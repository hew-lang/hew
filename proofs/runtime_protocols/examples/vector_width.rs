//! Runs the production vector module, the one Kani checks, on this target's
//! word width, beside a sequence model.
//!
//! Every history of three operations on two vectors runs from each starting
//! state, where the second vector begins as a copy of the first: plain vectors
//! share their backing until one is written, and vectors of elements that own
//! a resource never share. After each operation both vectors hold exactly their
//! model's elements in order, and each resource has one reference per element
//! that holds it. Once a history frees its vectors, every block it allocated
//! was freed once, with the layout it was allocated with, and every resource
//! was released. A freed or relocated block is overwritten first, so a read
//! through a backing its owner gave up is a wrong element.
//!
//! An index outside the vector, including one that a narrower word wraps back
//! inside it, reads, takes and truncates nothing.
//!
//! The run ends at the first history that breaks a rule, whose vectors may no
//! longer be safe to use.

use hew_cabi::value::{HewTypeOwnershipKind, HewValueLayout};
use hew_runtime_protocol_verification::vec::*;
use std::alloc::{GlobalAlloc, Layout, System};
use std::cell::Cell;
use std::ffi::c_void;
use std::fmt::Debug;
use std::ptr;
use std::sync::atomic::{AtomicUsize, Ordering};

const DEPTH: u32 = 3;

/// Records each block's layout before it and checks the one it is freed with.
struct Blocks;
static LIVE: AtomicUsize = AtomicUsize::new(0);
static MISFREED: AtomicUsize = AtomicUsize::new(0);

impl Blocks {
    fn outer(layout: Layout) -> (Layout, usize) {
        let align = layout.align().max(align_of::<Layout>());
        let offset = align.max(size_of::<Layout>());
        let outer = Layout::from_size_align(offset + layout.size(), align).unwrap();
        (outer, offset)
    }
}

// Reallocation is the trait's own: allocate, copy, free. Every growth moves.
unsafe impl GlobalAlloc for Blocks {
    unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
        let (outer, offset) = Self::outer(layout);
        let base = System.alloc(outer);
        if base.is_null() {
            return base;
        }
        let block = base.add(offset);
        block
            .sub(size_of::<Layout>())
            .cast::<Layout>()
            .write_unaligned(layout);
        LIVE.fetch_add(1, Ordering::Relaxed);
        block
    }

    unsafe fn dealloc(&self, block: *mut u8, layout: Layout) {
        let record = block.sub(size_of::<Layout>()).cast::<Layout>();
        if record.read_unaligned() != layout {
            MISFREED.fetch_add(1, Ordering::Relaxed);
            return;
        }
        let (outer, offset) = Self::outer(layout);
        record.write_unaligned(Layout::new::<[u64; 1 << 20]>());
        block.write_bytes(0xDD, layout.size());
        System.dealloc(block.sub(offset), outer);
        LIVE.fetch_sub(1, Ordering::Relaxed);
    }
}

#[global_allocator]
static BLOCKS: Blocks = Blocks;

#[derive(Default)]
struct Report {
    histories: u64,
    checks: u64,
    /// What the first history to break a rule broke.
    violations: Vec<String>,
    /// Writes to a vector whose backing the other vector shares.
    shared_writes: u64,
    /// Writes that moved a vector to a larger backing.
    growths: u64,
    /// Writes that reclaimed the prefix earlier removals consumed.
    compactions: u64,
}

impl Report {
    fn check(&mut self, holds: bool, violation: impl FnOnce() -> String) {
        self.checks += 1;
        if !holds {
            self.violations.push(violation());
        }
    }

    fn reach(&mut self, before: [HewVec; 2], after: [HewVec; 2], target: usize, writes: bool) {
        let (old, new) = (&before[target], &after[target]);
        if writes && !old.data.is_null() && backing(old) == backing(&before[1 - target]) {
            self.shared_writes += 1;
        }
        if new.cap > old.cap {
            self.growths += 1;
        }
        if old.front > 0 && new.front == 0 && new.cap == old.cap {
            self.compactions += 1;
        }
    }
}

fn backing(v: &HewVec) -> usize {
    v.data as usize - v.front * v.elem_size
}

fn header(v: *const HewVec) -> HewVec {
    // SAFETY: the copy is only compared; it owns nothing.
    unsafe { ptr::read(v) }
}

/// One operation on one of a history's two vectors.
#[derive(Clone, Copy, Debug)]
enum Op {
    Push,
    PushMoved,
    /// Push a copy of an element the vector holds.
    PushFirst,
    SetFirst,
    SetLastMoved,
    /// Overwrite the last element with a copy of the first.
    SetLastFromFirst,
    Pop,
    TakeLast,
    RemoveFirst,
    /// Remove the second element, if any, so a later one moves.
    RemoveSecond,
    RemoveLast,
    SwapEnds,
    TruncateToOne,
    Clear,
    AppendOther,
    AppendSelf,
    /// Replace the vector by a copy of the other.
    CopyOther,
    /// Replace the vector by a copy of the other's tail.
    SliceOther,
}

/// A kind of vector, and the elements a history gives it.
trait Subject {
    type Element: Clone + PartialEq + Debug;
    const OPS: &'static [Op];
    fn name() -> &'static str;
    fn new(&mut self) -> *mut HewVec;
    /// Run `op` on `v`, whose model is `model`, with `other` beside it.
    unsafe fn apply(
        &mut self,
        op: Op,
        v: &mut *mut HewVec,
        model: &mut Vec<Self::Element>,
        other: (*mut HewVec, &[Self::Element]),
        report: &mut Report,
    );
    unsafe fn element(&self, v: *mut HewVec, index: usize) -> Self::Element;
    unsafe fn free(&mut self, v: *mut HewVec);
    /// Every resource has one reference per element that holds it.
    fn check_owners(
        &self,
        held: [&[Self::Element]; 2],
        report: &mut Report,
        at: &dyn Fn() -> String,
    );
}

fn history<S: Subject>(mut subject: S, start: usize, ops: &[(usize, Op)], report: &mut Report) {
    let at = || format!("{} from {start}: {ops:?}", S::name());
    unsafe {
        let first = subject.new();
        let mut vectors = [first, hew_vec_clone(first)];
        let mut models = [Vec::new(), Vec::new()];
        let no_other = (ptr::null_mut(), &[][..]);
        for _ in 0..start {
            subject.apply(
                Op::PushMoved,
                &mut vectors[0],
                &mut models[0],
                no_other,
                report,
            );
        }
        let other = (vectors[0], &models[0].clone()[..]);
        subject.apply(
            Op::CopyOther,
            &mut vectors[1],
            &mut models[1],
            other,
            report,
        );
        for &(target, op) in ops {
            let before = vectors.map(|v| header(v));
            let other = (vectors[1 - target], &models[1 - target].clone()[..]);
            subject.apply(op, &mut vectors[target], &mut models[target], other, report);
            let replaced = matches!(op, Op::CopyOther | Op::SliceOther);
            let writes = !replaced && !matches!(op, Op::Pop | Op::TruncateToOne | Op::Clear);
            if !replaced {
                report.reach(before, vectors.map(|v| header(v)), target, writes);
            }
            for (v, model) in vectors.iter().zip(&models) {
                let held = header(*v);
                report.check(
                    held.len == model.len() && held.front + held.len <= held.cap,
                    || format!("{} holds {} of {}", at(), held.len, held.cap),
                );
                for index in 0..held.len.min(model.len()) {
                    let element = subject.element(*v, index);
                    report.check(element == model[index], || {
                        format!(
                            "{} reads {element:?} at {index}, not {:?}",
                            at(),
                            model[index]
                        )
                    });
                }
            }
            subject.check_owners([&models[0], &models[1]], report, &at);
            if !report.violations.is_empty() {
                return;
            }
        }
        for v in vectors {
            subject.free(v);
        }
    }
    subject.check_owners([&[], &[]], report, &at);
}

/// Every history of `DEPTH` operations, from each starting length.
fn histories<S: Subject>(subject: impl Fn() -> S, report: &mut Report) {
    let alphabet: Vec<(usize, Op)> = [0, 1]
        .into_iter()
        .flat_map(|target| S::OPS.iter().map(move |&op| (target, op)))
        .collect();
    for start in [0, 1, 3, 4] {
        for number in 0..alphabet.len().pow(DEPTH) {
            let mut rest = number;
            let ops: [_; DEPTH as usize] = std::array::from_fn(|_| {
                let op = alphabet[rest % alphabet.len()];
                rest /= alphabet.len();
                op
            });
            let live = LIVE.load(Ordering::Relaxed);
            history(subject(), start, &ops, report);
            report.histories += 1;
            if report.violations.is_empty() {
                let live = (live, LIVE.load(Ordering::Relaxed));
                let misfreed = MISFREED.load(Ordering::Relaxed);
                report.check(live.0 == live.1 && misfreed == 0, || {
                    format!(
                        "{} from {start}: {ops:?} has {misfreed} bad frees, {live:?} blocks",
                        S::name()
                    )
                });
            }
            if !report.violations.is_empty() {
                return;
            }
        }
    }
}

/// Plain elements of one width.
trait Scalar: Copy + PartialEq + Debug {
    fn numbered(number: u8) -> Self;
    unsafe fn vector() -> *mut HewVec;
    unsafe fn push(v: *mut HewVec, value: Self);
    unsafe fn get(v: *mut HewVec, index: i64) -> Self;
    unsafe fn set(v: *mut HewVec, index: i64, value: Self);
    unsafe fn pop(v: *mut HewVec) -> Self;
    unsafe fn remove_at(v: *mut HewVec, index: i64) -> Self;
    unsafe fn slice(v: *mut HewVec, start: i64, end: i64) -> *mut HewVec;
}

macro_rules! scalar {
    ($ty:ty, $new:ident, $push:ident, $get:ident, $set:ident, $pop:ident, $remove:ident, $slice:ident) => {
        impl Scalar for $ty {
            fn numbered(number: u8) -> Self {
                // Distinct in every byte, so a wrong stride is a wrong value.
                <$ty>::from_ne_bytes(std::array::from_fn(|byte| {
                    number.wrapping_add((byte as u8).wrapping_mul(29))
                }))
            }
            unsafe fn vector() -> *mut HewVec {
                $new()
            }
            unsafe fn push(v: *mut HewVec, value: Self) {
                $push(v, value);
            }
            unsafe fn get(v: *mut HewVec, index: i64) -> Self {
                $get(v, index)
            }
            unsafe fn set(v: *mut HewVec, index: i64, value: Self) {
                $set(v, index, value);
            }
            unsafe fn pop(v: *mut HewVec) -> Self {
                $pop(v)
            }
            unsafe fn remove_at(v: *mut HewVec, index: i64) -> Self {
                $remove(v, index)
            }
            unsafe fn slice(v: *mut HewVec, start: i64, end: i64) -> *mut HewVec {
                $slice(v, start, end)
            }
        }
    };
}
scalar!(
    u8,
    hew_vec_new_u8,
    hew_vec_push_u8,
    hew_vec_get_u8,
    hew_vec_set_u8,
    hew_vec_pop_u8,
    hew_vec_remove_at_u8,
    hew_vec_slice_range_bytesize
);
scalar!(
    i32,
    hew_vec_new,
    hew_vec_push_i32,
    hew_vec_get_i32,
    hew_vec_set_i32,
    hew_vec_pop_i32,
    hew_vec_remove_at_i32,
    hew_vec_slice_range_i32
);
scalar!(
    i64,
    hew_vec_new_i64,
    hew_vec_push_i64,
    hew_vec_get_i64,
    hew_vec_set_i64,
    hew_vec_pop_i64,
    hew_vec_remove_at_i64,
    hew_vec_slice_range_i64
);

#[derive(Default)]
struct Plain<T> {
    made: u8,
    element: std::marker::PhantomData<T>,
}

impl<T: Scalar> Plain<T> {
    fn fresh(&mut self) -> T {
        self.made += 1;
        T::numbered(self.made)
    }
}

impl<T: Scalar> Subject for Plain<T> {
    type Element = T;
    const OPS: &'static [Op] = &[
        Op::Push,
        Op::PushFirst,
        Op::SetFirst,
        Op::SetLastFromFirst,
        Op::Pop,
        Op::RemoveFirst,
        Op::RemoveSecond,
        Op::RemoveLast,
        Op::SwapEnds,
        Op::TruncateToOne,
        Op::Clear,
        Op::AppendOther,
        Op::AppendSelf,
        Op::CopyOther,
        Op::SliceOther,
    ];

    fn name() -> &'static str {
        std::any::type_name::<T>()
    }

    fn new(&mut self) -> *mut HewVec {
        unsafe { T::vector() }
    }

    unsafe fn apply(
        &mut self,
        op: Op,
        v: &mut *mut HewVec,
        model: &mut Vec<T>,
        (other, other_model): (*mut HewVec, &[T]),
        report: &mut Report,
    ) {
        let last = model.len() as i64 - 1;
        match op {
            Op::Push | Op::PushMoved => {
                let value = self.fresh();
                T::push(*v, value);
                model.push(value);
            }
            Op::Clear => {
                hew_vec_clear(*v);
                model.clear();
            }
            Op::AppendOther => {
                hew_vec_append(*v, other);
                model.extend_from_slice(other_model);
            }
            Op::AppendSelf => {
                hew_vec_append(*v, *v);
                model.extend_from_within(..);
            }
            Op::CopyOther => {
                hew_vec_free(*v);
                *v = hew_vec_clone(other);
                *model = other_model.to_vec();
                report.check(
                    header(*v).data == header(other).data || other_model.is_empty(),
                    || format!("a copied {} vector has its own backing", Self::name()),
                );
            }
            Op::SliceOther => {
                let start = other_model.len().min(1);
                hew_vec_free(*v);
                *v = T::slice(other, start as i64, other_model.len() as i64);
                *model = other_model[start..].to_vec();
            }
            _ if model.is_empty() => {}
            Op::PushFirst => {
                hew_vec_push_owned(*v, hew_vec_get_owned(*v, 0));
                model.push(model[0]);
            }
            Op::SetFirst => {
                model[0] = self.fresh();
                T::set(*v, 0, model[0]);
            }
            Op::SetLastFromFirst => {
                hew_vec_set_owned(*v, last, hew_vec_get_owned(*v, 0));
                *model.last_mut().unwrap() = model[0];
            }
            Op::Pop => {
                let popped = T::pop(*v);
                let expected = model.pop().unwrap();
                report.check(popped == expected, || {
                    format!("popped {popped:?}, not {expected:?}")
                });
            }
            Op::RemoveFirst | Op::RemoveSecond | Op::RemoveLast => {
                let index = match op {
                    Op::RemoveFirst => 0,
                    Op::RemoveSecond => last.min(1),
                    _ => last,
                };
                let removed = T::remove_at(*v, index);
                let expected = model.remove(index as usize);
                report.check(removed == expected, || {
                    format!("removed {removed:?}, not {expected:?}")
                });
            }
            Op::SwapEnds => {
                hew_vec_swap(*v, 0, last);
                model.swap(0, last as usize);
            }
            Op::TruncateToOne => {
                hew_vec_truncate(*v, 1);
                model.truncate(1);
            }
            Op::SetLastMoved | Op::TakeLast => {
                unreachable!("{op:?} is not a plain operation")
            }
        }
    }

    unsafe fn element(&self, v: *mut HewVec, index: usize) -> T {
        T::get(v, index as i64)
    }

    unsafe fn free(&mut self, v: *mut HewVec) {
        hew_vec_free(v);
    }

    fn check_owners(&self, _: [&[T]; 2], _: &mut Report, _: &dyn Fn() -> String) {}
}

/// An element that owns a reference to a counted resource. A zeroed slot, as
/// `take` leaves one, owns nothing.
#[repr(C)]
#[derive(Clone, Copy, Debug)]
struct Slot {
    references: *const Cell<isize>,
    scalar: u64,
}

unsafe extern "C" fn clone_slot(source: *const c_void, target: *mut c_void) -> i32 {
    let (source, target) = (&*source.cast::<Slot>(), &*target.cast::<Slot>());
    if source.references != target.references || source.scalar != target.scalar {
        return 1;
    }
    if let Some(references) = source.references.as_ref() {
        references.set(references.get() + 1);
    }
    0
}

unsafe extern "C-unwind" fn drop_slot(slot: *mut c_void) {
    if let Some(references) = (*slot.cast::<Slot>()).references.as_ref() {
        references.set(references.get() - 1);
    }
}

static SLOT: HewValueLayout = HewValueLayout {
    size: size_of::<Slot>(),
    align: align_of::<Slot>(),
    ownership_kind: HewTypeOwnershipKind::LayoutManaged,
    clone_fn: Some(clone_slot),
    drop_fn: Some(drop_slot),
    release_start: None,
    code_owner: ptr::null(),
    managed: ptr::null(),
};

/// Vectors of elements that own a resource. The model's element is the
/// resource's number and scalar, or nothing for a taken slot.
#[derive(Default)]
struct Owned {
    resources: Vec<Box<Cell<isize>>>,
}

type OwnedElement = Option<(usize, u64)>;

impl Owned {
    /// A slot owning the only reference to a new resource.
    fn fresh(&mut self) -> (Slot, OwnedElement) {
        let number = self.resources.len();
        let scalar = 0xA5A5_0000_0000_0001 + number as u64;
        self.resources.push(Box::new(Cell::new(1)));
        let references = ptr::from_ref(&*self.resources[number]);
        (Slot { references, scalar }, Some((number, scalar)))
    }

    /// What a slot holds.
    fn held(&self, slot: Slot) -> OwnedElement {
        let number = self
            .resources
            .iter()
            .position(|references| ptr::from_ref(&**references) == slot.references)?;
        Some((number, slot.scalar))
    }

    /// Run a move out of the vector, then release what it produced.
    unsafe fn moved_out(
        &self,
        expected: OwnedElement,
        report: &mut Report,
        move_out: impl FnOnce(*mut c_void) -> bool,
    ) {
        let mut out = Slot {
            references: ptr::null(),
            scalar: 0,
        };
        let moved = move_out((&raw mut out).cast());
        let found = self.held(out);
        report.check(moved && found == expected, || {
            format!("moved out {found:?}, not {expected:?}")
        });
        drop_slot((&raw mut out).cast());
    }
}

impl Subject for Owned {
    type Element = OwnedElement;
    const OPS: &'static [Op] = &[
        Op::Push,
        Op::PushMoved,
        Op::PushFirst,
        Op::SetFirst,
        Op::SetLastMoved,
        Op::SetLastFromFirst,
        Op::Pop,
        Op::TakeLast,
        Op::RemoveFirst,
        Op::RemoveSecond,
        Op::RemoveLast,
        Op::SwapEnds,
        Op::TruncateToOne,
        Op::Clear,
        Op::AppendOther,
        Op::AppendSelf,
        Op::CopyOther,
        Op::SliceOther,
    ];

    fn name() -> &'static str {
        "owned"
    }

    fn new(&mut self) -> *mut HewVec {
        unsafe { hew_vec_new_with_elem_layout(&raw const SLOT) }
    }

    unsafe fn apply(
        &mut self,
        op: Op,
        v: &mut *mut HewVec,
        model: &mut Vec<OwnedElement>,
        (other, other_model): (*mut HewVec, &[OwnedElement]),
        report: &mut Report,
    ) {
        let last = model.len() as i64 - 1;
        match op {
            Op::Push => {
                let (mut slot, element) = self.fresh();
                hew_vec_push_owned(*v, (&raw const slot).cast());
                drop_slot((&raw mut slot).cast());
                model.push(element);
            }
            Op::PushMoved => {
                let (slot, element) = self.fresh();
                hew_vec_push_owned_move(*v, (&raw const slot).cast());
                model.push(element);
            }
            Op::Clear => {
                hew_vec_clear(*v);
                model.clear();
            }
            Op::AppendOther => {
                hew_vec_append(*v, other);
                model.extend_from_slice(other_model);
            }
            Op::AppendSelf => {
                hew_vec_append(*v, *v);
                model.extend_from_within(..);
            }
            Op::CopyOther => {
                self.free(*v);
                *v = hew_vec_clone_owned(other);
                *model = other_model.to_vec();
                report.check(
                    header(*v).data != header(other).data || other_model.is_empty(),
                    || "a copied owned vector shares its backing".into(),
                );
            }
            Op::SliceOther => {
                let start = other_model.len().min(1);
                self.free(*v);
                *v = hew_vec_slice_range_owned(other, start as i64, other_model.len() as i64);
                *model = other_model[start..].to_vec();
            }
            _ if model.is_empty() => {}
            Op::PushFirst => {
                hew_vec_push_owned(*v, hew_vec_get_owned(*v, 0));
                model.push(model[0]);
            }
            Op::SetFirst => {
                let (mut slot, element) = self.fresh();
                hew_vec_set_owned(*v, 0, (&raw const slot).cast());
                drop_slot((&raw mut slot).cast());
                model[0] = element;
            }
            Op::SetLastMoved => {
                let (slot, element) = self.fresh();
                hew_vec_set_owned_move(*v, last, (&raw const slot).cast());
                *model.last_mut().unwrap() = element;
            }
            Op::SetLastFromFirst => {
                hew_vec_set_owned(*v, last, hew_vec_get_owned(*v, 0));
                *model.last_mut().unwrap() = model[0];
            }
            Op::Pop => {
                let expected = model.pop().unwrap();
                self.moved_out(expected, report, |out| hew_vec_pop_owned(*v, out) == 1);
            }
            Op::TakeLast => {
                let expected = model.last_mut().unwrap().take();
                self.moved_out(expected, report, |out| hew_vec_take_owned(*v, last, out));
            }
            Op::RemoveFirst | Op::RemoveSecond | Op::RemoveLast => {
                let index = match op {
                    Op::RemoveFirst => 0,
                    Op::RemoveSecond => last.min(1),
                    _ => last,
                };
                let expected = model.remove(index as usize);
                self.moved_out(expected, report, |out| {
                    hew_vec_remove_at_owned(*v, index, out) == 1
                });
            }
            Op::SwapEnds => {
                hew_vec_swap(*v, 0, last);
                model.swap(0, last as usize);
            }
            Op::TruncateToOne => {
                hew_vec_truncate(*v, 1);
                model.truncate(1);
            }
        }
    }

    /// A copy read out of the vector, checked against the borrowed slot.
    unsafe fn element(&self, v: *mut HewVec, index: usize) -> OwnedElement {
        let borrowed = hew_vec_get_owned(v, index as i64).cast::<Slot>().read();
        let mut copy = Slot {
            references: ptr::null(),
            scalar: 0,
        };
        let found = hew_vec_get_clone(v, index as i64, (&raw mut copy).cast());
        let element = self.held(copy);
        drop_slot((&raw mut copy).cast());
        (found && self.held(borrowed) == element)
            .then_some(element)
            .flatten()
    }

    unsafe fn free(&mut self, v: *mut HewVec) {
        hew_vec_clear(v);
        hew_vec_free_owned(v);
    }

    fn check_owners(
        &self,
        held: [&[OwnedElement]; 2],
        report: &mut Report,
        at: &dyn Fn() -> String,
    ) {
        for (number, references) in self.resources.iter().enumerate() {
            let expected = held
                .into_iter()
                .flatten()
                .flatten()
                .filter(|&&(resource, _)| resource == number)
                .count();
            let found = references.get();
            report.check(found == expected as isize, || {
                format!(
                    "{} leaves resource {number} with {found} of {expected}",
                    at()
                )
            });
        }
    }
}

/// Indices outside a three-element vector, as 64-bit values and as a 32-bit
/// word would narrow them.
const OUTSIDE: [i64; 7] = [
    -1,
    -4_294_967_296,
    -4_294_967_295,
    3,
    4_294_967_296,
    4_294_967_297,
    i64::MAX,
];

unsafe fn refused_reads(report: &mut Report) {
    for index in OUTSIDE {
        for op in 0..4 {
            let v = hew_vec_new();
            for value in [11, 22, 33] {
                hew_vec_push_i32(v, value);
            }
            let mut out = -99i32;
            let found = match op {
                0 => hew_vec_get_clone(v, index, (&raw mut out).cast()),
                1 => hew_vec_borrow_owned(v, index, (&raw mut out).cast()),
                2 => hew_vec_take_owned(v, index, (&raw mut out).cast()),
                _ => {
                    hew_vec_truncate(v, index);
                    false
                }
            };
            let len = header(v).len;
            report.check(!found && out == -99 && len == 3, || {
                format!("op {op} at {index} found {found}, {out}, length {len}")
            });
            for (i, value) in [11, 22, 33].into_iter().take(len).enumerate() {
                let kept = hew_vec_get_i32(v, i as i64) == value;
                report.check(kept, || format!("op {op} at {index} changed element {i}"));
            }
            hew_vec_free(v);
        }
    }
}

fn main() {
    let mut report = Report::default();
    unsafe { refused_reads(&mut report) };
    let subjects: [fn(&mut Report); 4] = [
        |report| histories(Plain::<u8>::default, report),
        |report| histories(Plain::<i32>::default, report),
        |report| histories(Plain::<i64>::default, report),
        |report| histories(Owned::default, report),
    ];
    for subject in subjects {
        if report.violations.is_empty() {
            subject(&mut report);
        }
    }
    if report.violations.is_empty() {
        for (path, count) in [
            ("a write to a shared backing", report.shared_writes),
            ("a growth", report.growths),
            ("a reclaimed prefix", report.compactions),
        ] {
            report.check(count > 0, || format!("no history reached {path}"));
        }
    }
    let violations: Vec<_> = report
        .violations
        .iter()
        .map(|violation| format!("\"{}\"", violation.replace('"', "'")))
        .collect();
    println!(
        "{{\"pointer_bits\":{},\"histories\":{},\"checks\":{},\"violations\":[{}]}}",
        usize::BITS,
        report.histories,
        report.checks,
        violations.join(",")
    );
}
