//! Runs the production vector module, the one Kani checks, on this target's
//! word width, beside a sequence model.
//!
//! Every history of three operations on two vectors runs from each starting
//! length, on one thread. The second vector begins as a copy of the first:
//! plain vectors share their backing until one is written, and vectors of
//! elements that own a resource never share. Each entry point runs alone.
//!
//! Vectors with a value descriptor run the entry points compiled Hew calls, and
//! the wrappers that check an invocation's quota with no invocation. Their
//! elements own a resource, are plain records aligned above the word, or have
//! no size. Vectors of each plain scalar, of records by type layout and of
//! elements by size alone run the entry points of runtime and library code.
//!
//! After each operation both vectors hold exactly their model's elements in
//! order, and each resource has one reference per element that holds it. Once
//! a history frees its vectors, every block it allocated was freed once, with
//! the layout it was allocated with, and every resource was released. A freed
//! or relocated block is overwritten first, so a read through a backing its
//! owner gave up is a wrong element.
//!
//! An index outside the vector, including one that a narrower word wraps back
//! inside it, reads, takes and truncates nothing. A missing element is refused
//! where the element has bytes or is copied or released.
//!
//! The run ends at the first history that breaks a rule, whose vectors may no
//! longer be safe to use. It fails unless some history grew a backing, some
//! reclaimed a consumed prefix, and some ran each operation on a backing the
//! other vector shares.

use hew_cabi::value::{HewTypeOwnershipKind, HewValueLayout};
use hew_cabi::vec::HewTypeLayout;
use hew_runtime_protocol_verification::vec::*;
use hew_runtime_protocol_verification::vector_host::release_walker::hew_release_sync;
use std::alloc::{GlobalAlloc, Layout, System};
use std::cell::Cell;
use std::ffi::c_void;
use std::fmt::Debug;
use std::marker::PhantomData;
use std::ptr;
use std::sync::atomic::{AtomicUsize, Ordering};

/// Operations in one history.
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
    /// Runs of each of the subject's operations on a vector whose backing the
    /// other vector shares.
    shared: Vec<u64>,
    /// Operations that moved a vector to a larger backing.
    growths: u64,
    /// Operations that reclaimed the prefix earlier removals consumed.
    compactions: u64,
}

impl Report {
    fn check(&mut self, holds: bool, violation: impl FnOnce() -> String) {
        self.checks += 1;
        if !holds {
            self.violations.push(violation());
        }
    }

    fn reach(
        &mut self,
        op: usize,
        before: [HewVec; 2],
        after: [HewVec; 2],
        target: usize,
        at: &dyn Fn() -> String,
    ) {
        let (old, new) = (&before[target], &after[target]);
        if shares(old, &before[1 - target]) {
            self.shared[op] += 1;
        }
        if new.cap > old.cap {
            self.growths += 1;
        }
        if old.front > 0 && new.front == 0 && new.cap == old.cap {
            self.compactions += 1;
            if !shares(old, &before[1 - target]) {
                self.check(backing(new) == backing(old), || {
                    format!("{} reclaimed a prefix in a new backing", at())
                });
            }
        }
    }
}

fn backing(v: &HewVec) -> usize {
    v.data as usize - v.front * v.elem_size
}

fn shares(v: &HewVec, other: &HewVec) -> bool {
    !v.data.is_null() && backing(v) == backing(other)
}

fn header(v: *const HewVec) -> HewVec {
    // SAFETY: the copy is only compared; it owns nothing.
    unsafe { ptr::read(v) }
}

/// How an operation enters the runtime.
#[derive(Clone, Copy, Debug)]
enum Via {
    Direct,
    /// Through the wrapper that checks an invocation's quota, with none.
    Managed,
}

/// One operation on one of a history's two vectors.
#[derive(Clone, Copy, Debug)]
enum Op {
    Push(Via),
    PushMoved(Via),
    /// Push a copy of an element the vector holds.
    PushFirst(Via),
    SetFirst(Via),
    SetLastMoved(Via),
    /// Overwrite the last element with a copy of the first.
    SetLastFromFirst(Via),
    Pop,
    TakeLast,
    RemoveFirst,
    /// Remove the second element, if any, so a later one moves.
    RemoveSecond,
    RemoveLast,
    /// Remove the first element equal to the last.
    RemoveValue,
    /// Give the vector a backing of its own.
    Detach,
    SwapEnds,
    /// Swap the second element, if any, with the last.
    SwapSecond,
    Sort,
    Reverse,
    TruncateToOne,
    Clear,
    AppendOther(Via),
    AppendSelf(Via),
    /// Replace the vector by a copy of the other.
    CopyOther,
    /// Replace the vector by a copy of the other without its ends, where it
    /// has a middle, or its tail.
    SliceOther,
}

impl Op {
    fn replaces(self) -> bool {
        matches!(self, Self::CopyOther | Self::SliceOther)
    }

    /// The index a swap exchanges with `last`, the vector's last.
    fn swapped(self, last: i64) -> i64 {
        match self {
            Self::SwapSecond => last.min(1),
            _ => 0,
        }
    }

    /// The index a removal takes, where the vector's last is `last`.
    fn removed(self, last: i64) -> i64 {
        match self {
            Self::RemoveFirst => 0,
            Self::RemoveSecond => last.min(1),
            _ => last,
        }
    }
}

/// The elements `SliceOther` takes of `len`.
fn middle(len: usize) -> std::ops::Range<usize> {
    len.min(1)..if len > 2 { len - 1 } else { len }
}

/// A kind of vector, and the elements a history gives it.
trait Subject {
    type Element: Clone + PartialEq + Debug;
    const OPS: &'static [Op];
    /// Whether a copy shares its source's backing until one is written.
    const SHARES: bool;
    fn name() -> &'static str;
    /// An empty vector for a history that starts with `start` elements.
    fn new(&mut self, start: usize) -> *mut HewVec;
    /// The capacity such a vector begins with.
    fn capacity(_start: usize) -> usize {
        0
    }
    unsafe fn copy(v: *const HewVec) -> *mut HewVec;
    /// Run `op` on `v`, whose model is `model`, with `other` beside it.
    unsafe fn apply(
        &mut self,
        op: Op,
        v: &mut *mut HewVec,
        model: &mut Vec<Self::Element>,
        other: (*mut HewVec, &[Self::Element]),
        report: &mut Report,
    );
    /// What every read of an element returns, or nothing if two disagree.
    unsafe fn element(&self, v: *mut HewVec, index: usize) -> Option<Self::Element>;
    /// Free a vector and its elements, alone or within a walk.
    unsafe fn free(&mut self, v: *mut HewVec, within_walk: bool);
    /// Every resource has one reference per element that holds it.
    fn check_owners(
        &self,
        _held: [&[Self::Element]; 2],
        _report: &mut Report,
        _at: &dyn Fn() -> String,
    ) {
    }
}

fn label<S: Subject>(start: usize, ops: &[(usize, usize)]) -> String {
    let ops: Vec<_> = ops
        .iter()
        .map(|&(target, op)| (target, S::OPS[op]))
        .collect();
    format!("{} from {start}: {ops:?}", S::name())
}

/// Run the operations `ops` numbers, each on one of the two vectors.
fn history<S: Subject>(mut subject: S, start: usize, ops: &[(usize, usize)], report: &mut Report) {
    let at = || label::<S>(start, ops);
    unsafe {
        let first = subject.new(start);
        let cap = header(first).cap;
        report.check(cap == S::capacity(start), || {
            format!("{} begins with capacity {cap}", at())
        });
        let mut vectors = [first, S::copy(first)];
        let mut models = [Vec::new(), Vec::new()];
        let no_other = (ptr::null_mut(), &[][..]);
        for _ in 0..start {
            let push = Op::PushMoved(Via::Direct);
            subject.apply(push, &mut vectors[0], &mut models[0], no_other, report);
        }
        let other = (vectors[0], &models[0].clone()[..]);
        subject.apply(
            Op::CopyOther,
            &mut vectors[1],
            &mut models[1],
            other,
            report,
        );
        for &(target, number) in ops {
            let op = S::OPS[number];
            let before = vectors.map(|v| header(v));
            let other = (vectors[1 - target], &models[1 - target].clone()[..]);
            subject.apply(op, &mut vectors[target], &mut models[target], other, report);
            if !op.replaces() {
                report.reach(number, before, vectors.map(|v| header(v)), target, &at);
            }
            for (&v, model) in vectors.iter().zip(&models) {
                let held = header(v);
                report.check(
                    held.len == model.len()
                        && hew_vec_len(v) == model.len() as i64
                        && hew_vec_is_empty(v) == model.is_empty()
                        && held.front + held.len <= held.cap,
                    || format!("{} holds {} of {}", at(), held.len, held.cap),
                );
                for index in 0..held.len.min(model.len()) {
                    let element = subject.element(v, index);
                    report.check(element.as_ref() == Some(&model[index]), || {
                        let expected = &model[index];
                        format!("{} reads {element:?} at {index}, not {expected:?}", at())
                    });
                }
            }
            subject.check_owners([&models[0], &models[1]], report, &at);
            if !report.violations.is_empty() {
                return;
            }
        }
        for (v, within_walk) in vectors.into_iter().zip([false, true]) {
            subject.free(v, within_walk);
        }
    }
    subject.check_owners([&[], &[]], report, &at);
}

/// Every history of `DEPTH` operations, from each starting length.
fn histories<S: Subject + Default>(report: &mut Report) {
    report.shared = vec![0; S::OPS.len()];
    let alphabet: Vec<(usize, usize)> = [0, 1]
        .into_iter()
        .flat_map(|target| (0..S::OPS.len()).map(move |op| (target, op)))
        .collect();
    let mut ops = [alphabet[0]; DEPTH as usize];
    for start in [0, 1, 3, 4] {
        for number in 0..alphabet.len().pow(DEPTH) {
            let mut rest = number;
            for op in &mut ops {
                *op = alphabet[rest % alphabet.len()];
                rest /= alphabet.len();
            }
            let live = LIVE.load(Ordering::Relaxed);
            history(S::default(), start, &ops, report);
            report.histories += 1;
            if report.violations.is_empty() {
                let live = (live, LIVE.load(Ordering::Relaxed));
                let misfreed = MISFREED.load(Ordering::Relaxed);
                report.check(live.0 == live.1 && misfreed == 0, || {
                    let at = label::<S>(start, &ops);
                    format!("{at} has {misfreed} bad frees, {live:?} blocks")
                });
            }
            if !report.violations.is_empty() {
                return;
            }
        }
    }
    for (number, op) in S::OPS.iter().enumerate() {
        if S::SHARES && !op.replaces() {
            report.check(report.shared[number] > 0, || {
                format!("no history ran {op:?} on a shared {} backing", S::name())
            });
        }
    }
}

/// Bytes of a plain element, distinct in each byte, so that a wrong stride is
/// a wrong value.
fn numbered<const N: usize>(number: u8) -> [u8; N] {
    std::array::from_fn(|byte| number.wrapping_add((byte as u8).wrapping_mul(29)))
}

/// The entry points for one kind of plain element.
trait Family {
    type Element: Copy + PartialEq + Debug;
    const OPS: &'static [Op];
    fn numbered(number: u8) -> Self::Element;
    unsafe fn vector() -> *mut HewVec;
    unsafe fn push(v: *mut HewVec, value: Self::Element);
    unsafe fn push_first(v: *mut HewVec) {
        hew_vec_push_owned(v, hew_vec_get_owned(v, 0));
    }
    unsafe fn get(v: *mut HewVec, index: i64) -> Self::Element;
    unsafe fn set(v: *mut HewVec, index: i64, value: Self::Element);
    unsafe fn set_from_first(v: *mut HewVec, index: i64) {
        hew_vec_set_owned(v, index, hew_vec_get_owned(v, 0));
    }
    unsafe fn pop(v: *mut HewVec) -> Self::Element;
    unsafe fn remove_at(v: *mut HewVec, index: i64) -> Self::Element;
    unsafe fn copy(v: *const HewVec) -> *mut HewVec {
        hew_vec_clone(v)
    }
    unsafe fn slice(_v: *mut HewVec, _start: i64, _end: i64) -> *mut HewVec {
        unreachable!("no slice entry point")
    }
    unsafe fn remove_value(_v: *mut HewVec, _value: Self::Element) {
        unreachable!("no entry point removes a value")
    }
    unsafe fn sort(_v: *mut HewVec, _model: &mut [Self::Element]) {
        unreachable!("no sort entry point")
    }
    unsafe fn reverse(_v: *mut HewVec) {
        unreachable!("no reverse entry point")
    }
}

macro_rules! family_ops {
    ($($op:expr,)*) => {
        &[
            Op::Push(Via::Direct),
            Op::PushFirst(Via::Direct),
            Op::SetFirst(Via::Direct),
            Op::SetLastMoved(Via::Direct),
            Op::SetLastFromFirst(Via::Direct),
            Op::Pop,
            Op::RemoveFirst,
            Op::RemoveSecond,
            Op::RemoveLast,
            Op::SwapEnds,
            Op::SwapSecond,
            Op::TruncateToOne,
            Op::Clear,
            Op::AppendOther(Via::Direct),
            Op::AppendSelf(Via::Direct),
            Op::CopyOther,
            $($op,)*
        ]
    };
}

macro_rules! scalar {
    (
        $ty:ty, $number:ident => $value:expr, $new:ident, $push:ident, $get:ident, $set:ident,
        $pop:ident, $remove:ident
        $(, slice $slice:ident)? $(, remove $value_of:ident)? $(, sort $sort:ident $order:path)?
        $(, reverse $reverse:ident)?
    ) => {
        impl Family for $ty {
            type Element = $ty;
            const OPS: &'static [Op] = family_ops!(
                $({ let _ = stringify!($slice); Op::SliceOther },)?
                $({ let _ = stringify!($value_of); Op::RemoveValue },)?
                $({ let _ = stringify!($sort); Op::Sort },)?
                $({ let _ = stringify!($reverse); Op::Reverse },)?
            );
            fn numbered($number: u8) -> $ty {
                $value
            }
            unsafe fn vector() -> *mut HewVec {
                $new()
            }
            unsafe fn push(v: *mut HewVec, value: $ty) {
                $push(v, value);
            }
            unsafe fn get(v: *mut HewVec, index: i64) -> $ty {
                $get(v, index)
            }
            unsafe fn set(v: *mut HewVec, index: i64, value: $ty) {
                $set(v, index, value);
            }
            unsafe fn pop(v: *mut HewVec) -> $ty {
                $pop(v)
            }
            unsafe fn remove_at(v: *mut HewVec, index: i64) -> $ty {
                $remove(v, index)
            }
            $(unsafe fn slice(v: *mut HewVec, start: i64, end: i64) -> *mut HewVec {
                $slice(v, start, end)
            })?
            $(unsafe fn remove_value(v: *mut HewVec, value: $ty) {
                $value_of(v, value);
            })?
            $(unsafe fn sort(v: *mut HewVec, model: &mut [$ty]) {
                $sort(v);
                model.sort_by($order);
            })?
            $(unsafe fn reverse(v: *mut HewVec) {
                $reverse(v);
            })?
        }
    };
}

scalar!(
    bool, number => number % 2 == 1, hew_vec_new_bool, hew_vec_push_bool, hew_vec_get_bool,
    hew_vec_set_bool, hew_vec_pop_bool, hew_vec_remove_at_bool,
    slice hew_vec_slice_range_bytesize
);
scalar!(
    i8, number => i8::from_ne_bytes(numbered(number)), hew_vec_new_i8, hew_vec_push_i8,
    hew_vec_get_i8, hew_vec_set_i8, hew_vec_pop_i8, hew_vec_remove_at_i8,
    slice hew_vec_slice_range_bytesize
);
scalar!(
    u8, number => number, hew_vec_new_u8, hew_vec_push_u8, hew_vec_get_u8, hew_vec_set_u8,
    hew_vec_pop_u8, hew_vec_remove_at_u8, slice hew_vec_slice_range_bytesize
);
scalar!(
    i16, number => i16::from_ne_bytes(numbered(number)), hew_vec_new_i16, hew_vec_push_i16,
    hew_vec_get_i16, hew_vec_set_i16, hew_vec_pop_i16, hew_vec_remove_at_i16
);
scalar!(
    u16, number => u16::from_ne_bytes(numbered(number)), hew_vec_new_u16, hew_vec_push_u16,
    hew_vec_get_u16, hew_vec_set_u16, hew_vec_pop_u16, hew_vec_remove_at_u16
);
scalar!(
    i32, number => i32::from_ne_bytes(numbered(number)), hew_vec_new, hew_vec_push_i32,
    hew_vec_get_i32, hew_vec_set_i32, hew_vec_pop_i32, hew_vec_remove_at_i32,
    slice hew_vec_slice_range_i32, remove hew_vec_remove_i32, sort hew_vec_sort_i32 i32::cmp,
    reverse hew_vec_reverse_i32
);
scalar!(
    i64, number => i64::from_ne_bytes(numbered(number)), hew_vec_new_i64, hew_vec_push_i64,
    hew_vec_get_i64, hew_vec_set_i64, hew_vec_pop_i64, hew_vec_remove_at_i64,
    slice hew_vec_slice_range_i64, remove hew_vec_remove_i64, sort hew_vec_sort_i64 i64::cmp
);
scalar!(
    f32, number => f32::from_ne_bytes(numbered(number)), hew_vec_new_f32, hew_vec_push_f32,
    hew_vec_get_f32, hew_vec_set_f32, hew_vec_pop_f32, hew_vec_remove_at_f32
);
scalar!(
    f64, number => f64::from_ne_bytes(numbered(number)), hew_vec_new_f64, hew_vec_push_f64,
    hew_vec_get_f64, hew_vec_set_f64, hew_vec_pop_f64, hew_vec_remove_at_f64,
    slice hew_vec_slice_range_f64, remove hew_vec_remove_f64, sort hew_vec_sort_f64 f64::total_cmp
);
scalar!(
    *mut c_void, number => usize::from_ne_bytes(numbered(number)) as *mut c_void,
    hew_vec_new_ptr, hew_vec_push_ptr, hew_vec_get_ptr, hew_vec_set_ptr, hew_vec_pop_ptr,
    hew_vec_remove_at_ptr, slice hew_vec_slice_range_ptr, remove hew_vec_remove_ptr
);

/// Bytes of a record whose size is no power of two.
type Bytes = [u8; 12];

/// What a move out of a vector produced, or zeros, which no element is.
fn moved_out(status: i32, out: Bytes) -> Bytes {
    if status == 1 {
        out
    } else {
        [0; _]
    }
}

/// Records by type layout.
struct TypeLayout;

static TYPE_LAYOUT: HewTypeLayout = HewTypeLayout {
    size: size_of::<Bytes>(),
    align: 4,
    ownership_kind: HewTypeOwnershipKind::Plain,
};

impl Family for TypeLayout {
    type Element = Bytes;
    const OPS: &'static [Op] = family_ops!(Op::SliceOther,);
    fn numbered(number: u8) -> Bytes {
        numbered(number)
    }
    unsafe fn vector() -> *mut HewVec {
        hew_vec_new_with_layout(&raw const TYPE_LAYOUT)
    }
    unsafe fn push(v: *mut HewVec, value: Bytes) {
        hew_vec_push_layout(v, (&raw const value).cast(), &raw const TYPE_LAYOUT);
    }
    unsafe fn push_first(v: *mut HewVec) {
        let first = hew_vec_get_layout(v, 0, &raw const TYPE_LAYOUT);
        hew_vec_push_layout(v, first, &raw const TYPE_LAYOUT);
    }
    unsafe fn get(v: *mut HewVec, index: i64) -> Bytes {
        *hew_vec_get_layout(v, index, &raw const TYPE_LAYOUT).cast()
    }
    unsafe fn set(v: *mut HewVec, index: i64, value: Bytes) {
        hew_vec_set_layout(v, index, (&raw const value).cast(), &raw const TYPE_LAYOUT);
    }
    unsafe fn set_from_first(v: *mut HewVec, index: i64) {
        let first = hew_vec_get_layout(v, 0, &raw const TYPE_LAYOUT);
        hew_vec_set_layout(v, index, first, &raw const TYPE_LAYOUT);
    }
    unsafe fn pop(v: *mut HewVec) -> Bytes {
        let mut out = [0; _];
        let status = hew_vec_pop_layout(v, (&raw mut out).cast(), &raw const TYPE_LAYOUT);
        moved_out(status, out)
    }
    unsafe fn remove_at(v: *mut HewVec, index: i64) -> Bytes {
        let mut out = [0; _];
        let status =
            hew_vec_remove_at_layout(v, index, (&raw mut out).cast(), &raw const TYPE_LAYOUT);
        moved_out(status, out)
    }
    unsafe fn copy(v: *const HewVec) -> *mut HewVec {
        hew_vec_clone_layout(v, &raw const TYPE_LAYOUT)
    }
    unsafe fn slice(v: *mut HewVec, start: i64, end: i64) -> *mut HewVec {
        hew_vec_slice_range_layout(v, start, end, &raw const TYPE_LAYOUT)
    }
}

/// Elements by size alone.
struct SizeOnly;

impl Family for SizeOnly {
    type Element = Bytes;
    const OPS: &'static [Op] = family_ops!(Op::SliceOther,);
    fn numbered(number: u8) -> Bytes {
        numbered(number)
    }
    unsafe fn vector() -> *mut HewVec {
        hew_vec_new_generic(size_of::<Bytes>() as i64, 0)
    }
    unsafe fn push(v: *mut HewVec, value: Bytes) {
        hew_vec_push_generic(v, (&raw const value).cast());
    }
    unsafe fn push_first(v: *mut HewVec) {
        hew_vec_push_generic(v, hew_vec_get_generic(v, 0));
    }
    unsafe fn get(v: *mut HewVec, index: i64) -> Bytes {
        *hew_vec_get_generic(v, index).cast()
    }
    unsafe fn set(v: *mut HewVec, index: i64, value: Bytes) {
        hew_vec_set_generic(v, index, (&raw const value).cast());
    }
    unsafe fn set_from_first(v: *mut HewVec, index: i64) {
        hew_vec_set_generic(v, index, hew_vec_get_generic(v, 0));
    }
    unsafe fn pop(v: *mut HewVec) -> Bytes {
        let mut out = [0; _];
        let status = hew_vec_pop_generic(v, (&raw mut out).cast());
        moved_out(status, out)
    }
    unsafe fn remove_at(v: *mut HewVec, index: i64) -> Bytes {
        let mut out = [0; _];
        let status = hew_vec_remove_at_owned(v, index, (&raw mut out).cast());
        moved_out(status, out)
    }
    unsafe fn slice(v: *mut HewVec, start: i64, end: i64) -> *mut HewVec {
        hew_vec_slice_range_bytesize(v, start, end)
    }
}

/// Vectors of one kind of plain element, through its entry points.
struct Plain<F> {
    made: u8,
    family: PhantomData<F>,
}

impl<F> Default for Plain<F> {
    fn default() -> Self {
        Self {
            made: 0,
            family: PhantomData,
        }
    }
}

impl<F: Family> Plain<F> {
    fn fresh(&mut self) -> F::Element {
        self.made += 1;
        F::numbered(self.made)
    }
}

impl<F: Family> Subject for Plain<F> {
    type Element = F::Element;
    const OPS: &'static [Op] = F::OPS;
    const SHARES: bool = true;

    fn name() -> &'static str {
        std::any::type_name::<F>()
    }

    fn new(&mut self, _start: usize) -> *mut HewVec {
        unsafe { F::vector() }
    }

    unsafe fn copy(v: *const HewVec) -> *mut HewVec {
        F::copy(v)
    }

    unsafe fn apply(
        &mut self,
        op: Op,
        v: &mut *mut HewVec,
        model: &mut Vec<F::Element>,
        (other, other_model): (*mut HewVec, &[F::Element]),
        report: &mut Report,
    ) {
        let last = model.len() as i64 - 1;
        match op {
            Op::Push(_) | Op::PushMoved(_) => {
                let value = self.fresh();
                F::push(*v, value);
                model.push(value);
            }
            Op::Clear => {
                hew_vec_clear(*v);
                model.clear();
            }
            Op::AppendOther(_) => {
                hew_vec_append(*v, other);
                model.extend_from_slice(other_model);
            }
            Op::AppendSelf(_) => {
                hew_vec_append(*v, *v);
                model.extend_from_within(..);
            }
            Op::CopyOther => {
                hew_vec_free(*v);
                *v = F::copy(other);
                *model = other_model.to_vec();
                report.check(
                    shares(&header(*v), &header(other)) || other_model.is_empty(),
                    || format!("a copied {} vector has its own backing", Self::name()),
                );
            }
            Op::SliceOther => {
                let range = middle(other_model.len());
                hew_vec_free(*v);
                *v = F::slice(other, range.start as i64, range.end as i64);
                *model = other_model[range].to_vec();
            }
            Op::Sort => F::sort(*v, model),
            Op::Reverse => {
                F::reverse(*v);
                model.reverse();
            }
            Op::RemoveValue => {
                let value = model.last().copied().unwrap_or_else(|| self.fresh());
                F::remove_value(*v, value);
                if let Some(first) = model.iter().position(|&held| held == value) {
                    model.remove(first);
                }
            }
            _ if model.is_empty() => {}
            Op::PushFirst(_) => {
                F::push_first(*v);
                model.push(model[0]);
            }
            Op::SetFirst(_) => {
                model[0] = self.fresh();
                F::set(*v, 0, model[0]);
            }
            Op::SetLastMoved(_) => {
                let value = self.fresh();
                F::set(*v, last, value);
                *model.last_mut().unwrap() = value;
            }
            Op::SetLastFromFirst(_) => {
                F::set_from_first(*v, last);
                *model.last_mut().unwrap() = model[0];
            }
            Op::Pop => {
                let popped = F::pop(*v);
                let expected = model.pop().unwrap();
                report.check(popped == expected, || {
                    format!("popped {popped:?}, not {expected:?}")
                });
            }
            Op::RemoveFirst | Op::RemoveSecond | Op::RemoveLast => {
                let index = op.removed(last);
                let removed = F::remove_at(*v, index);
                let expected = model.remove(index as usize);
                report.check(removed == expected, || {
                    format!("removed {removed:?}, not {expected:?}")
                });
            }
            Op::SwapEnds | Op::SwapSecond => {
                let first = op.swapped(last);
                hew_vec_swap(*v, first, last);
                model.swap(first as usize, last as usize);
            }
            Op::TruncateToOne => {
                hew_vec_truncate(*v, 1);
                model.truncate(1);
            }
            Op::TakeLast | Op::Detach => {
                unreachable!("{op:?} is not a plain operation")
            }
        }
    }

    unsafe fn element(&self, v: *mut HewVec, index: usize) -> Option<F::Element> {
        let index = index as i64;
        let element = F::get(v, index);
        let mut alias = std::mem::zeroed::<F::Element>();
        let aliased = hew_vec_borrow_owned(v, index, (&raw mut alias).cast());
        let mut copy = std::mem::zeroed::<F::Element>();
        let copied = hew_vec_get_clone(v, index, (&raw mut copy).cast());
        (aliased && copied && alias == element && copy == element).then_some(element)
    }

    unsafe fn free(&mut self, v: *mut HewVec, _within_walk: bool) {
        hew_vec_free(v);
    }
}

/// One kind of element with a value descriptor.
trait Described: Default {
    type Slot: Copy;
    /// The element in the model; a taken slot's is the default.
    type Element: Clone + Default + PartialEq + Debug;
    const SHARES: bool;
    fn layout() -> &'static HewValueLayout;
    /// A slot that owns a new element.
    fn fresh(&mut self) -> (Self::Slot, Self::Element);
    /// What a slot holds.
    fn held(&self, slot: &Self::Slot) -> Self::Element;
    /// Release what a slot owns.
    unsafe fn release(_slot: &mut Self::Slot) {}
    fn check_owners(
        &self,
        _held: [&[Self::Element]; 2],
        _report: &mut Report,
        _at: &dyn Fn() -> String,
    ) {
    }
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

/// Elements that own a resource. The model's element is the resource's number
/// and scalar, or nothing for a taken slot.
#[derive(Default)]
struct Owned {
    resources: Vec<Box<Cell<isize>>>,
}

static OWNED: HewValueLayout = HewValueLayout {
    size: size_of::<Slot>(),
    align: align_of::<Slot>(),
    ownership_kind: HewTypeOwnershipKind::LayoutManaged,
    clone_fn: Some(clone_slot),
    drop_fn: Some(drop_slot),
    release_start: None,
    code_owner: ptr::null(),
    managed: ptr::null(),
};

impl Described for Owned {
    type Slot = Slot;
    type Element = Option<(usize, u64)>;
    const SHARES: bool = false;

    fn layout() -> &'static HewValueLayout {
        &OWNED
    }

    fn fresh(&mut self) -> (Slot, Self::Element) {
        let number = self.resources.len();
        let scalar = 0xA5A5_0000_0000_0001 + number as u64;
        self.resources.push(Box::new(Cell::new(1)));
        let references = ptr::from_ref(&*self.resources[number]);
        (Slot { references, scalar }, Some((number, scalar)))
    }

    fn held(&self, slot: &Slot) -> Self::Element {
        let number = self
            .resources
            .iter()
            .position(|references| ptr::from_ref(&**references) == slot.references)?;
        Some((number, slot.scalar))
    }

    unsafe fn release(slot: &mut Slot) {
        drop_slot(ptr::from_mut(slot).cast());
    }

    fn check_owners(
        &self,
        held: [&[Self::Element]; 2],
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

/// A plain record whose alignment exceeds the word and whose size is no power
/// of two.
#[repr(C, align(32))]
#[derive(Clone, Copy)]
struct Wide([u8; 96]);

/// Plain records. The model's element is the record's number, zero for a
/// taken slot, or nothing for bytes that are neither.
#[derive(Default)]
struct Record {
    made: u8,
}

static RECORD: HewValueLayout = HewValueLayout {
    size: size_of::<Wide>(),
    align: align_of::<Wide>(),
    ownership_kind: HewTypeOwnershipKind::Plain,
    clone_fn: None,
    drop_fn: None,
    release_start: None,
    code_owner: ptr::null(),
    managed: ptr::null(),
};

/// A record's number.
#[derive(Clone, Copy, Debug, PartialEq)]
struct Number(Option<u8>);

impl Default for Number {
    fn default() -> Self {
        Self(Some(0))
    }
}

impl Described for Record {
    type Slot = Wide;
    type Element = Number;
    const SHARES: bool = true;

    fn layout() -> &'static HewValueLayout {
        &RECORD
    }

    fn fresh(&mut self) -> (Wide, Number) {
        self.made += 1;
        (Wide(numbered(self.made)), Number(Some(self.made)))
    }

    fn held(&self, slot: &Wide) -> Number {
        let number = slot.0[0];
        let taken = slot.0 == [0; _];
        Number((taken || slot.0 == numbered(number)).then_some(number))
    }
}

/// Elements of no size.
#[derive(Default)]
struct Unit;

static UNIT: HewValueLayout = HewValueLayout {
    size: 0,
    align: 1,
    ownership_kind: HewTypeOwnershipKind::Plain,
    clone_fn: None,
    drop_fn: None,
    release_start: None,
    code_owner: ptr::null(),
    managed: ptr::null(),
};

impl Described for Unit {
    type Slot = ();
    type Element = ();
    const SHARES: bool = true;

    fn layout() -> &'static HewValueLayout {
        &UNIT
    }

    fn fresh(&mut self) -> ((), ()) {
        ((), ())
    }

    fn held(&self, _slot: &()) {}
}

/// Vectors of described elements, through the entry points compiled Hew calls.
#[derive(Default)]
struct Compiled<D> {
    elements: D,
}

impl<D: Described> Compiled<D> {
    /// Give a new element to an entry point that copies or takes it.
    unsafe fn give(&mut self, moved: bool, entry: impl FnOnce(*const c_void)) -> D::Element {
        let (mut slot, element) = self.elements.fresh();
        entry((&raw const slot).cast());
        if !moved {
            D::release(&mut slot);
        }
        element
    }

    /// Run a move out of the vector, then release what it produced.
    unsafe fn moved_out(
        &self,
        expected: D::Element,
        report: &mut Report,
        move_out: impl FnOnce(*mut c_void) -> bool,
    ) {
        let mut out = std::mem::zeroed::<D::Slot>();
        let moved = move_out((&raw mut out).cast());
        let found = self.elements.held(&out);
        report.check(moved && found == expected, || {
            format!("moved out {found:?}, not {expected:?}")
        });
        D::release(&mut out);
    }
}

unsafe fn push(v: *mut HewVec, data: *const c_void, moved: bool, via: Via, report: &mut Report) {
    match via {
        Via::Direct if moved => hew_vec_push_owned_move(v, data),
        Via::Direct => hew_vec_push_owned(v, data),
        Via::Managed => {
            let status = hew_vec_push_managed(v, data, u32::from(moved), ptr::null());
            report.check(status == 0, || format!("push refused with {status}"));
        }
    }
}

unsafe fn set(
    v: *mut HewVec,
    index: i64,
    data: *const c_void,
    moved: bool,
    via: Via,
    report: &mut Report,
) {
    match via {
        Via::Direct if moved => hew_vec_set_owned_move(v, index, data),
        Via::Direct => hew_vec_set_owned(v, index, data),
        Via::Managed => {
            let mut displaced = ptr::dangling_mut();
            let out = &raw mut displaced;
            let status = hew_vec_set_managed(v, index, data, u32::from(moved), ptr::null(), out);
            report.check(status == 0, || format!("set refused with {status}"));
            if status == 0 {
                hew_release_sync(displaced);
            } else {
                report.check(displaced.is_null(), || "a refused set displaced".into());
            }
        }
    }
}

unsafe fn append(v: *mut HewVec, source: *const HewVec, via: Via, report: &mut Report) {
    match via {
        Via::Direct => hew_vec_append(v, source),
        Via::Managed => {
            let status = hew_vec_append_managed(v, source, ptr::null());
            report.check(status == 0, || format!("append refused with {status}"));
        }
    }
}

impl<D: Described> Subject for Compiled<D> {
    type Element = D::Element;
    const OPS: &'static [Op] = &[
        Op::Push(Via::Direct),
        Op::Push(Via::Managed),
        Op::PushMoved(Via::Direct),
        Op::PushMoved(Via::Managed),
        Op::PushFirst(Via::Managed),
        Op::SetFirst(Via::Direct),
        Op::SetFirst(Via::Managed),
        Op::SetLastMoved(Via::Direct),
        Op::SetLastMoved(Via::Managed),
        Op::SetLastFromFirst(Via::Managed),
        Op::Pop,
        Op::TakeLast,
        Op::RemoveFirst,
        Op::RemoveSecond,
        Op::RemoveLast,
        Op::Detach,
        Op::SwapEnds,
        Op::SwapSecond,
        Op::TruncateToOne,
        Op::Clear,
        Op::AppendOther(Via::Managed),
        Op::AppendSelf(Via::Managed),
        Op::CopyOther,
        Op::SliceOther,
    ];
    const SHARES: bool = D::SHARES;

    fn name() -> &'static str {
        std::any::type_name::<D>()
    }

    fn new(&mut self, start: usize) -> *mut HewVec {
        let layout = D::layout();
        unsafe {
            match start {
                0 => hew_vec_try_new_with_elem_layout_capacity(layout, 0),
                1 => hew_vec_new_with_elem_layout_capacity(layout, 1),
                4 => hew_vec_try_new_with_elem_layout_capacity(layout, 4),
                _ => hew_vec_new_with_elem_layout(layout),
            }
        }
    }

    fn capacity(start: usize) -> usize {
        match start {
            1 | 4 => start,
            _ => 0,
        }
    }

    unsafe fn copy(v: *const HewVec) -> *mut HewVec {
        hew_vec_clone_owned(v)
    }

    unsafe fn apply(
        &mut self,
        op: Op,
        v: &mut *mut HewVec,
        model: &mut Vec<D::Element>,
        (other, other_model): (*mut HewVec, &[D::Element]),
        report: &mut Report,
    ) {
        let last = model.len() as i64 - 1;
        match op {
            Op::Push(via) => {
                let element = self.give(false, |data| push(*v, data, false, via, report));
                model.push(element);
            }
            Op::PushMoved(via) => {
                let element = self.give(true, |data| push(*v, data, true, via, report));
                model.push(element);
            }
            Op::Clear => {
                hew_vec_clear(*v);
                model.clear();
            }
            Op::AppendOther(via) => {
                append(*v, other, via, report);
                model.extend_from_slice(other_model);
            }
            Op::AppendSelf(via) => {
                append(*v, *v, via, report);
                model.extend_from_within(..);
            }
            Op::CopyOther => {
                self.free(*v, false);
                *v = Self::copy(other);
                *model = other_model.to_vec();
                let shared = shares(&header(*v), &header(other));
                report.check(shared == (D::SHARES && !model.is_empty()), || {
                    format!(
                        "a copied {} vector shares its backing: {shared}",
                        Self::name()
                    )
                });
            }
            Op::SliceOther => {
                let range = middle(other_model.len());
                self.free(*v, false);
                *v = hew_vec_slice_range_owned(other, range.start as i64, range.end as i64);
                *model = other_model[range].to_vec();
            }
            Op::Detach => {
                let status = hew_vec_make_unique_managed(*v, ptr::null());
                let shared = shares(&header(*v), &header(other));
                report.check(status == 0 && !shared, || {
                    format!("a detach answered {status} and left the backing shared: {shared}")
                });
            }
            _ if model.is_empty() => {}
            Op::PushFirst(via) => {
                push(*v, hew_vec_get_owned(*v, 0), false, via, report);
                model.push(model[0].clone());
            }
            Op::SetFirst(via) => {
                model[0] = self.give(false, |data| set(*v, 0, data, false, via, report));
            }
            Op::SetLastMoved(via) => {
                let element = self.give(true, |data| set(*v, last, data, true, via, report));
                *model.last_mut().unwrap() = element;
            }
            Op::SetLastFromFirst(via) => {
                set(*v, last, hew_vec_get_owned(*v, 0), false, via, report);
                *model.last_mut().unwrap() = model[0].clone();
            }
            Op::Pop => {
                let expected = model.pop().unwrap();
                self.moved_out(expected, report, |out| hew_vec_pop_owned(*v, out) == 1);
            }
            Op::TakeLast => {
                let expected = std::mem::take(model.last_mut().unwrap());
                self.moved_out(expected, report, |out| hew_vec_take_owned(*v, last, out));
            }
            Op::RemoveFirst | Op::RemoveSecond | Op::RemoveLast => {
                let index = op.removed(last);
                let expected = model.remove(index as usize);
                self.moved_out(expected, report, |out| {
                    hew_vec_remove_at_owned(*v, index, out) == 1
                });
            }
            Op::SwapEnds | Op::SwapSecond => {
                let first = op.swapped(last);
                hew_vec_swap(*v, first, last);
                model.swap(first as usize, last as usize);
            }
            Op::TruncateToOne => {
                hew_vec_truncate(*v, 1);
                model.truncate(1);
            }
            Op::RemoveValue | Op::Sort | Op::Reverse => {
                unreachable!("{op:?} is not a described operation")
            }
        }
    }

    unsafe fn element(&self, v: *mut HewVec, index: usize) -> Option<D::Element> {
        let index = index as i64;
        let borrowed = hew_vec_get_owned(v, index).cast::<D::Slot>().read();
        let mut alias = std::mem::zeroed::<D::Slot>();
        let aliased = hew_vec_borrow_owned(v, index, (&raw mut alias).cast());
        let mut copy = std::mem::zeroed::<D::Slot>();
        let mut status = -1;
        let out = (&raw mut copy).cast();
        let copied = hew_vec_get_clone_managed(v, index, out, ptr::null(), &raw mut status);
        let element = self.elements.held(&copy);
        D::release(&mut copy);
        let agree = [borrowed, alias]
            .iter()
            .all(|slot| self.elements.held(slot) == element);
        (aliased && copied && status == 0 && agree).then_some(element)
    }

    unsafe fn free(&mut self, v: *mut HewVec, within_walk: bool) {
        if within_walk {
            hew_vec_free_owned_walk(v);
        } else {
            hew_vec_free_owned(v);
        }
    }

    fn check_owners(&self, held: [&[D::Element]; 2], report: &mut Report, at: &dyn Fn() -> String) {
        self.elements.check_owners(held, report, at);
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
        for op in 0..5 {
            let v = hew_vec_new();
            for value in [11, 22, 33] {
                hew_vec_push_i32(v, value);
            }
            let mut out = -99i32;
            let mut status = -1;
            let found = match op {
                0 => hew_vec_get_clone(v, index, (&raw mut out).cast()),
                1 => hew_vec_borrow_owned(v, index, (&raw mut out).cast()),
                2 => hew_vec_take_owned(v, index, (&raw mut out).cast()),
                3 => {
                    let out = (&raw mut out).cast();
                    hew_vec_get_clone_managed(v, index, out, ptr::null(), &raw mut status)
                        || status != 0
                }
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

unsafe extern "C" fn clone_nothing(_: *const c_void, _: *mut c_void) -> i32 {
    0
}

unsafe extern "C-unwind" fn drop_nothing(_: *mut c_void) {}

/// A null element is refused unless it has no bytes, copy or release.
unsafe fn missing_elements(report: &mut Report) {
    let copied = HewValueLayout {
        clone_fn: Some(clone_nothing),
        ..UNIT
    };
    let released = HewValueLayout {
        drop_fn: Some(drop_nothing),
        ..UNIT
    };
    for layout in [RECORD, OWNED, copied, released, UNIT] {
        let accepts = layout.size == 0 && layout.clone_fn.is_none() && layout.drop_fn.is_none();
        for (moved, via) in [
            (false, Via::Direct),
            (true, Via::Direct),
            (false, Via::Managed),
            (true, Via::Managed),
        ] {
            let v = hew_vec_new_with_elem_layout(&raw const layout);
            let mut refusals = Report::default();
            push(v, ptr::null(), moved, via, &mut refusals);
            let pushed = hew_vec_len(v);
            set(v, 0, ptr::null(), moved, via, &mut refusals);
            let told = refusals.violations.len();
            let expected = match via {
                Via::Managed if !accepts => 2,
                _ => 0,
            };
            report.check(pushed == i64::from(accepts) && told == expected, || {
                let size = layout.size;
                format!("a null {size}-byte element left {pushed} and was refused {told} times")
            });
            hew_vec_free_owned(v);
        }
    }
}

/// A vector of `i32` from bytes holds each byte's value.
unsafe fn widened_bytes(report: &mut Report) {
    let bytes: [u8; 6] = [0, 1, 127, 128, 200, 255];
    for len in 0..=bytes.len() {
        for data in [bytes.as_ptr(), ptr::null()] {
            let v = hew_vec_from_u8_data(data, len as u32);
            let expected = if data.is_null() { &[] } else { &bytes[..len] };
            let held = hew_vec_len(v);
            report.check(held == expected.len() as i64, || {
                format!("{len} bytes made {held}")
            });
            for (index, byte) in expected.iter().enumerate() {
                let found = hew_vec_get_i32(v, index as i64);
                report.check(found == i32::from(*byte), || {
                    format!("byte {byte} became {found}")
                });
            }
            hew_vec_free(v);
        }
    }
}

fn main() {
    let mut report = Report::default();
    unsafe {
        refused_reads(&mut report);
        missing_elements(&mut report);
        widened_bytes(&mut report);
    }
    let subjects: [fn(&mut Report); 15] = [
        histories::<Plain<bool>>,
        histories::<Plain<i8>>,
        histories::<Plain<u8>>,
        histories::<Plain<i16>>,
        histories::<Plain<u16>>,
        histories::<Plain<i32>>,
        histories::<Plain<i64>>,
        histories::<Plain<f32>>,
        histories::<Plain<f64>>,
        histories::<Plain<*mut c_void>>,
        histories::<Plain<TypeLayout>>,
        histories::<Plain<SizeOnly>>,
        histories::<Compiled<Unit>>,
        histories::<Compiled<Record>>,
        histories::<Compiled<Owned>>,
    ];
    for subject in subjects {
        if report.violations.is_empty() {
            subject(&mut report);
        }
    }
    if report.violations.is_empty() {
        for (path, count) in [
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
