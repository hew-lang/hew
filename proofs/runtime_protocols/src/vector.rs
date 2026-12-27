//! Direct checks of production Vec operations on arbitrary valid bounded states.
use super::*;
fn unexpected_panic(_: std::fmt::Arguments<'_>) -> ! {
    assert!(false, "vector: unexpected panic");
    kani::assume(false);
    loop {}
}
unsafe fn relocated_realloc(old: *mut u8, layout: Layout, size: usize) -> *mut u8 {
    let fresh = alloc(Layout::from_size_align(size, layout.align()).unwrap());
    assert!(!fresh.is_null());
    ptr::copy_nonoverlapping(old, fresh, layout.size().min(size));
    dealloc(old, layout);
    fresh
}
kani::stub_set!(
    checks,
    stub(core::panicking::panic_fmt, unexpected_panic),
    stub(std::alloc::realloc, relocated_realloc),
);
unsafe fn unexpected_abort() -> ! {
    assert!(false, "vector: valid operation aborted");
    kani::assume(false);
    loop {}
}
fn unexpected_process_abort() -> ! {
    unsafe { unexpected_abort() }
}
kani::stub_set!(
    normal_checks,
    use_stub_set(checks),
    stub(crate::vec::abort_vector, unexpected_abort),
    stub(std::process::abort, unexpected_process_abort),
);
// These histories start with one private backing and never clone it.
// Any detach is a proof failure, including one inside a nested operation.
unsafe fn unexpected_copy(_: *const HewVec, _: usize, _: usize) -> *mut HewVec {
    panic!("vector: detached a private backing")
}

kani::stub_set!(
    private_checks,
    use_stub_set(normal_checks),
    stub(crate::vec::copy_vector, unexpected_copy),
);

fn header(layout: HewValueLayout) -> HewVec {
    HewVec {
        data: ptr::null_mut(),
        len: 0,
        front: 0,
        cap: 0,
        elem_size: layout.size,
        elem_kind: ElemKind::Plain,
        layout: ptr::null(),
        layout_storage: layout,
        owners: AtomicUsize::new(1),
    }
}

trait Scalar: Copy {
    fn arbitrary() -> Self;
    fn bits(self) -> u64;
}
macro_rules! integer_scalar {
    ($($ty:ty),*) => {$(impl Scalar for $ty {
        fn arbitrary()->Self {kani::any()}
        fn bits(self)->u64 {self as u64}
    })*};
}
integer_scalar!(bool, i8, u8, i16, u16, i32, i64);
impl Scalar for f32 {
    fn arbitrary() -> Self {
        Self::from_bits(kani::any())
    }
    fn bits(self) -> u64 {
        self.to_bits() as u64
    }
}
impl Scalar for f64 {
    fn arbitrary() -> Self {
        Self::from_bits(kani::any())
    }
    fn bits(self) -> u64 {
        self.to_bits()
    }
}
impl Scalar for *mut c_void {
    fn arbitrary() -> Self {
        kani::any::<usize>() as Self
    }
    fn bits(self) -> u64 {
        self as usize as u64
    }
}
macro_rules! scalar_operations {
    ($proof:ident,$ty:ty) => {
        #[kani::proof]
        #[kani::unwind(2)]
        #[kani::use_stub_set(private_checks)]
        fn $proof() {
            let first = <$ty as Scalar>::arbitrary();
            let second = <$ty as Scalar>::arbitrary();
            let third = <$ty as Scalar>::arbitrary();
            unsafe {
                let mut layout = plain_layout();
                layout.size = size_of::<$ty>();
                layout.align = align_of::<$ty>();
                let mut v = header(layout);
                v.layout = ptr::addr_of!(v.layout_storage);
                v.cap = 4;
                v.len = 1;
                v.data = allocate_buffer(&v, 4);
                v.data.cast::<$ty>().write(first);
                hew_vec_push_owned(&mut &raw mut v, (&raw const second).cast());
                assert_eq!(v.len, 2, "vector: push length");
                assert_eq!(
                    v.data.cast::<$ty>().read().bits(),
                    first.bits(),
                    "vector: push changed prefix"
                );
                assert_eq!(
                    v.data.cast::<$ty>().add(1).read().bits(),
                    second.bits(),
                    "vector: push used wrong stride/value"
                );
                assert_eq!(
                    hew_vec_get_owned(&v, 1).cast::<$ty>().read().bits(),
                    second.bits(),
                    "vector: get used wrong stride/value"
                );
                hew_vec_set_owned(&mut &raw mut v, 0, (&raw const third).cast());
                assert_eq!(
                    v.data.cast::<$ty>().read().bits(),
                    third.bits(),
                    "vector: set used wrong stride/value"
                );
                assert_eq!(
                    v.data.cast::<$ty>().add(1).read().bits(),
                    second.bits(),
                    "vector: set damaged neighbour"
                );
                let mut popped = std::mem::MaybeUninit::<$ty>::uninit();
                assert_eq!(
                    hew_vec_pop_owned(&mut &raw mut v, popped.as_mut_ptr().cast()),
                    1
                );
                assert_eq!(
                    popped.assume_init().bits(),
                    second.bits(),
                    "vector: pop used wrong stride/value"
                );
                assert_eq!(v.len, 1, "vector: pop length");
                assert_eq!(
                    v.data.cast::<$ty>().read().bits(),
                    third.bits(),
                    "vector: pop changed prefix"
                );
                release_buffer(&v);
            }
        }
    };
}
scalar_operations!(vector_bool_ops, bool);
scalar_operations!(vector_i8_ops, i8);
scalar_operations!(vector_u8_ops, u8);
scalar_operations!(vector_i16_ops, i16);
scalar_operations!(vector_u16_ops, u16);
scalar_operations!(vector_i32_ops, i32);
scalar_operations!(vector_i64_ops, i64);
scalar_operations!(vector_f32_ops, f32);
scalar_operations!(vector_f64_ops, f64);
scalar_operations!(vector_ptr_ops, *mut c_void);
fn plain_layout() -> HewValueLayout {
    HewValueLayout {
        code_owner: ptr::null(),
        managed: ptr::null(),
        release_start: None,
        size: 4,
        align: 4,
        ownership_kind: HewTypeOwnershipKind::Plain,
        clone_fn: None,
        drop_fn: None,
    }
}
unsafe fn seed(v: &mut HewVec, values: &[i32]) {
    v.layout = ptr::addr_of!(v.layout_storage);
    v.cap = 4;
    v.len = values.len();
    v.data = allocate_buffer(v, 4);
    assert!(values.len() <= 4);
    let write = |i: usize| {
        if i < values.len() {
            v.data.cast::<i32>().add(i).write(values[i]);
        }
    };
    write(0);
    write(1);
    write(2);
    write(3);
}
unsafe fn same(v: &mut HewVec, expected: &[i32]) {
    assert_eq!(v.len, expected.len(), "vector: wrong length");
    assert!(v.len <= v.cap, "vector: length exceeds backing");
    // The getter borrows storage without modifying it. Prove the
    // assertion for every position by giving each observation its own
    // arbitrary index. Empty vectors have no element to inspect.
    let i = usize::from(kani::any::<u8>());
    assert!(expected.len() <= 6);
    if i < expected.len() {
        assert_eq!(
            hew_vec_get_owned(v, i as i64).cast::<i32>().read(),
            expected[i],
            "vector: wrong element/order"
        );
    }
}
#[kani::proof]
#[kani::unwind(65)]
#[kani::stub(core::panicking::panic_fmt, unexpected_panic)]
fn vector_capacity_covers_request_without_wrapping() {
    let capacity: usize = kani::any();
    let needed: usize = kani::any();
    let actual = capacity_for(capacity, needed);
    // Independent wide-arithmetic policy: smallest doubled capacity meeting
    // the request, or rejection if that capacity cannot fit a machine word.
    let mut expected = if capacity == 0 {
        4u128
    } else {
        capacity as u128
    };
    if capacity >= needed {
        expected = capacity as u128;
    } else {
        for _ in 0..usize::BITS {
            if expected < needed as u128 {
                expected *= 2;
            }
        }
    }
    assert_eq!(
        actual,
        usize::try_from(expected).ok(),
        "vector: growth wrapped, rejected a representable capacity, or lost the request"
    );
}

// buf_try_alloc reserves a header prefix that is private to hew-cabi.
// Prove the sized-block contract separately with the real allocator and
// deallocator, including both release orders and survival of the other block.
#[kani::proof]
#[kani::use_stub_set(normal_checks)]
fn vector_sized_headers_are_distinct_and_independently_releasable() {
    const SIZE: usize = size_of::<HewVec>();
    const {
        assert!(align_of::<HewVec>() <= hew_cabi::mem::BUF_ALIGN);
    }
    let a = hew_cabi::mem::buf_try_alloc(SIZE);
    let b = hew_cabi::mem::buf_try_alloc(SIZE);
    assert!(!a.is_null() && !b.is_null() && a != b);
    let offset = kani::any::<usize>() % SIZE;
    let x: u8 = kani::any();
    let y: u8 = kani::any();
    unsafe {
        a.cast::<u8>().add(offset).write(x);
        b.cast::<u8>().add(offset).write(y);
        assert_eq!(a.cast::<u8>().add(offset).read(), x);
        assert_eq!(b.cast::<u8>().add(offset).read(), y);
        let (first, last, expected) = if kani::any() { (a, b, y) } else { (b, a, x) };
        hew_cabi::mem::buf_free(first);
        assert_eq!(last.cast::<u8>().add(offset).read(), expected);
        hew_cabi::mem::buf_free(last);
    }
}

// Each of these histories can own at most two headers. Only the backing
// headers use fixed slots. The element allocations still move and free.
#[repr(align(16))]
struct Slot(std::cell::UnsafeCell<std::mem::MaybeUninit<HewVec>>);
// SAFETY: the host is single-threaded and allocates each slot once.
unsafe impl Sync for Slot {}
static FIRST: Slot = Slot(std::cell::UnsafeCell::new(std::mem::MaybeUninit::uninit()));
static SECOND: Slot = Slot(std::cell::UnsafeCell::new(std::mem::MaybeUninit::uninit()));
static NEXT: AtomicUsize = AtomicUsize::new(0);
static FREED: AtomicUsize = AtomicUsize::new(0);
static RELEASE: std::sync::atomic::AtomicPtr<HewVec> =
    std::sync::atomic::AtomicPtr::new(ptr::null_mut());

fn allocate_header(size: usize) -> *mut c_void {
    assert_eq!(
        size,
        size_of::<HewVec>(),
        "vector: unexpected sized-block request"
    );
    match NEXT.fetch_add(1, Ordering::Relaxed) {
        0 => FIRST.0.get().cast(),
        1 => SECOND.0.get().cast(),
        _ => panic!("vector: more than two headers"),
    }
}

unsafe fn free_header(p: *mut c_void) {
    let expected = RELEASE.swap(ptr::null_mut(), Ordering::Relaxed);
    assert!(
        !p.is_null() && p.cast::<HewVec>() == expected,
        "vector: premature, wrong or duplicate free"
    );
    let bit = if p == FIRST.0.get().cast() {
        1
    } else {
        assert_eq!(p, SECOND.0.get().cast(), "vector: freed a foreign header");
        2
    };
    assert_eq!(
        FREED.fetch_or(bit, Ordering::Relaxed) & bit,
        0,
        "vector: freed header twice"
    );
    assert_eq!(
        (*expected).owners.load(Ordering::Acquire),
        0,
        "vector: freed a live header"
    );
}

unsafe fn retire(v: *mut HewVec) {
    assert!(!v.is_null());
    RELEASE.store(v, Ordering::Relaxed);
    hew_vec_free_owned(v);
    assert!(
        RELEASE.load(Ordering::Relaxed).is_null(),
        "vector: missing final release"
    );
}
fn all_released() {
    assert_eq!(
        FREED.load(Ordering::Relaxed),
        (1 << NEXT.load(Ordering::Relaxed)) - 1,
        "vector: leaked a header"
    );
}
kani::stub_set!(
    plain_checks,
    use_stub_set(normal_checks),
    stub(hew_cabi::mem::buf_try_alloc, allocate_header),
    stub(hew_cabi::mem::buf_free, free_header),
);
#[kani::proof]
#[kani::unwind(2)]
#[kani::use_stub_set(plain_checks)]
fn vector_shared_set_preserves_other_owner() {
    let a: i32 = kani::any();
    let b: i32 = kani::any();
    unsafe {
        let source = hew_vec_new_with_elem_layout(&plain_layout());
        seed(&mut *source, &[a]);
        let mut target = hew_vec_clone_owned(source);
        hew_vec_set_owned(&mut target, 0, (&raw const b).cast());
        same(&mut *source, &[a]);
        same(&mut *target, &[b]);
        retire(source);
        same(&mut *target, &[b]);
        retire(target);
        all_released();
    }
}

static LAYOUT_REJECT: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);
unsafe fn checked_layout_abort() -> ! {
    assert!(
        LAYOUT_REJECT.load(Ordering::Relaxed),
        "vector: rejected a representable buffer"
    );
    kani::cover!(true, "vector cover: buffer overflow rejected");
    kani::assume(false);
    loop {}
}
#[kani::proof]
#[kani::use_stub_set(checks)]
#[kani::stub(crate::vec::abort_vector, checked_layout_abort)]
fn vector_buffer_layout_checks_full_width_extents() {
    let capacity: usize = kani::any();
    let width: usize = kani::any();
    let shift: u32 = kani::any();
    kani::assume(shift < usize::BITS);
    let align = 1usize << shift;
    kani::assume(width & (align - 1) == 0);
    let mut descriptor = plain_layout();
    descriptor.size = width;
    descriptor.align = align;
    let mut vector = header(descriptor);
    vector.layout = ptr::addr_of!(vector.layout_storage);
    let total = (capacity as u128 * width as u128).max(1);
    let allocation_align = align as u128;
    let rounded = (total + allocation_align - 1) & !(allocation_align - 1);
    let valid = rounded <= isize::MAX as u128;
    LAYOUT_REJECT.store(!valid, Ordering::Relaxed);
    let layout = unsafe { buffer_allocation(&vector, capacity) };
    assert!(valid, "vector: unrepresentable buffer accepted");
    assert_eq!(
        layout.size() as u128,
        total,
        "vector: allocation extent wrapped or lost payload"
    );
    assert_eq!(
        layout.align() as u128,
        allocation_align,
        "vector: wrong allocation alignment"
    );
    kani::cover!(valid, "vector cover: representable buffer");
}

macro_rules! cow_case {
    ($name:ident, $op:literal, $label:literal) => {
        #[kani::proof]
        #[kani::unwind(2)]
        #[kani::use_stub_set(plain_checks)]
        fn $name() {
            let detached = cow_mutation($op);
            kani::cover!(detached, $label);
        }
    };
}
cow_case!(
    vector_cow_mutations_preserve_sequences_push,
    0,
    "vector cover: shared growth"
);
cow_case!(
    vector_cow_mutations_preserve_sequences_set,
    1,
    "vector cover: shared set"
);
cow_case!(
    vector_cow_mutations_preserve_sequences_pop,
    2,
    "vector cover: shared pop"
);
cow_case!(
    vector_cow_mutations_preserve_sequences_remove,
    3,
    "vector cover: shared remove"
);
cow_case!(
    vector_cow_mutations_preserve_sequences_swap,
    4,
    "vector cover: shared swap"
);
cow_case!(
    vector_cow_mutations_preserve_sequences_truncate,
    5,
    "vector cover: shared truncate"
);
fn cow_mutation(op: u8) -> bool {
    let values: [i32; 4] = kani::any();
    let value: i32 = kani::any();
    let i: usize = kani::any();
    let j: usize = kani::any();
    kani::assume(i < 4 && j < 4);
    unsafe {
        let source = hew_vec_new_with_elem_layout(&plain_layout());
        seed(&mut *source, &values);
        let mut target = hew_vec_clone_owned(source);
        let mut expected = [values[0], values[1], values[2], values[3], 0];
        let mut len = 4;
        match op {
            0 => {
                hew_vec_push_owned(&mut target, (&raw const value).cast());
                expected[4] = value;
                len = 5;
            }
            1 => {
                hew_vec_set_owned(&mut target, i as i64, (&raw const value).cast());
                expected[i] = value;
            }
            2 => {
                let mut popped = 0;
                assert_eq!(hew_vec_pop_owned(&mut target, (&raw mut popped).cast()), 1);
                assert_eq!(popped, values[3], "vector: wrong popped value");
                len = 3;
            }
            3 => {
                let mut removed = 0;
                assert_eq!(
                    hew_vec_remove_at_owned(&mut target, i as i64, (&raw mut removed).cast()),
                    1
                );
                assert_eq!(removed, values[i], "vector: wrong removed value");
                if i == 0 {
                    expected[0] = values[1];
                }
                if i <= 1 {
                    expected[1] = values[2];
                }
                if i <= 2 {
                    expected[2] = values[3];
                }
                len = 3;
            }
            4 => {
                hew_vec_swap(&mut target, i as i64, j as i64);
                expected[i] = values[j];
                expected[j] = values[i];
            }
            _ => {
                release_walker::hew_release_sync(hew_vec_truncate_release(&mut target, i as i64));
                len = i;
            }
        }
        let detached = source != target;
        same(&mut *source, &values);
        same(&mut *target, &expected[..len]);
        if detached {
            retire(source);
        } else {
            hew_vec_free_owned(source);
        }
        same(&mut *target, &expected[..len]);
        retire(target);
        all_released();
        detached
    }
}

#[kani::proof]
#[kani::unwind(2)]
#[kani::use_stub_set(plain_checks)]
fn vector_interior_inputs_survive_reallocation() {
    let grew = interior(false);
    kani::cover!(grew, "vector cover: relocated interior source");
}
#[kani::proof]
#[kani::unwind(2)]
#[kani::use_stub_set(plain_checks)]
fn vector_interior_inputs_shared() {
    let grew = interior(true);
    kani::cover!(grew, "vector cover: shared interior source");
}
fn interior(shared: bool) -> bool {
    let values: [i32; 4] = kani::any();
    let i: usize = kani::any();
    let j: usize = kani::any();
    kani::assume(i < 4 && j < 5);
    unsafe {
        let mut vector = hew_vec_new_with_elem_layout(&plain_layout());
        seed(&mut *vector, &values);
        let alias = if shared {
            hew_vec_clone_owned(vector)
        } else {
            ptr::null_mut()
        };
        let source = hew_vec_get_owned(vector, i as i64);
        hew_vec_push_owned(&mut vector, source);
        let grew = (*vector).len == 5 && (*vector).cap >= 5;
        let mut expected = [values[0], values[1], values[2], values[3], values[i]];
        same(&mut *vector, &expected);
        let source = hew_vec_get_owned(vector, i as i64);
        hew_vec_set_owned(&mut vector, j as i64, source);
        expected[j] = values[i];
        same(&mut *vector, &expected);
        if shared {
            same(&mut *alias, &values);
            retire(alias);
        }
        retire(vector);
        all_released();
        grew
    }
}

#[kani::proof]
#[kani::unwind(2)]
#[kani::use_stub_set(plain_checks)]
fn vector_append_preserves_self_and_shared_sources() {
    let grown = append(true, kani::any());
    kani::cover!(grown, "vector cover: self append");
}

#[kani::proof]
#[kani::unwind(2)]
#[kani::use_stub_set(plain_checks)]
fn vector_append_shared_backing() {
    let grown = append(false, true);
    kani::cover!(grown, "vector cover: append shared backing");
}

#[kani::proof]
#[kani::unwind(2)]
#[kani::use_stub_set(plain_checks)]
fn vector_append_distinct_backings() {
    let grown = append(false, false);
    kani::cover!(grown, "vector cover: append distinct backing");
}

fn append(same_header: bool, shared: bool) -> bool {
    let a: [i32; 3] = kani::any();
    let b: [i32; 3] = kani::any();
    unsafe {
        let mut dst = hew_vec_new_with_elem_layout(&plain_layout());
        seed(&mut *dst, &a);
        let src = if same_header {
            dst
        } else if shared {
            hew_vec_clone_owned(dst)
        } else {
            let source = hew_vec_new_with_elem_layout(&plain_layout());
            seed(&mut *source, &b);
            source
        };
        let tail = if same_header || shared { a } else { b };
        hew_vec_append(&mut dst, src);
        same(&mut *dst, &[a[0], a[1], a[2], tail[0], tail[1], tail[2]]);
        if !same_header {
            same(&mut *src, &tail);
            retire(src);
        }
        let grown = (*dst).len == 6;
        retire(dst);
        all_released();
        grown
    }
}

#[kani::proof]
#[kani::unwind(4)]
#[kani::use_stub_set(private_checks)]
fn vector_get_clone_rejects_all_invalid_signed_indices() {
    let values: [i32; 3] = kani::any();
    let index: i64 = kani::any();
    let sentinel: i32 = kani::any();
    unsafe {
        let mut vector = header(plain_layout());
        seed(&mut vector, &values);
        let mut output = sentinel;
        let found = hew_vec_get_clone(&vector, index, (&raw mut output).cast());
        let valid = (0..3).contains(&index);
        assert_eq!(found, valid, "vector: wrong bounds decision");
        assert_eq!(
            output,
            if valid {
                values[index as usize]
            } else {
                sentinel
            },
            "vector: wrong output or write on miss"
        );
        same(&mut vector, &values);
        release_buffer(&vector);
        kani::cover!(index < 0, "vector cover: negative index");
        kani::cover!(index >= 3, "vector cover: past-end index");
        kani::cover!(valid, "vector cover: valid index");
    }
}

#[repr(C)]
#[derive(Clone, Copy)]
struct Element {
    resource: *mut Resource,
    scalar: u64,
}
struct Resource {
    refs: usize,
    counts: *mut Counts,
}

// Observation state belongs to one proof invocation. The callbacks run
// synchronously and every resource is released before these counts go away.
// Kani 0.68 can give an unrelated empty Vec a nonzero capacity after a mutable
// static counter changes; the standalone tool regression records that failure.
// Passing this local observer through the resource avoids that model interaction
// without replacing vector operations or weakening ownership assertions.
#[derive(Default)]
struct Counts {
    clones: usize,
    drops: usize,
    freed: usize,
}

unsafe extern "C" fn clone_element(src: *const c_void, dst: *mut c_void) -> i32 {
    let source = &*src.cast::<Element>();
    let target = &*dst.cast::<Element>();
    assert_eq!(
        source.resource, target.resource,
        "vector: clone destination not initialized"
    );
    assert_eq!(
        source.scalar, target.scalar,
        "vector: scalar field lost during clone"
    );
    assert!(
        (*source.resource).refs > 0,
        "vector: cloned released element"
    );
    (*source.resource).refs += 1;
    (*(*source.resource).counts).clones += 1;
    0
}
pub(crate) unsafe extern "C-unwind" fn drop_element(slot: *mut c_void) {
    let resource = (*slot.cast::<Element>()).resource;
    assert!((*resource).refs > 0, "vector: element released twice");
    (*resource).refs -= 1;
    let counts = (*resource).counts;
    (*counts).drops += 1;
    if (*resource).refs == 0 {
        drop(Box::from_raw(resource));
        (*counts).freed += 1;
    }
}
fn element_layout() -> HewValueLayout {
    HewValueLayout {
        code_owner: ptr::null(),
        managed: ptr::null(),
        release_start: None,
        size: size_of::<Element>(),
        align: align_of::<Element>(),
        ownership_kind: HewTypeOwnershipKind::LayoutManaged,
        clone_fn: Some(clone_element),
        drop_fn: Some(drop_element),
    }
}

#[kani::proof]
#[kani::unwind(2)]
#[kani::use_stub_set(private_checks)]
fn vector_truncate_checks_entire_abi_domain_before_releasing() {
    let new_len: i64 = kani::any();
    let scalar: u64 = kani::any();
    let mut counts = Counts::default();
    unsafe {
        let input = Element {
            resource: Box::into_raw(Box::new(Resource {
                refs: 1,
                counts: &raw mut counts,
            })),
            scalar,
        };
        let mut vector = header(element_layout());
        vector.layout = ptr::addr_of!(vector.layout_storage);
        hew_vec_push_owned_move(&mut &raw mut vector, (&raw const input).cast());
        release_walker::hew_release_sync(hew_vec_truncate_release(&mut &raw mut vector, new_len));
        // For a one-element vector, only exactly zero removes its owner.
        let removed = usize::from(new_len == 0);
        assert_eq!(
            vector.len,
            1 - removed,
            "vector: truncate narrowed ABI length"
        );
        assert_eq!(
            counts.drops, removed,
            "vector: truncate dropped wrong owner count"
        );
        assert_eq!(
            counts.freed, removed,
            "vector: truncate leaked removed owner"
        );
        assert_eq!(counts.clones, 0, "vector: truncate cloned an owner");
        if new_len != 0 {
            let stored = &*hew_vec_get_owned(&vector, 0).cast::<Element>();
            assert_eq!(
                stored.resource, input.resource,
                "vector: no-op truncate changed owner"
            );
            assert_eq!(
                stored.scalar, scalar,
                "vector: no-op truncate changed payload"
            );
            assert_eq!(
                (*input.resource).refs,
                1,
                "vector: no-op truncate changed reference count"
            );
        }
        hew_vec_clear(&mut &raw mut vector);
        release_buffer(&vector);
        assert_eq!(counts.freed, 1, "vector: truncate leaked retained owner");
        kani::cover!(new_len == 0, "vector cover: truncate removes owner");
        kani::cover!(
            new_len == -4_294_967_296,
            "vector cover: negative truncate wrap witness"
        );
        kani::cover!(
            new_len == 4_294_967_296,
            "vector cover: positive truncate wrap witness"
        );
    }
}

#[kani::proof]
#[kani::unwind(2)]
#[kani::use_stub_set(private_checks)]
fn vector_failed_owned_reads_preserve_outputs_and_owners() {
    let index: i64 = kani::any();
    let operation: u8 = kani::any();
    let scalar: u64 = kani::any();
    let sentinel: u64 = kani::any();
    kani::assume(index < 0 || index >= 1);
    kani::assume(operation < 3);
    let mut counts = Counts::default();
    unsafe {
        let input = Element {
            resource: Box::into_raw(Box::new(Resource {
                refs: 1,
                counts: &raw mut counts,
            })),
            scalar,
        };
        let mut vector = header(element_layout());
        vector.layout = ptr::addr_of!(vector.layout_storage);
        hew_vec_push_owned_move(&mut &raw mut vector, (&raw const input).cast());
        let mut out = Element {
            resource: ptr::null_mut(),
            scalar: sentinel,
        };
        let mut status = -99;
        let found = match operation {
            0 => hew_vec_get_clone(&vector, index, (&raw mut out).cast()),
            1 => hew_vec_borrow_owned(&vector, index, (&raw mut out).cast()),
            _ => hew_vec_get_clone_managed(
                &vector,
                index,
                (&raw mut out).cast(),
                ptr::null(),
                &raw mut status,
            ),
        };
        assert!(!found, "vector: failed read accepted an invalid ABI index");
        assert!(
            out.resource.is_null(),
            "vector: failed read overwrote output owner"
        );
        assert_eq!(
            out.scalar, sentinel,
            "vector: failed read overwrote output payload"
        );
        assert_eq!(
            status,
            if operation == 2 { 0 } else { -99 },
            "vector: failed read status changed"
        );
        assert_eq!(vector.len, 1, "vector: failed read changed live range");
        let stored = &*hew_vec_get_owned(&vector, 0).cast::<Element>();
        assert_eq!(
            stored.resource, input.resource,
            "vector: failed read changed source owner"
        );
        assert_eq!(
            stored.scalar, scalar,
            "vector: failed read changed source payload"
        );
        assert_eq!(
            (*input.resource).refs,
            1,
            "vector: failed read acquired or released an owner"
        );
        assert_eq!(counts.clones, 0, "vector: failed read cloned an owner");
        assert_eq!(counts.drops, 0, "vector: failed read dropped an owner");
        hew_vec_clear(&mut &raw mut vector);
        release_buffer(&vector);
        assert_eq!(counts.freed, 1, "vector: failed read leaked an owner");
        kani::cover!(operation == 0, "vector cover: failed clone read");
        kani::cover!(operation == 1, "vector cover: failed borrow read");
        kani::cover!(operation == 2, "vector cover: failed managed read");
        kani::cover!(index < 0, "vector cover: failed negative owned read");
        kani::cover!(
            index == 4_294_967_296,
            "vector cover: failed oversized owned read"
        );
    }
}

#[kani::proof]
#[kani::unwind(2)]
#[kani::use_stub_set(private_checks)]
fn vector_owned_copy_move_get_pop_preserve_ownership() {
    let scalar: u64 = kani::any();
    let moved: bool = kani::any();
    let mut counts = Counts::default();
    unsafe {
        let mut input = Element {
            resource: Box::into_raw(Box::new(Resource {
                refs: 1,
                counts: &raw mut counts,
            })),
            scalar,
        };
        let mut vector = header(element_layout());
        vector.layout = ptr::addr_of!(vector.layout_storage);
        if moved {
            hew_vec_push_owned_move(&mut &raw mut vector, (&raw const input).cast());
        } else {
            hew_vec_push_owned(&mut &raw mut vector, (&raw const input).cast());
        }
        assert_eq!(
            (*input.resource).refs,
            if moved { 1 } else { 2 },
            "vector: wrong copy/move ownership"
        );
        assert_eq!(
            counts.clones,
            usize::from(!moved),
            "vector: wrong clone policy"
        );
        let mut result = std::mem::MaybeUninit::<Element>::uninit();
        assert!(hew_vec_get_clone(&vector, 0, result.as_mut_ptr().cast()));
        let mut result = result.assume_init();
        assert_eq!(result.scalar, scalar, "vector: clone lost scalar fields");
        assert_eq!(
            (*input.resource).refs,
            if moved { 2 } else { 3 },
            "vector: get did not produce independent owner"
        );
        let mut popped = std::mem::MaybeUninit::<Element>::uninit();
        assert_eq!(
            hew_vec_pop_owned(&mut &raw mut vector, popped.as_mut_ptr().cast()),
            1
        );
        let mut popped = popped.assume_init();
        assert_eq!(popped.scalar, scalar, "vector: pop lost scalar fields");
        assert_eq!(vector.len, 0, "vector: pop kept moved slot live");
        assert_eq!(counts.drops, 0, "vector: pop destroyed moved owner");
        let mut untouched: [u64; 2] = kani::any();
        let before = untouched;
        assert_eq!(
            hew_vec_pop_owned(&mut &raw mut vector, untouched.as_mut_ptr().cast()),
            0
        );
        assert_eq!(untouched[0], before[0], "vector: empty pop wrote output");
        assert_eq!(untouched[1], before[1], "vector: empty pop wrote output");
        release_buffer(&vector);
        drop_element((&raw mut popped).cast());
        drop_element((&raw mut result).cast());
        if !moved {
            drop_element((&raw mut input).cast());
        }
        assert_eq!(counts.freed, 1, "vector: missing or duplicate finalization");
        assert_eq!(
            counts.drops,
            counts.clones + 1,
            "vector: unbalanced ownership"
        );
        kani::cover!(moved, "vector cover: move input");
        kani::cover!(!moved, "vector cover: copied input");
    }
}

#[kani::proof]
#[kani::unwind(2)]
#[kani::use_stub_set(private_checks)]
fn vector_owned_self_overwrite_then_clear_releases_once() {
    let scalar: u64 = kani::any();
    let replacement_scalar: u64 = kani::any();
    let moved: bool = kani::any();
    let mut counts = Counts::default();
    unsafe {
        let input = Element {
            resource: Box::into_raw(Box::new(Resource {
                refs: 1,
                counts: &raw mut counts,
            })),
            scalar,
        };
        let mut vector = header(element_layout());
        vector.layout = ptr::addr_of!(vector.layout_storage);
        hew_vec_push_owned_move(&mut &raw mut vector, (&raw const input).cast());
        let borrowed = hew_vec_get_owned(&vector, 0);
        hew_vec_set_owned(&mut &raw mut vector, 0, borrowed);
        assert_eq!(
            (*input.resource).refs,
            1,
            "vector: self overwrite changed ownership count"
        );
        assert_eq!(counts.clones, 1, "vector: self overwrite skipped retain");
        assert_eq!(
            counts.drops, 1,
            "vector: overwrite did not release old value"
        );
        assert_eq!(
            (*hew_vec_get_owned(&vector, 0).cast::<Element>()).scalar,
            scalar,
            "vector: self overwrite lost scalar"
        );
        let mut replacement = Element {
            resource: Box::into_raw(Box::new(Resource {
                refs: 1,
                counts: &raw mut counts,
            })),
            scalar: replacement_scalar,
        };
        if moved {
            hew_vec_set_owned_move(&mut &raw mut vector, 0, (&raw const replacement).cast());
        } else {
            hew_vec_set_owned(&mut &raw mut vector, 0, (&raw const replacement).cast());
        }
        assert_eq!(
            counts.freed, 1,
            "vector: displaced resource was not finalized"
        );
        assert_eq!(
            (*replacement.resource).refs,
            if moved { 1 } else { 2 },
            "vector: replacement owner was released or leaked"
        );
        let stored = &*hew_vec_get_owned(&vector, 0).cast::<Element>();
        assert_eq!(
            stored.resource, replacement.resource,
            "vector: wrong replacement identity"
        );
        assert_eq!(
            stored.scalar, replacement_scalar,
            "vector: wrong replacement payload"
        );
        hew_vec_clear(&mut &raw mut vector);
        assert_eq!(vector.len, 0, "vector: clear did not retire live range");
        assert_eq!(
            counts.drops, 3,
            "vector: clear lost or duplicated a release"
        );
        if !moved {
            assert_eq!(
                (*replacement.resource).refs,
                1,
                "vector: clear damaged external owner"
            );
            drop_element((&raw mut replacement).cast());
        }
        assert_eq!(
            counts.freed, 2,
            "vector: final owner was not uniquely finalized"
        );
        assert_eq!(
            counts.drops,
            counts.clones + 2,
            "vector: replacement ownership imbalance"
        );
        release_buffer(&vector);
        kani::cover!(moved, "vector cover: moved replacement");
        kani::cover!(!moved, "vector cover: copied replacement");
    }
}

// Focused witnesses use the production operations on one private backing.
// The shared and owning histories below still run in full.
#[kani::proof]
#[kani::unwind(2)]
#[kani::use_stub_set(private_checks)]
fn vector_private_remove_preserves_suffix() {
    let values: [i32; 4] = kani::any();
    let index = usize::from(kani::any::<u8>() % 4);
    unsafe {
        let mut v = header(plain_layout());
        seed(&mut v, &values);
        let mut removed = 0i32;
        assert_eq!(
            hew_vec_remove_at_owned(&mut &raw mut v, index as i64, (&raw mut removed).cast()),
            1
        );
        assert_eq!(removed, values[index], "vector: wrong removed value");
        assert_eq!(v.len, 3, "vector: wrong removal length");
        let i = usize::from(kani::any::<u8>() % 3);
        assert_eq!(
            v.data.cast::<i32>().add(i).read(),
            values[i + usize::from(i >= index)],
            "vector: removal lost a sibling"
        );
        release_buffer(&v);
    }
}

#[kani::proof]
#[kani::unwind(2)]
#[kani::use_stub_set(private_checks)]
fn vector_private_growth_relocates_borrow() {
    let values: [i32; 4] = kani::any();
    let index = usize::from(kani::any::<u8>() % 4);
    unsafe {
        let mut v = header(plain_layout());
        seed(&mut v, &values);
        let source = v.data.cast::<i32>().add(index);
        let moved = ensure_cap_with_source(&mut v, 5, source.cast());
        assert_eq!(
            moved.cast::<i32>().read(),
            values[index],
            "vector: relocated borrow lost its value"
        );
        release_buffer(&v);
    }
}

#[kani::proof]
#[kani::unwind(2)]
#[kani::use_stub_set(private_checks)]
fn vector_private_truncate_checks_abi_length() {
    let length: i64 = kani::any();
    unsafe {
        let mut v = header(plain_layout());
        seed(&mut v, &[42]);
        let cursor = hew_vec_truncate_release(&mut &raw mut v, length);
        assert!(
            cursor.is_null(),
            "vector: plain truncation released an owner"
        );
        assert_eq!(
            v.len,
            usize::from(length != 0),
            "vector: truncate narrowed ABI length"
        );
        release_buffer(&v);
    }
}
