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
unsafe fn unexpected_copy(_: *const HewVec, _: usize, _: usize) -> Result<*mut HewVec, i32> {
    assert!(false, "vector: detached a private backing");
    kani::assume(false);
    loop {}
}
kani::stub_set!(
    private_checks,
    use_stub_set(normal_checks),
    stub(crate::vec::copy_vector, unexpected_copy),
);

#[repr(C, align(16))]
struct HeaderBlock {
    header: HewVec,
    tail: [u8; EXACT_INLINE_MAX_BYTES],
}

struct HeaderSlot(std::cell::UnsafeCell<HeaderBlock>);
unsafe impl Sync for HeaderSlot {}

const fn const_header_block() -> HeaderBlock {
    HeaderBlock {
        header: const_header(),
        tail: [0u8; EXACT_INLINE_MAX_BYTES],
    }
}

const fn const_header() -> HewVec {
    HewVec {
        data: ptr::null_mut(),
        len: 0,
        front: 0,
        cap: 0,
        elem_size: 0,
        elem_kind: ElemKind::Plain,
        layout: ptr::null(),
        layout_storage: HewValueLayout {
            code_owner: ptr::null(),
            managed: ptr::null(),
            release_start: None,
            size: 0,
            align: 1,
            ownership_kind: HewTypeOwnershipKind::Plain,
            release_flags: 0,
            clone_fn: None,
            drop_fn: None,
        },
        owners: AtomicUsize::new(0),
    }
}

// Separate typed static headers keep distinct `HewVec` instances in disjoint
// CBMC objects with typed fields instead of untyped `u8[]` byte arrays.
// Each slot tracks liveness so double-free, unknown free, and header leaks fail,
// and serves one allocation, so a stale handle never finds a newer header.
static HEADER_0: HeaderSlot = HeaderSlot(std::cell::UnsafeCell::new(const_header_block()));
static HEADER_1: HeaderSlot = HeaderSlot(std::cell::UnsafeCell::new(const_header_block()));
static HEADER_2: HeaderSlot = HeaderSlot(std::cell::UnsafeCell::new(const_header_block()));
static HEADER_3: HeaderSlot = HeaderSlot(std::cell::UnsafeCell::new(const_header_block()));

struct HeaderFlags(std::cell::UnsafeCell<[bool; 4]>);
unsafe impl Sync for HeaderFlags {}
struct HeaderSizes(std::cell::UnsafeCell<[usize; 4]>);
unsafe impl Sync for HeaderSizes {}
static HEADER_LIVE: HeaderFlags = HeaderFlags(std::cell::UnsafeCell::new([false; 4]));
static HEADER_USED: HeaderFlags = HeaderFlags(std::cell::UnsafeCell::new([false; 4]));
static HEADER_SIZE: HeaderSizes = HeaderSizes(std::cell::UnsafeCell::new([0; 4]));

const POISON: usize = usize::MAX;
/// Overwrite every header field but the descriptor's owners and thunks, which
/// stay null: `word` fills identities and widths, `extent` what bounds a loop.
unsafe fn fill(header: *mut HewVec, word: usize, extent: usize, string: bool) {
    header.write(HewVec {
        data: ptr::without_provenance_mut(word),
        len: extent,
        front: word,
        cap: extent,
        elem_size: word,
        elem_kind: if string {
            ElemKind::String
        } else {
            ElemKind::Plain
        },
        layout: ptr::without_provenance(word),
        layout_storage: HewValueLayout {
            code_owner: ptr::null(),
            managed: ptr::null(),
            release_start: None,
            size: word,
            align: word,
            ownership_kind: HewTypeOwnershipKind::Plain,
            release_flags: 0,
            clone_fn: None,
            drop_fn: None,
        },
        owners: AtomicUsize::new(extent),
    });
}
/// A fresh header holds arbitrary values, as an allocator leaves it.
unsafe fn fresh(block: *mut HeaderBlock) -> *mut c_void {
    fill(
        block.cast::<HewVec>(),
        kani::any(),
        kani::any(),
        kani::any(),
    );
    block.cast()
}
/// A freed header holds values no live vector does.
unsafe fn poison(block: *mut HeaderBlock) {
    fill(block.cast::<HewVec>(), POISON, POISON, true);
}
unsafe fn intact(block: *mut HeaderBlock, used: bool) -> bool {
    let header = block.cast::<HewVec>();
    !used
        || ((*header).data.addr() == POISON
            && (*header).len == POISON
            && (*header).front == POISON
            && (*header).cap == POISON
            && (*header).elem_size == POISON
            && (*header).elem_kind == ElemKind::String
            && (*header).layout.addr() == POISON
            && (*header).layout_storage.size == POISON
            && (*header).layout_storage.align == POISON
            && (*header).owners.load(Ordering::Relaxed) == POISON)
}
fn typed_buf_try_alloc(size: usize) -> *mut c_void {
    assert!(
        size >= size_of::<HewVec>() && size <= size_of::<HeaderBlock>(),
        "vector: unexpected header allocation size"
    );
    unsafe {
        let live = &mut *HEADER_LIVE.0.get();
        let used = &mut *HEADER_USED.0.get();
        let sizes = &mut *HEADER_SIZE.0.get();
        if !used[0] {
            live[0] = true;
            used[0] = true;
            sizes[0] = size;
            fresh(HEADER_0.0.get())
        } else if !used[1] {
            live[1] = true;
            used[1] = true;
            sizes[1] = size;
            fresh(HEADER_1.0.get())
        } else if !used[2] {
            live[2] = true;
            used[2] = true;
            sizes[2] = size;
            fresh(HEADER_2.0.get())
        } else if !used[3] {
            live[3] = true;
            used[3] = true;
            sizes[3] = size;
            fresh(HEADER_3.0.get())
        } else {
            assert!(false, "vector: header pool exhausted");
            ptr::null_mut()
        }
    }
}
unsafe fn typed_buf_size(ptr: *const c_void) -> usize {
    let live = &*HEADER_LIVE.0.get();
    let sizes = &*HEADER_SIZE.0.get();
    if ptr == HEADER_0.0.get().cast() {
        assert!(live[0], "vector: buf_size on freed header");
        sizes[0]
    } else if ptr == HEADER_1.0.get().cast() {
        assert!(live[1], "vector: buf_size on freed header");
        sizes[1]
    } else if ptr == HEADER_2.0.get().cast() {
        assert!(live[2], "vector: buf_size on freed header");
        sizes[2]
    } else if ptr == HEADER_3.0.get().cast() {
        assert!(live[3], "vector: buf_size on freed header");
        sizes[3]
    } else {
        assert!(false, "vector: buf_size on unknown header pointer");
        0
    }
}
unsafe fn typed_buf_free(ptr: *mut c_void) {
    if ptr.is_null() {
        return;
    }
    let live = &mut *HEADER_LIVE.0.get();
    if ptr == HEADER_0.0.get().cast() {
        assert!(live[0], "vector: double free of header");
        live[0] = false;
        poison(HEADER_0.0.get());
    } else if ptr == HEADER_1.0.get().cast() {
        assert!(live[1], "vector: double free of header");
        live[1] = false;
        poison(HEADER_1.0.get());
    } else if ptr == HEADER_2.0.get().cast() {
        assert!(live[2], "vector: double free of header");
        live[2] = false;
        poison(HEADER_2.0.get());
    } else if ptr == HEADER_3.0.get().cast() {
        assert!(live[3], "vector: double free of header");
        live[3] = false;
        poison(HEADER_3.0.get());
    } else {
        assert!(false, "vector: freed unknown header pointer");
    }
}
fn assert_no_leaked_headers() {
    unsafe {
        let live = &*HEADER_LIVE.0.get();
        assert!(
            !live[0] && !live[1] && !live[2] && !live[3],
            "vector: leaked HewVec header"
        );
        let used = &*HEADER_USED.0.get();
        assert!(
            intact(HEADER_0.0.get(), used[0])
                && intact(HEADER_1.0.get(), used[1])
                && intact(HEADER_2.0.get(), used[2])
                && intact(HEADER_3.0.get(), used[3]),
            "vector: wrote a freed HewVec header"
        );
    }
}
kani::stub_set!(
    cow_checks,
    use_stub_set(normal_checks),
    stub(crate::mem::buf_try_alloc, typed_buf_try_alloc),
    stub(crate::mem::buf_size, typed_buf_size),
    stub(crate::mem::buf_free, typed_buf_free),
);
kani::stub_set!(
    private_pool_checks,
    use_stub_set(cow_checks),
    stub(crate::vec::copy_vector, unexpected_copy),
);
/// An empty private vector that keeps its first elements beside its header or
/// in their own buffer.
unsafe fn private_vector(layout: &HewValueLayout) -> *mut HewVec {
    let tail = if kani::any() {
        EXACT_INLINE_MAX_BYTES
    } else {
        0
    };
    kani::cover!(tail == 0, "vector cover: separate elements");
    kani::cover!(tail != 0, "vector cover: elements beside the header");
    alloc_vec_header_with_elem_layout(layout, tail)
}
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
        #[kani::unwind(6)]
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
        release_flags: 0,
        clone_fn: None,
        drop_fn: None,
    }
}
unsafe fn seed(v: &mut HewVec, values: &[i32]) {
    v.layout = ptr::addr_of!(v.layout_storage);
    v.cap = 4;
    v.len = values.len();
    v.data = allocate_buffer(v, 4);
    for (i, x) in values.iter().enumerate() {
        v.data.cast::<i32>().add(i).write(*x);
    }
}
unsafe fn same(v: &mut HewVec, expected: &[i32]) {
    assert_eq!(v.len, expected.len(), "vector: wrong length");
    assert!(v.len <= v.cap, "vector: length exceeds backing");
    for (i, x) in expected.iter().enumerate() {
        assert_eq!(
            hew_vec_get_owned(v, i as i64).cast::<i32>().read(),
            *x,
            "vector: wrong element/order"
        );
    }
}
#[kani::proof]
#[kani::unwind(66)]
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

// `cow_checks` stubs `buf_try_alloc`/`buf_free` with disjoint typed statics.
// Prove the underlying sized-block contract separately against the real
// allocator and deallocator: two `HewVec`-sized blocks are non-null, distinct,
// aligned to at least `align_of::<HewVec>()`, and a byte written to one
// survives freeing the other in either order.
#[kani::proof]
#[kani::use_stub_set(normal_checks)]
fn vector_sized_headers_are_distinct_and_independently_releasable() {
    const SIZE: usize = size_of::<HewVec>();
    const {
        assert!(align_of::<HewVec>() <= hew_cabi::mem::BUF_ALIGN);
    }
    let a = hew_cabi::mem::buf_try_alloc(SIZE);
    let b = hew_cabi::mem::buf_try_alloc(SIZE);
    assert!(
        !a.is_null() && !b.is_null() && a != b,
        "vector: sized-block allocator returned null or aliasing headers"
    );
    assert!(
        a.cast::<HewVec>().is_aligned() && b.cast::<HewVec>().is_aligned(),
        "vector: sized-block header under-aligned for HewVec"
    );
    let offset_a = kani::any::<usize>() % SIZE;
    let offset_b = kani::any::<usize>() % SIZE;
    let x: u8 = kani::any();
    let y: u8 = kani::any();
    let free_a_first: bool = kani::any();
    unsafe {
        a.cast::<u8>().add(offset_a).write(x);
        b.cast::<u8>().add(offset_b).write(y);
        assert_eq!(
            a.cast::<u8>().add(offset_a).read(),
            x,
            "vector: second header overlapped first"
        );
        assert_eq!(
            b.cast::<u8>().add(offset_b).read(),
            y,
            "vector: first header overlapped second"
        );
        let (first, last, last_offset, expected) = if free_a_first {
            (a, b, offset_b, y)
        } else {
            (b, a, offset_a, x)
        };
        hew_cabi::mem::buf_free(first);
        assert_eq!(
            last.cast::<u8>().add(last_offset).read(),
            expected,
            "vector: freeing one header corrupted the other"
        );
        hew_cabi::mem::buf_free(last);
    }
    kani::cover!(free_a_first, "vector cover: freed first header first");
    kani::cover!(!free_a_first, "vector cover: freed second header first");
}

#[kani::proof]
#[kani::unwind(6)]
#[kani::use_stub_set(cow_checks)]
#[kani::stub(crate::vec::copy_vector, unexpected_copy)]
fn vector_header_starts_with_every_field_set() {
    unsafe {
        let vector = hew_vec_new_with_elem_layout(&plain_layout());
        let header = &*vector;
        assert!(
            header.data.is_null()
                && header.len == 0
                && header.front == 0
                && header.cap == 0
                && header.elem_size == 4
                && header.elem_kind == ElemKind::Plain
                && header.layout == ptr::addr_of!(header.layout_storage)
                && header.layout_storage.size == 4
                && header.layout_storage.align == 4
                && header.owners.load(Ordering::Relaxed) == 1,
            "vector: constructor left a header field as the allocator had it"
        );
        hew_vec_free_owned(vector);
        assert_no_leaked_headers();
    }
}

#[kani::proof]
#[kani::unwind(6)]
#[kani::use_stub_set(cow_checks)]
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
        hew_vec_free_owned(source);
        same(&mut *target, &[b]);
        hew_vec_free_owned(target);
        assert_no_leaked_headers();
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

fn check_cow_mutation(op: u8) -> bool {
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
                for k in i..3 {
                    expected[k] = values[k + 1];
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
        hew_vec_free_owned(source);
        same(&mut *target, &expected[..len]);
        hew_vec_free_owned(target);
        assert_no_leaked_headers();
        detached
    }
}

#[kani::proof]
#[kani::unwind(7)]
#[kani::use_stub_set(cow_checks)]
fn vector_cow_mutations_push_preserves_sequences() {
    let detached = check_cow_mutation(0);
    kani::cover!(detached, "vector cover: shared growth");
}

#[kani::proof]
#[kani::unwind(7)]
#[kani::use_stub_set(cow_checks)]
fn vector_cow_mutations_set_preserves_sequences() {
    let detached = check_cow_mutation(1);
    kani::cover!(detached, "vector cover: shared set");
}

#[kani::proof]
#[kani::unwind(7)]
#[kani::use_stub_set(cow_checks)]
fn vector_cow_mutations_pop_preserves_sequences() {
    let detached = check_cow_mutation(2);
    kani::cover!(detached, "vector cover: shared pop");
}

#[kani::proof]
#[kani::unwind(7)]
#[kani::use_stub_set(cow_checks)]
fn vector_cow_mutations_remove_preserves_sequences() {
    let detached = check_cow_mutation(3);
    kani::cover!(detached, "vector cover: shared remove");
}

#[kani::proof]
#[kani::unwind(7)]
#[kani::use_stub_set(cow_checks)]
fn vector_cow_mutations_swap_preserves_sequences() {
    let detached = check_cow_mutation(4);
    kani::cover!(detached, "vector cover: shared swap");
}

#[kani::proof]
#[kani::unwind(7)]
#[kani::use_stub_set(cow_checks)]
fn vector_cow_mutations_truncate_preserves_sequences() {
    let detached = check_cow_mutation(5);
    kani::cover!(detached, "vector cover: shared truncate");
}

fn check_interior_push(shared: bool) -> bool {
    let values: [i32; 4] = kani::any();
    let i: usize = kani::any();
    kani::assume(i < 4);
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
        let grew = (*vector).len == 5 && (*vector).cap >= 5 && (!shared || vector != alias);
        let expected = [values[0], values[1], values[2], values[3], values[i]];
        same(&mut *vector, &expected);
        if shared {
            same(&mut *alias, &values);
            hew_vec_free_owned(alias);
        }
        hew_vec_free_owned(vector);
        assert_no_leaked_headers();
        grew
    }
}

fn check_interior_set(shared: bool) -> bool {
    let values: [i32; 4] = kani::any();
    let i: usize = kani::any();
    let j: usize = kani::any();
    kani::assume(i < 4 && j < 4);
    unsafe {
        let mut vector = hew_vec_new_with_elem_layout(&plain_layout());
        seed(&mut *vector, &values);
        let before = vector;
        let alias = if shared {
            hew_vec_clone_owned(vector)
        } else {
            ptr::null_mut()
        };
        let source = hew_vec_get_owned(vector, i as i64);
        hew_vec_set_owned(&mut vector, j as i64, source);
        let detached = vector != before;
        let mut expected = values;
        expected[j] = values[i];
        same(&mut *vector, &expected);
        if shared {
            same(&mut *alias, &values);
            hew_vec_free_owned(alias);
        }
        hew_vec_free_owned(vector);
        assert_no_leaked_headers();
        detached
    }
}

#[kani::proof]
#[kani::unwind(7)]
#[kani::use_stub_set(cow_checks)]
#[kani::stub(crate::vec::copy_vector, unexpected_copy)]
fn vector_interior_inputs_push_survives_unique_reallocation() {
    let grew = check_interior_push(false);
    kani::cover!(grew, "vector cover: relocated interior source");
}

#[kani::proof]
#[kani::unwind(7)]
#[kani::use_stub_set(cow_checks)]
fn vector_interior_inputs_push_survives_shared_detach() {
    let grew = check_interior_push(true);
    kani::cover!(grew, "vector cover: shared interior source");
}

#[kani::proof]
#[kani::unwind(7)]
#[kani::use_stub_set(cow_checks)]
#[kani::stub(crate::vec::copy_vector, unexpected_copy)]
fn vector_interior_inputs_set_survives_unique_overwrite() {
    let _ = check_interior_set(false);
}

#[kani::proof]
#[kani::unwind(7)]
#[kani::use_stub_set(cow_checks)]
fn vector_interior_inputs_set_survives_shared_detach() {
    let detached = check_interior_set(true);
    kani::cover!(detached, "vector cover: shared interior set");
}

/// The second write lands in spare capacity, including the pushed slot.
#[kani::proof]
#[kani::unwind(7)]
#[kani::use_stub_set(cow_checks)]
#[kani::stub(crate::vec::copy_vector, unexpected_copy)]
fn vector_interior_inputs_set_survives_after_growth() {
    let values: [i32; 4] = kani::any();
    let i: usize = kani::any();
    let j: usize = kani::any();
    kani::assume(i < 4 && j < 5);
    let grew = unsafe {
        let mut vector = hew_vec_new_with_elem_layout(&plain_layout());
        seed(&mut *vector, &values);
        let source = hew_vec_get_owned(vector, i as i64);
        hew_vec_push_owned(&mut vector, source);
        let grew = (*vector).len == 5 && (*vector).cap >= 5;
        let mut expected = [values[0], values[1], values[2], values[3], values[i]];
        let source = hew_vec_get_owned(vector, i as i64);
        hew_vec_set_owned(&mut vector, j as i64, source);
        expected[j] = values[i];
        same(&mut *vector, &expected);
        hew_vec_free_owned(vector);
        assert_no_leaked_headers();
        grew
    };
    kani::cover!(grew, "vector cover: grew before interior set");
    kani::cover!(grew && j == 4, "vector cover: overwrote the pushed element");
}

fn check_append(same_header: bool, shared: bool) -> bool {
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
        try_append(&mut dst, src).unwrap();
        let grew = (*dst).len == 6 && (*dst).cap >= 6 && (!shared || dst != src);
        same(&mut *dst, &[a[0], a[1], a[2], tail[0], tail[1], tail[2]]);
        if !same_header {
            same(&mut *src, &tail);
            hew_vec_free_owned(src);
        }
        hew_vec_free_owned(dst);
        assert_no_leaked_headers();
        grew
    }
}

#[kani::proof]
#[kani::unwind(8)]
#[kani::use_stub_set(cow_checks)]
#[kani::stub(crate::vec::copy_vector, unexpected_copy)]
fn vector_append_preserves_self_source() {
    let grew = check_append(true, false);
    kani::cover!(grew, "vector cover: self append");
}

#[kani::proof]
#[kani::unwind(8)]
#[kani::use_stub_set(cow_checks)]
fn vector_append_preserves_shared_source() {
    let grew = check_append(false, true);
    kani::cover!(grew, "vector cover: append shared backing");
}

#[kani::proof]
#[kani::unwind(8)]
#[kani::use_stub_set(cow_checks)]
#[kani::stub(crate::vec::copy_vector, unexpected_copy)]
fn vector_append_preserves_distinct_source() {
    let grew = check_append(false, false);
    kani::cover!(grew, "vector cover: append distinct backing");
}

#[kani::proof]
#[kani::unwind(5)]
#[kani::use_stub_set(private_checks)]
fn vector_get_clone_rejects_all_invalid_signed_indices() {
    let values: [i32; 3] = kani::any();
    let index: i64 = kani::any();
    let sentinel: i32 = kani::any();
    unsafe {
        let mut vector = header(plain_layout());
        seed(&mut vector, &values);
        let mut output = sentinel;
        let found = try_get_clone(&vector, index, (&raw mut output).cast()).unwrap();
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
fn element_layout_with_flags(direct_drop: bool) -> HewValueLayout {
    HewValueLayout {
        code_owner: ptr::null(),
        managed: ptr::null(),
        release_start: None,
        size: size_of::<Element>(),
        align: align_of::<Element>(),
        ownership_kind: HewTypeOwnershipKind::LayoutManaged,
        release_flags: if direct_drop {
            HewValueLayout::DIRECT_DROP
        } else {
            0
        },
        clone_fn: Some(clone_element),
        drop_fn: Some(drop_element),
    }
}

fn element_layout() -> HewValueLayout {
    element_layout_with_flags(false)
}

// Together the next two harnesses take every signed 64-bit length: for a
// one-element vector, only exactly zero removes its owner.
#[kani::proof]
#[kani::unwind(7)]
#[kani::use_stub_set(private_pool_checks)]
fn vector_truncate_to_zero_releases_the_owner() {
    let mut counts = Counts::default();
    unsafe {
        let input = Element {
            resource: Box::into_raw(Box::new(Resource {
                refs: 1,
                counts: &raw mut counts,
            })),
            scalar: kani::any(),
        };
        let mut vector = private_vector(&element_layout());
        hew_vec_push_owned_move(&mut vector, (&raw const input).cast());
        release_walker::hew_release_sync(hew_vec_truncate_release(&mut vector, 0));
        assert_eq!((*vector).len, 0, "vector: truncate kept a removed element");
        assert_eq!(
            counts.drops, 1,
            "vector: truncate dropped wrong owner count"
        );
        assert_eq!(counts.freed, 1, "vector: truncate leaked removed owner");
        assert_eq!(counts.clones, 0, "vector: truncate cloned an owner");
        hew_vec_free_owned(vector);
        assert_no_leaked_headers();
    }
}

#[kani::proof]
#[kani::unwind(7)]
#[kani::use_stub_set(private_pool_checks)]
fn vector_truncate_to_any_other_length_changes_nothing() {
    let new_len: i64 = kani::any();
    let scalar: u64 = kani::any();
    kani::assume(new_len != 0);
    let mut counts = Counts::default();
    unsafe {
        let input = Element {
            resource: Box::into_raw(Box::new(Resource {
                refs: 1,
                counts: &raw mut counts,
            })),
            scalar,
        };
        let mut vector = private_vector(&element_layout());
        hew_vec_push_owned_move(&mut vector, (&raw const input).cast());
        assert!(
            hew_vec_truncate_release(&mut vector, new_len).is_null(),
            "vector: no-op truncate detached an owner"
        );
        assert_eq!((*vector).len, 1, "vector: truncate narrowed ABI length");
        let stored = &*hew_vec_get_owned(vector, 0).cast::<Element>();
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
        assert_eq!(counts.clones, 0, "vector: no-op truncate cloned an owner");
        assert_eq!(counts.drops, 0, "vector: no-op truncate dropped an owner");
        release_walker::hew_release_sync(hew_vec_truncate_release(&mut vector, 0));
        hew_vec_free_owned(vector);
        assert_no_leaked_headers();
    }
    kani::cover!(
        new_len == -4_294_967_296,
        "vector cover: negative truncate wrap witness"
    );
    kani::cover!(
        new_len == 4_294_967_296,
        "vector cover: positive truncate wrap witness"
    );
}

#[kani::proof]
#[kani::unwind(7)]
#[kani::use_stub_set(private_pool_checks)]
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
        // A failed read never reaches the elements, wherever they lie.
        let mut vector = alloc_vec_header_with_elem_layout(&element_layout(), 0);
        hew_vec_push_owned_move(&mut vector, (&raw const input).cast());
        let mut out = Element {
            resource: ptr::null_mut(),
            scalar: sentinel,
        };
        let mut status = -99;
        let found = match operation {
            0 => try_get_clone(vector, index, (&raw mut out).cast()).unwrap(),
            1 => hew_vec_borrow_owned(vector, index, (&raw mut out).cast()),
            _ => hew_vec_get_clone_managed(
                vector,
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
        assert_eq!((*vector).len, 1, "vector: failed read changed live range");
        let stored = &*hew_vec_get_owned(vector, 0).cast::<Element>();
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
        hew_vec_clear(&mut vector);
        hew_vec_free_owned(vector);
        assert_no_leaked_headers();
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
#[kani::unwind(7)]
#[kani::use_stub_set(private_pool_checks)]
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
        let mut vector = private_vector(&element_layout());
        if moved {
            hew_vec_push_owned_move(&mut vector, (&raw const input).cast());
        } else {
            hew_vec_push_owned(&mut vector, (&raw const input).cast());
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
        assert!(try_get_clone(vector, 0, result.as_mut_ptr().cast()).unwrap());
        let mut result = result.assume_init();
        assert_eq!(result.scalar, scalar, "vector: clone lost scalar fields");
        assert_eq!(
            (*input.resource).refs,
            if moved { 2 } else { 3 },
            "vector: get did not produce independent owner"
        );
        let mut popped = std::mem::MaybeUninit::<Element>::uninit();
        assert_eq!(
            hew_vec_pop_owned(&mut vector, popped.as_mut_ptr().cast()),
            1
        );
        let mut popped = popped.assume_init();
        assert_eq!(popped.scalar, scalar, "vector: pop lost scalar fields");
        assert_eq!((*vector).len, 0, "vector: pop kept moved slot live");
        assert_eq!(counts.drops, 0, "vector: pop destroyed moved owner");
        let mut untouched: [u64; 2] = kani::any();
        let before = untouched;
        assert_eq!(
            hew_vec_pop_owned(&mut vector, untouched.as_mut_ptr().cast()),
            0
        );
        assert_eq!(untouched[0], before[0], "vector: empty pop wrote output");
        assert_eq!(untouched[1], before[1], "vector: empty pop wrote output");
        hew_vec_free_owned(vector);
        assert_no_leaked_headers();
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
#[kani::unwind(7)]
#[kani::use_stub_set(private_pool_checks)]
fn vector_owned_self_overwrite_then_clear_releases_once() {
    let scalar: u64 = kani::any();
    let replacement_scalar: u64 = kani::any();
    let moved: bool = kani::any();
    let direct_drop: bool = kani::any();
    let mut counts = Counts::default();
    unsafe {
        let input = Element {
            resource: Box::into_raw(Box::new(Resource {
                refs: 1,
                counts: &raw mut counts,
            })),
            scalar,
        };
        let mut vector = private_vector(&element_layout_with_flags(direct_drop));
        hew_vec_push_owned_move(&mut vector, (&raw const input).cast());
        let borrowed = hew_vec_get_owned(vector, 0);
        let self_cursor = hew_vec_set_owned_release(&mut vector, 0, borrowed);
        assert_eq!(
            self_cursor.is_null(),
            direct_drop,
            "vector: set release path disagreed with DIRECT_DROP flag"
        );
        assert_eq!(
            counts.drops,
            usize::from(direct_drop),
            "vector: direct drop timing disagreed on self overwrite"
        );
        release_walker::hew_release_sync(self_cursor);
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
            (*hew_vec_get_owned(vector, 0).cast::<Element>()).scalar,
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
        let replace_cursor = if moved {
            hew_vec_set_owned_move_release(&mut vector, 0, (&raw const replacement).cast())
        } else {
            hew_vec_set_owned_release(&mut vector, 0, (&raw const replacement).cast())
        };
        assert_eq!(
            replace_cursor.is_null(),
            direct_drop,
            "vector: replacement release path disagreed with DIRECT_DROP flag"
        );
        assert_eq!(
            counts.drops,
            1 + usize::from(direct_drop),
            "vector: direct drop timing disagreed on replacement"
        );
        release_walker::hew_release_sync(replace_cursor);
        assert_eq!(
            counts.freed, 1,
            "vector: displaced resource was not finalized"
        );
        assert_eq!(
            (*replacement.resource).refs,
            if moved { 1 } else { 2 },
            "vector: replacement owner was released or leaked"
        );
        let stored = &*hew_vec_get_owned(vector, 0).cast::<Element>();
        assert_eq!(
            stored.resource, replacement.resource,
            "vector: wrong replacement identity"
        );
        assert_eq!(
            stored.scalar, replacement_scalar,
            "vector: wrong replacement payload"
        );
        hew_vec_clear(&mut vector);
        assert_eq!((*vector).len, 0, "vector: clear did not retire live range");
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
        hew_vec_free_owned(vector);
        assert_no_leaked_headers();
        kani::cover!(
            direct_drop && moved,
            "vector cover: direct drop moved replacement"
        );
        kani::cover!(
            direct_drop && !moved,
            "vector cover: direct drop copied replacement"
        );
        kani::cover!(
            !direct_drop && moved,
            "vector cover: cursor moved replacement"
        );
        kani::cover!(
            !direct_drop && !moved,
            "vector cover: cursor copied replacement"
        );
    }
}
