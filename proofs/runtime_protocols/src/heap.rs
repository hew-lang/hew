//! Full-width layout validity and actual C ABI realloc ownership behaviour.
use super::*;
use std::cell::UnsafeCell;

#[repr(C, align(8))]
struct Heap {
    blocks: [[u8; 32]; 2],
    live: bool,
    index: usize,
    size: usize,
    align: usize,
}
struct Slot(UnsafeCell<Heap>);
unsafe impl Sync for Slot {}
static HEAP: Slot = Slot(UnsafeCell::new(Heap {
    blocks: [[0; 32]; 2],
    live: false,
    index: 0,
    size: 0,
    align: 0,
}));

// Only the allocator primitive is modeled. It enforces exact layout pairing,
// relocates on realloc, preserves the prefix, and records physical release.
unsafe fn allocate(layout: Layout) -> *mut u8 {
    let h = &mut *HEAP.0.get();
    assert!(!h.live, "heap: allocation lost an existing owner");
    assert!(layout.size() > 0 && layout.size() <= 32 && layout.align() <= 8);
    h.live = true;
    h.size = layout.size();
    h.align = layout.align();
    h.index = 0;
    h.blocks[0].as_mut_ptr()
}
unsafe fn release(p: *mut u8, layout: Layout) {
    let h = &mut *HEAP.0.get();
    assert!(h.live, "heap: double release");
    assert_eq!(
        p,
        h.blocks[h.index].as_mut_ptr(),
        "heap: freed the wrong allocation"
    );
    assert_eq!(layout.size(), h.size, "heap: free used the wrong size");
    assert_eq!(
        layout.align(),
        h.align,
        "heap: free used the wrong alignment"
    );
    h.live = false;
}
unsafe fn resize(p: *mut u8, old: Layout, size: usize) -> *mut u8 {
    let h = &mut *HEAP.0.get();
    assert!(h.live, "heap: resizing released memory");
    assert_eq!(
        p,
        h.blocks[h.index].as_mut_ptr(),
        "heap: resizing the wrong allocation"
    );
    assert_eq!(old.size(), h.size, "heap: realloc used the wrong old size");
    assert_eq!(
        old.align(),
        h.align,
        "heap: realloc used the wrong alignment"
    );
    assert!(size > 0 && size <= 32);
    let old_index = h.index;
    let new_index = 1 - old_index;
    for i in 0..h.size.min(size) {
        h.blocks[new_index][i] = h.blocks[old_index][i];
    }
    h.index = new_index;
    h.size = size;
    h.blocks[new_index].as_mut_ptr()
}
fn unexpected_panic(_: std::fmt::Arguments<'_>) -> ! {
    assert!(false, "heap: unexpected panic");
    kani::assume(false);
    loop {}
}

fn representable(size: usize, align: usize) -> bool {
    align.count_ones() == 1
        && size > 0
        && (size as u128).next_multiple_of(align as u128) <= isize::MAX as u128
}

/// What the entry point asked of the allocator: an operation and its layout.
#[derive(Clone, Copy, Debug, PartialEq)]
enum Request {
    Nothing,
    Allocate(usize, usize),
    Resize(usize, usize, usize),
    Release(usize, usize),
}
struct Allocator {
    requested: Request,
    /// It has no memory.
    exhausted: bool,
    /// The call must abort, as an allocator without memory or a free that
    /// matches no allocation does.
    aborts: bool,
}
struct Asked(UnsafeCell<Allocator>);
unsafe impl Sync for Asked {}
static ALLOCATOR: Asked = Asked(UnsafeCell::new(Allocator {
    requested: Request::Nothing,
    exhausted: false,
    aborts: false,
}));
fn expect_abort(aborts: bool) {
    unsafe { (*ALLOCATOR.0.get()).aborts = aborts };
}
/// The call returned, having asked the allocator for exactly `request`.
fn asked(request: Request) {
    let allocator = unsafe { &*ALLOCATOR.0.get() };
    assert!(
        !allocator.aborts,
        "heap: an unpaired free or failed request returned"
    );
    assert_eq!(
        allocator.requested, request,
        "heap: a layout changed on its way to the allocator"
    );
}
fn request(request: Request, block: *mut u8) -> *mut u8 {
    let allocator = unsafe { &mut *ALLOCATOR.0.get() };
    assert_eq!(
        allocator.requested,
        Request::Nothing,
        "heap: one call asked the allocator twice"
    );
    allocator.requested = request;
    if allocator.exhausted {
        ptr::null_mut()
    } else {
        block
    }
}
// Blocks no harness reads or writes: the caller's and the one it is handed.
fn held() -> *mut u8 {
    ptr::without_provenance_mut(usize::MAX)
}
fn handed() -> *mut u8 {
    ptr::without_provenance_mut(usize::MAX - 1)
}
unsafe fn allocate_request(layout: Layout) -> *mut u8 {
    request(Request::Allocate(layout.size(), layout.align()), handed())
}
unsafe fn resize_request(p: *mut u8, old: Layout, size: usize) -> *mut u8 {
    assert_eq!(p, held(), "heap: resizing the wrong allocation");
    request(Request::Resize(old.size(), old.align(), size), handed())
}
unsafe fn release_request(p: *mut u8, layout: Layout) {
    assert_eq!(p, held(), "heap: freed the wrong allocation");
    request(Request::Release(layout.size(), layout.align()), p);
}
fn expected_abort(_: Layout) -> ! {
    assert!(
        unsafe { (*ALLOCATOR.0.get()).aborts },
        "heap: a valid request aborted"
    );
    kani::assume(false);
    loop {}
}

#[kani::proof]
#[kani::stub(std::alloc::alloc, allocate_request)]
#[kani::stub(std::alloc::handle_alloc_error, expected_abort)]
#[kani::stub(core::panicking::panic_fmt, unexpected_panic)]
fn general_heap_alloc_asks_for_exactly_each_valid_layout() {
    let size: usize = kani::any();
    let align: usize = kani::any();
    let exhausted: bool = kani::any();
    unsafe { (*ALLOCATOR.0.get()).exhausted = exhausted };
    let valid = representable(size, align);
    let expected = if valid {
        Request::Allocate(size, align)
    } else {
        Request::Nothing
    };
    expect_abort(valid && exhausted);
    kani::cover!(valid && exhausted, "heap cover: no memory aborts");
    let result = unsafe { hew_alloc(size as u64, align as u64) };
    asked(expected);
    assert_eq!(
        result,
        if valid { handed() } else { ptr::null_mut() },
        "heap: invalid layout allocated or valid layout refused"
    );
    kani::cover!(valid, "heap cover: valid layout allocated");
    kani::cover!(!valid && size > 0, "heap cover: invalid layout refused");
}

#[kani::proof]
#[kani::stub(std::alloc::alloc, allocate_request)]
#[kani::stub(std::alloc::realloc, resize_request)]
#[kani::stub(std::alloc::dealloc, release_request)]
#[kani::stub(std::alloc::handle_alloc_error, expected_abort)]
#[kani::stub(core::panicking::panic_fmt, unexpected_panic)]
fn general_heap_realloc_asks_for_exactly_each_valid_layout() {
    let old_size: usize = kani::any();
    let size: usize = kani::any();
    let align: usize = kani::any();
    let null: bool = kani::any();
    let exhausted: bool = kani::any();
    unsafe { (*ALLOCATOR.0.get()).exhausted = exhausted };
    let valid = representable(size, align);
    let paired = representable(old_size, align);
    let expected = if null && valid {
        Request::Allocate(size, align)
    } else if null {
        Request::Nothing
    } else if size == 0 && paired {
        Request::Release(old_size, align)
    } else if paired && valid {
        Request::Resize(old_size, align, size)
    } else {
        Request::Nothing
    };
    let grows = matches!(expected, Request::Allocate(..) | Request::Resize(..));
    let unpaired_free = !null && size == 0 && old_size != 0 && !paired;
    expect_abort((grows && exhausted) || unpaired_free);
    kani::cover!(grows && exhausted, "heap cover: no memory aborts");
    kani::cover!(unpaired_free, "heap cover: unpaired free aborts");
    let block = if null { ptr::null_mut() } else { held() };
    let result = unsafe { hew_realloc(block, old_size as u64, size as u64, align as u64) };
    asked(expected);
    assert_eq!(
        result,
        if grows { handed() } else { ptr::null_mut() },
        "heap: invalid layout reallocated or valid layout refused"
    );
    kani::cover!(grows && !null, "heap cover: valid layout reallocated");
    kani::cover!(grows && null, "heap cover: grown from null");
    kani::cover!(
        !valid && paired && size > 0,
        "heap cover: invalid layout refused"
    );
    kani::cover!(
        valid && !paired && !null,
        "heap cover: invalid old layout refused"
    );
    kani::cover!(
        size == 0 && paired && !null,
        "heap cover: empty layout released"
    );
}

#[kani::proof]
#[kani::stub(std::alloc::dealloc, release_request)]
#[kani::stub(std::alloc::handle_alloc_error, expected_abort)]
#[kani::stub(core::panicking::panic_fmt, unexpected_panic)]
fn general_heap_dealloc_asks_for_exactly_each_valid_layout() {
    let size: usize = kani::any();
    let align: usize = kani::any();
    let null: bool = kani::any();
    let valid = representable(size, align);
    let expected = if valid && !null {
        Request::Release(size, align)
    } else {
        Request::Nothing
    };
    let unpaired = !null && size != 0 && !valid;
    expect_abort(unpaired);
    kani::cover!(unpaired, "heap cover: unpaired free aborts");
    let block = if null { ptr::null_mut() } else { held() };
    unsafe { hew_dealloc(block, size as u64, align as u64) };
    asked(expected);
    kani::cover!(valid && !null, "heap cover: valid layout released");
    kani::cover!(null && size > 0, "heap cover: null released");
    kani::cover!(!null && size == 0, "heap cover: empty block released");
}

#[kani::proof]
fn general_heap_layout_rejects_unrepresentable_extents() {
    let size: usize = kani::any();
    let align: usize = kani::any();
    let result = floor_layout(size, align);
    assert_eq!(
        result.is_some(),
        representable(size, align),
        "heap: invalid or unrepresentable layout accepted"
    );
    if let Some(layout) = result {
        assert_eq!(
            layout.size(),
            size,
            "heap: allocation layout truncated size"
        );
        assert_eq!(
            layout.align(),
            align,
            "heap: allocation layout truncated alignment"
        );
    }
}

#[kani::proof]
#[kani::unwind(33)]
#[kani::stub(std::alloc::alloc, allocate)]
#[kani::stub(std::alloc::dealloc, release)]
#[kani::stub(std::alloc::realloc, resize)]
#[kani::stub(core::panicking::panic_fmt, unexpected_panic)]
fn general_heap_realloc_preserves_or_releases_the_exact_owner() {
    let power: u8 = kani::any();
    kani::assume(power < 4);
    let align = 1u64 << power;
    let requested: u8 = kani::any();
    kani::assume(requested <= 16);
    let invalid: bool = kani::any();
    let size = if invalid {
        u64::MAX
    } else {
        u64::from(requested)
    };
    unsafe {
        let first = hew_alloc(8, align);
        assert!(!first.is_null());
        for i in 0..8 {
            first.add(i).write(i as u8 + 10);
        }
        let second = hew_realloc(first, 8, size, align);
        if invalid {
            assert!(second.is_null(), "heap: invalid realloc succeeded");
            let h = &*HEAP.0.get();
            assert!(
                h.live && h.size == 8 && h.index == 0,
                "heap: rejected realloc changed old ownership"
            );
            for i in 0..8 {
                assert_eq!(
                    first.add(i).read(),
                    i as u8 + 10,
                    "heap: rejected realloc damaged old bytes"
                );
            }
            hew_dealloc(first, 8, align);
        } else if requested == 0 {
            assert!(
                second.is_null(),
                "heap: shrink-to-empty returned live memory"
            );
            assert!(
                !(*HEAP.0.get()).live,
                "heap: shrink-to-empty leaked the allocation"
            );
        } else {
            assert!(!second.is_null());
            assert_eq!(
                second,
                (*HEAP.0.get()).blocks[1].as_mut_ptr(),
                "heap: realloc returned the old freed allocation"
            );
            for i in 0..8.min(usize::from(requested)) {
                assert_eq!(
                    second.add(i).read(),
                    i as u8 + 10,
                    "heap: realloc lost the live prefix"
                );
            }
            second.add(usize::from(requested) - 1).write(77);
            hew_dealloc(second, size, align);
        }
        assert!(
            !(*HEAP.0.get()).live,
            "heap: allocator lifecycle leaked its final owner"
        );
        let from_null = hew_realloc(ptr::null_mut(), 0, 8, align);
        assert!(
            !from_null.is_null(),
            "heap: grow-from-null refused a valid allocation"
        );
        hew_dealloc(from_null, 8, align);
        assert!(!(*HEAP.0.get()).live);
    }
}
