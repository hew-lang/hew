//! Hew runtime: `vec` module.
//!
//! Dynamic array (`HewVec`) with C ABI, matching the C runtime layout exactly.
//! Supports bool, i32, i64, f64, and string element types.
//!
//! Type definitions (`ElemKind`, `HewVec`) are re-exported from `hew-cabi`.
//! Mutators take an exclusive in/out slot holding one vector owner. A write
//! replaces that handle only when another holder still needs the old contents.
//! Any input borrowed from the vector remains valid until the call returns.
// Payload buffers preserve the element's declared alignment.
#![expect(
    clippy::cast_ptr_alignment,
    reason = "buffer allocation preserves the element type's alignment"
)]
// ABI indices are checked before narrowing to the target word size.
#![expect(
    clippy::cast_sign_loss,
    reason = "remaining signed casts are sizes or diagnostics after bounds rejection"
)]
#![expect(
    clippy::cast_possible_truncation,
    reason = "element indices use checked conversion; remaining casts are sizes or diagnostics"
)]

// Re-export types from hew-cabi so `crate::vec::HewVec` etc. continue to work.
pub use hew_cabi::vec::{ElemKind, HewTypeLayout, HewTypeOwnershipKind, HewValueLayout, HewVec};

use crate::internal::types::HEW_TRAP_INDEX_OUT_OF_BOUNDS;
use crate::release_walker::{self, HewReleaseCursor, ReleaseItem};
use crate::trap_code::{fmt_decimal_usize, runtime_bounds_trap};
use core::ffi::c_void;
use core::ptr;
use hew_cabi::string::HewString;
use std::alloc::{alloc, dealloc, realloc, Layout};
use std::sync::atomic::{AtomicUsize, Ordering};

#[cfg(all(kani, hew_protocol_host))]
#[path = "../../../proofs/runtime_protocols/src/vector.rs"]
pub(crate) mod formal_vectors;

#[path = "vec/bounds.rs"]
mod bounds;
#[cfg(test)]
#[path = "vec/index_width_tests.rs"]
mod index_width_tests;
use bounds::{checked_index, checked_range};

#[path = "vec/managed.rs"]
mod managed;
pub use managed::*;

// ---------------------------------------------------------------------------
// Inline element tail
// ---------------------------------------------------------------------------

/// Initial capacity speculatively reserved in the header's inline tail by
/// `Vec.new()` when `LAZY_INLINE_CAP * elem_size <= LAZY_INLINE_MAX_BYTES`.
pub(super) const LAZY_INLINE_CAP: usize = 4;

/// Maximum inline tail bytes reserved speculatively by lazy `Vec.new()`.
/// A vector that stays empty keeps them unused, so elements over 8 bytes get
/// only the `HewVec` header.
const LAZY_INLINE_MAX_BYTES: usize = 32;

/// Maximum inline tail bytes reserved by exact-capacity constructors
/// (literals, fixed arrays, `split`/`lines`, slices, and COW detaches). A
/// vector that outgrows its tail keeps those bytes unused until it is freed.
const EXACT_INLINE_MAX_BYTES: usize = 64;

const _: () = {
    assert!(core::mem::size_of::<HewVec>().is_multiple_of(crate::mem::BUF_ALIGN));
};

/// Bytes of inline tail to append to a lazy `Vec.new()` header.
#[inline]
fn lazy_inline_tail_bytes(elem_size: usize, align: usize) -> usize {
    if elem_size == 0 || align > crate::mem::BUF_ALIGN {
        return 0;
    }
    match elem_size.checked_mul(LAZY_INLINE_CAP) {
        Some(bytes) if bytes <= LAZY_INLINE_MAX_BYTES => bytes,
        _ => 0,
    }
}

/// Bytes of inline tail to append to an exact-capacity header, or `0` when
/// the payload must live in a separate allocation (or `capacity == 0`).
#[inline]
fn exact_inline_tail_bytes(capacity: usize, elem_size: usize, align: usize) -> usize {
    if capacity == 0 || elem_size == 0 || align > crate::mem::BUF_ALIGN {
        return 0;
    }
    match capacity.checked_mul(elem_size) {
        Some(bytes) if bytes <= EXACT_INLINE_MAX_BYTES => bytes,
        _ => 0,
    }
}

/// Address immediately following the `HewVec` header in the same sized block.
///
/// Because `buf_try_alloc` aligns every block to [`crate::mem::BUF_ALIGN`] (16)
/// and `size_of::<HewVec>()` is a multiple of 16, this pointer is 16-byte
/// aligned.
#[inline]
pub(super) unsafe fn inline_buf_ptr(v: *const HewVec) -> *mut u8 {
    // SAFETY: `v` points to a live `HewVec` block; offsetting by
    // `size_of::<HewVec>()` reaches either the one-past-the-end address or
    // the start of the inline tail in the same allocation.
    unsafe {
        v.cast::<u8>()
            .cast_mut()
            .add(core::mem::size_of::<HewVec>())
    }
}

/// Usable inline tail bytes reserved after the `HewVec` header.
#[inline]
pub(super) unsafe fn inline_tail_bytes(v: *const HewVec) -> usize {
    // SAFETY: every `HewVec` is allocated with `crate::mem::buf_try_alloc`.
    unsafe { crate::mem::buf_size(v.cast()).saturating_sub(core::mem::size_of::<HewVec>()) }
}

/// Whether `v`'s active element buffer resides in its inline tail.
#[inline]
unsafe fn is_inline_buffer(v: *const HewVec) -> bool {
    // SAFETY: `v` is live; when `data` is non-null, `buffer_start(v)` equals
    // `inline_buf_ptr(v)` only while the non-empty inline tail is active,
    // because no separate heap allocation can start inside `[v, v + sizeof + tail)`.
    unsafe {
        !(*v).data.is_null() && inline_tail_bytes(v) > 0 && buffer_start(v) == inline_buf_ptr(v)
    }
}

// ---------------------------------------------------------------------------
// Internal helpers
// ---------------------------------------------------------------------------

// Preserve the C abort boundary behind a Rust function so validators can
// distinguish required rejection from an unexpected process termination.
#[inline]
unsafe fn abort_vector() -> ! {
    // SAFETY: abort terminates the process and accepts no arguments.
    unsafe { libc::abort() }
}

use crate::trap_code::write_stderr;

/// Grow or compact a private backing to fit at least `needed` elements.
///
/// # Safety
///
/// `v` must point to a uniquely owned `HewVec` from the sized-block allocator.
/// Callers must have already validated any layout descriptor semantics.
#[inline]
unsafe fn ensure_cap_raw(v: *mut HewVec, needed: usize) {
    // SAFETY: caller guarantees `v` is valid.
    unsafe {
        let capacity = (*v).cap;
        if capacity - (*v).front >= needed {
            return;
        }
        let new_cap = capacity_for(capacity, needed).unwrap_or_else(|| allocation_size_overflow());
        resize_buffer(v, new_cap);
    }
}

/// The same growth policy serves allocation and checked preflight.
pub(crate) fn capacity_for(capacity: usize, needed: usize) -> Option<usize> {
    if capacity >= needed {
        return Some(capacity);
    }
    let mut new_cap = if capacity == 0 { 4 } else { capacity };
    while new_cap < needed {
        new_cap = new_cap.checked_mul(2)?;
    }
    Some(new_cap)
}

/// Check whether a value descriptor requires a non-null element slot pointer.
#[inline]
pub(crate) unsafe fn layout_needs_slot(layout: &HewValueLayout) -> bool {
    // SAFETY: caller guarantees `layout.managed` is either null or a valid descriptor.
    let managed_visit = unsafe { layout.managed.as_ref() }.is_some_and(|m| m.visit.is_some());
    layout.size != 0
        || layout.clone_fn.is_some()
        || layout.drop_fn.is_some()
        || layout.release_start.is_some()
        || managed_visit
}

/// Check whether `v` requires a non-null element slot pointer.
#[inline]
pub(crate) unsafe fn vec_needs_slot_data(v: *const HewVec) -> bool {
    // SAFETY: caller guarantees `v` is live and `(*v).layout` is either null or valid.
    unsafe { (*v).layout.as_ref() }.map_or_else(
        // SAFETY: caller guarantees `v` is live.
        || unsafe { (*v).elem_size != 0 },
        // SAFETY: descriptor reference is live for this vec.
        |layout| unsafe { layout_needs_slot(layout) },
    )
}

/// Validated element alignment for a live vector's buffer allocation.
#[inline]
unsafe fn buffer_align(v: *const HewVec) -> usize {
    // SAFETY: constructors validate that a non-null layout has power-of-two align.
    unsafe {
        (*v).layout
            .as_ref()
            .map_or(core::mem::align_of::<u128>(), |layout| layout.align)
    }
}

/// Construct a validated allocation `Layout` for `size` bytes and power-of-two `align`.
#[inline]
unsafe fn layout_for_bytes(size: usize, align: usize) -> Layout {
    debug_assert!(align != 0 && align.is_power_of_two());
    let size = size.max(1);
    if size > (isize::MAX as usize) - (align - 1) {
        // SAFETY: overflow terminates via the standard vector panic path.
        unsafe { allocation_size_overflow() };
    }
    // SAFETY: `align` is a validated non-zero power of two and `size` fits
    // `Layout`'s rounded-up `isize::MAX` bound checked immediately above.
    unsafe { Layout::from_size_align_unchecked(size, align) }
}

/// Geometry of the payload allocation. The count lives in the backing header.
#[inline]
unsafe fn buffer_allocation(v: *const HewVec, capacity: usize) -> Layout {
    // SAFETY: callers supply a live vector and an addressable capacity.
    unsafe {
        let size = capacity
            .checked_mul((*v).elem_size)
            .unwrap_or_else(|| allocation_size_overflow());
        layout_for_bytes(size, buffer_align(v))
    }
}

unsafe fn allocation_size_overflow() -> ! {
    // SAFETY: writing the existing capacity diagnostic precedes a terminal abort.
    unsafe {
        write_stderr(b"PANIC: Vec allocation size overflow\n");
        abort_vector();
    }
}

/// Original backing identity, independent of the live element range.
#[inline]
pub(crate) unsafe fn buffer_start(v: *const HewVec) -> *mut u8 {
    // SAFETY: the header records the consumed prefix within this allocation.
    unsafe { (*v).data.sub((*v).front * (*v).elem_size) }
}

#[inline]
unsafe fn allocate_buffer(v: *const HewVec, capacity: usize) -> *mut u8 {
    // SAFETY: geometry is checked for size, alignment and addressability.
    unsafe {
        let data = alloc(buffer_allocation(v, capacity));
        if data.is_null() {
            abort_vector();
        }
        data
    }
}

#[inline]
unsafe fn release_buffer(v: *const HewVec) {
    // SAFETY: only a unique or retired owner releases payload storage.
    unsafe {
        dealloc(buffer_start(v), buffer_allocation(v, (*v).cap)); // ALLOCATOR-PAIRING: std::alloc
    }
}

#[cold]
#[inline(never)]
unsafe fn resize_buffer(v: *mut HewVec, capacity: usize) {
    // SAFETY: the caller exclusively borrows the header. Shared bytes remain
    // immutable until this value has copied its live range into private storage.
    unsafe {
        let elem_size = (*v).elem_size;
        let old_cap = (*v).cap;
        let front = (*v).front;
        let data = if (*v).data.is_null() {
            let new_bytes = capacity
                .checked_mul(elem_size)
                .unwrap_or_else(|| allocation_size_overflow());
            let tail = inline_tail_bytes(v);
            if tail > 0 && new_bytes > 0 && new_bytes <= tail {
                debug_assert!(buffer_align(v) <= crate::mem::BUF_ALIGN);
                inline_buf_ptr(v)
            } else {
                let ptr = alloc(layout_for_bytes(new_bytes, buffer_align(v)));
                if ptr.is_null() {
                    abort_vector();
                }
                ptr
            }
        } else if front != 0 && capacity == old_cap {
            // Reuse the consumed prefix without allocating or changing its
            // budget identity. Overlap is expected when compacting live slots.
            let data = (*v).data.sub(front * elem_size);
            ptr::copy((*v).data, data, (*v).len * elem_size);
            data
        } else if capacity == old_cap {
            return;
        } else if is_inline_buffer(v) {
            // Growing out of the inline tail moves live elements into a fresh
            // external allocation; the inline tail is never passed to realloc
            // or dealloc and is released together with the header by buf_free.
            let align = buffer_align(v);
            let new_bytes = capacity
                .checked_mul(elem_size)
                .unwrap_or_else(|| allocation_size_overflow());
            let data = alloc(layout_for_bytes(new_bytes, align));
            if data.is_null() {
                abort_vector();
            }
            ptr::copy_nonoverlapping((*v).data, data, (*v).len * elem_size);
            data
        } else if front == 0 {
            let align = buffer_align(v);
            let old_layout = layout_for_bytes(old_cap * elem_size, align);
            let new_bytes = capacity
                .checked_mul(elem_size)
                .unwrap_or_else(|| allocation_size_overflow());
            let new_layout = layout_for_bytes(new_bytes, align);
            let base = realloc((*v).data, old_layout, new_layout.size());
            if base.is_null() {
                abort_vector();
            }
            base
        } else {
            let align = buffer_align(v);
            let new_bytes = capacity
                .checked_mul(elem_size)
                .unwrap_or_else(|| allocation_size_overflow());
            let data = alloc(layout_for_bytes(new_bytes, align));
            if data.is_null() {
                abort_vector();
            }
            ptr::copy_nonoverlapping((*v).data, data, (*v).len * elem_size);
            dealloc(
                (*v).data.sub(front * elem_size),
                layout_for_bytes(old_cap * elem_size, align),
            ); // ALLOCATOR-PAIRING: std::alloc
            data
        };
        (*v).data = data;
        (*v).front = 0;
        (*v).cap = capacity;
    }
}

/// Preserve an input borrowed from this buffer across detachment or growth.
unsafe fn ensure_cap_with_source(
    v: *mut HewVec,
    needed: usize,
    source: *const c_void,
) -> *const c_void {
    // SAFETY: the input is readable through the operation. A source within
    // this live range is copied with the range before its old storage releases.
    unsafe {
        if (*v).cap - (*v).front >= needed {
            return source;
        }
        let offset = source
            .addr()
            .checked_sub((*v).data.addr())
            .filter(|offset| *offset < (*v).len * (*v).elem_size);
        ensure_cap_raw(v, needed);
        offset.map_or(source, |offset| (*v).data.add(offset).cast())
    }
}

/// Test uniqueness using the backing's own counter, independent of target layout.
///
/// # Safety
/// The caller retains a live owner while observing its count.
#[no_mangle]
pub unsafe extern "C" fn hew_vec_is_unique(v: *const HewVec) -> bool {
    // SAFETY: a live handle protects the counter against concurrent reclamation.
    unsafe { !v.is_null() && (*v).owners.load(Ordering::Acquire) == 1 }
}

/// Keep the old allocation alive through any reads borrowed by the mutator.
/// Its budget interest has already transferred to the new backing.
struct OldVector(*mut HewVec);

impl Drop for OldVector {
    fn drop(&mut self) {
        if !self.0.is_null() {
            // SAFETY: this guard owns the remaining physical interest.
            crate::owned_value_budget::with_value_owner(&None, || unsafe {
                release_vector(self.0, false);
            });
        }
    }
}

unsafe fn handle(slot: *mut *mut HewVec) -> *mut HewVec {
    // SAFETY: a non-null slot contains the caller's live vector handle.
    unsafe { slot.as_ref().copied().unwrap_or(ptr::null_mut()) }
}

/// Give the slot a private backing. When an element refuses its copy, the slot
/// keeps the shared one and the caller gets that element's status.
unsafe fn try_unique(
    slot: *mut *mut HewVec,
    needed: usize,
) -> Result<(*mut HewVec, OldVector), i32> {
    // SAFETY: the caller exclusively owns this handle slot.
    unsafe {
        let v = handle(slot);
        if v.is_null() || hew_vec_is_unique(v) {
            return Ok((v, OldVector(ptr::null_mut())));
        }
        let capacity = capacity_for((*v).cap, needed).unwrap_or_else(|| allocation_size_overflow());
        let detached = copy_vector(v, (*v).len, capacity)?;
        slot.write(detached);
        Ok((detached, OldVector(v)))
    }
}

/// Detach where every element copy succeeds or the backing is private already.
unsafe fn unique(slot: *mut *mut HewVec, needed: usize) -> (*mut HewVec, OldVector) {
    // SAFETY: forwarded slot ownership.
    copied(unsafe { try_unique(slot, needed) })
}

/// Unwrap a copy whose caller has no status to return.
fn copied<T>(result: Result<T, i32>) -> T {
    result.unwrap_or_else(|_| {
        // SAFETY: the message is static, and abort accepts no arguments.
        unsafe {
            write_stderr(b"PANIC: Vec element clone failed\n");
            abort_vector()
        }
    })
}

/// Replace shared storage with a private backing before a direct write.
///
/// # Safety
/// A non-null slot exclusively lends one live vector owner.
#[no_mangle]
pub unsafe extern "C" fn hew_vec_make_unique(slot: *mut *mut HewVec) {
    // SAFETY: the caller provides the unique handle slot.
    unsafe { unique(slot, 0) };
}

/// Trap with an out-of-bounds message.
unsafe fn abort_oob(operation: &str, index: usize, len: usize) -> ! {
    // SAFETY: writing to stderr and trapping is always safe on this failure path.
    unsafe {
        let mut index_buf = [0u8; 20];
        let mut len_buf = [0u8; 20];
        write_stderr(b"PANIC: ");
        write_stderr(operation.as_bytes());
        write_stderr(b" index ");
        write_stderr(fmt_decimal_usize(index, &mut index_buf));
        write_stderr(b" out of bounds (len ");
        write_stderr(fmt_decimal_usize(len, &mut len_buf));
        write_stderr(b")\n");
        runtime_bounds_trap(HEW_TRAP_INDEX_OUT_OF_BOUNDS);
    }
}

/// Validate the complete ABI index before any target-width element arithmetic.
#[inline]
unsafe fn require_index(index: i64, len: usize, operation: &str) -> usize {
    checked_index(index, len).unwrap_or_else(|| unsafe {
        // SAFETY: this path terminates; the narrowing affects diagnostics only.
        abort_oob(operation, index as usize, len)
    })
}

unsafe fn abort_pop_empty() -> ! {
    // SAFETY: writing to stderr and trapping is always safe on this failure path.
    unsafe {
        let msg = b"PANIC: Vec.pop() on an empty vector\n";
        write_stderr(msg);
        runtime_bounds_trap(HEW_TRAP_INDEX_OUT_OF_BOUNDS);
    }
}

/// Abort when a non-null layout descriptor reaches an operation whose
/// layout-driven ownership semantics are intentionally not implemented yet.
unsafe fn abort_layout_aware_operation() -> ! {
    // SAFETY: writing to stderr and aborting is always safe.
    unsafe {
        let msg = b"PANIC: Vec layout-aware operation is not implemented\n\0";
        write_stderr(&msg[..msg.len() - 1]);
        abort_vector();
    }
}

/// Validate the static descriptor fields required to allocate a layout-aware Vec.
///
/// # Safety
///
/// `layout` must point to a valid `HewTypeLayout`.
unsafe fn validate_type_layout(layout: *const HewTypeLayout) {
    // SAFETY: caller guarantees `layout` is valid.
    unsafe {
        let descriptor = &*layout;
        if descriptor.size == 0 {
            let msg = b"PANIC: HewTypeLayout size must be non-zero\n\0";
            write_stderr(&msg[..msg.len() - 1]);
            abort_vector();
        }
        if descriptor.align == 0 || !descriptor.align.is_power_of_two() {
            let msg = b"PANIC: HewTypeLayout align must be a non-zero power of two\n\0";
            write_stderr(&msg[..msg.len() - 1]);
            abort_vector();
        }
        if !descriptor.size.is_multiple_of(descriptor.align) {
            write_stderr(b"PANIC: HewTypeLayout size must preserve element alignment\n");
            abort_vector();
        }
    }
}

#[cold]
#[inline(never)]
unsafe fn abort_invalid_elem_layout(msg: &[u8]) -> ! {
    // SAFETY: writing a static diagnostic precedes a terminal abort.
    unsafe {
        write_stderr(msg);
        abort_vector();
    }
}

/// Validate the authoritative thunk-bearing descriptor stored in a Vec.
///
/// # Safety
///
/// `layout` must point to a valid `HewValueLayout`.
#[inline]
unsafe fn validate_elem_layout(layout: *const HewValueLayout) {
    // SAFETY: caller guarantees `layout` is valid.
    unsafe {
        let descriptor = &*layout;
        if descriptor.align == 0 || !descriptor.align.is_power_of_two() {
            abort_invalid_elem_layout(
                b"PANIC: HewValueLayout align must be a non-zero power of two\n",
            );
        }
        if !descriptor.size.is_multiple_of(descriptor.align) {
            abort_invalid_elem_layout(
                b"PANIC: HewValueLayout size must preserve element alignment\n",
            );
        }
        if descriptor.ownership_kind != HewTypeOwnershipKind::Plain
            && descriptor.drop_fn.is_none()
            && descriptor.release_start.is_none()
        {
            abort_invalid_elem_layout(
                b"PANIC: HewValueLayout non-Plain ownership requires drop_fn\n",
            );
        }
    }
}

/// Validate that a layout-aware operation is restricted to `BitCopy` elements.
///
/// # Safety
///
/// `v` and `layout` must be valid, non-null pointers.
unsafe fn validate_bitcopy_layout_operation(v: *const HewVec, layout: *const HewTypeLayout) {
    // SAFETY: caller guarantees both pointers are valid.
    unsafe {
        validate_type_layout(layout);
        let vec_layout = (*v).layout;
        if vec_layout.is_null() {
            abort_layout_aware_operation();
        }
        validate_elem_layout(vec_layout);
        let requested = &*layout;
        let stored = &*vec_layout;
        if requested.size != stored.size
            || requested.align != stored.align
            || requested.ownership_kind != stored.ownership_kind
            || (*v).elem_size != requested.size
            || (*v).elem_kind != ElemKind::Plain
            || requested.ownership_kind != HewTypeOwnershipKind::Plain
        {
            abort_layout_aware_operation();
        }
    }
}

// ---------------------------------------------------------------------------
// Constructors
// ---------------------------------------------------------------------------

/// Create a new `HewVec` with the given element size.
///
/// The vector has no element descriptor, so a `#[max_heap]` actor that
/// receives it traps with `HeapExceeded`; use
/// [`hew_vec_new_with_elem_layout`] for a vector Hew code may hold.
///
/// # Safety
///
/// The returned pointer must eventually be freed with [`hew_vec_free`].
#[no_mangle]
pub unsafe extern "C" fn hew_vec_new_with_elem_size(elem_size: i64) -> *mut HewVec {
    let Ok(elem_size) = usize::try_from(elem_size) else {
        // SAFETY: negative element sizes cannot represent a valid buffer layout.
        unsafe { abort_vector() };
    };
    // SAFETY: allocating a zeroed struct via the sized-block allocator is safe.
    unsafe {
        let v: *mut HewVec = crate::mem::buf_try_alloc(core::mem::size_of::<HewVec>()).cast(); // ALLOCATOR-PAIRING: GlobalAlloc
        if v.is_null() {
            abort_vector();
        }
        (*v).owners = AtomicUsize::new(1);
        (*v).data = ptr::null_mut();
        (*v).len = 0;
        (*v).front = 0;
        (*v).cap = 0;
        (*v).elem_size = elem_size;
        (*v).elem_kind = ElemKind::Plain;
        (*v).layout_storage = HewValueLayout {
            size: elem_size,
            align: 1,
            ownership_kind: HewTypeOwnershipKind::Plain,
            release_flags: 0,
            clone_fn: None,
            drop_fn: None,
            release_start: None,
            code_owner: ptr::null(),
            managed: ptr::null(),
        };
        (*v).layout = ptr::null();
        v
    }
}

/// Typed runtime producers install the canonical element descriptor, so a
/// bounded actor can charge, copy and release what they return like any
/// generated vector.
unsafe fn new_typed_vec(layout: &'static HewValueLayout) -> *mut HewVec {
    // SAFETY: each caller passes the static descriptor of its element type.
    unsafe { hew_vec_new_with_elem_layout(layout) }
}

/// Create a new `HewVec` for `i32` elements.
///
/// # Safety
///
/// The returned pointer must eventually be freed with [`hew_vec_free`].
#[no_mangle]
pub unsafe extern "C" fn hew_vec_new() -> *mut HewVec {
    // SAFETY: this typed ABI fixes the element size, alignment and ownership.
    unsafe { new_typed_vec(&crate::layout_intrinsics::hew_layout_val_i32) }
}

/// Create a new `HewVec` for managed string handle elements.
///
/// Installs the canonical [`crate::layout_intrinsics::hew_layout_val_string`]
/// descriptor so runtime string-vector producers participate in managed heap
/// budget visits, detachment, and teardown.
///
/// # Safety
///
/// The returned pointer must eventually be freed with [`hew_vec_free`].
#[no_mangle]
pub unsafe extern "C" fn hew_vec_new_str() -> *mut HewVec {
    // SAFETY: `hew_layout_val_string` is a static, valid element descriptor for
    // managed `*const HewString` slots.
    unsafe {
        hew_vec_new_with_elem_layout(&raw const crate::layout_intrinsics::hew_layout_val_string)
    }
}

/// Create a new `HewVec` for `i64` elements.
///
/// # Safety
///
/// The returned pointer must eventually be freed with [`hew_vec_free`].
#[no_mangle]
pub unsafe extern "C" fn hew_vec_new_i64() -> *mut HewVec {
    // SAFETY: this typed ABI fixes the element size, alignment and ownership.
    unsafe { new_typed_vec(&crate::layout_intrinsics::hew_layout_val_i64) }
}

/// Create a new `HewVec` for `f64` elements.
///
/// # Safety
///
/// The returned pointer must eventually be freed with [`hew_vec_free`].
#[no_mangle]
pub unsafe extern "C" fn hew_vec_new_f64() -> *mut HewVec {
    // SAFETY: this typed ABI fixes the element size, alignment and ownership.
    unsafe { new_typed_vec(&crate::layout_intrinsics::hew_layout_val_f64) }
}

/// Create a `HewVec` of i32 elements from raw byte data, widening each `u8` to `i32`.
///
/// # Safety
///
/// `data` must be valid for `len` bytes (or null if `len == 0`).
/// The returned pointer must eventually be freed with [`hew_vec_free`].
#[must_use]
pub unsafe extern "C" fn hew_vec_from_u8_data(data: *const u8, len: u32) -> *mut HewVec {
    if len == 0 || data.is_null() {
        // SAFETY: Creates an empty i32-element vec.
        return unsafe { hew_vec_new() };
    }
    // SAFETY: `hew_layout_val_i32` is static and valid; allocates exact capacity.
    let v = unsafe {
        new_vec_with_elem_layout_exact(&crate::layout_intrinsics::hew_layout_val_i32, len as usize)
    };
    // SAFETY: v is valid and has capacity for len i32 elements.
    let dst = unsafe { (*v).data.cast::<i32>() };
    for i in 0..len as usize {
        // SAFETY: data is valid for len bytes; dst has capacity for len i32s.
        unsafe {
            let byte = *data.add(i);
            dst.add(i).write(i32::from(byte));
        }
    }
    // SAFETY: v is valid.
    unsafe { (*v).len = len as usize };
    v
}

/// Create a new `HewVec` backed by a runtime type layout descriptor.
///
/// The thunk-less compatibility descriptor is widened into the Vec's
/// authoritative [`HewValueLayout`] storage. Only Plain and String ownership
/// are admissible through this entry point; layout-managed elements must use
/// [`hew_vec_new_with_elem_layout`] and provide a drop thunk.
///
/// # Safety
///
/// `layout` must be a valid, non-null pointer for the duration of this call.
/// The returned pointer must eventually be freed with [`hew_vec_free`].
#[no_mangle]
pub unsafe extern "C" fn hew_vec_new_with_layout(layout: *const HewTypeLayout) -> *mut HewVec {
    cabi_guard!(layout.is_null(), ptr::null_mut());
    // SAFETY: null was rejected above.
    unsafe {
        validate_type_layout(layout);
        let descriptor = &*layout;
        if descriptor.ownership_kind == HewTypeOwnershipKind::LayoutManaged {
            let msg = b"PANIC: HewTypeLayout LayoutManaged requires HewValueLayout thunks\n\0";
            write_stderr(&msg[..msg.len() - 1]);
            abort_vector();
        }
        let elem_size = i64::try_from(descriptor.size).unwrap_or_else(|_| {
            let msg = b"PANIC: HewTypeLayout size exceeds Hew ABI range\n\0";
            write_stderr(&msg[..msg.len() - 1]);
            abort_vector();
        });
        let v = hew_vec_new_with_elem_size(elem_size);
        (*v).elem_kind = match descriptor.ownership_kind {
            HewTypeOwnershipKind::String | HewTypeOwnershipKind::Plain => ElemKind::Plain,
            HewTypeOwnershipKind::LayoutManaged => unreachable!(),
            HewTypeOwnershipKind::Bytes => {
                // Bytes need clone/drop thunks and must use the complete
                // HewValueLayout entry rather than this thunk-less ABI.
                let msg = b"PANIC: HewTypeLayout ownership_kind=Bytes is not valid for Vec\n\0";
                write_stderr(&msg[..msg.len() - 1]);
                abort_vector();
            }
        };
        (*v).layout_storage = HewValueLayout {
            code_owner: core::ptr::null(),
            managed: core::ptr::null(),
            release_start: None,
            size: descriptor.size,
            align: descriptor.align,
            ownership_kind: descriptor.ownership_kind,
            release_flags: 0,
            clone_fn: (descriptor.ownership_kind == HewTypeOwnershipKind::String)
                .then_some(vec_string_clone_inplace),
            drop_fn: (descriptor.ownership_kind == HewTypeOwnershipKind::String)
                .then_some(vec_string_drop_inplace),
        };
        (*v).layout = core::ptr::addr_of!((*v).layout_storage);
        v
    }
}

// ---------------------------------------------------------------------------
// String-element ownership
// ---------------------------------------------------------------------------
//
// Elements are managed `String` handles: ingress and propagation retain one
// owner, dropping an element releases one via `hew_string_drop`. Foreign C
// strings must be copied through the carrier adapter before reaching a Vec.

/// Retain one managed string owner for vec ingress (`push`/`set`).
///
/// # Safety
///
/// `val` must be null or a live managed string handle.
#[inline]
unsafe fn copy_string_element_in(val: *const HewString) -> *mut HewString {
    // SAFETY: callers provide a live managed handle; retain realizes value copy.
    unsafe { crate::string::hew_string_clone(val) }
}

/// Retain one owner of a stored string element for internal propagation
/// (`clone`/`slice`/`append`/`get`).
///
/// # Safety
///
/// `s` must be null or a live managed string handle.
#[inline]
unsafe fn retain_string_element(s: *const HewString) -> *mut HewString {
    // SAFETY: `s` satisfies `hew_string_clone`'s precondition per this fn's
    // contract.
    unsafe { crate::string::hew_string_clone(s) }
}

/// Release one owner of a string element removed from or dropped with a
/// string `HewVec`.
///
/// # Safety
///
/// `s` must be null or one owned managed string handle.
#[inline]
unsafe fn release_string_element(s: *mut HewString) {
    // SAFETY: `s` satisfies `hew_string_drop`'s precondition per this fn's
    // contract.
    unsafe { crate::string::hew_string_drop(s) };
}

unsafe extern "C" fn vec_string_clone_inplace(src: *const c_void, dst: *mut c_void) -> i32 {
    // SAFETY: descriptor callers provide valid pointer-sized string slots.
    unsafe {
        let value = *src.cast::<*const HewString>();
        *dst.cast::<*mut HewString>() = retain_string_element(value);
    }
    0
}

unsafe extern "C-unwind" fn vec_string_drop_inplace(slot: *mut c_void) {
    // SAFETY: descriptor callers provide a valid pointer-sized string slot.
    unsafe {
        let value = *slot.cast::<*mut HewString>();
        release_string_element(value);
        *slot.cast::<*mut HewString>() = ptr::null_mut();
    }
}

/// Retain `count` string elements from `src` into `dst` (one VWT `copy` per
/// element). `src`/`dst` point at the first managed-handle slot of each region;
/// the regions must not overlap. Shared by `clone`/`clone_managed`/`slice`/
/// `append`.
///
/// # Safety
///
/// `src` must be valid for `count` readable managed-handle slots whose values
/// satisfy [`retain_string_element`]'s contract; `dst` must be valid for
/// `count` writable slots and must not overlap `src`.
#[inline]
unsafe fn retain_string_elements_into(
    src: *const *const HewString,
    dst: *mut *mut HewString,
    count: usize,
) {
    // SAFETY: per this fn's contract `src`/`dst` are valid for `count` slots and
    // do not overlap; each element satisfies the retain precondition.
    unsafe {
        for i in 0..count {
            let retained = retain_string_element(src.add(i).read());
            dst.add(i).write(retained);
        }
    }
}

// ---------------------------------------------------------------------------
// Push
// ---------------------------------------------------------------------------

macro_rules! vec_push_primitive {
    ($name:ident, $ty:ty) => {
        /// Push a primitive value onto the vec.
        ///
        /// # Safety
        ///
        /// `v` must be a valid `HewVec` pointer whose element storage matches this symbol's type.
        #[no_mangle]
        pub unsafe extern "C" fn $name(slot: *mut *mut HewVec, val: $ty) {
            // SAFETY: the mutator exclusively borrows one owning handle slot.
            let v = unsafe { handle(slot) };
            cabi_guard!(v.is_null());
            // SAFETY: caller guarantees `v` is valid.
            unsafe {
                let len = (*v).len;
                let Some(new_len) = len.checked_add(1) else {
                    abort_vector();
                };
                let (v, _old) = unique(slot, new_len);
                ensure_cap_raw(v, new_len);
                let slot = (*v).data.cast::<$ty>().add(len);
                slot.write(val);
                (*v).len = new_len;
            }
        }
    };
}

vec_push_primitive!(hew_vec_push_i32, i32);
vec_push_primitive!(hew_vec_push_i64, i64);

/// Push a string onto the vec. The vec retains one independent owner and the
/// caller keeps its owner. The vec releases its owner on removal/drop.
///
/// # Safety
///
/// `v` must be a valid string `HewVec` pointer. `val` must be null or a live
/// managed string handle.
#[no_mangle]
pub unsafe extern "C" fn hew_vec_push_str(slot: *mut *mut HewVec, val: *const HewString) {
    // SAFETY: the mutator exclusively borrows one owning handle slot.
    let v = unsafe { handle(slot) };
    cabi_guard!(v.is_null());
    // SAFETY: caller guarantees `v` and `val` are valid.
    unsafe {
        let len = (*v).len;
        let Some(new_len) = len.checked_add(1) else {
            abort_vector();
        };
        let (v, _old) = unique(slot, new_len);
        ensure_cap_raw(v, new_len);
        // Retain one owner for the vec (VWT copy ingress).
        let owned = copy_string_element_in(val);
        let slot = (*v).data.cast::<*mut HewString>().add(len);
        slot.write(owned);
        (*v).len = new_len;
    }
}

/// Build a freshly allocated string `HewVec` with exact capacity `count` and
/// let `fill` initialize every slot in order without per-element capacity checks.
///
/// # Safety
///
/// `fill` must initialize every slot in the provided slice with null or a live
/// owned managed string handle without unwinding.
pub(crate) unsafe fn vec_new_str_with_slots(
    count: usize,
    fill: impl FnOnce(&mut [core::mem::MaybeUninit<*mut HewString>]),
) -> *mut HewVec {
    // SAFETY: `hew_layout_val_string` is a static valid descriptor;
    // `new_vec_with_elem_layout_exact` reserves `count` writable handle slots
    // inline when `count * size_of::<*mut HewString>() <= EXACT_INLINE_MAX_BYTES`.
    unsafe {
        let v =
            new_vec_with_elem_layout_exact(&crate::layout_intrinsics::hew_layout_val_string, count);
        if count > 0 {
            let slots = core::slice::from_raw_parts_mut(
                (*v).data.cast::<core::mem::MaybeUninit<*mut HewString>>(),
                count,
            );
            fill(slots);
            (*v).len = count;
        }
        v
    }
}

/// Borrow the live managed string handles stored in a string `HewVec`.
///
/// # Safety
///
/// `v` must be null or a valid string `HewVec`, and the returned slice must not
/// outlive `v` or span a mutation of `v`.
pub(crate) unsafe fn vec_as_str_slice<'a>(v: *const HewVec) -> &'a [*const HewString] {
    if v.is_null() {
        return &[];
    }
    // SAFETY: caller guarantees `v` is a live string `HewVec` with aligned handle slots.
    unsafe {
        let len = (*v).len;
        if len == 0 || (*v).data.is_null() {
            return &[];
        }
        core::slice::from_raw_parts((*v).data.cast::<*const HewString>(), len)
    }
}

vec_push_primitive!(hew_vec_push_f64, f64);

// ---------------------------------------------------------------------------
// Get
// ---------------------------------------------------------------------------

macro_rules! vec_get_primitive {
    ($name:ident, $ty:ty) => {
        /// Get a primitive value at `index`. Aborts if out of bounds.
        ///
        /// # Safety
        ///
        /// `v` must be a valid `HewVec` pointer whose element storage matches this symbol's type.
        #[no_mangle]
        pub unsafe extern "C-unwind" fn $name(v: *mut HewVec, index: i64) -> $ty {
            cabi_guard!(v.is_null(), <$ty>::default());
            // SAFETY: caller guarantees `v` is valid.
            unsafe {
                let index = require_index(index, (*v).len, "Vec.get()");
                (*v).data.cast::<$ty>().add(index).read()
            }
        }
    };
}

vec_get_primitive!(hew_vec_get_i64, i64);

/// Get a string pointer at `index`. Aborts if out of bounds.
///
/// **Note:** Returns a **retained** owner (VWT `copy`) that aliases the stored
/// immutable allocation. The caller owns one reference and must release it with
/// `hew_string_drop`.
///
/// # Safety
///
/// `v` must be a valid string `HewVec` pointer.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_get_str(v: *mut HewVec, index: i64) -> *const HewString {
    cabi_guard!(v.is_null(), ptr::null());
    // SAFETY: caller guarantees `v` is valid.
    unsafe {
        let index = require_index(index, (*v).len, "Vec.get()");
        let raw = (*v).data.cast::<*const HewString>().add(index).read();
        // Retain one owner for the caller (VWT copy); handles null/static.
        retain_string_element(raw)
    }
}

// ---------------------------------------------------------------------------
// Range-slice
//
// `hew_vec_slice_range_owned(v, start, end)` allocates a fresh vector holding
// the elements of `v` in the half-open range `[start, end)`. The MIR emitter
// checks `start <= end <= len(v)` before the call; the runtime repeats the
// check so a stray caller still fails closed rather than reading past the end.
// ---------------------------------------------------------------------------

/// Helper: validate `start` and `end` are within `[0, len]` and `start <=
/// end`. Aborts with the OOB message if either check fails, matching the
/// `abort_oob` used by the `_get_*` family. The MIR emitter has already
/// checked the same invariants; this runtime check is defence-in-depth.
///
/// # Safety
///
/// `v` must be a valid `HewVec` pointer.
unsafe fn check_slice_bounds(v: *mut HewVec, start: i64, end: i64) -> (usize, usize) {
    // SAFETY: caller guarantees a live header; rejection performs no element access.
    unsafe {
        checked_range(start, end, (*v).len)
            .unwrap_or_else(|| abort_oob("Vec slice", start as usize, (*v).len))
    }
}

/// Allocate a new `HewVec` populated from `v[start..end)` for owned
/// descriptor-backed elements. Each selected element is acquired through the
/// stamped `HewValueLayout.clone_fn`, so the returned vec owns independent
/// element heaps and frees through `hew_vec_free_owned`. When an element
/// refuses its copy the result is null, with nothing left to free.
///
/// # Safety
///
/// `v` must be an owned-element `HewVec`. A non-null result must be freed
/// via [`hew_vec_free_owned`].
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_slice_range_owned(
    v: *mut HewVec,
    start: i64,
    end: i64,
) -> *mut HewVec {
    cabi_guard!(v.is_null(), ptr::null_mut());
    // SAFETY: guard rejects null; descriptor presence/thunks are validated by helpers.
    unsafe {
        let layout = owned_descriptor(v);
        let clone_fn = owned_clone_fn(layout);
        let (start_u, end_u) = check_slice_bounds(v, start, end);
        let count = end_u - start_u;
        if count == 0 {
            let out = hew_vec_new_with_elem_layout(layout);
            if out.is_null() {
                abort_vector();
            }
            return out;
        }
        let elem_size = layout.size;
        let first = (*v).data.add(start_u * elem_size);
        let cap = capacity_for(0, count).unwrap_or_else(|| allocation_size_overflow());
        let Some(clone_fn) = clone_fn else {
            let out = new_vec_with_elem_layout_exact(layout, cap);
            core::ptr::copy_nonoverlapping(first, (*out).data, count * elem_size);
            (*out).len = count;
            return out;
        };
        // The caller charges the finished slice. Until then this reservation
        // covers its backing and its elements.
        let Ok(mut reservation) = slice_reservation(layout, first, count) else {
            return ptr::null_mut();
        };
        let out = new_vec_with_elem_layout_exact(layout, cap);
        let copy = || {
            (0..count).all(|i| {
                let src = first.add(i * elem_size);
                let dst = (*out).data.add(i * elem_size);
                core::ptr::copy_nonoverlapping(src, dst, elem_size);
                let copied = clone_fn(src.cast(), dst.cast()) == 0;
                (*out).len += usize::from(copied);
                copied
            })
        };
        let finished = match &mut reservation {
            Some(reservation) => reservation.copying(copy),
            None => copy(),
        };
        if !finished {
            drop(reservation);
            abandon_vector(out);
            return ptr::null_mut();
        }
        out
    }
}

/// Reserve the backing of a slice and copies of its `count` elements.
unsafe fn slice_reservation(
    layout: &HewValueLayout,
    first: *const u8,
    count: usize,
) -> Result<Option<crate::owned_value_budget::StorageReservation>, i32> {
    let Some(owner) = crate::owned_value_budget::current_owner() else {
        return Ok(None);
    };
    // SAFETY: the caller lends `count` live elements of `layout` from `first`.
    unsafe {
        let width = crate::owned_value_budget::visit::slot_bytes(layout)?;
        let backing = capacity_for(0, count)
            .and_then(|capacity| width.checked_mul(capacity as u64))
            .ok_or(hew_cabi::managed::HEAP_EXCEEDED)?;
        let copies: Vec<_> = (0..count)
            .map(|i| (layout, first.add(i * layout.size).cast::<c_void>(), 1))
            .collect();
        owner.reserve_materialization(backing, &copies).map(Some)
    }
}

// ---------------------------------------------------------------------------
// Set
// ---------------------------------------------------------------------------

/// Set a string at `index`. Retains an independent owner of the new
/// value (VWT `copy` ingress) and releases the old element (VWT `destroy`).
/// Aborts if out of bounds.
///
/// # Safety
///
/// `v` must be a valid string `HewVec` pointer. `val` must be null or a live
/// managed string handle.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_set_str(
    slot: *mut *mut HewVec,
    index: i64,
    val: *const HewString,
) {
    // SAFETY: the mutator exclusively borrows one owning handle slot.
    let v = unsafe { handle(slot) };
    // SAFETY: caller guarantees `v` and `val` are valid.
    unsafe {
        let index = require_index(index, (*v).len, "Vec.set()");
        let (v, _old) = unique(slot, 0);
        let slot = (*v).data.cast::<*mut HewString>().add(index);
        let old = slot.read();
        // Copy in the new owner BEFORE releasing the old, so a `set` of an
        // element to itself (aliased pointer) reads the old contents before any
        // release can free them.
        let owned = copy_string_element_in(val);
        release_string_element(old);
        slot.write(owned);
    }
}

// ---------------------------------------------------------------------------
// Pop
// ---------------------------------------------------------------------------

/// Pop the last string pointer. The caller now owns the returned pointer.
/// Aborts if empty.
///
/// # Safety
///
/// `v` must be a valid string `HewVec` pointer.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_pop_str(slot: *mut *mut HewVec) -> *const HewString {
    // SAFETY: the mutator exclusively borrows one owning handle slot.
    let v = unsafe { handle(slot) };
    // SAFETY: caller guarantees `v` is valid.
    unsafe {
        if (*v).len == 0 {
            abort_pop_empty();
        }
        let (v, _old) = unique(slot, 0);
        (*v).len -= 1;
        (*v).data.cast::<*const HewString>().add((*v).len).read()
    }
}

// ---------------------------------------------------------------------------
// Queries
// ---------------------------------------------------------------------------

/// Return the number of elements.
///
/// # Safety
///
/// `v` must be a valid `HewVec` pointer.
#[no_mangle]
pub unsafe extern "C" fn hew_vec_len(v: *mut HewVec) -> i64 {
    cabi_guard!(v.is_null(), 0);
    #[expect(
        clippy::cast_possible_wrap,
        reason = "vec length won't exceed i64::MAX"
    )]
    // SAFETY: caller guarantees `v` is a valid HewVec pointer.
    unsafe {
        (*v).len as i64
    }
}

/// Whether this Vec's elements own anything the release protocol must drop.
///
/// # Safety
///
/// `v` must be a valid `HewVec` pointer.
unsafe fn element_needs_drop(v: *mut HewVec) -> bool {
    // SAFETY: caller guarantees `v` is valid.
    unsafe {
        let vec = &*v;
        let descriptor_drop = !vec.layout.is_null()
            && ((*vec.layout).drop_fn.is_some() || (*vec.layout).release_start.is_some());
        descriptor_drop || vec.elem_kind == ElemKind::String
    }
}

/// Walker step: queue this Vec's elements, then its own storage beneath them.
///
/// # Safety
///
/// `v` must be a Vec allocation the walk in progress exclusively owns.
pub(crate) unsafe fn expand_vector(v: *mut HewVec, pending: &mut Vec<ReleaseItem>) {
    // SAFETY: caller guarantees the allocation contract.
    unsafe {
        // The elements sit above the storage step, so the buffer outlives every
        // element slot the cursor still addresses.
        pending.push(ReleaseItem::VectorStorage { vec: v });
        if (*v).data.is_null() || (*v).len == 0 {
            return;
        }
        pending.push(ReleaseItem::VectorElements {
            vec: v,
            next: 0,
            end: (*v).len,
        });
    }
}

/// Walker step: release the next chunk of `[next, end)` and keep the rest.
///
/// # Safety
///
/// `v` must be a Vec the walk owns, with `next < end <= (*v).len`.
pub(crate) unsafe fn release_element_chunk(
    v: *mut HewVec,
    next: usize,
    end: usize,
    pending: &mut Vec<ReleaseItem>,
) {
    // SAFETY: the walk owns this live range and retains the buffer below it.
    unsafe {
        let vec = &*v;
        let stop = next + (end - next).min(release_walker::STEP_ELEMENTS);
        if stop < end {
            pending.push(ReleaseItem::VectorElements {
                vec: v,
                next: stop,
                end,
            });
        }
        // The stack consumes forward indices, completing each subtree before
        // the following sibling. Descriptor copies outlive their yielded slot.
        for index in (next..stop).rev() {
            if let Some(layout) = vec.layout.as_ref() {
                if layout.drop_fn.is_some() || layout.release_start.is_some() {
                    pending.push(ReleaseItem::Value {
                        slot: vec.data.add(index * layout.size).cast(),
                        layout: *layout,
                    });
                }
            } else if vec.elem_kind == ElemKind::String {
                pending.push(ReleaseItem::String {
                    value: vec.data.cast::<*mut HewString>().add(index).read(),
                });
            }
        }
    }
}

/// Walker step: release the Vec's element buffer and its header.
///
/// # Safety
///
/// `v` must be a Vec allocation whose live elements are already released.
pub(crate) unsafe fn free_vector_storage(v: *mut HewVec) {
    let owner = crate::owned_value_budget::current_owner();
    // SAFETY: caller guarantees the allocation contract.
    unsafe { free_vector_storage_with_owner(v, owner.as_ref()) };
}

#[cold]
#[inline(never)]
unsafe fn release_vector_backing_budget(
    v: *mut HewVec,
    owner: &crate::owned_value_budget::ValueOwner,
) {
    // SAFETY: caller guarantees `v` is live and `(*v).data` is non-null.
    unsafe {
        let layout = owned_descriptor(v);
        if let Some(managed) = layout.managed.as_ref() {
            let bytes = managed
                .slot_bytes
                .checked_mul((*v).cap as u64)
                .unwrap_or_else(|| std::process::abort());
            owner.release_backing(buffer_start(v).cast(), bytes);
        }
    }
}

/// Release the Vec's element buffer and header using a pre-fetched budget owner.
///
/// # Safety
///
/// `v` must be a Vec allocation whose live elements are already released.
#[inline(always)]
#[expect(
    clippy::inline_always,
    reason = "release_vector folds away owner=None on the unbudgeted fast path and tail-calls buf_free"
)]
unsafe fn free_vector_storage_with_owner(
    v: *mut HewVec,
    owner: Option<&crate::owned_value_budget::ValueOwner>,
) {
    // SAFETY: caller guarantees the allocation contract.
    unsafe {
        if let Some(owner) = owner {
            if !(*v).data.is_null() {
                release_vector_backing_budget(v, owner);
            }
        }

        let _code = (*v)
            .layout
            .as_ref()
            .map(|layout| crate::code_owner::CodeRoot::take(layout.code_owner));
        if !(*v).data.is_null() && !is_inline_buffer(v) {
            release_buffer(v);
        }
        crate::mem::buf_free(v.cast()); // ALLOCATOR-PAIRING: GlobalAlloc
    }
}

/// Leaf element kinds whose vector teardown can loop directly without the
/// release walker's worklist.
#[derive(Clone, Copy)]
enum LeafVecKind {
    String,
    Bytes,
}

/// Classify a vector whose elements are leaf `string` or `bytes` handles that
/// run no user code, cannot suspend and never recurse into nested containers.
///
/// Only descriptors certified with [`HewValueLayout::DIRECT_DROP`] (or legacy
/// null-layout `ElemKind::String` vectors) qualify, so custom drop thunks with
/// `release_flags == 0` continue through the walker.
///
/// # Safety
///
/// `v` must be a live `HewVec` pointer.
unsafe fn leaf_vector_kind(v: *const HewVec) -> Option<LeafVecKind> {
    // SAFETY: caller guarantees `v` is live.
    unsafe {
        let vec = &*v;
        let Some(layout) = vec.layout.as_ref() else {
            return (vec.elem_kind == ElemKind::String).then_some(LeafVecKind::String);
        };
        if !layout.can_direct_drop() {
            return None;
        }
        if layout.ownership_kind == HewTypeOwnershipKind::String
            && layout.size == core::mem::size_of::<*mut HewString>()
        {
            return Some(LeafVecKind::String);
        }
        let is_bytes_layout = layout.ownership_kind == HewTypeOwnershipKind::Bytes
            || matches!(
                (
                    layout.drop_fn,
                    crate::layout_intrinsics::hew_layout_val_bytes.drop_fn,
                ),
                (Some(actual), Some(expected)) if core::ptr::fn_addr_eq(actual, expected)
            );
        if is_bytes_layout && layout.size == core::mem::size_of::<crate::bytes::BytesTriple>() {
            return Some(LeafVecKind::Bytes);
        }
        None
    }
}

/// Release a flat leaf `string` or `bytes` vector directly in forward element
/// order, preserving budget accounting and observe counters, then free storage.
///
/// # Safety
///
/// `v` must be a uniquely owned (`last_vector` returned `true`) vector whose
/// elements match `kind`.
unsafe fn release_leaf_vector_with_owner(
    v: *mut HewVec,
    kind: LeafVecKind,
    owner: Option<&crate::owned_value_budget::ValueOwner>,
) {
    // SAFETY: caller exclusively owns `v` and its initialized elements.
    unsafe {
        if !(*v).data.is_null() {
            let len = (*v).len;
            match kind {
                LeafVecKind::String => {
                    let slots = (*v).data.cast::<*mut HewString>();
                    for index in 0..len {
                        crate::string::release_owned(slots.add(index).read(), owner);
                    }
                }
                LeafVecKind::Bytes => {
                    let slots = (*v).data.cast::<crate::bytes::BytesTriple>();
                    for index in 0..len {
                        let triple = slots.add(index).read();
                        crate::bytes::release_owned(triple.ptr, owner);
                    }
                }
            }
        }
        free_vector_storage_with_owner(v, owner);
    }
}

/// Retire one physical interest using a pre-fetched budget owner.
#[inline]
unsafe fn last_vector_with_owner(
    v: *mut HewVec,
    owner: Option<&crate::owned_value_budget::ValueOwner>,
) -> bool {
    // SAFETY: the caller transfers one physical interest in this vector.
    unsafe {
        // Sole owner fast path: `Acquire` synchronizes with every prior owner's
        // `Release` decrement and avoids an atomic RMW on unshared vectors.
        if (*v).owners.load(Ordering::Acquire) == 1 {
            return true;
        }
        let release =
            owner.map(|owner| crate::owned_value_budget::prepare_shared_vector_release(owner, v));
        if (*v).owners.fetch_sub(1, Ordering::Release) == 1 {
            // Every other owner's use happens before the teardown. This is a
            // load and not a fence, which ThreadSanitizer does not model.
            (*v).owners.load(Ordering::Acquire);
            return true;
        }
        if let Some(release) = release {
            release.commit();
        }
        false
    }
}

/// Retire one physical interest. Capture the accounting graph while our
/// reference still protects every slot. The last owner refunds during teardown.
pub(crate) unsafe fn last_vector(v: *mut HewVec) -> bool {
    let owner = crate::owned_value_budget::current_owner();
    // SAFETY: forwarded exclusive physical interest transfer.
    unsafe { last_vector_with_owner(v, owner.as_ref()) }
}

/// Release a whole Vec through the walker.
///
/// `deferred` joins a walk already in progress instead of draining here, which
/// is admitted only where the whole released subtree is ordinary data.
///
/// # Safety
///
/// `v` must be null or a Vec allocation this call exclusively owns.
#[inline]
unsafe fn release_vector(v: *mut HewVec, deferred: bool) {
    // SAFETY: caller guarantees the allocation contract.
    unsafe {
        if v.is_null() {
            return;
        }
        if !crate::owned_value_budget::has_live_owners()
            && (*v).owners.load(Ordering::Acquire) == 1
            && ((*v).len == 0 || !element_needs_drop(v))
        {
            free_vector_storage_with_owner(v, None);
            return;
        }
        release_vector_slow(v, deferred);
    }
}

#[cold]
#[inline(never)]
unsafe fn release_vector_slow(v: *mut HewVec, deferred: bool) {
    // SAFETY: caller guarantees `v` is a non-null Vec allocation it owns.
    unsafe {
        let owner = crate::owned_value_budget::current_owner();
        if !last_vector_with_owner(v, owner.as_ref()) {
            return;
        }
        if (*v).len == 0 || !element_needs_drop(v) {
            // Nothing below owns anything: skip the worklist entirely.
            free_vector_storage_with_owner(v, owner.as_ref());
            return;
        }
        if let Some(kind) = leaf_vector_kind(v) {
            release_leaf_vector_with_owner(v, kind, owner.as_ref());
            return;
        }
        let item = ReleaseItem::Vector { vec: v };
        if deferred {
            release_walker::release_deferred(item);
        } else {
            release_walker::release_now(item);
        }
    }
}

/// Remove every element. A private vector retains capacity. A shared one
/// releases its interest and starts with no allocated slots.
/// # Safety
/// `v` is a live, exclusively borrowed vector. The returned cursor is owned.
#[no_mangle]
pub unsafe extern "C" fn hew_vec_clear_release(v: *mut *mut HewVec) -> *mut HewReleaseCursor {
    // SAFETY: clear shares truncate's storage and ownership contract.
    unsafe { hew_vec_truncate_release(v, 0) }
}

/// Clear a vector whose selected element release cannot suspend.
/// # Safety
/// `v` must be a live, exclusively borrowed vector.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_clear(v: *mut *mut HewVec) {
    // SAFETY: the synchronous ABI consumes the same detached owner traversal.
    unsafe { release_walker::hew_release_sync(hew_vec_clear_release(v)) };
}

/// Free the Vec through the release walker.
///
/// # Safety
///
/// `v` must be a valid `HewVec` pointer (or null). After this call, `v` is
/// invalid.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_free(v: *mut HewVec) {
    // SAFETY: forwarded allocation contract.
    unsafe { release_vector(v, false) }
}

/// Release a fixed array's initialized elements in index order, then its buffer.
///
/// # Safety
/// `value` must be null or an independently owned descriptor-backed array allocation.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_array_free(value: *mut HewVec) {
    // SAFETY: the array shares the vector allocation and element descriptor protocol.
    unsafe { release_vector(value, false) }
}

/// Release a fixed array through the walker, joining a walk already in progress.
///
/// # Safety
/// `value` must be null or an independently owned descriptor-backed array allocation.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_array_free_walk(value: *mut HewVec) {
    // SAFETY: the array shares the vector allocation and element descriptor protocol.
    unsafe { release_vector(value, true) }
}

/// Retain a fixed array stored in a counted vector backing.
///
/// # Safety
/// `value` must be null or a readable array allocation with a cloneable element descriptor.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_array_clone(value: *const HewVec) -> *mut HewVec {
    // SAFETY: the array shares the vector allocation and element descriptor protocol.
    unsafe { hew_vec_clone(value) }
}

// ---------------------------------------------------------------------------
// Sort
// ---------------------------------------------------------------------------

// ---------------------------------------------------------------------------
// Clone
// ---------------------------------------------------------------------------

/// Copy just the retained prefix into a new backing on detach. An element that
/// refuses its copy releases the elements copied before it.
unsafe fn copy_vector(v: *const HewVec, len: usize, capacity: usize) -> Result<*mut HewVec, i32> {
    // SAFETY: caller holds an initialized source throughout the copy.
    unsafe {
        let src = &*v;
        debug_assert!(len <= src.len && len <= capacity);
        crate::observe::record_collection_detach(len, src.elem_size, len);
        let new_v = if src.layout.is_null() {
            let out = hew_vec_new_with_elem_size(
                #[expect(clippy::cast_possible_wrap, reason = "elem_size is small, fits in i64")]
                {
                    src.elem_size as i64
                },
            );
            (*out).elem_kind = src.elem_kind;
            allocate_exact_capacity(out, capacity);
            out
        } else {
            let layout = &*src.layout;
            if len != 0
                && layout.ownership_kind != HewTypeOwnershipKind::Plain
                && layout.clone_fn.is_none()
            {
                abort_owned_thunk_missing("clone");
            }
            new_vec_with_elem_layout_exact(layout, capacity)
        };
        if len == 0 {
            return Ok(new_v);
        }
        if src.layout.is_null() {
            if src.elem_kind == ElemKind::String {
                retain_string_elements_into(
                    src.data.cast::<*const HewString>(),
                    (*new_v).data.cast::<*mut HewString>(),
                    len,
                );
            } else {
                let byte_count = len * src.elem_size;
                core::ptr::copy_nonoverlapping(src.data, (*new_v).data, byte_count);
            }
            (*new_v).len = len;
            return Ok(new_v);
        }

        let layout = &*src.layout;
        if let Some(clone_fn) = layout.clone_fn {
            for i in 0..len {
                let src_slot = src.data.add(i * layout.size);
                let dst_slot = (*new_v).data.add(i * layout.size);
                core::ptr::copy_nonoverlapping(src_slot, dst_slot, layout.size);
                let status = clone_fn(src_slot.cast::<c_void>(), dst_slot.cast::<c_void>());
                if status != 0 {
                    abandon_vector(new_v);
                    return Err(status);
                }
                (*new_v).len = i + 1;
            }
        } else {
            let byte_count = len * layout.size;
            core::ptr::copy_nonoverlapping(src.data, (*new_v).data, byte_count);
            (*new_v).len = len;
        }
        Ok(new_v)
    }
}

/// Retain a vector and all its storage without visiting any element.
///
/// # Safety
///
/// `v` must be a valid `HewVec` pointer (or null, which returns null).
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_clone(v: *const HewVec) -> *mut HewVec {
    // SAFETY: the caller lends a live immutable backing.
    unsafe {
        let Some(value) = v.as_ref() else {
            return ptr::null_mut();
        };
        if let Some(layout) = value.layout.as_ref() {
            owned_clone_fn(layout);
        }
        crate::observe::record_collection_retain();
        if value.owners.fetch_add(1, Ordering::Relaxed) >= isize::MAX as usize {
            abort_vector();
        }
        v.cast_mut()
    }
}

// ---------------------------------------------------------------------------
// Append (bulk)
// ---------------------------------------------------------------------------

// ---------------------------------------------------------------------------
// Contains
// ---------------------------------------------------------------------------

/// Append an independent copy of every element of `src` to `dst`. `src` keeps
/// its own elements and stays usable afterwards.
///
/// Both vectors must agree on element size, kind and descriptor. A
/// descriptor-backed element is copied through the descriptor's clone thunk,
/// using the same protocol as detachment.
///
/// # Safety
///
/// Both `dst` and `src` must be valid `HewVec` pointers (or null).
///
/// # Errors
///
/// Returns the status of an element that refused its copy; `dst` keeps only
/// the elements it had.
pub(crate) unsafe fn try_append(slot: *mut *mut HewVec, src: *const HewVec) -> Result<(), i32> {
    // SAFETY: the mutator exclusively borrows one owning handle slot.
    let dst = unsafe { handle(slot) };
    cabi_guard!(dst.is_null() || src.is_null(), Ok(()));
    // SAFETY: caller guarantees both pointers are valid HewVecs with matching elem_size.
    unsafe {
        let src_len = (*src).len;
        if src_len == 0 {
            return Ok(());
        }
        if (*dst).elem_size != (*src).elem_size
            || (*dst).elem_kind != (*src).elem_kind
            || (*dst).layout.is_null() != (*src).layout.is_null()
        {
            abort_vector();
        }
        let Some(new_len) = (*dst).len.checked_add(src_len) else {
            abort_vector();
        };
        let (dst, _old) = try_unique(slot, new_len)?;
        ensure_cap_raw(dst, new_len);
        let kept = (*dst).len;
        let elem_size = (*dst).elem_size;
        let dst_ptr = (*dst).data.add((*dst).len * elem_size);
        if (*dst).layout.is_null() {
            if (*dst).elem_kind == ElemKind::String {
                retain_string_elements_into(
                    (*src).data.cast::<*const HewString>(),
                    dst_ptr.cast::<*mut HewString>(),
                    src_len,
                );
            } else {
                core::ptr::copy_nonoverlapping((*src).data, dst_ptr, src_len * elem_size);
            }
            (*dst).len += src_len;
            return Ok(());
        }
        let layout = &*(*dst).layout;
        if layout.ownership_kind != HewTypeOwnershipKind::Plain && layout.clone_fn.is_none() {
            abort_owned_thunk_missing("clone");
        }
        let Some(clone_fn) = layout.clone_fn else {
            core::ptr::copy_nonoverlapping((*src).data, dst_ptr, src_len * elem_size);
            (*dst).len += src_len;
            return Ok(());
        };
        for i in 0..src_len {
            let src_slot = (*src).data.add(i * layout.size);
            let dst_slot = dst_ptr.add(i * layout.size);
            core::ptr::copy_nonoverlapping(src_slot, dst_slot, layout.size);
            let status = clone_fn(src_slot.cast::<c_void>(), dst_slot.cast::<c_void>());
            if status != 0 {
                abandon_tail(dst, kept);
                return Err(status);
            }
            (*dst).len += 1;
        }
        Ok(())
    }
}

/// Release the uncharged copies past the first `kept` elements, in index order.
unsafe fn abandon_tail(vector: *mut HewVec, kept: usize) {
    // SAFETY: the caller owns the vector and every element in it.
    unsafe {
        let layout = *owned_descriptor(vector);
        let end = std::mem::replace(&mut (*vector).len, kept);
        for index in kept..end {
            let slot = (*vector).data.add(index * layout.size);
            crate::owned_value_budget::copying::abandon_value(slot.cast(), layout);
        }
    }
}

/// Release a vector whose copy was never charged, elements and all.
///
/// # Safety
/// The caller transfers the only owner of a descriptor-backed vector.
pub(crate) unsafe fn abandon_vector(vector: *mut HewVec) {
    // SAFETY: forwarded exclusive ownership.
    unsafe {
        if let Some(owner) = crate::owned_value_budget::current_owner() {
            crate::owned_value_budget::charge_built_vector(&owner, vector);
        }
        crate::owned_value_budget::copying::outside_copy(|| {
            if owned_descriptor(vector).release_start.is_some() {
                let cursor = HewReleaseCursor::new(vec![ReleaseItem::Vector { vec: vector }]);
                crate::abandoned_release::release_abandoned(cursor);
            } else {
                release_vector(vector, false);
            }
        });
    }
}

/// Close a moved-out slot while preserving the ordered live range.
unsafe fn finish_remove(v: *mut HewVec, index: usize) {
    // SAFETY: the caller moved the in-bounds slot out of unique storage.
    unsafe {
        if index == 0 {
            (*v).data = (*v).data.add((*v).elem_size);
            (*v).front += 1;
        } else {
            let width = (*v).elem_size;
            ptr::copy(
                (*v).data.add((index + 1) * width),
                (*v).data.add(index * width),
                ((*v).len - index - 1) * width,
            );
        }
        (*v).len -= 1;
    }
}

// ── remove-at move-out family (index-based; mirrors the `pop` family) ────────
//
// `Vec<T>.remove(i) -> T` moves element `i` OUT of the vec (transferring
// ownership to the caller). Removing the first element advances the live range;
// other indices shift the tail left over the vacated slot.
// The move-out semantics mirror `pop` exactly — the sole difference is the
// element index and the live range update. NO element drop runs: the returned value
// is the sole owner (scalars are trivially Copy; str/ptr move the pointer;
// owned/layout memcpy the blob into the caller's `out`). The tail shift is a
// raw `memmove` — the remaining owned elements slide down unchanged, each
// still owned by exactly one live slot, so no double-free.
//
// Aborts with an `IndexOutOfBounds` trap if `index >= len` (matches the
// trapping accessor contract `v[i]`).

/// Remove the owned element at `index`, moving it into `out` and shifting the
/// tail left. Ownership of the removed element transfers to the caller, so NO
/// drop runs. The tail shift is a raw `memmove` — remaining owned elements
/// slide down unchanged, each still owned by exactly one live slot, so there
/// is no double-free. Aborts if `index >= len`. Returns 1 on success.
///
/// # Safety
///
/// `v` must be a valid `HewVec`. `out` must point to at least `elem_size`
/// writable bytes.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_remove_at_owned(
    slot: *mut *mut HewVec,
    index: i64,
    out: *mut core::ffi::c_void,
) -> i32 {
    // SAFETY: the mutator exclusively borrows one owning handle slot.
    let v = unsafe { handle(slot) };
    cabi_guard!(v.is_null() || out.is_null(), 0);
    // SAFETY: guards reject null pointers.
    unsafe {
        // Moving bytes out acquires nothing, so every element class removes the
        // same way and `elem_size` answers for all of them.
        let elem_size = (*v).elem_size;
        let len = (*v).len;
        let idx = require_index(index, len, "Vec.remove()");
        let (v, _old) = unique(slot, 0);
        // Move the removed element OUT into `out` before the shift. No drop —
        // possession transfers to the caller.
        let removed = (*v).data.add(idx * elem_size);
        core::ptr::copy_nonoverlapping(removed, out.cast::<u8>(), elem_size);
        finish_remove(v, idx);
        1
    }
}

/// Move an element out of private storage, filling its place with the last
/// element. This keeps the live range contiguous for cancellation and release.
/// The saved logical index is independent of the target pointer width.
///
/// # Safety
/// The caller has checked bounds and made the vector unique. `out` is a
/// disjoint writable slot for one element.
#[no_mangle]
pub unsafe extern "C" fn hew_vec_open_slot(v: *mut HewVec, index: i64, out: *mut c_void) {
    // SAFETY: only the checked element and the last live element move.
    unsafe {
        if !hew_vec_is_unique(v) || out.is_null() {
            std::process::abort();
        }
        let v = &mut *v;
        let index = checked_index(index, v.len).unwrap_or_else(|| std::process::abort());
        let slot = v.data.add(index * v.elem_size);
        ptr::copy_nonoverlapping(slot, out.cast(), v.elem_size);
        v.len -= 1;
        if index != v.len {
            ptr::copy_nonoverlapping(v.data.add(v.len * v.elem_size), slot, v.elem_size);
        }
    }
}

/// Return the displaced tail element to its original position, then transfer
/// the updated element back into the saved slot. No growth is necessary.
///
/// # Safety
/// `v` and `index` match an open slot with no intervening access. The
/// disjoint typed input transfers one element.
#[no_mangle]
pub unsafe extern "C" fn hew_vec_refill_slot(v: *mut HewVec, index: i64, value: *const c_void) {
    // SAFETY: open reserved the last slot by shortening the live range.
    unsafe {
        if !hew_vec_is_unique(v) || value.is_null() || (*v).len >= (*v).cap - (*v).front {
            std::process::abort();
        }
        let v = &mut *v;
        let index = checked_index(index, v.len + 1).unwrap_or_else(|| std::process::abort());
        let slot = v.data.add(index * v.elem_size);
        if index != v.len {
            ptr::copy_nonoverlapping(slot, v.data.add(v.len * v.elem_size), v.elem_size);
        }
        ptr::copy_nonoverlapping(value.cast(), slot, v.elem_size);
        v.len += 1;
    }
}

/// Check if the string vec contains `val` by complete UTF-8 contents. Returns 1/0.
///
/// # Safety
///
/// `v` must be a valid string `HewVec` pointer (or null).
/// `val` must be null or a live managed string handle.
#[no_mangle]
pub unsafe extern "C" fn hew_vec_contains_str(v: *const HewVec, val: *const HewString) -> i32 {
    cabi_guard!(v.is_null(), 0);
    // SAFETY: caller guarantees `v` is a valid string HewVec and `val` is valid.
    unsafe {
        let len = (*v).len;
        let data = (*v).data.cast::<*const HewString>();
        for i in 0..len {
            let elem = data.add(i).read();
            if crate::string::hew_string_equals(elem, val) != 0 {
                return 1;
            }
        }
        0
    }
}

// ---------------------------------------------------------------------------
// Swap
// ---------------------------------------------------------------------------

/// Swap two elements in the vec by index. Aborts if either index is OOB.
///
/// # Safety
///
/// `v` must be a valid `HewVec` pointer (or null).
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_swap(slot: *mut *mut HewVec, i: i64, j: i64) {
    // SAFETY: the mutator exclusively borrows one owning handle slot.
    let v = unsafe { handle(slot) };
    cabi_guard!(v.is_null());
    // SAFETY: caller guarantees `v` is valid.
    unsafe {
        let len = (*v).len;
        let i = require_index(i, len, "Vec.swap()");
        let j = require_index(j, len, "Vec.swap()");
        if i == j {
            return;
        }
        let (v, _old) = unique(slot, 0);
        let elem_size = (*v).elem_size;
        let pi = (*v).data.add(i * elem_size);
        let pj = (*v).data.add(j * elem_size);
        core::ptr::swap_nonoverlapping(pi, pj, elem_size);
    }
}

// ---------------------------------------------------------------------------
// Truncate
// ---------------------------------------------------------------------------

/// Truncate before exposing displaced owners for cooperative release.
/// If a shared prefix exceeds the managed heap budget, or one of its elements
/// refuses its copy, the vector remains unchanged and the thread's last error
/// records the refusal.
/// # Safety
/// `v` is null or an exclusively borrowed vector. The returned cursor is owned.
pub unsafe extern "C" fn hew_vec_truncate_release(
    slot: *mut *mut HewVec,
    new_len: i64,
) -> *mut HewReleaseCursor {
    // SAFETY: the mutator exclusively borrows one owning handle slot.
    let v = unsafe { handle(slot) };
    cabi_guard!(v.is_null(), ptr::null_mut());
    // SAFETY: no callback runs while slots move out and the live range changes.
    unsafe {
        let old_len = (*v).len;
        let Some((_, new_len)) = checked_range(0, new_len, old_len) else {
            return ptr::null_mut();
        };
        // A shared empty vector may still have reserved capacity to relinquish.
        if new_len != 0 && new_len == old_len {
            return ptr::null_mut();
        }
        if !hew_vec_is_unique(v) {
            if let Some(owner) = crate::owned_value_budget::current_owner().filter(|_| new_len != 0)
            {
                if managed::detach_prefix(&owner, slot, new_len, new_len).is_err() {
                    crate::set_last_error(
                        "retaining a vector prefix exceeds the managed heap budget",
                    );
                }
                return ptr::null_mut();
            }
            // Empty backing has no managed payload. Retire the old interest
            // through the normal ledger and yield teardown if we raced the
            // last other owner. No discarded slot needs a copy or a drop.
            let Ok(prefix) = copy_vector(v, new_len, new_len) else {
                crate::set_last_error("an element of the retained vector prefix refused its copy");
                return ptr::null_mut();
            };
            slot.write(prefix);
            return if last_vector(v) {
                HewReleaseCursor::new(vec![ReleaseItem::Vector { vec: v }])
            } else {
                ptr::null_mut()
            };
        }
        let mut cursors = Vec::new();
        if let Some(layout) = (*v).layout.as_ref() {
            if layout.drop_fn.is_some() || layout.release_start.is_some() {
                for index in new_len..old_len {
                    cursors.push(HewReleaseCursor::detached(
                        (*v).data.add(index * layout.size).cast(),
                        *layout,
                    ));
                }
            }
        } else if (*v).elem_kind == ElemKind::String {
            let mut pending = Vec::new();
            for index in (new_len..old_len).rev() {
                pending.push(ReleaseItem::String {
                    value: (*v).data.cast::<*mut HewString>().add(index).read(),
                });
            }
            cursors.push(HewReleaseCursor::new(pending));
        }
        (*v).len = new_len;
        HewReleaseCursor::join(cursors)
    }
}

// ---------------------------------------------------------------------------
// Reverse
// ---------------------------------------------------------------------------

// ---------------------------------------------------------------------------
// Generic (arbitrary element size via void* + elem_size)
// ---------------------------------------------------------------------------

/// Push a `BitCopy` layout-descriptor element by copying `layout.size` bytes.
///
/// # Safety
///
/// `v` must be a valid layout-aware `HewVec` pointer created with a matching
/// plain ownership layout. `data` must point to at least `layout.size`
/// readable bytes.
#[no_mangle]
pub unsafe extern "C" fn hew_vec_push_layout(
    slot: *mut *mut HewVec,
    data: *const core::ffi::c_void,
    layout: *const HewTypeLayout,
) {
    // SAFETY: the mutator exclusively borrows one owning handle slot.
    let v = unsafe { handle(slot) };
    cabi_guard!(v.is_null() || data.is_null() || layout.is_null());
    // SAFETY: guards reject null pointers; helper validates BitCopy layout semantics.
    unsafe {
        validate_bitcopy_layout_operation(v, layout);
        let len = (*v).len;
        let Some(new_len) = len.checked_add(1) else {
            abort_vector();
        };
        let (v, _old) = unique(slot, new_len);
        let data = ensure_cap_with_source(v, new_len, data);
        let elem_size = (*layout).size;
        let dst = (*v).data.add(len * elem_size);
        core::ptr::copy_nonoverlapping(data.cast::<u8>(), dst, elem_size);
        (*v).len = new_len;
    }
}

// ---------------------------------------------------------------------------
// Owned-element Vec operations
// ---------------------------------------------------------------------------
//
// These ops back `Vec<T>` where `T` owns heap (strings, owned-payload or
// recursive enums, records with owned fields). They are the descriptor-driven
// twin of the HashMap owned-value path. The per-element ownership contract is
// pinned on `HewValueLayout` (`runtime/hew-cabi/src/value.rs`):
//
//   * push  — memcpy `src` bytes into the new slot, then `clone_fn(src, slot)`
//             to acquire element owners. The Vec owns the new element.
//   * get   — borrow a pointer into the live buffer; no clone/drop runs.
//   * set   — `drop_fn(old_slot)` to release the replaced element, then memcpy
//             + `clone_fn(new, slot)`.
//   * pop   — memcpy the last slot to `out` (move out), NO drop.
//   * free  — `drop_fn(slot)` on every live slot exactly once, then free.
//   * clone — retain the backing. Only detach clones live slots.
//
// `clone_fn` REQUIRES the caller to have memcpy'd `dst <- src` first so the
// BitCopy fields and any enum tag/inactive bytes are correct; the thunk
// acquires only the owned fields. Every owned op below satisfies this
// precondition before calling `clone_fn`.

/// Abort fail-closed when an owned Vec op is reached without a stamped owned
/// descriptor. A null `layout` on an owned op means codegen routed a
/// non-owned vec into the owned path — a substrate invariant violation that
/// must never silently bit-copy owned handles.
unsafe fn abort_owned_descriptor_missing() -> ! {
    // SAFETY: writing to stderr and aborting is always safe.
    unsafe {
        let msg = b"PANIC: Vec owned operation requires an element layout descriptor\n\0";
        write_stderr(&msg[..msg.len() - 1]);
        abort_vector();
    }
}

/// Abort fail-closed when an owned descriptor is missing a required thunk. A
/// `None` clone/drop thunk on a non-Plain descriptor is a silent UAF/leak
/// channel; reject it at first use.
unsafe fn abort_owned_thunk_missing(which: &str) -> ! {
    // SAFETY: writing to stderr and aborting is always safe.
    unsafe {
        write_stderr(b"PANIC: Vec owned descriptor is missing the ");
        write_stderr(which.as_bytes());
        write_stderr(b" thunk\n");
        abort_vector();
    }
}

/// Read the stamped owned descriptor from a vec, aborting fail-closed if it is
/// absent. The returned reference borrows the vec's inline `layout_storage`.
///
/// # Safety
///
/// `v` must point to a valid, non-null `HewVec`.
unsafe fn owned_descriptor<'a>(v: *const HewVec) -> &'a HewValueLayout {
    // SAFETY: caller guarantees `v` is valid.
    unsafe {
        let layout = (*v).layout;
        if layout.is_null() {
            abort_owned_descriptor_missing();
        }
        &*layout
    }
}

/// Resolve the descriptor's semantic copy action. Plain values need no thunk;
/// a non-plain value must never silently fall back to a byte copy.
unsafe fn owned_clone_fn(layout: &HewValueLayout) -> Option<hew_cabi::value::HewValueCloneThunk> {
    match layout.clone_fn {
        Some(f) => Some(f),
        None if layout.ownership_kind == HewTypeOwnershipKind::Plain => None,
        // SAFETY: abort path.
        None => unsafe { abort_owned_thunk_missing("clone") },
    }
}

/// Allocate and initialize a descriptor-backed `HewVec` header with an optional
/// inline tail of `inline_tail` bytes. Leaves `data = null` and `cap = 0`.
///
/// # Safety
///
/// `descriptor` must already have passed `validate_elem_layout` and ABI size
/// validation.
#[inline]
unsafe fn alloc_vec_header_with_elem_layout(
    descriptor: &HewValueLayout,
    inline_tail: usize,
) -> *mut HewVec {
    // SAFETY: `size_of::<HewVec>() + inline_tail` fits `usize` because callers
    // bound `inline_tail` by `EXACT_INLINE_MAX_BYTES`.
    unsafe {
        let total = core::mem::size_of::<HewVec>()
            .checked_add(inline_tail)
            .unwrap_or_else(|| allocation_size_overflow());
        let v: *mut HewVec = crate::mem::buf_try_alloc(total).cast(); // ALLOCATOR-PAIRING: GlobalAlloc
        if v.is_null() {
            abort_vector();
        }
        crate::code_owner::CodeRoot::retain_for_carrier(descriptor.code_owner);
        (*v).data = ptr::null_mut();
        (*v).len = 0;
        (*v).front = 0;
        (*v).cap = 0;
        (*v).elem_size = descriptor.size;
        // Owned elements use the Plain bulk-buffer kind; ownership is driven by
        // the descriptor thunks, not the legacy `elem_kind` string path.
        (*v).elem_kind = ElemKind::Plain;
        (*v).layout_storage = *descriptor;
        (*v).layout = core::ptr::addr_of!((*v).layout_storage);
        (*v).owners = AtomicUsize::new(1);
        v
    }
}

/// Allocate a descriptor-backed `HewVec` with exact `capacity`, storing the
/// element buffer in the header's inline tail when it fits within
/// [`EXACT_INLINE_MAX_BYTES`] and `descriptor.align <= BUF_ALIGN`.
///
/// # Safety
///
/// `descriptor` must already have passed `validate_elem_layout` and ABI size
/// validation.
#[inline]
unsafe fn new_vec_with_elem_layout_exact(
    descriptor: &HewValueLayout,
    capacity: usize,
) -> *mut HewVec {
    // SAFETY: `descriptor` is validated; `inline_buf_ptr(v)` is 16-byte aligned
    // and has at least `tail == capacity * descriptor.size` writable bytes.
    unsafe {
        let tail = exact_inline_tail_bytes(capacity, descriptor.size, descriptor.align);
        let v = alloc_vec_header_with_elem_layout(descriptor, tail);
        if tail > 0 {
            (*v).data = inline_buf_ptr(v);
            (*v).cap = capacity;
        } else if capacity > 0 {
            (*v).data = allocate_buffer(v, capacity);
            (*v).cap = capacity;
        }
        v
    }
}

/// Create a new owned-element `HewVec` backed by a `HewValueLayout`.
///
/// Copies the descriptor into the vec's inline `layout_storage` so `layout`
/// never dangles. Non-Plain descriptors require a drop thunk; clone operations
/// independently fail closed if their descriptor has no clone thunk.
///
/// # Safety
///
/// `layout` must be a valid, non-null pointer for the duration of this call.
/// The returned pointer must eventually be freed with [`hew_vec_free_owned`].
#[no_mangle]
pub unsafe extern "C" fn hew_vec_new_with_elem_layout(
    layout: *const HewValueLayout,
) -> *mut HewVec {
    cabi_guard!(layout.is_null(), ptr::null_mut());
    // SAFETY: null was rejected above.
    unsafe {
        validate_elem_layout(layout);
        let descriptor = &*layout;
        if i64::try_from(descriptor.size).is_err() {
            let msg = b"PANIC: HewValueLayout size exceeds Hew ABI range\n\0";
            write_stderr(&msg[..msg.len() - 1]);
            abort_vector();
        }
        let tail = lazy_inline_tail_bytes(descriptor.size, descriptor.align);
        alloc_vec_header_with_elem_layout(descriptor, tail)
    }
}

/// Allocate descriptor-backed storage with an exact, initially empty capacity.
/// Fixed array construction initializes the slots in order; `len` counts only
/// completed elements, so the ordinary element cleanup protocol applies.
///
/// # Safety
///
/// `layout` must be a valid descriptor for this call. `capacity` must be
/// nonnegative and its allocation must fit the target address space. The
/// returned owner must use its container's release protocol: [`hew_array_free`]
/// for a fixed array or [`hew_vec_free_owned`] for a vector.
#[no_mangle]
pub unsafe extern "C" fn hew_vec_new_with_elem_layout_capacity(
    layout: *const HewValueLayout,
    capacity: i64,
) -> *mut HewVec {
    cabi_guard!(layout.is_null(), ptr::null_mut());
    // SAFETY: null was rejected above; validates descriptor and capacity.
    unsafe {
        let capacity = usize::try_from(capacity).unwrap_or_else(|_| abort_vector());
        validate_elem_layout(layout);
        let descriptor = &*layout;
        if i64::try_from(descriptor.size).is_err() {
            let msg = b"PANIC: HewValueLayout size exceeds Hew ABI range\n\0";
            write_stderr(&msg[..msg.len() - 1]);
            abort_vector();
        }
        new_vec_with_elem_layout_exact(descriptor, capacity)
    }
}

/// Allocate an empty descriptor-backed vector with exact capacity, returning
/// null instead of aborting if its bounded storage cannot be allocated.
///
/// # Safety
/// `layout` is a live compiler-verified element descriptor. A non-null result
/// is one vector owner and must be released with `hew_vec_free_owned`.
#[no_mangle]
pub unsafe extern "C" fn hew_vec_try_new_with_elem_layout_capacity(
    layout: *const HewValueLayout,
    capacity: i64,
) -> *mut HewVec {
    // SAFETY: the caller supplies a live compiler-verified descriptor or null.
    let Some(descriptor) = (unsafe { layout.as_ref() }) else {
        return ptr::null_mut();
    };
    let Ok(capacity) = usize::try_from(capacity) else {
        return ptr::null_mut();
    };
    let Some(size) = capacity.checked_mul(descriptor.size) else {
        return ptr::null_mut();
    };
    let Ok(buffer_layout) = Layout::from_size_align(size.max(1), descriptor.align) else {
        return ptr::null_mut();
    };
    // SAFETY: the compiler emits a fully described element layout.
    unsafe { validate_elem_layout(layout) };
    let tail = exact_inline_tail_bytes(capacity, descriptor.size, descriptor.align);
    let Some(total) = core::mem::size_of::<HewVec>().checked_add(tail) else {
        return ptr::null_mut();
    };
    let value = crate::mem::buf_try_alloc(total).cast::<HewVec>();
    if value.is_null() {
        return ptr::null_mut();
    }
    let base = if tail > 0 {
        // SAFETY: `value` was allocated with `size_of::<HewVec>() + tail` bytes.
        unsafe { inline_buf_ptr(value) }
    } else if capacity == 0 {
        ptr::null_mut()
    } else {
        // SAFETY: the computed layout is non-zero and valid.
        let external = unsafe { alloc(buffer_layout) };
        if external.is_null() {
            // SAFETY: no element or descriptor owner has been published yet.
            unsafe { crate::mem::buf_free(value.cast()) };
            return ptr::null_mut();
        }
        external
    };
    // SAFETY: the fresh header and optional aligned buffer are uniquely owned.
    unsafe {
        (*value).owners = AtomicUsize::new(1);
        (*value).data = base;
        (*value).len = 0;
        (*value).front = 0;
        (*value).cap = capacity;
        (*value).elem_size = descriptor.size;
        (*value).elem_kind = ElemKind::Plain;
        (*value).layout_storage = *descriptor;
        (*value).layout = core::ptr::addr_of!((*value).layout_storage);
        crate::code_owner::CodeRoot::retain_for_carrier(descriptor.code_owner);
    }
    value
}

/// Allocate a fresh buffer without geometric capacity rounding.
unsafe fn allocate_exact_capacity(value: *mut HewVec, capacity: usize) {
    // SAFETY: callers supply a new vector with no backing allocation.
    unsafe {
        if capacity == 0 {
            return;
        }
        (*value).data = allocate_buffer(value, capacity);
        (*value).cap = capacity;
    }
}

/// Copy an element into a new slot through its descriptor. The source remains
/// independently owned by the caller. Plain values need only a byte copy.
///
/// # Safety
///
/// `v` must be an owned-element `HewVec` (created by
/// [`hew_vec_new_with_elem_layout`]). `data` must point to at least
/// `descriptor.size` readable bytes.
#[no_mangle]
pub unsafe extern "C" fn hew_vec_push_owned(
    slot: *mut *mut HewVec,
    data: *const core::ffi::c_void,
) {
    // SAFETY: forwarded vector and source contracts.
    copied(unsafe { try_push_owned(slot, data) });
}

/// Unbudgeted push entry point flattened for unique vectors: skips redundant
/// handle/null/uniqueness checks and skips source-aliasing arithmetic when the
/// buffer is empty. Shared vectors fall back to `try_push_owned[_move]`.
///
/// # Safety
/// `slot` holds a non-null live descriptor-backed `HewVec`, and `data` has
/// already passed `vec_needs_slot_data`.
#[inline]
pub(super) unsafe fn push_unbounded(
    slot: *mut *mut HewVec,
    data: *const c_void,
    moved: u32,
) -> i32 {
    // SAFETY: caller verified `*slot` is non-null and `data` matches the descriptor.
    unsafe {
        let v = *slot;
        if (*v).owners.load(Ordering::Acquire) != 1 {
            return if moved == 0 {
                try_push_owned(slot, data)
            } else {
                try_push_owned_move(slot, data)
            }
            .err()
            .unwrap_or(0);
        }
        let layout = owned_descriptor(v);
        let clone_fn = if moved == 0 {
            if layout.ownership_kind == HewTypeOwnershipKind::Plain {
                layout.clone_fn
            } else {
                owned_clone_fn(layout)
            }
        } else {
            None
        };
        let elem_size = layout.size;
        let len = (*v).len;
        let Some(new_len) = len.checked_add(1) else {
            abort_vector();
        };
        let mut src = data;
        if (*v).cap - (*v).front < new_len {
            let tail = if (*v).data.is_null() && new_len <= LAZY_INLINE_CAP {
                inline_tail_bytes(v)
            } else {
                0
            };
            if tail > 0
                && elem_size > 0
                && elem_size
                    .checked_mul(LAZY_INLINE_CAP)
                    .is_some_and(|bytes| bytes <= tail)
            {
                debug_assert!(buffer_align(v) <= crate::mem::BUF_ALIGN);
                (*v).data = inline_buf_ptr(v);
                (*v).front = 0;
                (*v).cap = LAZY_INLINE_CAP;
            } else {
                let offset = if (*v).data.is_null() {
                    None
                } else {
                    src.addr()
                        .checked_sub((*v).data.addr())
                        .filter(|offset| *offset < len * elem_size)
                };
                let new_cap =
                    capacity_for((*v).cap, new_len).unwrap_or_else(|| allocation_size_overflow());
                resize_buffer(v, new_cap);
                if let Some(offset) = offset {
                    src = (*v).data.add(offset).cast();
                }
            }
        }
        let dst = (*v).data.add(len * elem_size);
        match elem_size {
            8 => {
                // SAFETY: `src` and `dst` are non-overlapping 8-byte slots.
                dst.cast::<u64>()
                    .write_unaligned(src.cast::<u64>().read_unaligned());
            }
            4 => {
                // SAFETY: `src` and `dst` are non-overlapping 4-byte slots.
                dst.cast::<u32>()
                    .write_unaligned(src.cast::<u32>().read_unaligned());
            }
            0 => {}
            _ => {
                core::ptr::copy_nonoverlapping(src.cast::<u8>(), dst, elem_size);
            }
        }
        if let Some(clone_fn) = clone_fn {
            let status = clone_fn(src, dst.cast::<c_void>());
            if status != 0 {
                return status;
            }
        }
        (*v).len = new_len;
        0
    }
}

/// Copy an element in, or return the status it refused with. A refusal leaves
/// every element in place.
pub(crate) unsafe fn try_push_owned(
    slot: *mut *mut HewVec,
    data: *const c_void,
) -> Result<(), i32> {
    // SAFETY: the mutator exclusively borrows one owning handle slot.
    let v = unsafe { handle(slot) };
    cabi_guard!(v.is_null(), Ok(()));
    // SAFETY: guards reject null `v`; descriptor presence is validated.
    unsafe {
        let layout = owned_descriptor(v);
        if data.is_null() && layout_needs_slot(layout) {
            return Ok(());
        }
        let elem_size = layout.size;
        let clone_fn = owned_clone_fn(layout);
        let len = (*v).len;
        let Some(new_len) = len.checked_add(1) else {
            abort_vector();
        };
        let (v, _old) = try_unique(slot, new_len)?;
        let data = ensure_cap_with_source(v, new_len, data);
        let dst = (*v).data.add(len * elem_size);
        // Memcpy first so BitCopy fields / enum tag bytes are correct, then run
        // the clone thunk to acquire each owned field.
        if elem_size > 0 {
            core::ptr::copy_nonoverlapping(data.cast::<u8>(), dst, elem_size);
        }
        let status = clone_fn.map_or(0, |clone_fn| {
            clone_fn(data, dst.cast::<core::ffi::c_void>())
        });
        if status != 0 {
            // The clone thunk rolled back its own partial work; the slot is not
            // live.
            return Err(status);
        }
        (*v).len = new_len;
        Ok(())
    }
}

/// Push an owned element by MOVE: byte-copy it into a new slot and transfer
/// ownership of its heap to the Vec WITHOUT running the descriptor `clone_fn`.
///
/// The caller transfers its source ownership and must not subsequently destroy
/// that source. The vector releases the element when it is removed or the
/// vector is destroyed. Use [`hew_vec_push_owned`] when the caller retains the
/// source value.
///
/// # Safety
///
/// `v` must be an owned-element `HewVec` (created by
/// [`hew_vec_new_with_elem_layout`]). `data` must point to at least
/// `descriptor.size` readable bytes whose ownership is transferred to the Vec.
#[no_mangle]
pub unsafe extern "C" fn hew_vec_push_owned_move(
    slot: *mut *mut HewVec,
    data: *const core::ffi::c_void,
) {
    // SAFETY: forwarded vector and source contracts.
    copied(unsafe { try_push_owned_move(slot, data) });
}

/// Move an element in, or return the status a detaching element refused its
/// copy with. A refusal leaves the moved value with the caller.
unsafe fn try_push_owned_move(slot: *mut *mut HewVec, data: *const c_void) -> Result<(), i32> {
    // SAFETY: the mutator exclusively borrows one owning handle slot.
    let v = unsafe { handle(slot) };
    cabi_guard!(v.is_null(), Ok(()));
    // SAFETY: guards reject null `v`; descriptor presence is validated.
    unsafe {
        let layout = owned_descriptor(v);
        if data.is_null() && layout_needs_slot(layout) {
            return Ok(());
        }
        let elem_size = layout.size;
        let len = (*v).len;
        let Some(new_len) = len.checked_add(1) else {
            abort_vector();
        };
        let (v, _old) = try_unique(slot, new_len)?;
        let data = ensure_cap_with_source(v, new_len, data);
        let dst = (*v).data.add(len * elem_size);
        // Move-in: byte-copy transfers the element (BitCopy fields, enum tag
        // bytes, AND owned-heap pointers) into the slot. No `clone_fn` — the
        // source's heap is now owned by the Vec; the source is dead.
        if elem_size > 0 {
            core::ptr::copy_nonoverlapping(data.cast::<u8>(), dst, elem_size);
        }
        (*v).len = new_len;
        Ok(())
    }
}

/// Return a borrowed pointer to an owned element at `index`. The pointer aliases
/// the live buffer (BORROW) — the caller must NOT free or drop it, and it is
/// valid only until the next mutation. Aborts on out-of-bounds.
///
/// # Safety
///
/// `v` must be an owned-element `HewVec`. The returned pointer is valid only
/// while the vec is not reallocated.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_get_owned(
    v: *const HewVec,
    index: i64,
) -> *const core::ffi::c_void {
    cabi_guard!(v.is_null(), ptr::null());
    // SAFETY: guards reject null pointers; descriptor presence is validated.
    unsafe {
        let layout = owned_descriptor(v);
        let index = require_index(index, (*v).len, "Vec.get()");
        (*v).data.add(index * layout.size).cast()
    }
}

/// Indexed `Option<T>` getter — the trait-routed `Vec::get` choke point.
///
/// Bounds-checks `index`; on out-of-bounds (or negative) returns `false`
/// leaving `out` untouched (the caller builds `None`). On success writes a
/// FRESH OWNER of the element into `out` and returns `true` (the caller builds
/// `Some(out)`). This is the single drop-safe Vec-get site: the payload handed
/// to `Some` is always a freshly retained/cloned owner, never a borrow into the
/// live buffer, so dropping the `Option` balances exactly one owner and never
/// double-frees the element the Vec still holds.
///
/// Element-class dispatch (exhaustive, fail-closed):
/// - `String` → `retain_string_element` (refcount bump), write the retained ptr.
/// - owned (`elem_layout` non-null) → memcpy the slot bytes then run `clone_fn`
///   (acquire the owned fields; the clone-fn contract requires the memcpy first
///   so `BitCopy` fields / enum tag bytes are correct before cloning).
/// - otherwise (scalar / `BitCopy` `layout` / `Copy` handle) → memcpy
///   `elem_size` bytes (the bits ARE a fresh owner for these classes).
///
/// # Safety
///
/// `v` must be a valid `HewVec`. `out` must point to at least the element's
/// size in writable, properly aligned bytes (the `Option` payload slot).
///
/// # Errors
///
/// Returns the status of an element that refused its copy, leaving `out`
/// without an owner.
pub(crate) unsafe fn try_get_clone(
    v: *const HewVec,
    index: i64,
    out: *mut c_void,
) -> Result<bool, i32> {
    cabi_guard!(v.is_null() || out.is_null(), Ok(false));
    // SAFETY: guards reject null pointers.
    unsafe {
        let Some(idx) = checked_index(index, (*v).len) else {
            return Ok(false);
        };
        match (*v).elem_kind {
            ElemKind::String => {
                let raw = (*v).data.cast::<*const HewString>().add(idx).read();
                let retained = retain_string_element(raw);
                out.cast::<*mut HewString>().write(retained);
            }
            ElemKind::Plain => {
                if (*v).layout.is_null()
                    || (*(*v).layout).ownership_kind == HewTypeOwnershipKind::Plain
                {
                    // scalar / BitCopy / Copy handle: the bits are a fresh owner.
                    let elem_size = (*v).elem_size;
                    let src = (*v).data.add(idx * elem_size);
                    core::ptr::copy_nonoverlapping(src, out.cast::<u8>(), elem_size);
                } else {
                    // Seed all fields and acquire the semantic owners.
                    let layout = owned_descriptor(v);
                    let elem_size = layout.size;
                    let clone_fn = owned_clone_fn(layout);
                    let src = (*v).data.add(idx * elem_size);
                    core::ptr::copy_nonoverlapping(src, out.cast::<u8>(), elem_size);
                    let status = clone_fn
                        .map_or(0, |clone_fn| clone_fn(src.cast::<core::ffi::c_void>(), out));
                    if status != 0 {
                        // The clone thunk rolled back its partial work; the
                        // payload is not live.
                        return Err(status);
                    }
                }
            }
        }
        Ok(true)
    }
}

/// Copy the bytes of one element into `out` without cloning it and without
/// changing the Vec's length.
///
/// This is the borrowed element read (D432): the Vec keeps ownership of the
/// slot and `out` is a readable alias of it, valid only while the Vec is not
/// mutated or reallocated. The compiler proves that window with a loan on the
/// receiver, and checks the index before calling.
///
/// Every element class copies the same way, because a borrow acquires nothing:
/// a string element aliases the same `HewString` with no retain, an owned
/// element aliases the same heap with no clone thunk, and a scalar's bits are
/// their own value. `elem_size` is the descriptor size for a Vec that has one
/// and the requested size otherwise, so one path covers all three.
///
/// # Safety
///
/// `v` must be a valid `HewVec` and `out` must point to at least
/// `elem_size` writable bytes.
#[no_mangle]
pub unsafe extern "C" fn hew_vec_borrow_owned(
    v: *const HewVec,
    index: i64,
    out: *mut core::ffi::c_void,
) -> bool {
    cabi_guard!(v.is_null() || out.is_null(), false);
    // SAFETY: null pointers were rejected above.
    unsafe {
        let Some(index) = checked_index(index, (*v).len) else {
            return false;
        };
        let elem_size = (*v).elem_size;
        let src = (*v).data.add(index * elem_size);
        core::ptr::copy_nonoverlapping(src, out.cast::<u8>(), elem_size);
        true
    }
}

/// Copy a replacement into a vector and synchronously consume its old owner.
/// # Safety
/// `v` has an owned descriptor, `data` matches it, and release cannot suspend.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_set_owned(
    v: *mut *mut HewVec,
    index: i64,
    data: *const c_void,
) {
    // SAFETY: forwarded vector and source contracts.
    unsafe { release_walker::hew_release_sync(hew_vec_set_owned_release(v, index, data)) };
}

/// Move a replacement into a vector and synchronously consume its old owner.
/// # Safety
/// `data` transfers one independent initialized owner matching `v`'s descriptor.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_set_owned_move(
    v: *mut *mut HewVec,
    index: i64,
    data: *const c_void,
) {
    // SAFETY: forwarded vector and source ownership contracts.
    unsafe { release_walker::hew_release_sync(hew_vec_set_owned_move_release(v, index, data)) };
}

/// Copy a replacement before detaching the displaced owner for release.
/// # Safety
/// `v` is exclusively borrowed; `data` lends an initialized matching value.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_set_owned_release(
    v: *mut *mut HewVec,
    index: i64,
    data: *const c_void,
) -> *mut HewReleaseCursor {
    // SAFETY: the copying variant retains ownership of the borrowed input.
    copied(unsafe { set_owned_release(v, index, data, true, None) })
}

/// Install a moved replacement before detaching the displaced owner for release.
/// # Safety
/// `v` is exclusively borrowed; `data` transfers an independent matching owner.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_set_owned_move_release(
    v: *mut *mut HewVec,
    index: i64,
    data: *const c_void,
) -> *mut HewReleaseCursor {
    // SAFETY: the moving variant transfers the independent input owner.
    copied(unsafe { set_owned_release(v, index, data, false, None) })
}

/// Release an owned value that was never installed into a destination slot
/// (for example on an out-of-bounds trap unwind).
///
/// Synchronous layouts drain through [`release_walker::hew_release_sync`], and
/// the others, which must never enter it, through
/// [`crate::abandoned_release::release_abandoned`].
///
/// # Safety
///
/// `ptr` must be non-null and hold an initialized value matching `layout` whose
/// sole ownership was transferred to this cleanup path.
pub(crate) unsafe fn release_abandoned_value(ptr: *const c_void, layout: HewValueLayout) {
    if layout.drop_fn.is_none() && layout.release_start.is_none() {
        return;
    }
    if layout.can_direct_drop() {
        // SAFETY: copy out of caller's read-only slot into local storage and
        // invoke `drop_fn` directly with a `CodeRoot` guard.
        unsafe {
            let mut buf = crate::release_walker::StackSlot::new(layout.size, layout.align);
            if layout.size > 0 {
                ptr::copy_nonoverlapping(ptr.cast::<u8>(), buf.as_mut_ptr(), layout.size);
            }
            let _ = crate::release_walker::release_or_detach(buf.as_mut_ptr().cast(), layout);
        }
        return;
    }
    // SAFETY: caller transfers sole ownership of the initialized value at `ptr`.
    let cursor = unsafe { HewReleaseCursor::detached(ptr.cast_mut(), layout) };
    if cursor.is_null() {
        return;
    }
    if layout.release_start.is_none() {
        // SAFETY: `release_start` is absent, so synchronous release is sound.
        unsafe { crate::release_walker::hew_release_sync(cursor) };
        return;
    }
    // SAFETY: the detached cursor is exclusively owned here.
    unsafe { crate::abandoned_release::release_abandoned(cursor) };
}

struct OwnedScratchGuard {
    ptr: *mut u8,
    layout: HewValueLayout,
    live: bool,
}

impl Drop for OwnedScratchGuard {
    fn drop(&mut self) {
        if self.live && !self.ptr.is_null() {
            // SAFETY: `self.ptr` holds an initialized value matching `self.layout`.
            unsafe { release_abandoned_value(self.ptr.cast(), self.layout) };
        }
    }
}

struct MovedValueGuard {
    ptr: *const c_void,
    layout: HewValueLayout,
    armed: bool,
}

impl Drop for MovedValueGuard {
    fn drop(&mut self) {
        if self.armed && !self.ptr.is_null() {
            // SAFETY: `self.ptr` holds the caller-transferred owner that was not installed.
            unsafe { release_abandoned_value(self.ptr, self.layout) };
        }
    }
}

unsafe fn set_owned_release(
    slot: *mut *mut HewVec,
    index: i64,
    data: *const c_void,
    copy: bool,
    mut permit: Option<crate::owned_value_budget::materialize::MaterializationPermit>,
) -> Result<*mut HewReleaseCursor, i32> {
    use crate::owned_value_budget::copying::{abandon_value, copying};
    use crate::release_walker::{release_or_detach, StackSlot};
    // SAFETY: caller lends this owning vector slot exclusively.
    let v = unsafe { handle(slot) };
    cabi_guard!(v.is_null(), Ok(ptr::null_mut()));
    // SAFETY: the caller supplies initialized, correctly laid out slots.
    unsafe {
        let layout = *owned_descriptor(v);
        if data.is_null() && layout_needs_slot(&layout) {
            return Ok(ptr::null_mut());
        }
        let mut moved_guard = MovedValueGuard {
            ptr: data,
            layout,
            armed: !copy,
        };
        let index = require_index(index, (*v).len, "Vec.set()");
        let (v, _old) = match try_unique(slot, 0) {
            Ok(private) => private,
            Err(status) => {
                // The caller still owns a value it could not move in.
                moved_guard.armed = false;
                return Err(status);
            }
        };
        let data = ensure_cap_with_source(v, (*v).len, data);
        let slot = (*v).data.add(index * layout.size);
        if layout.ownership_kind == HewTypeOwnershipKind::Plain
            && layout.clone_fn.is_none()
            && layout.drop_fn.is_none()
            && layout.release_start.is_none()
        {
            // The borrowed replacement may be this element or another slot.
            if layout.size > 0 {
                ptr::copy(data.cast::<u8>(), slot, layout.size);
            }
            moved_guard.armed = false;
            return Ok(ptr::null_mut());
        }
        let mut scratch_buf = StackSlot::new(layout.size, layout.align);
        let scratch = scratch_buf.as_mut_ptr();
        let mut scratch_guard = OwnedScratchGuard {
            ptr: scratch,
            layout,
            live: false,
        };
        if layout.size > 0 {
            ptr::copy_nonoverlapping(data.cast::<u8>(), scratch, layout.size);
        }
        if copy {
            let status = owned_clone_fn(&layout).map_or(0, |clone| {
                copying(&mut permit, || clone(data, scratch.cast()))
            });
            if status != 0 {
                return Err(status);
            }
            if let Some(permit) = permit {
                if let Err(status) = permit.commit_copy(&layout, scratch.cast()) {
                    abandon_value(scratch.cast(), layout);
                    return Err(status);
                }
            }
            scratch_guard.live = true;
        } else {
            // A moved value brings its own charge.
            scratch_guard.live = true;
            moved_guard.armed = false;
        }
        if layout.can_direct_drop() {
            let mut displaced_buf = StackSlot::new(layout.size, layout.align);
            if layout.size > 0 {
                ptr::copy_nonoverlapping(slot, displaced_buf.as_mut_ptr(), layout.size);
                ptr::copy_nonoverlapping(scratch, slot, layout.size);
            }
            scratch_guard.live = false;
            drop(scratch_guard);
            drop(scratch_buf);
            // All borrows of `v` have ended; drop the stashed element directly.
            let _ = release_or_detach(displaced_buf.as_mut_ptr().cast(), layout);
            return Ok(ptr::null_mut());
        }
        let displaced = HewReleaseCursor::detached(slot.cast(), layout);
        if layout.size > 0 {
            ptr::copy_nonoverlapping(scratch, slot, layout.size);
        }
        scratch_guard.live = false;
        Ok(displaced)
    }
}

/// Pop the last owned element, moving it into `out`. The element's ownership
/// transfers to the caller, so NO drop runs — `out` is the new owner. Returns 1
/// on success, 0 if the vec is empty.
///
/// # Safety
///
/// `v` must be an owned-element `HewVec`. `out` must point to at least
/// `descriptor.size` writable bytes.
#[no_mangle]
pub unsafe extern "C" fn hew_vec_pop_owned(
    slot: *mut *mut HewVec,
    out: *mut core::ffi::c_void,
) -> i32 {
    // SAFETY: the mutator exclusively borrows one owning handle slot.
    let v = unsafe { handle(slot) };
    cabi_guard!(v.is_null() || out.is_null(), 0);
    // SAFETY: guards reject null pointers; descriptor presence is validated.
    unsafe {
        let layout = owned_descriptor(v);
        let elem_size = layout.size;
        if (*v).len == 0 {
            return 0;
        }
        let (v, _old) = unique(slot, 0);
        (*v).len -= 1;
        let src = (*v).data.add((*v).len * elem_size);
        // Move out: byte-copy to `out`, leaving no live copy in the buffer (the
        // length decrement makes the slot unreachable). No drop — possession
        // transfers to the caller.
        core::ptr::copy_nonoverlapping(src, out.cast::<u8>(), elem_size);
        1
    }
}

/// Free an owned-element Vec through the same release walker as
/// [`hew_vec_free`].
///
/// # Safety
///
/// `v` must have been returned by [`hew_vec_new_with_elem_layout`] /
/// [`hew_vec_clone_owned`] (or be null). After this call `v` is invalid.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_free_owned(v: *mut HewVec) {
    // SAFETY: forwarded allocation contract.
    unsafe { release_vector(v, false) }
}

/// Free an owned-element Vec through the walker, joining a walk already in
/// progress.
///
/// Codegen emits this where physical MIR proved the whole released subtree is
/// ordinary data.
///
/// # Safety
///
/// `v` must have been returned by [`hew_vec_new_with_elem_layout`] /
/// [`hew_vec_clone_owned`] (or be null). After this call `v` is invalid.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_free_owned_walk(v: *mut HewVec) {
    // SAFETY: forwarded allocation contract.
    unsafe { release_vector(v, true) }
}

/// Retain the vector backing through [`hew_vec_clone`].
///
/// # Safety
///
/// `v` must be an owned-element `HewVec` (or null, which returns null). The
/// result must eventually be freed with [`hew_vec_free_owned`].
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_clone_owned(v: *const HewVec) -> *mut HewVec {
    // SAFETY: forwarded allocation contract.
    unsafe { hew_vec_clone(v) }
}

// ---------------------------------------------------------------------------
// Reverse
// ---------------------------------------------------------------------------

#[cfg(test)]
mod tests {
    use super::*;
    use hew_cabi::string::{string_as_str, string_from_str};

    /// Build a header-aware `String` (the contract for a value a caller hands to
    /// a string `HewVec`). The returned pointer is a fresh owner (`rc==1`);
    /// `hew_vec_push_str` stores an independent header-aware copy, so the caller
    /// must still release this buffer via [`super::release_string_element`]
    /// (mirroring how a Hew caller drops its own `String` after pushing it).
    fn hew_string(s: &str) -> *mut HewString {
        string_from_str(s)
    }

    #[test]
    fn test_vec_new_with_layout_records_descriptor() {
        #[repr(C)]
        struct Payload {
            a: u64,
            b: u64,
        }

        let layout = HewTypeLayout {
            size: core::mem::size_of::<Payload>(),
            align: core::mem::align_of::<Payload>(),
            ownership_kind: HewTypeOwnershipKind::Plain,
        };

        // SAFETY: layout is valid for this call; the vec copies the descriptor.
        unsafe {
            let v = hew_vec_new_with_layout(&raw const layout);
            assert!(!v.is_null());
            assert_eq!((*v).elem_size, core::mem::size_of::<Payload>());
            assert_eq!((*v).elem_kind, ElemKind::Plain);
            // layout is copied into layout_storage; the pointer now points
            // into the vec itself, not the caller's original address.
            assert!(!(*v).layout.is_null());
            assert_eq!((*(*v).layout).size, layout.size);
            assert_eq!((*(*v).layout).align, layout.align);
            assert_eq!((*(*v).layout).ownership_kind, layout.ownership_kind);
            assert_eq!(hew_vec_len(v), 0);
            hew_vec_free(v);
        }
    }

    #[cfg(not(target_arch = "wasm32"))]
    fn run_vec_death_helper(helper: &str) -> std::process::Output {
        std::process::Command::new(std::env::current_exe().unwrap())
            .args(["--exact", "--nocapture", helper])
            .env("RUST_TEST_THREADS", "1")
            .env("HEW_DEATH_TEST", helper)
            .output()
            .unwrap()
    }

    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    #[cfg_attr(
        miri,
        ignore = "spawns a subprocess to observe the trap exit; Miri cannot posix_spawn"
    )]
    fn test_vec_set_i32_oob_traps_main_context() {
        let output = run_vec_death_helper("vec::tests::_helper_vec_set_i32_oob");
        assert_eq!(
            output.status.code(),
            Some(1),
            "out-of-bounds Vec.set() must exit 1 without actor context"
        );
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            stderr.contains("PANIC: Vec.set() index 1 out of bounds (len 1)"),
            "out-of-bounds Vec.set() must report index and len; got: {stderr}"
        );
        assert!(
            stderr.contains("hew: failure: IndexOutOfBounds (205)"),
            "out-of-bounds Vec.set() must route through the trap code; got: {stderr}"
        );
    }

    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    fn _helper_vec_set_i32_oob() {
        if std::env::var("HEW_DEATH_TEST")
            .map_or(true, |value| value != "vec::tests::_helper_vec_set_i32_oob")
        {
            return;
        }
        // SAFETY: FFI calls use a valid string vec; the set is intentionally OOB.
        unsafe {
            let mut v = hew_vec_new_str();
            let s = hew_string("x");
            hew_vec_push_str(&raw mut v, s);
            hew_vec_set_str(&raw mut v, 1, s);
        }
    }

    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    #[cfg_attr(
        miri,
        ignore = "spawns a subprocess to observe the trap exit; Miri cannot posix_spawn"
    )]
    fn test_vec_pop_i32_empty_traps_main_context() {
        let output = run_vec_death_helper("vec::tests::_helper_vec_pop_i32_empty");
        assert_eq!(
            output.status.code(),
            Some(1),
            "empty Vec.pop() must exit 1 without actor context"
        );
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            stderr.contains("PANIC: Vec.pop() on an empty vector"),
            "empty Vec.pop() must report the operation; got: {stderr}"
        );
        assert!(
            stderr.contains("hew: failure: IndexOutOfBounds (205)"),
            "empty Vec.pop() must route through the trap code; got: {stderr}"
        );
    }

    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    fn _helper_vec_pop_i32_empty() {
        if std::env::var("HEW_DEATH_TEST").map_or(true, |value| {
            value != "vec::tests::_helper_vec_pop_i32_empty"
        }) {
            return;
        }
        // SAFETY: FFI calls use a valid vec; the pop is intentionally empty.
        unsafe {
            let mut v = hew_vec_new_str();
            let _ = hew_vec_pop_str(&raw mut v);
        }
    }

    // ------------------------------------------------------------------
    // Layout-backed record helpers
    // ------------------------------------------------------------------

    /// `Point`-shaped layout descriptor for test use.
    fn point_layout() -> HewTypeLayout {
        #[repr(C)]
        struct Point {
            x: i64,
            y: i64,
        }
        HewTypeLayout {
            size: core::mem::size_of::<Point>(),
            align: core::mem::align_of::<Point>(),
            ownership_kind: HewTypeOwnershipKind::Plain,
        }
    }

    /// Push a `(x, y)` pair into a layout-backed Vec using `hew_vec_push_layout`.
    ///
    /// # Safety
    ///
    /// `v` must be a valid layout-backed `HewVec` with a Plain `{i64, i64}` element layout.
    unsafe fn push_point(v: &mut *mut HewVec, x: i64, y: i64, layout: &HewTypeLayout) {
        #[repr(C)]
        struct Point {
            x: i64,
            y: i64,
        }
        let p = Point { x, y };
        // SAFETY: caller guarantees v and layout are valid.
        unsafe {
            hew_vec_push_layout(v, (&raw const p).cast(), (&raw const *layout).cast());
        }
    }

    /// Read `(x, y)` from slot `index` of a layout-backed Vec.
    ///
    /// # Safety
    ///
    /// `v` must be a valid layout-backed `HewVec` with a Plain `{i64, i64}` element layout.
    unsafe fn get_point(v: *const HewVec, index: i64, layout: &HewTypeLayout) -> (i64, i64) {
        #[repr(C)]
        struct Point {
            x: i64,
            y: i64,
        }
        assert_eq!(layout.size, core::mem::size_of::<Point>());
        // SAFETY: caller guarantees v is a live Point vec and index is in bounds.
        let p = unsafe {
            &*(*v)
                .data
                .cast::<Point>()
                .add(usize::try_from(index).unwrap())
        };
        (p.x, p.y)
    }

    // ------------------------------------------------------------------
    // String-element COW ownership
    //
    // These exercise the migrated retain/release element discipline and assert
    // the refcount transitions directly, so each test FAILS if `hew_string_clone`
    // / `hew_string_drop` were inert (the pre-__PAGEZERO-fix bug, where macOS
    // misclassified heap strings as static literals and made every retain/release
    // a no-op). [`element_refcount`] reads the live header refcount of the
    // element stored in a vec slot WITHOUT perturbing it, so the asserted
    // 1→2→1→0 ladder is the actual ownership ledger, not just a liveness probe.
    // ASan remains the second net (no UAF / no double-free / free-at-zero). The
    // refcount *mechanism* itself is also unit-tested in `hew-cabi`
    // (`cstring_retain_*`); here we prove the vec layer drives it correctly —
    // retain on internal propagation, release on egress, exactly once each —
    // without corrupting shared elements.
    //
    // Platform note: with the `__PAGEZERO` fix on trunk, heap strings classify
    // NON-static on both Linux/ELF and macOS/Mach-O, so the refcounted
    // free-at-zero path (and these rc assertions) run on both.
    // ------------------------------------------------------------------

    /// Read the element pointer stored in string-vec slot `index` WITHOUT
    /// retaining it (a raw read of the `*const c_char` slot). Lets a test
    /// observe an element's resting refcount without perturbing it.
    ///
    /// # Safety
    /// `v` must be a valid string `HewVec` with `index < len`.
    unsafe fn vec_str_slot(v: *const HewVec, index: usize) -> *const HewString {
        // SAFETY: caller guarantees a valid string vec and in-bounds index;
        // string slots hold one `*const c_char` each.
        unsafe { *(*v).data.cast::<*const HewString>().add(index) }
    }

    /// Read the live owner count at the offset supplied by the managed carrier.
    ///
    /// # Safety
    /// `data` must be a live header-aware element produced by the `hew-cabi`
    /// allocator (every string vec element is, post-copy-in).
    pub(super) unsafe fn element_refcount(data: *const HewString) -> u32 {
        use core::sync::atomic::AtomicU32;
        // SAFETY: the live header contains the atomic field at its declared offset.
        let rc = unsafe {
            data.cast::<u8>()
                .add(hew_cabi::string::STRING_DEBUG_REFCOUNT_OFFSET)
                .cast::<AtomicU32>()
        };
        // SAFETY: `rc` addresses the live header's atomic reference count.
        unsafe { (*rc).load(Ordering::Relaxed) }
    }

    /// A clone shares the backing. The element has one owner until a
    /// separate read acquires it, regardless of the number of vector owners.
    #[test]
    fn vec_string_element_survives_until_last_owner_freed() {
        // SAFETY: FFI calls use a valid string HewVec and header-aware strings.
        unsafe {
            let mut v = hew_vec_new_str();
            let s = hew_string("shared");
            hew_vec_push_str(&raw mut v, s); // vec stores an independent header-aware copy
            release_string_element(s); // caller frees its own buffer

            // The vec is the sole owner of its element copy: rc == 1.
            let e = vec_str_slot(v, 0);
            assert_eq!(element_refcount(e), 1, "vec is the only owner after push");

            // A clone shares the complete backing.
            let cloned = hew_vec_clone(v);
            assert_eq!(
                vec_str_slot(cloned, 0),
                e,
                "clone aliases the same element buffer (COW), not a deep copy",
            );
            assert_eq!(element_refcount(e), 1, "clone retains only the backing");

            // Freeing the first vec releases one owner; the element survives at rc 1.
            hew_vec_free(v);
            assert_eq!(
                element_refcount(e),
                1,
                "releasing one backing interest leaves elements unchanged",
            );

            // get_str hands back a retained owner (rc 1→2); the value is intact.
            let r = hew_vec_get_str(cloned, 0);
            assert_eq!(r, e, "get_str returns the same aliased buffer");
            assert_eq!(element_refcount(e), 2, "get_str retains: rc 1→2");
            assert_eq!(string_as_str(r), "shared");
            release_string_element(r.cast_mut());
            assert_eq!(
                element_refcount(e),
                1,
                "releasing the get_str owner: rc 2→1"
            );

            // Freeing the clone releases the last owner (free-at-zero); ASan proves
            // the buffer is freed exactly once here.
            hew_vec_free(cloned);
        }
    }

    /// Mutating one vec's element (`set_str`) must not disturb a clone that
    /// shares the (refcounted) element buffers: `set` releases the old owner and
    /// retains the new one, leaving the original vec's slot intact and readable.
    /// This is the element-level copy-on-write the migration delivers.
    #[test]
    fn vec_set_str_is_element_cow_against_a_clone() {
        // SAFETY: FFI calls use valid string HewVecs and header-aware strings.
        unsafe {
            let mut v = hew_vec_new_str();
            let original = hew_string("original");
            hew_vec_push_str(&raw mut v, original);
            release_string_element(original);

            let orig_elem = vec_str_slot(v, 0);
            assert_eq!(element_refcount(orig_elem), 1, "sole owner after push");

            let mut cloned = hew_vec_clone(v); // v and clone share the element owner
            assert_eq!(
                vec_str_slot(cloned, 0),
                orig_elem,
                "clone shares the original element buffer",
            );
            assert_eq!(
                element_refcount(orig_elem),
                1,
                "v and clone share the backing",
            );

            // Overwrite the clone's slot 0 — releases its shared owner of the
            // original (rc 2→1, original NOT freed: v still owns it) and stores a
            // freshly copied-in element.
            let replacement = hew_string("replacement");
            hew_vec_set_str(&raw mut cloned, 0, replacement);
            release_string_element(replacement);
            assert_eq!(
                element_refcount(orig_elem),
                1,
                "set_str releases the clone's owner of the original: rc 2→1, not freed",
            );

            // The original vec is untouched; both vecs read their own value.
            let r = hew_vec_get_str(v, 0);
            assert_eq!(r, orig_elem, "v still holds the original buffer");
            assert_eq!(string_as_str(r), "original");
            release_string_element(r.cast_mut());
            let rc = hew_vec_get_str(cloned, 0);
            assert_eq!(string_as_str(rc), "replacement");
            release_string_element(rc.cast_mut());

            hew_vec_free(v);
            hew_vec_free(cloned);
        }
    }

    /// pop transfers the vec's owner to the caller (no retain, no release at the
    /// pop site). The caller releasing the popped owner plus `hew_vec_free`
    /// releasing the remaining element must each free exactly once — no
    /// double-free (`ASan`).
    #[test]
    fn vec_pop_str_transfers_owner_without_double_free() {
        // SAFETY: FFI calls use a valid string HewVec and header-aware strings.
        unsafe {
            let mut v = hew_vec_new_str();
            let a = hew_string("first");
            let b = hew_string("second");
            hew_vec_push_str(&raw mut v, a);
            hew_vec_push_str(&raw mut v, b);
            release_string_element(a);
            release_string_element(b);

            let elem_b = vec_str_slot(v, 1);
            assert_eq!(element_refcount(elem_b), 1, "sole owner before pop");

            let popped = hew_vec_pop_str(&raw mut v); // ownership transferred to caller
            assert_eq!(popped, elem_b, "pop hands back the vec's buffer");
            // Ownership *moved* — no retain, no release at the pop site: rc stays 1.
            assert_eq!(
                element_refcount(popped),
                1,
                "pop transfers the owner without a retain or release: rc stays 1",
            );
            assert_eq!(string_as_str(popped), "second");
            assert_eq!(hew_vec_len(v), 1);
            // Releasing the popped owner frees it; the vec no longer references it.
            release_string_element(popped.cast_mut());
            // Freeing the vec releases the remaining element exactly once.
            hew_vec_free(v);
        }
    }

    // ------------------------------------------------------------------

    #[test]
    fn vec_clone_owned_plain_primitive_roundtrip() {
        // SAFETY: FFI calls use a valid i64 HewVec (layout absent).
        unsafe {
            let mut v = hew_vec_new_i64();
            hew_vec_push_i64(&raw mut v, 11);
            hew_vec_push_i64(&raw mut v, 22);
            hew_vec_push_i64(&raw mut v, 33);

            let cloned = hew_vec_clone_owned(v);
            assert!(!cloned.is_null());
            assert_eq!(hew_vec_len(cloned), 3);
            assert_eq!(hew_vec_get_i64(cloned, 0), 11);
            assert_eq!(hew_vec_get_i64(cloned, 1), 22);
            assert_eq!(hew_vec_get_i64(cloned, 2), 33);

            // Independence: mutating the source leaves the clone intact.
            hew_vec_make_unique(&raw mut v);
            (*v).data.cast::<i64>().write(99);
            assert_eq!(hew_vec_get_i64(cloned, 0), 11);

            hew_vec_free_owned(cloned);
            hew_vec_free_owned(v);
        }
    }

    #[test]
    fn vec_clone_owned_string_elements_are_independent() {
        // SAFETY: FFI calls use a valid string HewVec and header-aware C strings.
        unsafe {
            let mut v = hew_vec_new_str();
            let a = hew_string("alpha");
            let b = hew_string("beta");
            hew_vec_push_str(&raw mut v, a);
            hew_vec_push_str(&raw mut v, b);
            release_string_element(a);
            release_string_element(b);

            let cloned = hew_vec_clone_owned(v);
            assert!(!cloned.is_null());
            assert_eq!(hew_vec_len(cloned), 2);

            let c0 = hew_vec_get_str(cloned, 0);
            assert_eq!(string_as_str(c0), "alpha");
            release_string_element(c0.cast_mut());

            // The retained source backing still owns the original strings.
            hew_vec_free_owned(cloned);
            let s0 = hew_vec_get_str(v, 0);
            assert_eq!(string_as_str(s0), "alpha");
            release_string_element(s0.cast_mut());
            hew_vec_free_owned(v);
        }
    }

    #[test]
    fn vec_clone_owned_layout_backed_plain_roundtrip() {
        #[repr(C)]
        struct Point {
            x: i64,
            y: i64,
        }
        let layout = point_layout();
        // SAFETY: layout is valid and outlives both vecs.
        unsafe {
            let mut v = hew_vec_new_with_layout(&raw const layout);
            push_point(&mut v, 10, 20, &layout);
            push_point(&mut v, 30, 40, &layout);

            let cloned = hew_vec_clone_owned(v);
            assert!(!cloned.is_null());
            assert_eq!(hew_vec_len(cloned), 2);
            assert!(!(*cloned).layout.is_null());
            assert_eq!((*cloned).elem_size, layout.size);
            assert_eq!(get_point(cloned, 0, &layout), (10, 20));
            assert_eq!(get_point(cloned, 1, &layout), (30, 40));

            // Independence across the layout-backed copy.
            hew_vec_make_unique(&raw mut v);
            (*v).data.cast::<Point>().write(Point { x: 7, y: 8 });
            assert_eq!(get_point(cloned, 0, &layout), (10, 20));

            hew_vec_free_owned(cloned);
            hew_vec_free_owned(v);
        }
    }

    #[test]
    fn vec_free_owned_empty_layout_backed_is_safe() {
        let layout = point_layout();
        // SAFETY: layout is valid and outlives the vec.
        unsafe {
            let v = hew_vec_new_with_layout(&raw const layout);
            hew_vec_free_owned(v);
        }
    }
}

// ---------------------------------------------------------------------------
// Owned-element op tests: substrate-level no-leak / no-double-free
// oracle with hand-written clone/drop thunks, before any Hew code exists.
// ---------------------------------------------------------------------------
#[cfg(test)]
mod vec_owned_tests {
    use super::*;
    use core::sync::atomic::AtomicI64;
    use std::sync::{Mutex, MutexGuard};

    /// Releases a test-owned owned-element vec when its frame exits, including
    /// by unwind, as generated scope cleanup does for a Hew local.
    struct VecDropGuard(*mut HewVec);
    impl Drop for VecDropGuard {
        fn drop(&mut self) {
            // SAFETY: `self.0` came from `hew_vec_new_with_elem_layout` and is
            // released only here.
            unsafe { hew_vec_free_owned(self.0) };
        }
    }

    #[test]
    fn zero_sized_elements_preserve_length_without_reading_or_writing_payload() {
        let layout = HewValueLayout {
            code_owner: core::ptr::null(),
            managed: core::ptr::null(),
            release_start: None,
            size: 0,
            align: 1,
            ownership_kind: HewTypeOwnershipKind::Plain,
            release_flags: 0,
            clone_fn: None,
            drop_fn: None,
        };
        let input = ();
        let mut output = 0xa5_u8;
        // SAFETY: unit has no payload bytes; input/output are non-null aligned
        // slots. Each created vector is released exactly once.
        unsafe {
            let mut original = hew_vec_new_with_elem_layout(&raw const layout);
            for _ in 0..10 {
                hew_vec_push_owned(&raw mut original, (&raw const input).cast());
            }
            assert_eq!(hew_vec_len(original), 10);
            assert_eq!((*original).elem_size, 0);
            let mut copy = hew_vec_clone_owned(original);
            let slice = hew_vec_slice_range_owned(original, 2, 5);
            hew_vec_set_owned(&raw mut copy, 0, (&raw const input).cast());
            assert!(try_get_clone(copy, 9, (&raw mut output).cast()).unwrap());
            assert_eq!(
                hew_vec_pop_owned(&raw mut copy, (&raw mut output).cast()),
                1
            );
            assert_eq!(hew_vec_len(copy), 9);
            assert_eq!(
                hew_vec_remove_at_owned(&raw mut copy, 0, (&raw mut output).cast()),
                1
            );
            assert_eq!(hew_vec_len(copy), 8);
            assert_eq!(hew_vec_len(original), 10);
            assert_eq!(hew_vec_len(slice), 3);
            assert_eq!(
                output, 0xa5,
                "zero-sized results do not initialize any byte"
            );
            hew_vec_clear(&raw mut copy);
            assert_eq!(hew_vec_len(copy), 0);
            assert_eq!(
                hew_vec_pop_owned(&raw mut copy, (&raw mut output).cast()),
                0
            );
            hew_vec_free_owned(copy);
            hew_vec_free_owned(slice);
            hew_vec_free_owned(original);
        }
    }

    #[test]
    fn plain_descriptor_uses_the_same_value_operations_without_thunks() {
        let layout = HewValueLayout {
            code_owner: core::ptr::null(),
            managed: core::ptr::null(),
            release_start: None,
            size: size_of::<(i64, i64)>(),
            align: align_of::<(i64, i64)>(),
            ownership_kind: HewTypeOwnershipKind::Plain,
            release_flags: 0,
            clone_fn: None,
            drop_fn: None,
        };
        // SAFETY: the descriptor matches every input/output; source values are
        // separate from both vector buffers, and each vector is released once.
        unsafe {
            let mut original = hew_vec_new_with_elem_layout(&raw const layout);
            let first = (11_i64, 12_i64);
            let second = (21_i64, 22_i64);
            hew_vec_push_owned(&raw mut original, (&raw const first).cast());
            hew_vec_push_owned_move(&raw mut original, (&raw const second).cast());
            let mut copy = hew_vec_clone_owned(original);

            let replacement = (31_i64, 32_i64);
            hew_vec_set_owned(&raw mut copy, 0, (&raw const replacement).cast());
            hew_vec_set_owned_move(&raw mut copy, 1, (&raw const replacement).cast());
            let mut value = (0_i64, 0_i64);
            assert!(try_get_clone(original, 0, (&raw mut value).cast()).unwrap());
            assert_eq!(value, first);
            assert!(try_get_clone(original, 1, (&raw mut value).cast()).unwrap());
            assert_eq!(value, second);
            let slice = hew_vec_slice_range_owned(original, 1, 2);
            hew_vec_free_owned(original);
            assert_eq!(hew_vec_len(slice), 1);
            assert!(try_get_clone(slice, 0, (&raw mut value).cast()).unwrap());
            assert_eq!(value, second);
            hew_vec_free_owned(slice);

            assert_eq!(hew_vec_pop_owned(&raw mut copy, (&raw mut value).cast()), 1);
            assert_eq!(value, replacement);
            assert_eq!(hew_vec_len(copy), 1);
            assert!(try_get_clone(copy, 0, (&raw mut value).cast()).unwrap());
            assert_eq!(value, replacement);
            hew_vec_clear(&raw mut copy);
            value = (-1, -2);
            assert_eq!(hew_vec_pop_owned(&raw mut copy, (&raw mut value).cast()), 0);
            assert!(!try_get_clone(copy, 0, (&raw mut value).cast()).unwrap());
            assert_eq!(value, (-1, -2), "empty results leave output untouched");
            hew_vec_free_owned(copy);
        }
    }

    // The thunk counters are process-global, so the counter-using tests must run
    // serially. This mutex serializes them; each test holds the guard for its
    // duration. (The death tests run in subprocesses and need no guard.)
    static COUNTER_LOCK: Mutex<()> = Mutex::new(());

    // Global counters: every owned-heap allocation by the clone thunk bumps
    // ALLOC_COUNT; every release by the drop thunk bumps FREE_COUNT. A correct
    // ownership discipline keeps (ALLOC - FREE) equal to the number of live
    // elements at all times and == 0 after free. CLONE_CALLS / DROP_CALLS track
    // thunk invocation counts directly.
    static ALLOC_COUNT: AtomicI64 = AtomicI64::new(0);
    static FREE_COUNT: AtomicI64 = AtomicI64::new(0);
    static CLONE_CALLS: AtomicI64 = AtomicI64::new(0);
    static DROP_CALLS: AtomicI64 = AtomicI64::new(0);

    /// Acquire the serialization lock and zero every counter. The returned guard
    /// must be held for the test's duration. Recovers from a poisoned lock so one
    /// failing test does not cascade.
    fn reset_counters() -> MutexGuard<'static, ()> {
        let guard = COUNTER_LOCK
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        ALLOC_COUNT.store(0, Ordering::SeqCst);
        FREE_COUNT.store(0, Ordering::SeqCst);
        CLONE_CALLS.store(0, Ordering::SeqCst);
        DROP_CALLS.store(0, Ordering::SeqCst);
        guard
    }

    fn live_allocations() -> i64 {
        ALLOC_COUNT.load(Ordering::SeqCst) - FREE_COUNT.load(Ordering::SeqCst)
    }

    /// Test element: an 8-byte struct that owns a heap-allocated `i64`. Models a
    /// `String`-element / owned-aggregate whose heap must be deep-copied on push
    /// and freed exactly once on drop.
    #[repr(C)]
    #[derive(Clone, Copy)]
    struct OwnedElem {
        payload: *mut i64,
    }

    /// Build a source `OwnedElem` owning a fresh heap `i64`. The caller owns it
    /// (the deep-copy contract: push clones it in, this source stays the
    /// caller's to free). Counted under ALLOC so leak/double-free of the source
    /// is visible too.
    fn make_source(value: i64) -> OwnedElem {
        let payload = Box::into_raw(Box::new(value));
        ALLOC_COUNT.fetch_add(1, Ordering::SeqCst);
        OwnedElem { payload }
    }

    /// Free a source `OwnedElem` the test still owns.
    ///
    /// # Safety
    /// `e.payload` must be a live allocation produced by `make_source`/clone.
    unsafe fn free_source(e: OwnedElem) {
        // SAFETY: payload is a Box::into_raw allocation.
        unsafe {
            drop(Box::from_raw(e.payload));
        }
        FREE_COUNT.fetch_add(1, Ordering::SeqCst);
    }

    /// Clone thunk: `dst` was bit-copied from `src` (so `dst.payload` aliases
    /// `src.payload`). Deep-copy: allocate a fresh heap `i64` and overwrite
    /// `dst.payload`, so the two elements own independent heap. Mirrors the
    /// codegen `__hew_record_clone_inplace` contract (caller memcpy'd first).
    unsafe extern "C" fn clone_thunk(src: *const c_void, dst: *mut c_void) -> i32 {
        CLONE_CALLS.fetch_add(1, Ordering::SeqCst);
        // SAFETY: src/dst point to OwnedElem-sized blobs per the descriptor.
        unsafe {
            let src_elem = &*src.cast::<OwnedElem>();
            let value = *src_elem.payload;
            let fresh = Box::into_raw(Box::new(value));
            ALLOC_COUNT.fetch_add(1, Ordering::SeqCst);
            (*dst.cast::<OwnedElem>()).payload = fresh;
        }
        0
    }

    /// Drop thunk: release the element's owned heap exactly once. Does NOT free
    /// the slot bytes (the Vec owns the buffer).
    unsafe extern "C-unwind" fn drop_thunk(slot: *mut c_void) {
        DROP_CALLS.fetch_add(1, Ordering::SeqCst);
        // SAFETY: slot points to a live OwnedElem with a heap payload.
        unsafe {
            let elem = &*slot.cast::<OwnedElem>();
            drop(Box::from_raw(elem.payload));
        }
        FREE_COUNT.fetch_add(1, Ordering::SeqCst);
    }

    fn owned_layout() -> HewValueLayout {
        HewValueLayout {
            code_owner: core::ptr::null(),
            managed: core::ptr::null(),
            release_start: None,
            size: core::mem::size_of::<OwnedElem>(),
            align: core::mem::align_of::<OwnedElem>(),
            ownership_kind: HewTypeOwnershipKind::LayoutManaged,
            release_flags: 0,
            clone_fn: Some(clone_thunk),
            drop_fn: Some(drop_thunk),
        }
    }

    #[test]
    fn fallible_trace_vector_rejects_overflow_and_releases_owned_elements() {
        let _guard = reset_counters();
        let layout = owned_layout();
        // SAFETY: this compiler-shaped descriptor remains live throughout.
        unsafe {
            assert!(
                hew_vec_try_new_with_elem_layout_capacity(&raw const layout, i64::MAX).is_null()
            );
            let mut vector = hew_vec_try_new_with_elem_layout_capacity(&raw const layout, 1);
            assert!(!vector.is_null());
            let value = make_source(41);
            hew_vec_push_owned_move(&raw mut vector, (&raw const value).cast());
            hew_vec_free_owned(vector);
            assert_eq!(DROP_CALLS.load(Ordering::SeqCst), 1);
        }
    }

    #[cfg(not(target_arch = "wasm32"))]
    mod owner_histories {
        use super::*;
        use proptest::prelude::*;
        use std::cell::RefCell;

        // Give each source and each cloned owner its own ticket. Recording a
        // second release is safe even if the vector mishandles an owner.
        thread_local! {
            static RELEASES: RefCell<Vec<usize>> = const { RefCell::new(Vec::new()) };
        }

        #[repr(C)]
        #[derive(Clone, Copy)]
        struct Element {
            ticket: usize,
            value: i16,
        }

        fn issue_ticket() -> usize {
            RELEASES.with_borrow_mut(|releases| {
                let ticket = releases.len();
                releases.push(0);
                ticket
            })
        }

        unsafe extern "C" fn clone_element(_: *const c_void, dst: *mut c_void) -> i32 {
            // SAFETY: the ABI copies the element (including its value) before cloning.
            unsafe { (*dst.cast::<Element>()).ticket = issue_ticket() };
            0
        }

        unsafe extern "C-unwind" fn release_element(slot: *mut c_void) {
            // SAFETY: the descriptor requires an initialized Element slot.
            let ticket = unsafe { (*slot.cast::<Element>()).ticket };
            RELEASES.with_borrow_mut(|releases| releases[ticket] += 1);
        }

        #[derive(Clone, Debug)]
        enum Op {
            Push(i16, bool),
            Set(u8, i16, bool),
            Pop,
            Remove(u8),
            Clone,
            Truncate(u8),
            Clear,
        }

        fn operation() -> impl Strategy<Value = Op> {
            prop_oneof![
                4 => (any::<i16>(), any::<bool>()).prop_map(|(value, copy)| Op::Push(value, copy)),
                2 => (any::<u8>(), any::<i16>(), any::<bool>()).prop_map(|(i, v, c)| Op::Set(i, v, c)),
                1 => Just(Op::Pop),
                1 => any::<u8>().prop_map(Op::Remove),
                2 => Just(Op::Clone),
                1 => any::<u8>().prop_map(Op::Truncate),
                1 => Just(Op::Clear),
            ]
        }

        fn check_owners(vectors: &[VecDropGuard], model: &[Vec<i16>], expected_tickets: usize) {
            let mut live_tickets = Vec::new();
            let mut seen = std::collections::HashSet::new();
            for (vector, expected) in vectors.iter().zip(model) {
                let first = seen.insert(vector.0);
                // SAFETY: the guard owns this vector and its elements are only borrowed here.
                unsafe {
                    assert_eq!(
                        hew_vec_len(vector.0),
                        i64::try_from(expected.len()).unwrap()
                    );
                    for (i, &value) in (0_i64..).zip(expected) {
                        let element = &*hew_vec_get_owned(vector.0, i).cast::<Element>();
                        assert_eq!(element.value, value);
                        if first {
                            live_tickets.push(element.ticket);
                        }
                    }
                }
            }
            // Borrowing must not mint or release tickets either.
            let mut accounted = RELEASES.with_borrow(Clone::clone);
            assert_eq!(accounted.len(), expected_tickets, "source and clone count");
            for ticket in live_tickets {
                accounted[ticket] += 1;
            }
            for (ticket, count) in accounted.into_iter().enumerate() {
                assert_eq!(
                    count, 1,
                    "ticket {ticket} must have one live owner or one release"
                );
            }
        }

        fn descriptor(plain: bool, release_only: bool) -> HewValueLayout {
            HewValueLayout {
                size: size_of::<Element>(),
                align: align_of::<Element>(),
                ownership_kind: if plain {
                    HewTypeOwnershipKind::Plain
                } else {
                    HewTypeOwnershipKind::LayoutManaged
                },
                release_flags: 0,
                clone_fn: if release_only {
                    None
                } else {
                    Some(clone_element)
                },
                drop_fn: Some(release_element),
                release_start: None,
                code_owner: ptr::null(),
                managed: ptr::null(),
            }
        }

        fn check_history(plain: bool, release_only: bool, steps: Vec<(bool, Op)>) {
            RELEASES.with_borrow_mut(Vec::clear);
            let layout = descriptor(plain, release_only);
            // SAFETY: every source, destination and borrowed slot matches the
            // descriptor. Guards own all vector handles, including on unwind.
            unsafe {
                let mut vectors: [VecDropGuard; 2] = std::array::from_fn(|_| {
                    VecDropGuard(hew_vec_new_with_elem_layout(&raw const layout))
                });
                let mut model = [Vec::new(), Vec::new()];
                let mut expected_tickets = 0;
                for (side, op) in steps {
                    let side = usize::from(side);
                    let mut vector = vectors[side].0;
                    let values = &mut model[side];
                    let prior_len = values.len();
                    let prior = vector;
                    match op {
                        Op::Set(..) if values.is_empty() => {}
                        Op::Push(value, copy) | Op::Set(_, value, copy) => {
                            let mut source = Element {
                                ticket: issue_ticket(),
                                value,
                            };
                            let input = (&raw const source).cast();
                            let copy = copy && !release_only;
                            expected_tickets += 1 + usize::from(copy);
                            if let Op::Set(index, _, _) = op {
                                let index = usize::from(index) % values.len();
                                values[index] = value;
                                let index = i64::try_from(index).unwrap();
                                if copy {
                                    hew_vec_set_owned(&raw mut vector, index, input);
                                } else {
                                    hew_vec_set_owned_move(&raw mut vector, index, input);
                                }
                            } else {
                                values.push(value);
                                if copy {
                                    hew_vec_push_owned(&raw mut vector, input);
                                } else {
                                    hew_vec_push_owned_move(&raw mut vector, input);
                                }
                            }
                            if copy {
                                release_element((&raw mut source).cast());
                            }
                        }
                        Op::Pop | Op::Remove(_) if !values.is_empty() => {
                            let mut out = Element {
                                ticket: usize::MAX,
                                value: 0,
                            };
                            let result = (&raw mut out).cast();
                            let expected = if let Op::Remove(index) = op {
                                let index = usize::from(index) % values.len();
                                assert_eq!(
                                    hew_vec_remove_at_owned(
                                        &raw mut vector,
                                        i64::try_from(index).unwrap(),
                                        result
                                    ),
                                    1
                                );
                                values.remove(index)
                            } else {
                                assert_eq!(hew_vec_pop_owned(&raw mut vector, result), 1);
                                values.pop().unwrap()
                            };
                            assert_eq!(out.value, expected);
                            release_element(result);
                        }
                        Op::Clone if !release_only => {
                            vectors[1 - side] = VecDropGuard(hew_vec_clone_owned(vector));
                            model[1 - side] = values.clone();
                        }
                        Op::Truncate(index) => {
                            let len = usize::from(index) % (values.len() + 1);
                            release_walker::hew_release_sync(hew_vec_truncate_release(
                                &raw mut vector,
                                i64::try_from(len).unwrap(),
                            ));
                            values.truncate(len);
                        }
                        Op::Clear => {
                            hew_vec_clear(&raw mut vector);
                            values.clear();
                        }
                        Op::Pop | Op::Remove(_) | Op::Clone => {}
                    }
                    if vector != prior {
                        expected_tickets += match op {
                            Op::Clear | Op::Truncate(_) => model[side].len(),
                            _ => prior_len,
                        };
                        vectors[side].0 = vector;
                    }
                    check_owners(&vectors, &model, expected_tickets);
                }
                drop(vectors);
                check_owners(&[], &[], expected_tickets);
            }
        }

        proptest! {
            #![proptest_config(ProptestConfig::with_cases(if cfg!(miri) { 8 } else { 64 }))]
            #[test]
            fn descriptor_owners_are_released_exactly_once(
                plain in any::<bool>(),
                release_only in any::<bool>(),
                steps in prop::collection::vec((any::<bool>(), operation()), 1..64),
            ) {
                check_history(plain, release_only, steps);
            }
        }
    }

    #[test]
    fn plain_set_accepts_an_element_alias() {
        let layout = HewValueLayout {
            code_owner: core::ptr::null(),
            managed: core::ptr::null(),
            size: size_of::<i64>(),
            align: align_of::<i64>(),
            ownership_kind: HewTypeOwnershipKind::Plain,
            release_flags: 0,
            clone_fn: None,
            drop_fn: None,
            release_start: None,
        };
        // SAFETY: each source names an initialized i64. Replacement must keep
        // its input valid even when detachment changes the buffer address.
        unsafe {
            let mut vector = hew_vec_new_with_elem_layout(&raw const layout);
            for value in [11_i64, 22] {
                hew_vec_push_owned(&raw mut vector, (&raw const value).cast());
            }
            let snapshot = hew_vec_clone_owned(vector);
            let second = hew_vec_get_owned(vector, 1);
            hew_vec_set_owned(&raw mut vector, 0, second);
            let first = hew_vec_get_owned(vector, 0);
            assert_eq!(*first.cast::<i64>(), 22);
            hew_vec_set_owned(&raw mut vector, 0, first);
            assert_eq!(*hew_vec_get_owned(vector, 0).cast::<i64>(), 22);
            assert_eq!(*hew_vec_get_owned(vector, 1).cast::<i64>(), 22);
            assert_eq!(*hew_vec_get_owned(snapshot, 0).cast::<i64>(), 11);
            assert_eq!(*hew_vec_get_owned(snapshot, 1).cast::<i64>(), 22);
            hew_vec_free_owned(snapshot);
            hew_vec_free_owned(vector);
        }
    }

    #[test]
    fn open_slot_restores_the_tail_after_front_removal() {
        let layout = plain_i64_layout();
        // SAFETY: the layout matches every input and output. No other owner
        // accesses the vector between each open and its matching refill.
        unsafe {
            let mut vector = hew_vec_new_with_elem_layout(&raw const layout);
            for value in [1_i64, 2, 3, 4] {
                hew_vec_push_owned(&raw mut vector, (&raw const value).cast());
            }
            let mut value = 0_i64;
            assert_eq!(
                hew_vec_remove_at_owned(&raw mut vector, 0, (&raw mut value).cast()),
                1
            );
            for index in [1, 0, 2] {
                hew_vec_open_slot(vector, index, (&raw mut value).cast());
                assert_eq!(value, index + 2);
                value *= 10;
                hew_vec_refill_slot(vector, index, (&raw const value).cast());
            }
            assert_eq!([0, 1, 2].map(|i| read_i64(vector, i)), [20, 30, 40]);
            hew_vec_free_owned(vector);
        }
    }

    #[test]
    fn plain_truncate_releases_without_element_cursors() {
        let layout = HewValueLayout {
            size: size_of::<i64>(),
            align: align_of::<i64>(),
            ownership_kind: HewTypeOwnershipKind::Plain,
            release_flags: 0,
            clone_fn: None,
            drop_fn: None,
            release_start: None,
            code_owner: ptr::null(),
            managed: core::ptr::null(),
        };
        // SAFETY: initialized i64 values match the plain descriptor.
        unsafe {
            let mut vector = hew_vec_new_with_elem_layout(&raw const layout);
            for value in [11_i64, 22, 33] {
                hew_vec_push_owned(&raw mut vector, (&raw const value).cast());
            }
            let capacity = (*vector).cap;

            assert!(hew_vec_truncate_release(&raw mut vector, 1).is_null());
            assert_eq!((*vector).len, 1);
            assert_eq!((*vector).cap, capacity);
            assert_eq!(*hew_vec_get_owned(vector, 0).cast::<i64>(), 11);

            assert!(hew_vec_clear_release(&raw mut vector).is_null());
            assert_eq!((*vector).len, 0);
            assert_eq!((*vector).cap, capacity);
            hew_vec_free_owned(vector);
        }
    }

    fn plain_i64_layout() -> HewValueLayout {
        HewValueLayout {
            size: size_of::<i64>(),
            align: align_of::<i64>(),
            ownership_kind: HewTypeOwnershipKind::Plain,
            release_flags: 0,
            clone_fn: None,
            drop_fn: None,
            release_start: None,
            code_owner: ptr::null(),
            managed: ptr::null(),
        }
    }

    /// # Safety
    /// `v` is a live plain `i64` vector and `index` is in bounds.
    unsafe fn read_i64(v: *const HewVec, index: i64) -> i64 {
        // SAFETY: forwarded caller contract.
        unsafe { *hew_vec_get_owned(v, index).cast::<i64>() }
    }

    #[test]
    fn plain_snapshot_survives_each_buffer_mutation() {
        let layout = plain_i64_layout();
        // SAFETY: every operation receives a separately owned i64 vector;
        // borrowed source pointers are used only by the immediately following call.
        unsafe {
            let mut saved = hew_vec_new_with_elem_layout(&raw const layout);
            for value in [99_i64, 30, 10, 20] {
                hew_vec_push_owned(&raw mut saved, (&raw const value).cast());
            }
            // Leave a consumed prefix so every mutation starts past `front`.
            let mut out = 0_i64;
            assert_eq!(
                hew_vec_remove_at_owned(&raw mut saved, 0, (&raw mut out).cast()),
                1
            );
            assert_eq!(out, 99);
            let ninety_nine = 99_i64;
            let ninety_nine = (&raw const ninety_nine).cast();
            for operation in 0..9 {
                let mut value = hew_vec_clone_owned(saved);
                match operation {
                    0 => hew_vec_set_owned(&raw mut value, 0, ninety_nine),
                    1 => hew_vec_push_owned(&raw mut value, ninety_nine),
                    2 => {
                        assert_eq!(
                            hew_vec_remove_at_owned(&raw mut value, 0, (&raw mut out).cast()),
                            1
                        );
                    }
                    3 => hew_vec_swap(&raw mut value, 0, 2),
                    4 => try_append(&raw mut value, saved).unwrap(),
                    5 => {
                        assert_eq!(hew_vec_pop_owned(&raw mut value, (&raw mut out).cast()), 1);
                        assert_eq!(out, 20);
                        hew_vec_push_owned(&raw mut value, ninety_nine);
                    }
                    6 => {
                        hew_vec_clear(&raw mut value);
                        hew_vec_push_owned(&raw mut value, ninety_nine);
                    }
                    7 => {
                        crate::random::hew_random_seed(42);
                        crate::random::hew_random_shuffle_i64(&raw mut value);
                        assert_eq!(read_i64(value, 0), 10);
                    }
                    8 => {
                        let first = hew_vec_get_owned(value, 0);
                        hew_vec_push_owned(&raw mut value, first);
                        assert_eq!(read_i64(value, 3), 30);
                    }
                    _ => unreachable!(),
                }
                assert_eq!(hew_vec_len(saved), 3, "mutation {operation}");
                for (index, expected) in (0_i64..).zip([30, 10, 20]) {
                    assert_eq!(read_i64(saved, index), expected, "mutation {operation}");
                }
                hew_vec_free_owned(value);
            }
            hew_vec_free_owned(saved);
        }
    }

    #[test]
    fn borrowed_inputs_survive_every_backing_state() {
        let layout = plain_i64_layout();
        // SAFETY: each source is an initialized element or local that outlives
        // the immediately following call, and every handle is released once.
        unsafe {
            for (filled, removed) in
                (1..=if cfg!(miri) { 5 } else { 9_i64 }).flat_map(|n| (0..n).map(move |r| (n, r)))
            {
                for (source, target) in
                    (0..filled - removed).flat_map(|i| (0..=filled - removed).map(move |j| (i, j)))
                {
                    for (shared, outside) in
                        [(false, false), (true, false), (false, true), (true, true)]
                    {
                        let mut vector = hew_vec_new_with_elem_layout(&raw const layout);
                        for value in 0..filled {
                            hew_vec_push_owned(&raw mut vector, (&raw const value).cast());
                        }
                        let mut out = 0_i64;
                        for _ in 0..removed {
                            hew_vec_remove_at_owned(&raw mut vector, 0, (&raw mut out).cast());
                        }
                        let mut expected: Vec<i64> = (removed..filled).collect();
                        let before = expected.clone();
                        let alias = if shared {
                            hew_vec_clone_owned(vector)
                        } else {
                            ptr::null_mut()
                        };
                        let local = 77_i64;
                        let (input, value) = if outside {
                            ((&raw const local).cast(), local)
                        } else {
                            (
                                hew_vec_get_owned(vector, source).cast(),
                                expected[usize::try_from(source).unwrap()],
                            )
                        };
                        // One past the last index pushes; the rest replace.
                        if target == filled - removed {
                            hew_vec_push_owned(&raw mut vector, input);
                            expected.push(value);
                        } else {
                            hew_vec_set_owned(&raw mut vector, target, input);
                            expected[usize::try_from(target).unwrap()] = value;
                        }
                        let read = |v: *const HewVec| -> Vec<i64> {
                            (0..hew_vec_len(v.cast_mut()))
                                .map(|i| read_i64(v, i))
                                .collect()
                        };
                        assert_eq!(read(vector), expected);
                        assert!((*vector).front + (*vector).len <= (*vector).cap);
                        if shared {
                            assert_eq!(read(alias), before);
                            hew_vec_free_owned(alias);
                        }
                        hew_vec_free_owned(vector);
                    }
                }
            }
        }
    }

    #[test]
    fn shared_plain_removal_detaches_before_changing_the_live_range() {
        let layout = plain_i64_layout();
        // SAFETY: every header owns a reference to a valid i64 buffer; only
        // mutating the remaining elements requires a private backing.
        unsafe {
            let mut original = hew_vec_new_with_elem_layout(&raw const layout);
            for value in [10_i64, 20, 30, 40] {
                hew_vec_push_owned(&raw mut original, (&raw const value).cast());
            }
            let mut cursor = hew_vec_clone_owned(original);
            let backing = buffer_start(original);
            let mut out = 0_i64;
            assert_eq!(
                hew_vec_remove_at_owned(&raw mut cursor, 0, (&raw mut out).cast()),
                1
            );
            assert_eq!(out, 10);
            assert_ne!(buffer_start(cursor), backing);
            assert_eq!(hew_vec_pop_owned(&raw mut cursor, (&raw mut out).cast()), 1);
            assert_eq!(out, 40);
            assert_eq!(read_i64(original, 0), 10);
            assert_eq!(read_i64(original, 3), 40);
            let ninety_nine = 99_i64;
            hew_vec_set_owned(&raw mut cursor, 0, (&raw const ninety_nine).cast());
            assert_ne!(buffer_start(cursor), backing);
            assert_eq!(read_i64(original, 1), 20);
            assert_eq!(read_i64(cursor, 0), 99);
            assert_eq!(read_i64(cursor, 1), 30);
            hew_vec_free_owned(original);
            hew_vec_free_owned(cursor);
        }
    }

    /// set-move drops the old element exactly once and MOVES the new one in
    /// WITHOUT a clone: the source temp's heap transfers into the slot, so the
    /// caller must NOT free the source (it is dead after the move). The moved-in
    /// element is freed exactly once by `hew_vec_free_owned`. Using
    /// `hew_vec_set_owned` for an unbound temp would leak the source.
    #[test]
    fn set_move_drops_old_once_and_moves_new_without_clone() {
        let _guard = reset_counters();
        // SAFETY: owned ops use a valid descriptor.
        unsafe {
            let layout = owned_layout();
            let mut v = hew_vec_new_with_elem_layout(&raw const layout);
            let s0 = make_source(1);
            hew_vec_push_owned(&raw mut v, (&raw const s0).cast());
            free_source(s0);
            // 1 element live (the vec's cloned copy).
            assert_eq!(live_allocations(), 1);

            let clones_before = CLONE_CALLS.load(Ordering::SeqCst);
            // The source temp owning a fresh heap box (2 live: vec copy + source).
            let s1 = make_source(99);
            assert_eq!(live_allocations(), 2);

            hew_vec_set_owned_move(&raw mut v, 0, (&raw const s1).cast());
            assert_eq!(
                DROP_CALLS.load(Ordering::SeqCst),
                1,
                "old element dropped exactly once (overwrite-drop preserved)"
            );
            assert_eq!(
                CLONE_CALLS.load(Ordering::SeqCst),
                clones_before,
                "move-in must NOT clone the new element"
            );
            // The old vec copy was freed; s1's heap moved into the slot — no new
            // allocation, no source to free. Exactly one live element (the slot).
            assert_eq!(
                live_allocations(),
                1,
                "move transferred the single owner; nothing leaked, nothing cloned"
            );
            // The caller MUST NOT free s1 — its heap is now owned by the vec.

            let borrowed = hew_vec_get_owned(v, 0).cast::<OwnedElem>();
            assert_eq!(*(*borrowed).payload, 99, "set-move replaced the value");

            hew_vec_free_owned(v);
            assert_eq!(
                DROP_CALLS.load(Ordering::SeqCst),
                2,
                "free drops the moved-in element (old + moved-in = 2 drops total)"
            );
            assert_eq!(
                live_allocations(),
                0,
                "no leak, no double-free after set-move + free"
            );
        }
    }

    #[test]
    fn moved_prefix_is_excluded_from_clone_growth_and_cleanup() {
        let _guard = reset_counters();
        // SAFETY: every input transfers a distinct heap owner through the
        // matching descriptor; the removed owner is released separately.
        unsafe {
            let layout = owned_layout();
            let mut value = hew_vec_new_with_elem_layout(&raw const layout);
            for id in 0..4 {
                let item = make_source(id);
                hew_vec_push_owned_move(&raw mut value, (&raw const item).cast());
            }
            let mut removed = OwnedElem {
                payload: ptr::null_mut(),
            };
            assert_eq!(
                hew_vec_remove_at_owned(&raw mut value, 0, (&raw mut removed).cast()),
                1
            );
            assert_eq!(*removed.payload, 0);
            assert_eq!(CLONE_CALLS.load(Ordering::SeqCst), 0);
            let copied = hew_vec_clone_owned(value);
            assert_eq!(CLONE_CALLS.load(Ordering::SeqCst), 0);
            for id in 4..10 {
                let item = make_source(id);
                hew_vec_push_owned_move(&raw mut value, (&raw const item).cast());
            }
            assert_eq!(CLONE_CALLS.load(Ordering::SeqCst), 3);
            assert_eq!(
                *(*hew_vec_get_owned(copied, 0).cast::<OwnedElem>()).payload,
                1
            );
            assert_eq!(
                *(*hew_vec_get_owned(value, 8).cast::<OwnedElem>()).payload,
                9
            );
            hew_vec_clear(&raw mut value);
            assert_eq!(DROP_CALLS.load(Ordering::SeqCst), 9);
            hew_vec_free_owned(value);
            hew_vec_free_owned(copied);
            free_source(removed);
            assert_eq!(DROP_CALLS.load(Ordering::SeqCst), 12);
            assert_eq!(live_allocations(), 0);
        }
    }

    /// A release-only descriptor is constructible, but clone fails closed when
    /// its semantic clone thunk is unavailable.
    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    #[cfg_attr(
        miri,
        ignore = "spawns a subprocess to observe the trap exit; Miri cannot posix_spawn"
    )]
    fn clone_rejects_missing_clone_thunk_aborts() {
        let status = std::process::Command::new(std::env::current_exe().unwrap())
            .args([
                "--exact",
                "vec::vec_owned_tests::_helper_constructor_missing_clone_thunk",
            ])
            .env("RUST_TEST_THREADS", "1")
            .env("HEW_DEATH_TEST", "_helper_constructor_missing_clone_thunk")
            .output()
            .unwrap();
        assert!(
            !status.status.success(),
            "owned clone with no clone thunk must terminate abnormally"
        );
        let stderr = String::from_utf8_lossy(&status.stderr);
        assert!(
            stderr.contains("missing the clone thunk"),
            "must report the fail-closed clone-thunk diagnostic; got: {stderr}"
        );
    }

    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    fn _helper_constructor_missing_clone_thunk() {
        if std::env::var("HEW_DEATH_TEST")
            .map_or(true, |v| v != "_helper_constructor_missing_clone_thunk")
        {
            return;
        }
        let layout = HewValueLayout {
            code_owner: core::ptr::null(),
            managed: core::ptr::null(),
            release_start: None,
            size: core::mem::size_of::<OwnedElem>(),
            align: core::mem::align_of::<OwnedElem>(),
            ownership_kind: HewTypeOwnershipKind::LayoutManaged,
            release_flags: 0,
            clone_fn: None,
            drop_fn: Some(drop_thunk),
        };
        // SAFETY: the release-only descriptor is valid; clone must fail closed.
        unsafe {
            let v = hew_vec_new_with_elem_layout(&raw const layout);
            let _ = hew_vec_clone_owned(v);
        }
    }

    /// Owned operations reject size-only vectors even when the raw element
    /// size matches: releasing owned elements requires a descriptor.
    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    #[cfg_attr(
        miri,
        ignore = "spawns a subprocess to observe the trap exit; Miri cannot posix_spawn"
    )]
    fn owned_op_rejects_missing_descriptor_aborts() {
        let status = std::process::Command::new(std::env::current_exe().unwrap())
            .args([
                "--exact",
                "vec::vec_owned_tests::_helper_owned_op_missing_descriptor",
            ])
            .env("RUST_TEST_THREADS", "1")
            .env("HEW_DEATH_TEST", "_helper_owned_op_missing_descriptor")
            .output()
            .unwrap();
        assert!(
            !status.status.success(),
            "owned op on a descriptor-less vec must terminate abnormally"
        );
        let stderr = String::from_utf8_lossy(&status.stderr);
        assert!(
            stderr.contains("requires an element layout descriptor"),
            "must report the fail-closed missing-descriptor diagnostic; got: {stderr}"
        );
    }

    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    fn _helper_owned_op_missing_descriptor() {
        if std::env::var("HEW_DEATH_TEST")
            .map_or(true, |v| v != "_helper_owned_op_missing_descriptor")
        {
            return;
        }
        // SAFETY: the fail-closed abort is the expected outcome.
        unsafe {
            let mut v =
                hew_vec_new_with_elem_size(core::mem::size_of::<OwnedElem>().try_into().unwrap());
            let s0 = OwnedElem {
                payload: core::ptr::null_mut(),
            };
            hew_vec_push_owned(&raw mut v, (&raw const s0).cast());
        }
    }

    #[test]
    fn null_guards_and_set_installs_before_drop() {
        use std::sync::atomic::{AtomicI64, AtomicUsize, Ordering};

        static OBSERVED_DURING_DROP: AtomicI64 = AtomicI64::new(0);
        static LIVE_VEC: std::sync::atomic::AtomicPtr<HewVec> =
            std::sync::atomic::AtomicPtr::new(core::ptr::null_mut());

        unsafe extern "C-unwind" fn drop_ptr_checks_live_slot(slot: *mut c_void) {
            // SAFETY: slot holds an owned *mut i64 box removed from LIVE_VEC before drop.
            unsafe {
                let old_ptr = slot.cast::<*mut i64>().read();
                let _ = Box::from_raw(old_ptr);
                let vec_ptr = LIVE_VEC.load(Ordering::SeqCst);
                if !vec_ptr.is_null() {
                    let live_replacement = hew_vec_get_owned(vec_ptr, 0).cast::<*mut i64>().read();
                    OBSERVED_DURING_DROP.store(*live_replacement, Ordering::SeqCst);
                }
            }
        }

        // SAFETY: exercises C ABI null guards and set replacement-before-drop order.
        unsafe {
            hew_vec_make_unique(core::ptr::null_mut());
            hew_vec_push_i32(core::ptr::null_mut(), 7);
            hew_vec_push_str(core::ptr::null_mut(), core::ptr::null());
            assert!(hew_vec_get_str(core::ptr::null_mut(), 0).is_null());
            assert_eq!(hew_vec_len(core::ptr::null_mut()), 0);
            assert_ne!(
                hew_vec_push_managed(
                    core::ptr::null_mut(),
                    core::ptr::null(),
                    0,
                    core::ptr::null()
                ),
                0
            );
            assert_ne!(
                hew_vec_make_unique_managed(core::ptr::null_mut(), core::ptr::null()),
                0
            );
            assert_ne!(
                hew_vec_append_managed(core::ptr::null_mut(), core::ptr::null(), core::ptr::null()),
                0
            );
            let mut status = 0_i32;
            let mut dummy_out = 0_u64;
            assert!(!hew_vec_get_clone_managed(
                core::ptr::null(),
                0,
                (&raw mut dummy_out).cast(),
                core::ptr::null(),
                &raw mut status
            ));
            assert!(!hew_vec_get_clone_managed(
                core::ptr::null(),
                0,
                core::ptr::null_mut(),
                core::ptr::null(),
                core::ptr::null_mut()
            ));

            let layout = HewValueLayout {
                code_owner: core::ptr::null(),
                managed: core::ptr::null(),
                release_start: None,
                size: core::mem::size_of::<*mut i64>(),
                align: core::mem::align_of::<*mut i64>(),
                ownership_kind: HewTypeOwnershipKind::LayoutManaged,
                release_flags: 0,
                clone_fn: None,
                drop_fn: Some(drop_ptr_checks_live_slot),
            };
            let mut v = hew_vec_new_with_elem_layout(&raw const layout);
            let first = Box::into_raw(Box::new(111_i64));
            let second = Box::into_raw(Box::new(222_i64));
            hew_vec_push_owned_move(&raw mut v, (&raw const first).cast());
            LIVE_VEC.store(v, Ordering::SeqCst);
            OBSERVED_DURING_DROP.store(0, Ordering::SeqCst);
            hew_vec_set_owned_move(&raw mut v, 0, (&raw const second).cast());
            assert_eq!(OBSERVED_DURING_DROP.load(Ordering::SeqCst), 222);
            LIVE_VEC.store(core::ptr::null_mut(), Ordering::SeqCst);
            hew_vec_free(v);
            let _ = AtomicUsize::new(0);
        }
    }

    #[test]
    fn zst_plain_managed_vec_accepts_null_data_while_callback_zst_rejects() {
        unsafe extern "C-unwind" fn noop_drop(_slot: *mut c_void) {}
        static DROP_ZST_MANAGED: hew_cabi::managed::HewManagedValueDescriptor =
            hew_cabi::managed::HewManagedValueDescriptor {
                slot_bytes: 0,
                visit: None,
            };
        static DROP_ZST_LAYOUT: HewValueLayout = HewValueLayout {
            size: 0,
            align: 1,
            ownership_kind: HewTypeOwnershipKind::LayoutManaged,
            release_flags: 0,
            clone_fn: None,
            drop_fn: Some(noop_drop),
            release_start: None,
            code_owner: core::ptr::null(),
            managed: &raw const DROP_ZST_MANAGED,
        };

        // SAFETY: exercises plain ZST null data acceptance vs callback ZST refusal.
        unsafe {
            let mut v_unit = hew_vec_new_with_elem_layout(
                &raw const crate::layout_intrinsics::hew_layout_val_unit,
            );
            assert_eq!(
                hew_vec_push_managed(&raw mut v_unit, core::ptr::null(), 0, core::ptr::null()),
                0
            );
            assert_eq!(hew_vec_len(v_unit), 1);
            let mut cleanup = core::ptr::null_mut();
            assert_eq!(
                super::managed::hew_vec_set_managed(
                    &raw mut v_unit,
                    0,
                    core::ptr::null(),
                    0,
                    core::ptr::null(),
                    &raw mut cleanup,
                ),
                0
            );
            release_walker::hew_release_sync(cleanup);
            hew_vec_free_owned(v_unit);

            let mut v_drop = hew_vec_new_with_elem_layout(&raw const DROP_ZST_LAYOUT);
            assert_eq!(
                hew_vec_push_managed(&raw mut v_drop, core::ptr::null(), 0, core::ptr::null()),
                hew_cabi::managed::UNDESCRIBED
            );
            assert_eq!(
                super::managed::hew_vec_set_managed(
                    &raw mut v_drop,
                    0,
                    core::ptr::null(),
                    0,
                    core::ptr::null(),
                    &raw mut cleanup,
                ),
                hew_cabi::managed::UNDESCRIBED
            );
            hew_vec_free_owned(v_drop);
        }
    }

    #[cfg(not(target_arch = "wasm32"))]
    static RESUMABLE_TEST_POLLS: AtomicUsize = AtomicUsize::new(0);

    #[cfg(not(target_arch = "wasm32"))]
    fn resumable_test_layout() -> &'static HewValueLayout {
        #[repr(C)]
        struct CleanupFrame {
            resume: Option<unsafe extern "C-unwind" fn(*mut c_void)>,
            destroy: Option<unsafe extern "C-unwind" fn(*mut c_void)>,
            owner: OwnedElem,
            state: *mut crate::coro_state::HewCoroState,
        }

        unsafe extern "C-unwind" fn resume_cleanup(frame: *mut c_void) {
            // SAFETY: frame came from `hew_cont_frame_alloc` and owns `owner`.
            unsafe {
                let frame = &mut *frame.cast::<CleanupFrame>();
                RESUMABLE_TEST_POLLS.fetch_add(1, Ordering::SeqCst);
                drop_thunk((&raw mut frame.owner).cast());
                crate::coro_state::hew_coro_state_finish(frame.state, 0);
                frame.resume = None;
            }
        }

        unsafe extern "C-unwind" fn destroy_cleanup(frame: *mut c_void) {
            // SAFETY: frame completed `resume_cleanup` and is freed once.
            unsafe {
                assert!((*frame.cast::<CleanupFrame>()).resume.is_none());
                crate::cont::hew_cont_frame_free(frame);
            }
        }

        unsafe extern "C" fn start_cleanup(
            slot: *mut c_void,
            _fault: *mut *mut c_void,
            state: *mut c_void,
        ) -> *mut c_void {
            // SAFETY: `slot` transfers one initialized `OwnedElem`; `state` stays live.
            unsafe {
                let owner = ptr::replace(
                    slot.cast::<OwnedElem>(),
                    OwnedElem {
                        payload: ptr::null_mut(),
                    },
                );
                let frame = crate::cont::hew_cont_frame_alloc(size_of::<CleanupFrame>() as u64)
                    .cast::<CleanupFrame>();
                frame.write(CleanupFrame {
                    resume: Some(resume_cleanup),
                    destroy: Some(destroy_cleanup),
                    owner,
                    state: state.cast(),
                });
                let waker = crate::coro_state::hew_coro_state_waker(state.cast());
                ((*waker).wake)((*waker).context);
                frame.cast()
            }
        }

        static RESUMABLE_LAYOUT: HewValueLayout = HewValueLayout {
            code_owner: ptr::null(),
            managed: ptr::null(),
            size: size_of::<OwnedElem>(),
            align: align_of::<OwnedElem>(),
            ownership_kind: HewTypeOwnershipKind::LayoutManaged,
            release_flags: 0,
            clone_fn: None,
            drop_fn: None,
            release_start: Some(start_cleanup),
        };
        &RESUMABLE_LAYOUT
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn moved_value_guard_drop_with_resumable_destructor_runs_fallback() {
        let _guard = reset_counters();
        RESUMABLE_TEST_POLLS.store(0, Ordering::SeqCst);

        let layout = *resumable_test_layout();
        let mut actor = crate::test_actor::stub_actor();
        let mut ctx = crate::execution_context::HewExecutionContext {
            actor: &raw mut actor,
            actor_id: actor.id,
            flags: crate::execution_context::HEW_CTX_FLAG_UNWIND_BOUNDARY_INSTALLED,
            ..crate::execution_context::HewExecutionContext::default()
        };
        let previous = crate::execution_context::set_current_context(&raw mut ctx);

        // `replacement` is initialized for `layout`; simulated unwind drops
        // `MovedValueGuard` cleanly via `release_abandoned_value`.
        let unwound = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            let replacement = make_source(33);
            let _guard = MovedValueGuard {
                ptr: (&raw const replacement).cast(),
                layout,
                armed: true,
            };
            panic!("simulated unwind before installation");
        }));
        let _ = crate::execution_context::set_current_context(previous);

        assert!(unwound.is_err());
        assert_eq!(RESUMABLE_TEST_POLLS.load(Ordering::SeqCst), 1);
        assert_eq!(DROP_CALLS.load(Ordering::SeqCst), 1);
        assert_eq!(live_allocations(), 0);
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn oob_set_move_release_with_resumable_destructor_unwinds_and_releases_fallback() {
        let _guard = reset_counters();
        RESUMABLE_TEST_POLLS.store(0, Ordering::SeqCst);

        let layout = resumable_test_layout();
        let mut actor = crate::test_actor::stub_actor();
        let mut ctx = crate::execution_context::HewExecutionContext {
            actor: &raw mut actor,
            actor_id: actor.id,
            flags: crate::execution_context::HEW_CTX_FLAG_UNWIND_BOUNDARY_INSTALLED,
            ..crate::execution_context::HewExecutionContext::default()
        };
        let previous = crate::execution_context::set_current_context(&raw mut ctx);

        // SAFETY: `v` uses `resumable_test_layout()`; OOB unwinds `HewPanic` inside the
        // installed execution context and drops `MovedValueGuard` through `release_abandoned_value`.
        let unwound = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| unsafe {
            let mut v = hew_vec_new_with_elem_layout(layout);
            let _vec_guard = VecDropGuard(v);
            let replacement = make_source(55);
            let _ = hew_vec_set_owned_move_release(&raw mut v, 0, (&raw const replacement).cast());
        }));
        let _ = crate::execution_context::set_current_context(previous);

        let payload = unwound.expect_err("OOB set must unwind with HewPanic");
        assert_eq!(
            payload
                .downcast_ref::<crate::actor::HewPanic>()
                .map(|p| p.code),
            Some(HEW_TRAP_INDEX_OUT_OF_BOUNDS)
        );
        assert_eq!(
            actor.error_code.load(Ordering::Acquire),
            HEW_TRAP_INDEX_OUT_OF_BOUNDS
        );
        assert_eq!(RESUMABLE_TEST_POLLS.load(Ordering::SeqCst), 1);
        assert_eq!(
            DROP_CALLS.load(Ordering::SeqCst),
            1,
            "resumable destructor must release the moved replacement once on OOB unwind"
        );
        assert_eq!(
            live_allocations(),
            0,
            "moved replacement payload must not leak on OOB unwind"
        );
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn supervised_actor_oob_set_move_release_with_resumable_destructor_cleans_up_and_restarts() {
        use crate::supervisor::test_tree::{child_constructor, role, spawn_tree};
        use crate::supervisor::{RESTART_PERMANENT, ROLE_KIND_ACTOR, STRATEGY_ONE_FOR_ONE};
        unsafe extern "C-unwind" fn oob_child_dispatch(
            _ctx: *mut crate::execution_context::HewExecutionContext,
            _state: *mut c_void,
            _msg_type: i32,
            _data: *mut c_void,
            _data_size: usize,
            _borrow_mode: i32,
        ) -> *mut c_void {
            // SAFETY: triggers an OOB `hew_vec_set_owned_move_release` with a resumable layout.
            unsafe {
                let mut v = hew_vec_new_with_elem_layout(resumable_test_layout());
                let _vec_guard = VecDropGuard(v);
                let replacement = make_source(77);
                let _ =
                    hew_vec_set_owned_move_release(&raw mut v, 5, (&raw const replacement).cast());
            }
            ptr::null_mut()
        }

        let scheduler = crate::scheduler::NoWorkerSchedulerForTest::install();
        let _guard = reset_counters();
        RESUMABLE_TEST_POLLS.store(0, Ordering::SeqCst);

        child_constructor!(
            spawn_oob,
            crate::actor::hew_actor_spawn(ptr::null_mut(), 0, Some(oob_child_dispatch))
        );
        // SAFETY: the test owns the tree until `hew_supervisor_stop`.
        unsafe {
            let sup = spawn_tree(
                STRATEGY_ONE_FOR_ONE,
                3,
                &[role(ROLE_KIND_ACTOR, RESTART_PERMANENT, 0, spawn_oob)],
            );
            let child = crate::supervisor::hew_supervisor_child_get(sup, 0).handle;
            assert!(!child.is_null());
            let initial_child_id = (*child).id;
            assert_eq!(
                crate::mailbox::hew_mailbox_send((*child).mailbox.cast(), 1, ptr::null_mut(), 0),
                0
            );
            (*child).actor_state.store(
                crate::internal::types::HewActorState::Runnable as i32,
                Ordering::Release,
            );
            // The handler traps OOB and unwinds. `MovedValueGuard` drives the resumable
            // release to its end before terminal cleanup begins, which frees the
            // child unless something still holds it.
            let held = crate::lifetime::live_actors::pin_actor((*child).local_pid_id)
                .expect("the child is live");
            crate::scheduler::activate_actor_for_test(child);
            assert_eq!(
                (*child).error_code.load(Ordering::Acquire),
                HEW_TRAP_INDEX_OUT_OF_BOUNDS
            );
            drop(held);
            assert_eq!(RESUMABLE_TEST_POLLS.load(Ordering::SeqCst), 1);
            assert_eq!(DROP_CALLS.load(Ordering::SeqCst), 1);
            assert_eq!(live_allocations(), 0);

            // The supervisor's own turn builds the replacement.
            while scheduler.activate_one_global() {}
            let restarted = crate::supervisor::hew_supervisor_child_get(sup, 0).handle;
            assert!(!restarted.is_null());
            assert_ne!((*restarted).id, initial_child_id);
            crate::supervisor::hew_supervisor_stop(sup);
            while scheduler.activate_one_global() {}
        }
    }

    #[test]
    fn flat_leaf_string_and_bytes_vector_release_preserves_budget_and_sharing() {
        use crate::owned_value_budget::{with_value_owner, ValueOwner};
        use hew_cabi::managed::HewManagedValueDescriptor;

        static VEC_MANAGED: HewManagedValueDescriptor = HewManagedValueDescriptor {
            slot_bytes: 8,
            visit: Some(crate::owned_value_budget::visit::hew_managed_visit_vector),
        };
        let vec_layout = HewValueLayout {
            size: core::mem::size_of::<*mut c_void>(),
            align: core::mem::align_of::<*mut c_void>(),
            ownership_kind: HewTypeOwnershipKind::LayoutManaged,
            release_flags: 0,
            clone_fn: None,
            drop_fn: None,
            release_start: None,
            code_owner: ptr::null(),
            managed: &raw const VEC_MANAGED,
        };

        let owner = ValueOwner::new(Some(1024 * 1024));
        with_value_owner(&Some(owner.clone()), || {
            // SAFETY: every vector and element is owned by this test.
            unsafe {
                // 1. Leaf Vec<string>: unique + shared retain/release returns budget to 0.
                let mut kept_text = ptr::null_mut();
                let vec_str = vec_new_str_with_slots(6, |slots| {
                    let texts = ["alpha", "beta", "gamma", "delta", "epsilon", "zeta"];
                    for (slot, text) in slots.iter_mut().zip(texts) {
                        kept_text = hew_cabi::string::string_from_str(text);
                        slot.write(kept_text);
                    }
                });
                assert!(matches!(
                    leaf_vector_kind(vec_str),
                    Some(LeafVecKind::String)
                ));
                let shared = hew_vec_clone(vec_str);
                for value in [vec_str, shared] {
                    owner
                        .acquire_value(&vec_layout, (&raw const value).cast())
                        .unwrap()
                        .commit();
                }
                let live_after_acquire = owner.live_bytes();
                assert!(live_after_acquire > 0);

                // Releasing one owner leaves elements, storage and accounting live.
                assert_eq!((*vec_str).owners.load(Ordering::Acquire), 2);
                hew_vec_free(vec_str);
                assert_eq!((*shared).owners.load(Ordering::Acquire), 1);
                assert_eq!(owner.live_bytes(), live_after_acquire);
                assert_eq!(hew_vec_len(shared), 6);
                assert_eq!(
                    hew_cabi::string::string_as_str(vec_as_str_slice(shared)[5]),
                    "zeta"
                );
                // Releasing the final owner runs the direct leaf loop and refunds every byte.
                let kept_text = hew_cabi::string::string_retain(kept_text);
                hew_array_free_walk(shared);
                assert_eq!(owner.live_bytes(), 0);
                assert_eq!(super::tests::element_refcount(kept_text), 1);
                hew_cabi::string::string_release(kept_text);

                // 2. Leaf Vec<bytes>: unique + shared retain/release returns budget to 0.
                let bytes_layout = &raw const crate::layout_intrinsics::hew_layout_val_bytes;
                let mut vec_bytes = hew_vec_new_with_elem_layout(bytes_layout);
                let mut kept_bytes = ptr::null_mut();
                for payload in [&b"hello"[..], &b"world!"[..], &b""[..], &b"0123456789"[..]] {
                    let triple = crate::bytes::hew_bytes_from_static(
                        payload.as_ptr(),
                        u32::try_from(payload.len()).unwrap(),
                    );
                    hew_vec_push_owned(&raw mut vec_bytes, (&raw const triple).cast());
                    crate::bytes::hew_bytes_drop(kept_bytes);
                    kept_bytes = triple.ptr;
                }
                assert!(matches!(
                    leaf_vector_kind(vec_bytes),
                    Some(LeafVecKind::Bytes)
                ));
                let shared_bytes = hew_vec_clone(vec_bytes);
                for value in [vec_bytes, shared_bytes] {
                    owner
                        .acquire_value(&vec_layout, (&raw const value).cast())
                        .unwrap()
                        .commit();
                }
                let live_bytes = owner.live_bytes();
                assert!(live_bytes > 0);
                hew_vec_free(vec_bytes);
                assert_eq!(owner.live_bytes(), live_bytes);
                assert_eq!(hew_vec_len(shared_bytes), 4);
                hew_array_free_walk(shared_bytes);
                assert_eq!(owner.live_bytes(), 0);
                assert_eq!(crate::bytes::owner_count(kept_bytes), 1);
                crate::bytes::hew_bytes_drop(kept_bytes);
            }
        });
    }

    #[test]
    fn custom_string_descriptor_without_direct_drop_uses_walker() {
        static CUSTOM_DROPS: AtomicUsize = AtomicUsize::new(0);
        unsafe extern "C-unwind" fn custom_drop(slot: *mut c_void) {
            CUSTOM_DROPS.fetch_add(1, Ordering::SeqCst);
            // SAFETY: slot holds an owned managed string handle.
            let value = unsafe { slot.cast::<*mut HewString>().read() };
            // SAFETY: transfers the slot's string owner.
            unsafe { crate::string::hew_string_drop_managed(value) };
        }
        static CUSTOM_STR_LAYOUT: HewValueLayout = HewValueLayout {
            code_owner: ptr::null(),
            managed: ptr::null(),
            release_start: None,
            size: core::mem::size_of::<*mut HewString>(),
            align: core::mem::align_of::<*mut HewString>(),
            ownership_kind: HewTypeOwnershipKind::String,
            release_flags: 0,
            clone_fn: crate::layout_intrinsics::hew_layout_val_string.clone_fn,
            drop_fn: Some(custom_drop),
        };
        CUSTOM_DROPS.store(0, Ordering::SeqCst);
        // SAFETY: vector and pushed string are owned by this test.
        unsafe {
            let mut custom = hew_vec_new_with_elem_layout(&raw const CUSTOM_STR_LAYOUT);
            assert!(leaf_vector_kind(custom).is_none());
            let s = hew_cabi::string::string_from_str("spy");
            hew_vec_push_owned(&raw mut custom, (&raw const s).cast());
            crate::string::hew_string_drop_managed(s);
            hew_vec_free(custom);
        }
        assert_eq!(CUSTOM_DROPS.load(Ordering::SeqCst), 1);
    }

    #[test]
    fn inline_tail_activation_thresholds_and_growth() {
        // 1. i64 (8B, align 8): 4 * 8 = 32 <= 32 -> lazy inline tail reserved.
        let i64_layout = &raw const crate::layout_intrinsics::hew_layout_val_i64;
        // SAFETY: descriptor is static and valid; vector is freed once.
        unsafe {
            let mut v = hew_vec_new_with_elem_layout(i64_layout);
            assert!((*v).data.is_null());
            assert_eq!((*v).cap, 0);
            assert_eq!(inline_tail_bytes(v), 32);
            assert!(!is_inline_buffer(v));

            for n in 1..=4_i64 {
                assert_eq!(
                    hew_vec_push_managed(&raw mut v, (&raw const n).cast(), 0, ptr::null()),
                    0
                );
                assert!(is_inline_buffer(v), "push {n} must stay in inline tail");
                assert_eq!((*v).data, inline_buf_ptr(v));
                assert_eq!((*v).cap, 4);
            }

            // 5th push grows out of the inline tail into an external buffer.
            let fifth = 5_i64;
            assert_eq!(
                hew_vec_push_managed(&raw mut v, (&raw const fifth).cast(), 0, ptr::null()),
                0
            );
            assert!(
                !is_inline_buffer(v),
                "5th push must move to external storage"
            );
            assert_eq!((*v).cap, 8);
            assert_eq!((*v).len, 5);
            for i in 0..5_i64 {
                assert_eq!(hew_vec_get_i64(v, i), i + 1);
            }
            hew_vec_free_owned(v);
        }

        // 2. 16B struct (4 * 16 = 64 > 32): no lazy inline tail.
        let big_layout = HewValueLayout {
            code_owner: ptr::null(),
            managed: ptr::null(),
            release_start: None,
            size: 16,
            align: 8,
            ownership_kind: HewTypeOwnershipKind::Plain,
            release_flags: 0,
            clone_fn: None,
            drop_fn: None,
        };
        // SAFETY: descriptor is live for constructor; vector is freed once.
        unsafe {
            let mut v = hew_vec_new_with_elem_layout(&raw const big_layout);
            assert_eq!(inline_tail_bytes(v), 0);
            let elem = [7u64, 8];
            assert_eq!(
                hew_vec_push_managed(&raw mut v, (&raw const elem).cast(), 0, ptr::null()),
                0
            );
            assert!(!is_inline_buffer(v));
            assert_eq!((*v).cap, 4);
            hew_vec_free_owned(v);
        }

        // 3. Over-aligned element (align 32 > BUF_ALIGN 16): no inline tail.
        let over_aligned_layout = HewValueLayout {
            code_owner: ptr::null(),
            managed: ptr::null(),
            release_start: None,
            size: 32,
            align: 32,
            ownership_kind: HewTypeOwnershipKind::Plain,
            release_flags: 0,
            clone_fn: None,
            drop_fn: None,
        };
        // SAFETY: descriptor is live for constructor; vector is freed once.
        unsafe {
            let mut v = hew_vec_new_with_elem_layout(&raw const over_aligned_layout);
            assert_eq!(inline_tail_bytes(v), 0);
            let elem = [0u8; 32];
            assert_eq!(
                hew_vec_push_managed(&raw mut v, (&raw const elem).cast(), 0, ptr::null()),
                0
            );
            assert!(!is_inline_buffer(v));
            assert_eq!((*v).data as usize % 32, 0);
            hew_vec_free_owned(v);
        }

        // 4. Zero-sized element: no inline tail, never treated as inline.
        let zst_layout = HewValueLayout {
            code_owner: ptr::null(),
            managed: ptr::null(),
            release_start: None,
            size: 0,
            align: 1,
            ownership_kind: HewTypeOwnershipKind::Plain,
            release_flags: 0,
            clone_fn: None,
            drop_fn: None,
        };
        // SAFETY: descriptor is live for constructor; vector is freed once.
        unsafe {
            let mut v = hew_vec_new_with_elem_layout(&raw const zst_layout);
            assert_eq!(inline_tail_bytes(v), 0);
            assert_eq!(
                hew_vec_push_managed(&raw mut v, ptr::null(), 0, ptr::null()),
                0
            );
            assert!(!is_inline_buffer(v));
            assert_eq!((*v).len, 1);
            hew_vec_free_owned(v);
        }
    }

    #[test]
    fn exact_capacity_constructors_inline_threshold() {
        let i64_layout = &raw const crate::layout_intrinsics::hew_layout_val_i64;
        // SAFETY: static descriptor; each allocated vector is freed once.
        unsafe {
            // Exact capacity 8 * 8 = 64B fits inline; 9 * 8 = 72B is external.
            let v_inline = hew_vec_new_with_elem_layout_capacity(i64_layout, 8);
            assert!(is_inline_buffer(v_inline));
            assert_eq!((*v_inline).cap, 8);
            assert_eq!(inline_tail_bytes(v_inline), 64);
            hew_vec_free_owned(v_inline);

            let v_ext = hew_vec_new_with_elem_layout_capacity(i64_layout, 9);
            assert!(!is_inline_buffer(v_ext));
            assert_eq!((*v_ext).cap, 9);
            assert_eq!(inline_tail_bytes(v_ext), 0);
            hew_vec_free_owned(v_ext);

            let v_zero = hew_vec_new_with_elem_layout_capacity(i64_layout, 0);
            assert!((*v_zero).data.is_null());
            assert_eq!(inline_tail_bytes(v_zero), 0);
            hew_vec_free_owned(v_zero);

            // Fallible exact-capacity constructor obeys the same 64B rule.
            let t_inline = hew_vec_try_new_with_elem_layout_capacity(i64_layout, 8);
            assert!(!t_inline.is_null() && is_inline_buffer(t_inline));
            hew_vec_free_owned(t_inline);

            let t_ext = hew_vec_try_new_with_elem_layout_capacity(i64_layout, 9);
            assert!(!t_ext.is_null() && !is_inline_buffer(t_ext));
            assert_eq!(inline_tail_bytes(t_ext), 0);
            hew_vec_free_owned(t_ext);

            // vec_new_str_with_slots (split / lines) uses inline tail up to 64B.
            let s_inline = vec_new_str_with_slots(4, |slots| {
                for slot in slots {
                    slot.write(hew_cabi::string::string_from_str("ok"));
                }
            });
            assert!(is_inline_buffer(s_inline));
            hew_vec_free_owned(s_inline);

            let over_count = EXACT_INLINE_MAX_BYTES / core::mem::size_of::<*mut HewString>() + 1;
            let s_ext = vec_new_str_with_slots(over_count, |slots| {
                for slot in slots {
                    slot.write(ptr::null_mut());
                }
            });
            assert!(!is_inline_buffer(s_ext));
            assert_eq!(inline_tail_bytes(s_ext), 0);
            hew_vec_free_owned(s_ext);

            // Slice and COW detach preserve inline storage for short vectors.
            let mut src = hew_vec_new_with_elem_layout(i64_layout);
            for i in 0..40_i64 {
                hew_vec_push_owned(&raw mut src, (&raw const i).cast());
            }
            let slice_short = hew_vec_slice_range_owned(src, 2, 8); // len 6, cap 8 = 64B
            assert!(is_inline_buffer(slice_short));
            assert_eq!(hew_vec_len(slice_short), 6);
            assert_eq!(hew_vec_get_i64(slice_short, 0), 2);
            assert_eq!(hew_vec_get_i64(slice_short, 5), 7);

            // Share the inline slice, then mutate one handle to trigger COW detach.
            let mut shared = hew_vec_clone_owned(slice_short);
            let extra = 99_i64;
            assert_eq!(
                hew_vec_push_managed(&raw mut shared, (&raw const extra).cast(), 0, ptr::null()),
                0
            );
            assert!(is_inline_buffer(shared));
            assert_ne!(shared, slice_short);
            assert_eq!(hew_vec_len(slice_short), 6);
            assert_eq!(hew_vec_len(shared), 7);
            assert_eq!(hew_vec_get_i64(shared, 6), 99);

            let slice_long = hew_vec_slice_range_owned(src, 0, 40); // cap 64 = 512B
            assert!(!is_inline_buffer(slice_long));

            hew_vec_free_owned(slice_short);
            hew_vec_free_owned(shared);
            hew_vec_free_owned(slice_long);
            hew_vec_free_owned(src);
        }
    }

    #[test]
    fn inline_tail_front_compaction_and_growth_from_front() {
        let i64_layout = &raw const crate::layout_intrinsics::hew_layout_val_i64;
        // SAFETY: static descriptor; vector is freed once.
        unsafe {
            let mut v = hew_vec_new_with_elem_layout(i64_layout);
            for n in [10_i64, 20, 30, 40] {
                assert_eq!(
                    hew_vec_push_managed(&raw mut v, (&raw const n).cast(), 0, ptr::null()),
                    0
                );
            }
            assert!(is_inline_buffer(v));

            // Remove two elements from the front: front == 2, still inline.
            let mut out = 0_i64;
            assert_eq!(
                hew_vec_remove_at_owned(&raw mut v, 0, (&raw mut out).cast()),
                1
            );
            assert_eq!(out, 10);
            assert_eq!(
                hew_vec_remove_at_owned(&raw mut v, 0, (&raw mut out).cast()),
                1
            );
            assert_eq!(out, 20);
            assert_eq!((*v).front, 2);
            assert!(is_inline_buffer(v));

            // Pushing 50 and 60 compacts in place inside the inline tail.
            for n in [50_i64, 60] {
                assert_eq!(
                    hew_vec_push_managed(&raw mut v, (&raw const n).cast(), 0, ptr::null()),
                    0
                );
            }
            assert!(is_inline_buffer(v));
            assert_eq!((*v).front, 0);
            assert_eq!((*v).cap, 4);
            assert_eq!((*v).len, 4);
            assert_eq!(hew_vec_get_i64(v, 0), 30);
            assert_eq!(hew_vec_get_i64(v, 3), 60);

            // Remove one more (front == 1), then push two to force growth out
            // of the inline tail while front > 0.
            assert_eq!(
                hew_vec_remove_at_owned(&raw mut v, 0, (&raw mut out).cast()),
                1
            );
            assert_eq!(out, 30);
            assert_eq!((*v).front, 1);
            assert!(is_inline_buffer(v));

            for n in [70_i64, 80] {
                assert_eq!(
                    hew_vec_push_managed(&raw mut v, (&raw const n).cast(), 0, ptr::null()),
                    0
                );
            }
            assert!(!is_inline_buffer(v));
            assert_eq!((*v).front, 0);
            assert_eq!((*v).cap, 8);
            assert_eq!((*v).len, 5);
            for (i, expected) in [40_i64, 50, 60, 70, 80].into_iter().enumerate() {
                assert_eq!(hew_vec_get_i64(v, i64::try_from(i).unwrap()), expected);
            }
            hew_vec_free_owned(v);
        }
    }

    #[test]
    fn inline_tail_max_heap_accounting_exact() {
        use crate::owned_value_budget::{with_value_owner, ValueOwner};

        let i64_layout = &raw const crate::layout_intrinsics::hew_layout_val_i64;
        let owner = ValueOwner::new(Some(128));
        with_value_owner(&Some(owner.clone()), || {
            // SAFETY: all vectors and handles are owned by this test.
            unsafe {
                let mut v = hew_vec_new_with_elem_layout(i64_layout);
                assert_eq!(
                    owner.live_bytes(),
                    0,
                    "empty vector with inline tail must charge 0 bytes"
                );
                for n in 1..=4_i64 {
                    assert_eq!(
                        hew_vec_push_managed(&raw mut v, (&raw const n).cast(), 0, ptr::null()),
                        0
                    );
                    assert!(is_inline_buffer(v));
                    assert_eq!(owner.live_bytes(), 32);
                }

                // Remove front + compact in place keeps inline identity and 32B charge.
                let mut removed = 0_i64;
                assert_eq!(
                    hew_vec_remove_at_owned(&raw mut v, 0, (&raw mut removed).cast()),
                    1
                );
                let extra = 5_i64;
                assert_eq!(
                    hew_vec_push_managed(&raw mut v, (&raw const extra).cast(), 0, ptr::null()),
                    0
                );
                assert!(is_inline_buffer(v));
                assert_eq!(owner.live_bytes(), 32);

                // 5th live element grows inline (32B) -> external (64B).
                let sixth = 6_i64;
                assert_eq!(
                    hew_vec_push_managed(&raw mut v, (&raw const sixth).cast(), 0, ptr::null()),
                    0
                );
                assert!(!is_inline_buffer(v));
                assert_eq!(owner.live_bytes(), 64);

                hew_vec_free_owned(v);
                assert_eq!(owner.live_bytes(), 0);
            }
        });

        // Tight budget refuses the very first push without activating inline storage.
        let tight = ValueOwner::new(Some(16));
        with_value_owner(&Some(tight.clone()), || {
            // SAFETY: vector is owned by this test and freed once.
            unsafe {
                let mut v = hew_vec_new_with_elem_layout(i64_layout);
                let n = 1_i64;
                assert_eq!(
                    hew_vec_push_managed(&raw mut v, (&raw const n).cast(), 0, ptr::null()),
                    hew_cabi::managed::HEAP_EXCEEDED
                );
                assert_eq!((*v).len, 0);
                assert!((*v).data.is_null());
                assert_eq!(tight.live_bytes(), 0);
                hew_vec_free_owned(v);
                assert_eq!(tight.live_bytes(), 0);
            }
        });
    }

    #[test]
    fn inline_tail_drop_order_inline_shared_and_front() {
        use std::sync::Mutex;

        static DROPS: Mutex<Vec<i64>> = Mutex::new(Vec::new());

        unsafe extern "C" fn clone_id(src: *const c_void, dst: *mut c_void) -> i32 {
            // SAFETY: `src` and `dst` are valid i64 slots.
            unsafe {
                dst.cast::<i64>().write(src.cast::<i64>().read());
            }
            0
        }
        unsafe extern "C-unwind" fn drop_id(slot: *mut c_void) {
            // SAFETY: `slot` holds an initialized i64 element.
            let id = unsafe { slot.cast::<i64>().read() };
            DROPS.lock().unwrap().push(id);
        }

        static DROP_ORDER_LAYOUT: HewValueLayout = HewValueLayout {
            code_owner: ptr::null(),
            managed: ptr::null(),
            release_start: None,
            size: core::mem::size_of::<i64>(),
            align: core::mem::align_of::<i64>(),
            ownership_kind: HewTypeOwnershipKind::LayoutManaged,
            release_flags: 0,
            clone_fn: Some(clone_id),
            drop_fn: Some(drop_id),
        };

        // SAFETY: descriptor is static; vectors are freed once per handle.
        unsafe {
            // (a) Inline-tail Vec drops in exact forward index order.
            DROPS.lock().unwrap().clear();
            let mut v = hew_vec_new_with_elem_layout(&raw const DROP_ORDER_LAYOUT);
            for id in [10_i64, 20, 30] {
                hew_vec_push_owned(&raw mut v, (&raw const id).cast());
            }
            assert!(is_inline_buffer(v));
            hew_vec_free_owned(v);
            assert_eq!(*DROPS.lock().unwrap(), vec![10, 20, 30]);

            // (b) Shared inline-tail Vec drops only on the final handle.
            DROPS.lock().unwrap().clear();
            let mut a = hew_vec_new_with_elem_layout(&raw const DROP_ORDER_LAYOUT);
            for id in [1_i64, 2, 3] {
                hew_vec_push_owned(&raw mut a, (&raw const id).cast());
            }
            assert!(is_inline_buffer(a));
            let b = hew_vec_clone_owned(a);
            hew_vec_free_owned(a);
            assert!(DROPS.lock().unwrap().is_empty());
            hew_vec_free_owned(b);
            assert_eq!(*DROPS.lock().unwrap(), vec![1, 2, 3]);

            // (c) Inline-tail Vec after remove_at(0) (front > 0) drops only live slots in order.
            DROPS.lock().unwrap().clear();
            let mut q = hew_vec_new_with_elem_layout(&raw const DROP_ORDER_LAYOUT);
            for id in [100_i64, 200, 300, 400] {
                hew_vec_push_owned(&raw mut q, (&raw const id).cast());
            }
            assert!(is_inline_buffer(q));
            let mut moved_out = 0_i64;
            assert_eq!(
                hew_vec_remove_at_owned(&raw mut q, 0, (&raw mut moved_out).cast()),
                1
            );
            assert_eq!(moved_out, 100);
            assert_eq!((*q).front, 1);
            assert!(is_inline_buffer(q));
            hew_vec_free_owned(q);
            assert_eq!(*DROPS.lock().unwrap(), vec![200, 300, 400]);
        }
    }
}
