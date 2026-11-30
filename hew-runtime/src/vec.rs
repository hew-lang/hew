//! Hew runtime: `vec` module.
//!
//! Dynamic array (`HewVec`) with C ABI, matching the C runtime layout exactly.
//! Supports bool, i32, i64, f64, and string element types.
//!
//! Type definitions (`ElemKind`, `HewVec`) are re-exported from `hew-cabi`.
//! This module provides the actual implementations of all `hew_vec_*` functions.
// Buffers preserve the element's alignment after their reference count.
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
pub use hew_cabi::vec::{
    ElemKind, HewTypeLayout, HewTypeOwnershipKind, HewValueLayout, HewVec, HewVecEqThunk,
};

use crate::internal::types::HEW_TRAP_INDEX_OUT_OF_BOUNDS;
use crate::release_walker::{self, HewReleaseCursor, ReleaseItem};
use crate::trap_code::{fmt_decimal_usize, runtime_bounds_trap};
use core::ffi::c_void;
use core::ptr;
use hew_cabi::string::HewString;
use std::alloc::{alloc, dealloc, realloc, Layout};
use std::sync::atomic::{fence, AtomicUsize, Ordering};

#[cfg(all(kani, hew_protocol_host))]
#[path = "../../proofs/runtime_protocols/src/vector.rs"]
pub(crate) mod formal_vectors;

#[path = "vec/bounds.rs"]
mod bounds;
#[cfg(test)]
mod index_width_tests;
use bounds::{checked_index, checked_range};

#[path = "vec/managed.rs"]
mod managed;
pub use managed::*;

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

/// Ensure `v` has unique storage for at least `needed` elements.
///
/// # Safety
///
/// `v` must point to a valid, non-null `HewVec` from the sized-block allocator.
/// Callers must have already validated any layout descriptor semantics.
unsafe fn ensure_cap_raw(v: *mut HewVec, needed: usize) {
    // SAFETY: caller guarantees `v` is valid.
    unsafe {
        let capacity = (*v).cap;
        if capacity - (*v).front >= needed {
            hew_vec_make_unique(v);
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

/// Push through a checked managed-storage boundary before changing any input.
/// # Safety
/// Vector, element and invocation are live and match the compiler descriptor.
#[no_mangle]
pub unsafe extern "C" fn hew_vec_push_managed(
    v: *mut HewVec,
    data: *const c_void,
    moved: u32,
    invocation: *const crate::coro_state::HewCoroState,
) -> i32 {
    cabi_guard!(v.is_null(), hew_cabi::managed::UNDESCRIBED);
    // SAFETY: `v` was verified non-null above.
    if data.is_null() && unsafe { vec_needs_slot_data(v) } {
        return hew_cabi::managed::UNDESCRIBED;
    }
    // SAFETY: the caller retains the invocation and both typed inputs.
    let Some(owner) =
        (unsafe { crate::owned_value_budget::materialize::invocation_owner(invocation) })
    else {
        // SAFETY: unbounded execution retains the ordinary ownership contract.
        unsafe {
            if moved != 0 {
                hew_vec_push_owned_move(v, data);
            } else {
                hew_vec_push_owned(v, data);
            }
        }
        return 0;
    };
    // SAFETY: bounded execution retains the same inputs through publication.
    unsafe { push_managed_bounded(v, data, moved, &owner) }
}

// Keep reservation bookkeeping off the ordinary unbounded push's stack.
#[inline(never)]
unsafe fn push_managed_bounded(
    v: *mut HewVec,
    data: *const c_void,
    moved: u32,
    owner: &crate::owned_value_budget::ValueOwner,
) -> i32 {
    use crate::owned_value_budget::{
        materialize::{HewManagedInput, MaterializationPermit},
        ManagedStorage,
    };
    // SAFETY: the checked caller retains the inputs until publication succeeds.
    unsafe {
        let layout = owned_descriptor(v);
        let Some(managed) = layout.managed.as_ref() else {
            return hew_cabi::managed::UNDESCRIBED;
        };
        let Some(needed) = (*v).len.checked_add(1) else {
            return hew_cabi::managed::HEAP_EXCEEDED;
        };
        let Some(capacity) = capacity_for((*v).cap, needed) else {
            return hew_cabi::managed::HEAP_EXCEEDED;
        };
        let Some(bytes) = managed.slot_bytes.checked_mul(capacity as u64) else {
            return hew_cabi::managed::HEAP_EXCEEDED;
        };
        let unique = (*v).data.is_null() || (*buffer_owner(v)).load(Ordering::Acquire) == 1;
        let old = (!(*v).data.is_null()).then(|| ManagedStorage {
            identity: buffer_start(v) as usize,
            bytes: managed.slot_bytes * (*v).cap as u64,
        });
        let backing = if capacity != (*v).cap || !unique {
            match owner.prepare_backing_change(old, bytes, unique) {
                Ok(permit) => Some(permit),
                Err(_) => return hew_cabi::managed::HEAP_EXCEEDED,
            }
        } else {
            None
        };
        let inputs = [HewManagedInput {
            layout,
            slot: data,
            copies: u64::from(moved == 0),
            consume: u8::from(moved != 0),
        }];
        let element = match MaterializationPermit::prepare(owner.clone(), 0, &inputs) {
            Ok(permit) => permit,
            Err(status) => return status,
        };
        let index = (*v).len;
        if moved != 0 {
            hew_vec_push_owned_move(v, data);
        } else {
            hew_vec_push_owned(v, data);
        }
        if let Some(backing) = backing {
            backing.commit(buffer_start(v) as usize);
        }
        if element
            .commit(layout, (*v).data.add(index * layout.size).cast())
            .is_err()
        {
            std::process::abort();
        }
        0
    }
}

/// Buffer references precede the aligned data. Each value retains its own
/// `HewVec` header; only callback-free plain elements may share their bytes.
unsafe fn buffer_allocation(v: *const HewVec, capacity: usize) -> (Layout, usize) {
    // SAFETY: callers supply a live vector and an addressable capacity.
    unsafe {
        let size = capacity
            .checked_mul((*v).elem_size)
            .unwrap_or_else(|| allocation_size_overflow());
        let align = (*v)
            .layout
            .as_ref()
            .map_or(core::mem::align_of::<u128>(), |layout| layout.align);
        let offset = align.max(core::mem::size_of::<AtomicUsize>());
        let bytes = offset
            .checked_add(size.max(1))
            .unwrap_or_else(|| allocation_size_overflow());
        let layout =
            Layout::from_size_align(bytes, align.max(core::mem::align_of::<AtomicUsize>()))
                .unwrap_or_else(|_| abort_vector());
        (layout, offset)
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
pub(crate) unsafe fn buffer_start(v: *const HewVec) -> *mut u8 {
    // SAFETY: the header records the consumed prefix within this allocation.
    unsafe { (*v).data.sub((*v).front * (*v).elem_size) }
}

unsafe fn buffer_owner(v: *const HewVec) -> *mut AtomicUsize {
    // SAFETY: the reference count precedes the allocation's aligned data.
    unsafe {
        buffer_start(v)
            .sub(core::mem::size_of::<AtomicUsize>())
            .cast()
    }
}

unsafe fn allocate_buffer(v: *const HewVec, capacity: usize) -> *mut u8 {
    // SAFETY: the checked layout includes the reference count and data region.
    unsafe {
        let (layout, offset) = buffer_allocation(v, capacity);
        let base = alloc(layout);
        if base.is_null() {
            abort_vector();
        }
        let data = base.add(offset);
        data.sub(core::mem::size_of::<AtomicUsize>())
            .cast::<AtomicUsize>()
            .write(AtomicUsize::new(1));
        data
    }
}

unsafe fn release_buffer(v: *const HewVec) {
    // SAFETY: the caller releases one buffer reference, retaining its header.
    unsafe {
        let owner = buffer_owner(v);
        if (*owner).fetch_sub(1, Ordering::Release) == 1 {
            fence(Ordering::Acquire);
            let (layout, offset) = buffer_allocation(v, (*v).cap);
            dealloc(buffer_start(v).sub(offset), layout); // ALLOCATOR-PAIRING: std::alloc
        }
    }
}

unsafe fn resize_buffer(v: *mut HewVec, capacity: usize) {
    // SAFETY: the caller exclusively borrows the header. Shared bytes remain
    // immutable until this value has copied its live range into private storage.
    unsafe {
        let data = if (*v).data.is_null() {
            allocate_buffer(v, capacity)
        } else if (*v).front != 0
            && capacity == (*v).cap
            && (*buffer_owner(v)).load(Ordering::Acquire) == 1
        {
            // Reuse the consumed prefix without allocating or changing its
            // budget identity. Overlap is expected when compacting live slots.
            let data = buffer_start(v);
            ptr::copy((*v).data, data, (*v).len * (*v).elem_size);
            data
        } else if (*v).front == 0 && (*buffer_owner(v)).load(Ordering::Acquire) == 1 {
            let (old_layout, old_offset) = buffer_allocation(v, (*v).cap);
            let (new_layout, offset) = buffer_allocation(v, capacity);
            let base = realloc((*v).data.sub(old_offset), old_layout, new_layout.size());
            if base.is_null() {
                abort_vector();
            }
            base.add(offset)
        } else {
            let data = allocate_buffer(v, capacity);
            ptr::copy_nonoverlapping((*v).data, data, (*v).len * (*v).elem_size);
            release_buffer(v);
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
        let offset = source
            .addr()
            .checked_sub((*v).data.addr())
            .filter(|offset| *offset < (*v).len * (*v).elem_size);
        ensure_cap_raw(v, needed);
        offset.map_or(source, |offset| (*v).data.add(offset).cast())
    }
}

/// Detach a shared plain buffer before writing its elements.
///
/// # Safety
/// `v` must be a live, exclusively borrowed vector from the runtime constructors.
#[no_mangle]
pub unsafe extern "C" fn hew_vec_make_unique(v: *mut HewVec) {
    cabi_guard!(v.is_null());
    // SAFETY: the caller exclusively owns this header; other headers may read
    // the shared buffer concurrently but cannot write it without detaching.
    unsafe {
        if !(*v).data.is_null() && (*buffer_owner(v)).load(Ordering::Acquire) != 1 {
            resize_buffer(v, (*v).cap);
        }
    }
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

/// C-ABI abort for out-of-bounds access, called by inline codegen bounds checks.
///
/// # Safety
///
/// Always aborts — safe to call from any context.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_abort_oob(index: i64, len: i64) -> ! {
    // SAFETY: abort_oob writes to stderr and traps; always safe to call.
    unsafe { abort_oob("Vec index", index as usize, len as usize) }
}

/// Abort on pop of empty vec.
unsafe fn abort_pop_empty() -> ! {
    // SAFETY: writing to stderr and trapping is always safe on this failure path.
    unsafe {
        let msg = b"PANIC: Vec.pop() on an empty vector\n";
        write_stderr(msg);
        runtime_bounds_trap(HEW_TRAP_INDEX_OUT_OF_BOUNDS);
    }
}

/// Abort on pop of empty vec.
///
/// # Safety
///
/// Always aborts — safe to call from any context.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_abort_pop_empty() -> ! {
    // SAFETY: abort_pop_empty writes to stderr and traps; always safe to call.
    unsafe { abort_pop_empty() }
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

/// Fail-closed gate rejecting `String`-kind elements at the untyped generic Vec
/// constructor.
///
/// The generic family (`hew_vec_new_generic` / `push_generic` / `set_generic`
/// / `pop_generic`) moves raw `elem_size` bytes with **no copy-in on ingress
/// and no retain on internal propagation**, yet the shared `free`/`truncate`/
/// `clone` paths *do* release `String`-kind elements (`release_string_element`
/// → `hew_string_drop`). That asymmetry would release owners the generic path
/// never acquired — a refcount underflow that frees caller-owned buffers
/// (UAF / double-free). The typed surface (`hew_vec_new_str` and its
/// `push_str`/`set_str`/`get_str`/`pop_str` siblings) is the *only* sanctioned
/// way to build a refcounted string Vec, and codegen emits exactly that. No
/// caller constructs a generic `String` Vec, so we reject it at the source
/// rather than silently storing unowned pointers (fail-closed; substrate over
/// surface).
///
/// Panics fail-closed when `elem_kind == 1` (`String`). Reached through the
/// `extern "C"` constructor the panic is a non-unwinding abort under
/// `panic = "abort"`; tests observe it via `should_panic` at this Rust-only
/// call site (mirroring the `ffi_boundary_layout_*` gate convention).
pub(crate) fn assert_generic_elem_kind_supported(elem_kind: i64) {
    assert!(
        elem_kind != 1,
        "Vec generic constructor does not support string elements (elem_kind=1); \
         build refcounted string vecs with hew_vec_new_str"
    );
}

/// Abort when a C caller omits the required layout Vec equality thunk.
unsafe fn abort_null_eq_fn() -> ! {
    // SAFETY: writing to stderr and aborting is always safe.
    unsafe {
        let msg = b"PANIC: Vec layout contains equality thunk is null\n\0";
        write_stderr(&msg[..msg.len() - 1]);
        abort_vector();
    }
}

/// Fail closed for Stage 1 layout-aware Vec operations.
///
/// # Safety
///
/// `v` must point to a valid, non-null `HewVec`.
unsafe fn abort_if_layout_aware(v: *const HewVec) {
    // SAFETY: caller guarantees `v` is valid.
    unsafe {
        if !(*v).layout.is_null() {
            abort_layout_aware_operation();
        }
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

/// Validate the authoritative thunk-bearing descriptor stored in a Vec.
///
/// # Safety
///
/// `layout` must point to a valid `HewValueLayout`.
unsafe fn validate_elem_layout(layout: *const HewValueLayout) {
    // SAFETY: caller guarantees `layout` is valid.
    unsafe {
        let descriptor = &*layout;
        if descriptor.align == 0 || !descriptor.align.is_power_of_two() {
            let msg = b"PANIC: HewValueLayout align must be a non-zero power of two\n\0";
            write_stderr(&msg[..msg.len() - 1]);
            abort_vector();
        }
        if !descriptor.size.is_multiple_of(descriptor.align) {
            write_stderr(b"PANIC: HewValueLayout size must preserve element alignment\n");
            abort_vector();
        }
        if descriptor.ownership_kind != HewTypeOwnershipKind::Plain
            && descriptor.drop_fn.is_none()
            && descriptor.release_start.is_none()
        {
            let msg = b"PANIC: HewValueLayout non-Plain ownership requires drop_fn\n\0";
            write_stderr(&msg[..msg.len() - 1]);
            abort_vector();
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
        (*v).data = ptr::null_mut();
        (*v).len = 0;
        (*v).front = 0;
        (*v).cap = 0;
        (*v).elem_size = elem_size;
        (*v).elem_kind = ElemKind::Plain;
        (*v).layout = ptr::null();
        v
    }
}

/// Typed runtime producers use the same descriptor and aligned-buffer protocol
/// as generated vectors. No conversion or element copy is needed on return.
unsafe fn new_typed_vec<T>(ownership_kind: HewTypeOwnershipKind) -> *mut HewVec {
    let layout = HewTypeLayout {
        size: core::mem::size_of::<T>(),
        align: core::mem::align_of::<T>(),
        ownership_kind,
    };
    // SAFETY: callers select Plain or String for the corresponding concrete T;
    // the constructor copies this descriptor before returning.
    unsafe { hew_vec_new_with_layout(&raw const layout) }
}

/// Create a new `HewVec` for `i32` elements.
///
/// # Safety
///
/// The returned pointer must eventually be freed with [`hew_vec_free`].
#[no_mangle]
pub unsafe extern "C" fn hew_vec_new() -> *mut HewVec {
    // SAFETY: this typed ABI fixes the element size, alignment and ownership.
    unsafe { new_typed_vec::<i32>(HewTypeOwnershipKind::Plain) }
}

/// Create a new `HewVec` for `bool` elements.
///
/// # Safety
///
/// The returned pointer must eventually be freed with [`hew_vec_free`].
#[no_mangle]
pub unsafe extern "C" fn hew_vec_new_bool() -> *mut HewVec {
    // SAFETY: this typed ABI fixes the element size, alignment and ownership.
    unsafe { new_typed_vec::<bool>(HewTypeOwnershipKind::Plain) }
}

/// Create a new `HewVec` for `i8` elements.
///
/// # Safety
///
/// The returned pointer must eventually be freed with [`hew_vec_free`].
#[no_mangle]
pub unsafe extern "C" fn hew_vec_new_i8() -> *mut HewVec {
    // SAFETY: this typed ABI fixes the element size, alignment and ownership.
    unsafe { new_typed_vec::<i8>(HewTypeOwnershipKind::Plain) }
}

/// Create a new `HewVec` for `u8` elements.
///
/// # Safety
///
/// The returned pointer must eventually be freed with [`hew_vec_free`].
#[no_mangle]
pub unsafe extern "C" fn hew_vec_new_u8() -> *mut HewVec {
    // SAFETY: this typed ABI fixes the element size, alignment and ownership.
    unsafe { new_typed_vec::<u8>(HewTypeOwnershipKind::Plain) }
}

/// Create a new `HewVec` for `i16` elements.
///
/// # Safety
///
/// The returned pointer must eventually be freed with [`hew_vec_free`].
#[no_mangle]
pub unsafe extern "C" fn hew_vec_new_i16() -> *mut HewVec {
    // SAFETY: this typed ABI fixes the element size, alignment and ownership.
    unsafe { new_typed_vec::<i16>(HewTypeOwnershipKind::Plain) }
}

/// Create a new `HewVec` for `u16` elements.
///
/// # Safety
///
/// The returned pointer must eventually be freed with [`hew_vec_free`].
#[no_mangle]
pub unsafe extern "C" fn hew_vec_new_u16() -> *mut HewVec {
    // SAFETY: this typed ABI fixes the element size, alignment and ownership.
    unsafe { new_typed_vec::<u16>(HewTypeOwnershipKind::Plain) }
}

/// Create a new `HewVec` for managed string handle elements.
///
/// # Safety
///
/// The returned pointer must eventually be freed with [`hew_vec_free`].
#[no_mangle]
pub unsafe extern "C" fn hew_vec_new_str() -> *mut HewVec {
    // SAFETY: this typed ABI fixes the element size, alignment and ownership.
    unsafe { new_typed_vec::<*const HewString>(HewTypeOwnershipKind::String) }
}

/// Create a new `HewVec` for `i64` elements.
///
/// # Safety
///
/// The returned pointer must eventually be freed with [`hew_vec_free`].
#[no_mangle]
pub unsafe extern "C" fn hew_vec_new_i64() -> *mut HewVec {
    // SAFETY: this typed ABI fixes the element size, alignment and ownership.
    unsafe { new_typed_vec::<i64>(HewTypeOwnershipKind::Plain) }
}

/// Create a new `HewVec` for `f64` elements.
///
/// # Safety
///
/// The returned pointer must eventually be freed with [`hew_vec_free`].
#[no_mangle]
pub unsafe extern "C" fn hew_vec_new_f64() -> *mut HewVec {
    // SAFETY: this typed ABI fixes the element size, alignment and ownership.
    unsafe { new_typed_vec::<f64>(HewTypeOwnershipKind::Plain) }
}

/// Create a new `HewVec` for `f32` elements.
///
/// # Safety
///
/// The returned pointer must eventually be freed with [`hew_vec_free`].
#[no_mangle]
pub unsafe extern "C" fn hew_vec_new_f32() -> *mut HewVec {
    // SAFETY: this typed ABI fixes the element size, alignment and ownership.
    unsafe { new_typed_vec::<f32>(HewTypeOwnershipKind::Plain) }
}

/// Create a new `HewVec` for pointer-sized elements (e.g. actor handles).
///
/// # Safety
///
/// The returned pointer must eventually be freed with [`hew_vec_free`].
#[no_mangle]
pub unsafe extern "C" fn hew_vec_new_ptr() -> *mut HewVec {
    // SAFETY: this typed ABI fixes the element size, alignment and ownership.
    unsafe { new_typed_vec::<*mut c_void>(HewTypeOwnershipKind::Plain) }
}

/// Create a `HewVec` of i32 elements from raw byte data, widening each `u8` to `i32`.
///
/// # Safety
///
/// `data` must be valid for `len` bytes (or null if `len == 0`).
/// The returned pointer must eventually be freed with [`hew_vec_free`].
#[no_mangle]
pub unsafe extern "C" fn hew_vec_from_u8_data(data: *const u8, len: u32) -> *mut HewVec {
    // SAFETY: Creates an i32-element vec.
    let v = unsafe { hew_vec_new() };
    if len == 0 || data.is_null() {
        return v;
    }
    // Pre-allocate capacity.
    // SAFETY: v is freshly created and valid.
    unsafe { ensure_cap_raw(v, len as usize) };
    // SAFETY: v is valid and has capacity for len i32 elements after ensure_cap.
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
// String-element ownership (W5.011 P2b-vec)
// ---------------------------------------------------------------------------
//
// Vec string *elements* are migrated off the legacy headerless `libc::strdup`
// onto the managed immutable `String` discipline. Ingress and internal
// propagation both retain one explicit owner of the supplied managed handle.
// Foreign C strings must be copied through the named carrier adapter before
// reaching this container.
//
// Dropping an element (`free`/`truncate`/`set` old/`pop` transfer) is a VWT
// `destroy` (release: `hew_string_drop`, which decrements the header refcount
// and frees at zero). The single source of truth is the managed carrier in
// `hew-cabi::string`.
//
// Because stored elements are now header-bearing, a Vec string element is safe
// to reach `hew_string_drop` — which is exactly why the P1.5b container-domain
// canary's Vec danger is retired (see
// `hew-mir/tests/cstring_container_domain_canary.rs`). HashMap/HashSet elements
// remain headerless until `W5.011-P2b-maps`.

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

/// Retain one owner of an already-stored managed string element for
/// internal propagation (VWT `copy`: `clone`/`slice`/`append`/`get`). Delegates
/// to the universal `String` retain (`hew_string_clone`): a refcount bump that
/// returns the same opaque handle.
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

/// Release one owner of a string element removed from or dropped with a string
/// `HewVec` (VWT `destroy`). Delegates to the universal `String` consumer
/// (`hew_string_drop`): decrements the refcount and frees at zero.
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
/// the regions must not overlap. This is the single shared element-retain path
/// for `clone`/`clone_managed`/`slice`/`append` (CLAUDE §6: one mechanism, no
/// per-site `strdup` loops).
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
        pub unsafe extern "C" fn $name(v: *mut HewVec, val: $ty) {
            cabi_guard!(v.is_null());
            // SAFETY: caller guarantees `v` is valid.
            unsafe {
                let len = (*v).len;
                let Some(new_len) = len.checked_add(1) else {
                    abort_vector();
                };
                ensure_cap_raw(v, new_len);
                let slot = (*v).data.cast::<$ty>().add(len);
                slot.write(val);
                (*v).len = new_len;
            }
        }
    };
}

vec_push_primitive!(hew_vec_push_i32, i32);
vec_push_primitive!(hew_vec_push_bool, bool);
vec_push_primitive!(hew_vec_push_i8, i8);
vec_push_primitive!(hew_vec_push_u8, u8);
vec_push_primitive!(hew_vec_push_i16, i16);
vec_push_primitive!(hew_vec_push_u16, u16);
vec_push_primitive!(hew_vec_push_i64, i64);

/// Push a string onto the vec. The vec retains one independent owner and the
/// caller keeps its owner. The vec releases its owner on removal/drop.
///
/// # Safety
///
/// `v` must be a valid string `HewVec` pointer. `val` must be null or a live
/// managed string handle.
#[no_mangle]
pub unsafe extern "C" fn hew_vec_push_str(v: *mut HewVec, val: *const HewString) {
    cabi_guard!(v.is_null());
    // SAFETY: caller guarantees `v` and `val` are valid.
    unsafe {
        let len = (*v).len;
        let Some(new_len) = len.checked_add(1) else {
            abort_vector();
        };
        ensure_cap_raw(v, new_len);
        // Retain one owner for the vec (VWT copy ingress).
        let owned = copy_string_element_in(val);
        let slot = (*v).data.cast::<*mut HewString>().add(len);
        slot.write(owned);
        (*v).len = new_len;
    }
}

vec_push_primitive!(hew_vec_push_f64, f64);
vec_push_primitive!(hew_vec_push_f32, f32);

/// Push a pointer-sized element. Descriptor-backed pointer Vecs use this as a
/// move-in operation (closure-pair boxes); plain pointer Vecs retain the legacy
/// behavior.
///
/// # Safety
///
/// `v` must be a valid pointer-element Vec.
#[no_mangle]
pub unsafe extern "C" fn hew_vec_push_ptr(v: *mut HewVec, val: *mut c_void) {
    cabi_guard!(v.is_null());
    // SAFETY: caller guarantees `v` is valid.
    unsafe {
        if (*v).elem_size != core::mem::size_of::<*mut c_void>() {
            abort_ptr_stride_mismatch((*v).elem_size);
        }
        let len = (*v).len;
        let Some(new_len) = len.checked_add(1) else {
            abort_vector();
        };
        ensure_cap_raw(v, new_len);
        (*v).data.cast::<*mut c_void>().add(len).write(val);
        (*v).len = new_len;
    }
}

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

vec_get_primitive!(hew_vec_get_i32, i32);
vec_get_primitive!(hew_vec_get_bool, bool);
vec_get_primitive!(hew_vec_get_i8, i8);
vec_get_primitive!(hew_vec_get_u8, u8);
vec_get_primitive!(hew_vec_get_i16, i16);
vec_get_primitive!(hew_vec_get_u16, u16);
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

vec_get_primitive!(hew_vec_get_f64, f64);
vec_get_primitive!(hew_vec_get_f32, f32);

/// Abort when `hew_vec_get_ptr` is called on a vec whose `elem_size` is not
/// pointer-sized. This indicates a misroute: a value-record (`BitCopy`)
/// element type that should have been lowered through `hew_vec_get_layout`
/// was mistakenly routed here, which would produce silently-wrong results.
/// Failing closed here converts a silent data-corruption bug into a loud abort.
unsafe fn abort_ptr_stride_mismatch(elem_size: usize) -> ! {
    // SAFETY: writing to stderr and aborting is always safe.
    unsafe {
        let msg = b"PANIC: hew_vec_get_ptr called on a vec with elem_size != sizeof(pointer); \
                    use hew_vec_get_layout for value-record element types\n\0";
        write_stderr(&msg[..msg.len() - 1]);
        let _ = elem_size; // suppress unused warning; carries diagnostic context
        abort_vector();
    }
}

/// Get a pointer-shaped (heap-handle) element at `index`. Aborts if out of
/// bounds or if the vec's `elem_size` is not pointer-sized.
///
/// **Fail-closed guard**: `hew_vec_get_ptr` assumes every element occupies
/// exactly `size_of::<*mut c_void>()` bytes (8 bytes on 64-bit targets).
/// If called on a vec whose `elem_size` differs (e.g. a value-record vec
/// that should route through `hew_vec_get_layout`), it aborts with a
/// diagnostic rather than returning silently-wrong data.
///
/// # Safety
///
/// `v` must be a valid `HewVec` pointer whose elements are pointer-sized
/// opaque handles.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_get_ptr(v: *mut HewVec, index: i64) -> *mut c_void {
    cabi_guard!(v.is_null(), ptr::null_mut());
    // SAFETY: caller guarantees `v` is valid.
    unsafe {
        let expected = core::mem::size_of::<*mut c_void>();
        if (*v).elem_size != expected {
            abort_ptr_stride_mismatch((*v).elem_size);
        }
        let index = require_index(index, (*v).len, "Vec.get()");
        (*v).data.cast::<*mut c_void>().add(index).read()
    }
}

// ---------------------------------------------------------------------------
// Range-slice (C-3)
//
// `hew_vec_slice_range_T(v, start, end)` allocates a fresh `HewVec<T>` and
// populates it with elements from `v` in the half-open range `[start, end)`.
//
// Bounds discipline: the MIR emitter performs `start <= end` and
// `end <= len(v)` checks BEFORE calling these functions. The runtime
// repeats the same checks as defence-in-depth (matching `hew_vec_get_T`),
// so a stray caller that forgets the front-end check still fails closed
// rather than reading past the end.
//
// String element ownership: `hew_vec_slice_range_str` retains each element
// (VWT copy) into the fresh vec and sets `elem_kind == String`, so the
// release-on-drop path in `hew_vec_free` releases the shared refs. Other
// element kinds use a single bulk byte-copy. Both shapes follow `hew_vec_clone`.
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

/// Allocate a new `HewVec` populated from `v[start..end)` for i32 elements.
///
/// # Safety
///
/// `v` must be a valid i32 `HewVec` pointer. The returned pointer must be
/// freed via [`hew_vec_free`].
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_slice_range_i32(
    v: *mut HewVec,
    start: i64,
    end: i64,
) -> *mut HewVec {
    // SAFETY: caller guarantees `v` is valid.
    unsafe {
        let (start_u, end_u) = check_slice_bounds(v, start, end);
        let count = end_u - start_u;
        let out = hew_vec_new();
        if count == 0 {
            return out;
        }
        ensure_cap_raw(out, count);
        let src = (*v).data.cast::<i32>().add(start_u);
        let dst = (*out).data.cast::<i32>();
        core::ptr::copy_nonoverlapping(src, dst, count);
        (*out).len = count;
        out
    }
}

/// Allocate a new `HewVec` populated from `v[start..end)` for i64 elements.
///
/// # Safety
///
/// `v` must be a valid i64 `HewVec` pointer. The returned pointer must be
/// freed via [`hew_vec_free`].
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_slice_range_i64(
    v: *mut HewVec,
    start: i64,
    end: i64,
) -> *mut HewVec {
    // SAFETY: caller guarantees `v` is valid.
    unsafe {
        let (start_u, end_u) = check_slice_bounds(v, start, end);
        let count = end_u - start_u;
        let out = hew_vec_new_i64();
        if count == 0 {
            return out;
        }
        ensure_cap_raw(out, count);
        let src = (*v).data.cast::<i64>().add(start_u);
        let dst = (*out).data.cast::<i64>();
        core::ptr::copy_nonoverlapping(src, dst, count);
        (*out).len = count;
        out
    }
}

/// Allocate a new `HewVec` populated from `v[start..end)` for f64 elements.
///
/// # Safety
///
/// `v` must be a valid f64 `HewVec` pointer. The returned pointer must be
/// freed via [`hew_vec_free`].
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_slice_range_f64(
    v: *mut HewVec,
    start: i64,
    end: i64,
) -> *mut HewVec {
    // SAFETY: caller guarantees `v` is valid.
    unsafe {
        let (start_u, end_u) = check_slice_bounds(v, start, end);
        let count = end_u - start_u;
        let out = hew_vec_new_f64();
        if count == 0 {
            return out;
        }
        ensure_cap_raw(out, count);
        let src = (*v).data.cast::<f64>().add(start_u);
        let dst = (*out).data.cast::<f64>();
        core::ptr::copy_nonoverlapping(src, dst, count);
        (*out).len = count;
        out
    }
}

/// Allocate a new `HewVec` populated from `v[start..end)` by byte-copying
/// elements at the source vec's element stride. Only plain, non-layout element
/// vecs may use this entry; ownership-aware vecs keep their typed slice paths.
///
/// # Safety
///
/// `v` must be a valid plain `HewVec` pointer. The returned pointer must be
/// freed via [`hew_vec_free`].
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_slice_range_bytesize(
    v: *mut HewVec,
    start: i64,
    end: i64,
) -> *mut HewVec {
    // SAFETY: caller guarantees `v` is valid.
    unsafe {
        if (*v).elem_kind != ElemKind::Plain {
            abort_layout_aware_operation();
        }
        if let Some(layout) = (*v).layout.as_ref() {
            if layout.ownership_kind != HewTypeOwnershipKind::Plain {
                abort_layout_aware_operation();
            }
            return hew_vec_slice_range_owned(v, start, end);
        }
        let (start_u, end_u) = check_slice_bounds(v, start, end);
        let elem_size = (*v).elem_size;
        let count = end_u - start_u;
        let out = hew_vec_new_with_elem_size(i64::try_from(elem_size).unwrap_or_else(|_| {
            let msg = b"PANIC: Vec element size overflow\n\0";
            write_stderr(&msg[..msg.len() - 1]);
            abort_vector();
        }));
        if count == 0 {
            return out;
        }
        ensure_cap_raw(out, count);
        let byte_count = count.checked_mul(elem_size).unwrap_or_else(|| {
            let msg = b"PANIC: Vec slice byte count overflow\n\0";
            write_stderr(&msg[..msg.len() - 1]);
            abort_vector();
        });
        let start_byte = start_u.checked_mul(elem_size).unwrap_or_else(|| {
            let msg = b"PANIC: Vec slice start offset overflow\n\0";
            write_stderr(&msg[..msg.len() - 1]);
            abort_vector();
        });
        let src = (*v).data.add(start_byte);
        core::ptr::copy_nonoverlapping(src, (*out).data, byte_count);
        (*out).len = count;
        out
    }
}

/// Allocate a new `HewVec` populated from `v[start..end)` for pointer-sized
/// elements (handles, named heap types). The element pointers are byte-
/// copied verbatim; the result vec does not duplicate or refcount them.
///
/// # Safety
///
/// `v` must be a valid pointer `HewVec`. The returned pointer must be freed
/// via [`hew_vec_free`].
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_slice_range_ptr(
    v: *mut HewVec,
    start: i64,
    end: i64,
) -> *mut HewVec {
    // SAFETY: caller guarantees `v` is valid.
    unsafe {
        let (start_u, end_u) = check_slice_bounds(v, start, end);
        let count = end_u - start_u;
        let out = hew_vec_new_ptr();
        if count == 0 {
            return out;
        }
        ensure_cap_raw(out, count);
        let src = (*v).data.cast::<*mut c_void>().add(start_u);
        let dst = (*out).data.cast::<*mut c_void>();
        core::ptr::copy_nonoverlapping(src, dst, count);
        (*out).len = count;
        out
    }
}

/// Allocate a new `HewVec` populated from `v[start..end)` for string
/// elements. Each element is **retained** (VWT `copy`) into the fresh vec; the
/// result vec owns one reference per element and releases them via the standard
/// descriptor-driven path in [`hew_vec_free`].
///
/// # Safety
///
/// `v` must be a valid string `HewVec`. The
/// returned pointer must be freed via [`hew_vec_free`].
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_slice_range_str(
    v: *mut HewVec,
    start: i64,
    end: i64,
) -> *mut HewVec {
    // SAFETY: caller guarantees `v` is valid.
    unsafe {
        let (start_u, end_u) = check_slice_bounds(v, start, end);
        let count = end_u - start_u;
        let out = hew_vec_new_str();
        if count == 0 {
            return out;
        }
        ensure_cap_raw(out, count);
        // Retain one owner per element into the slice (VWT copy); handles
        // null/static. Shared element-retain path (CLAUDE §6).
        retain_string_elements_into(
            (*v).data.cast::<*const HewString>().add(start_u),
            (*out).data.cast::<*mut HewString>(),
            count,
        );
        (*out).len = count;
        out
    }
}

/// Allocate a new `HewVec` populated from `v[start..end)` for `BitCopy`
/// layout-backed elements. The fresh vec is constructed with the same
/// thunk-less layout descriptor and receives a byte-for-byte copy of the
/// selected initialized element range.
///
/// # Safety
///
/// - `v` must be a valid layout-backed `HewVec`.
/// - `layout` must match the layout descriptor stamped into `v`.
/// - The returned pointer must be freed via [`hew_vec_free`].
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_slice_range_layout(
    v: *mut HewVec,
    start: i64,
    end: i64,
    layout: *const HewTypeLayout,
) -> *mut HewVec {
    cabi_guard!(v.is_null() || layout.is_null(), ptr::null_mut());
    // SAFETY: guards reject null pointers; helper validates BitCopy layout semantics.
    unsafe {
        validate_bitcopy_layout_operation(v, layout);
        let (start_u, end_u) = check_slice_bounds(v, start, end);
        let count = end_u - start_u;
        let out = hew_vec_new_with_layout(layout);
        if out.is_null() {
            abort_vector();
        }
        if count == 0 {
            return out;
        }
        ensure_cap_raw(out, count);
        let elem_size = (*layout).size;
        let byte_count = count.checked_mul(elem_size).unwrap_or_else(|| {
            let msg = b"PANIC: Vec layout slice byte count overflow\n\0";
            write_stderr(&msg[..msg.len() - 1]);
            abort_vector();
        });
        let start_byte = start_u.checked_mul(elem_size).unwrap_or_else(|| {
            let msg = b"PANIC: Vec layout slice start offset overflow\n\0";
            write_stderr(&msg[..msg.len() - 1]);
            abort_vector();
        });
        let src = (*v).data.add(start_byte);
        core::ptr::copy_nonoverlapping(src, (*out).data, byte_count);
        (*out).len = count;
        out
    }
}

/// Allocate a new `HewVec` populated from `v[start..end)` for owned
/// descriptor-backed elements. Each selected element is deep-cloned through the
/// stamped `HewValueLayout.clone_fn`, so the returned vec owns independent
/// element heaps and frees through `hew_vec_free_owned`.
///
/// # Safety
///
/// `v` must be an owned-element `HewVec`. The returned pointer must be freed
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
        let out = hew_vec_new_with_elem_layout(layout);
        if out.is_null() {
            abort_vector();
        }
        if count == 0 {
            return out;
        }
        ensure_cap_raw(out, count);
        let elem_size = layout.size;
        for i in 0..count {
            let src = (*v).data.add((start_u + i) * elem_size);
            let dst = (*out).data.add(i * elem_size);
            core::ptr::copy_nonoverlapping(src, dst, elem_size);
            let status = clone_fn.map_or(0, |clone_fn| {
                clone_fn(
                    src.cast::<core::ffi::c_void>(),
                    dst.cast::<core::ffi::c_void>(),
                )
            });
            if status != 0 {
                (*out).len = i;
                hew_vec_free_owned(out);
                let msg = b"PANIC: Vec owned slice clone failed\n\0";
                write_stderr(&msg[..msg.len() - 1]);
                abort_vector();
            }
            (*out).len = i + 1;
        }
        out
    }
}

// ---------------------------------------------------------------------------
// Set
// ---------------------------------------------------------------------------

/// Set an `i32` at `index`. Aborts if out of bounds.
///
/// # Safety
///
/// `v` must be a valid i32 `HewVec` pointer.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_set_i32(v: *mut HewVec, index: i64, val: i32) {
    // SAFETY: caller guarantees `v` is valid.
    unsafe {
        let index = require_index(index, (*v).len, "Vec.set()");
        hew_vec_make_unique(v);
        (*v).data.cast::<i32>().add(index).write(val);
    }
}

/// Set a `bool` at `index`. Aborts if out of bounds.
///
/// # Safety
///
/// `v` must be a valid bool `HewVec` pointer.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_set_bool(v: *mut HewVec, index: i64, val: bool) {
    // SAFETY: caller guarantees `v` is valid.
    unsafe {
        let index = require_index(index, (*v).len, "Vec.set()");
        hew_vec_make_unique(v);
        (*v).data.cast::<bool>().add(index).write(val);
    }
}

macro_rules! vec_set_primitive {
    ($name:ident, $ty:ty) => {
        /// Set a primitive value at `index`. Aborts if out of bounds.
        ///
        /// # Safety
        ///
        /// `v` must be a valid `HewVec` pointer whose element storage matches this symbol's type.
        #[no_mangle]
        pub unsafe extern "C-unwind" fn $name(v: *mut HewVec, index: i64, val: $ty) {
            // SAFETY: caller guarantees `v` is valid.
            unsafe {
                let index = require_index(index, (*v).len, "Vec.set()");
                hew_vec_make_unique(v);
                (*v).data.cast::<$ty>().add(index).write(val);
            }
        }
    };
}

vec_set_primitive!(hew_vec_set_i8, i8);
vec_set_primitive!(hew_vec_set_u8, u8);
vec_set_primitive!(hew_vec_set_i16, i16);
vec_set_primitive!(hew_vec_set_u16, u16);

/// Set an `i64` at `index`. Aborts if out of bounds.
///
/// # Safety
///
/// `v` must be a valid i64 `HewVec` pointer.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_set_i64(v: *mut HewVec, index: i64, val: i64) {
    // SAFETY: caller guarantees `v` is valid.
    unsafe {
        let index = require_index(index, (*v).len, "Vec.set()");
        hew_vec_make_unique(v);
        (*v).data.cast::<i64>().add(index).write(val);
    }
}

/// Set a string at `index`. Retains an independent owner of the new
/// value (VWT `copy` ingress) and releases the old element (VWT `destroy`).
/// Aborts if out of bounds.
///
/// # Safety
///
/// `v` must be a valid string `HewVec` pointer. `val` must be null or a live
/// managed string handle.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_set_str(v: *mut HewVec, index: i64, val: *const HewString) {
    // SAFETY: caller guarantees `v` and `val` are valid.
    unsafe {
        let index = require_index(index, (*v).len, "Vec.set()");
        hew_vec_make_unique(v);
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

/// Set an `f64` at `index`. Aborts if out of bounds.
///
/// # Safety
///
/// `v` must be a valid f64 `HewVec` pointer.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_set_f64(v: *mut HewVec, index: i64, val: f64) {
    // SAFETY: caller guarantees `v` is valid.
    unsafe {
        let index = require_index(index, (*v).len, "Vec.set()");
        hew_vec_make_unique(v);
        (*v).data.cast::<f64>().add(index).write(val);
    }
}

vec_set_primitive!(hew_vec_set_f32, f32);

// ---------------------------------------------------------------------------
// Pop
// ---------------------------------------------------------------------------

macro_rules! vec_pop_primitive {
    ($name:ident, $ty:ty) => {
        /// Pop the last primitive value. Aborts if empty.
        ///
        /// # Safety
        ///
        /// `v` must be a valid `HewVec` pointer whose element storage matches this symbol's type.
        #[no_mangle]
        pub unsafe extern "C-unwind" fn $name(v: *mut HewVec) -> $ty {
            // SAFETY: caller guarantees `v` is valid.
            unsafe {
                if (*v).len == 0 {
                    abort_pop_empty();
                }
                (*v).len -= 1;
                (*v).data.cast::<$ty>().add((*v).len).read()
            }
        }
    };
    ($name:ident, $ty:ty, $null_ret:expr) => {
        /// Pop the last primitive value. Returns the supplied null value for a null vec.
        ///
        /// # Safety
        ///
        /// Non-null `v` must be a valid `HewVec` pointer whose element storage matches this symbol's type.
        #[no_mangle]
        pub unsafe extern "C-unwind" fn $name(v: *mut HewVec) -> $ty {
            cabi_guard!(v.is_null(), $null_ret);
            // SAFETY: caller guarantees `v` is valid.
            unsafe {
                if (*v).len == 0 {
                    abort_pop_empty();
                }
                (*v).len -= 1;
                (*v).data.cast::<$ty>().add((*v).len).read()
            }
        }
    };
}

vec_pop_primitive!(hew_vec_pop_i32, i32);
vec_pop_primitive!(hew_vec_pop_bool, bool);
vec_pop_primitive!(hew_vec_pop_i8, i8);
vec_pop_primitive!(hew_vec_pop_u8, u8);
vec_pop_primitive!(hew_vec_pop_i16, i16);
vec_pop_primitive!(hew_vec_pop_u16, u16);
vec_pop_primitive!(hew_vec_pop_i64, i64);

/// Pop the last string pointer. The caller now owns the returned pointer.
/// Aborts if empty.
///
/// # Safety
///
/// `v` must be a valid string `HewVec` pointer.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_pop_str(v: *mut HewVec) -> *const HewString {
    // SAFETY: caller guarantees `v` is valid.
    unsafe {
        if (*v).len == 0 {
            abort_pop_empty();
        }
        (*v).len -= 1;
        (*v).data.cast::<*const HewString>().add((*v).len).read()
    }
}

vec_pop_primitive!(hew_vec_pop_f64, f64);
vec_pop_primitive!(hew_vec_pop_f32, f32);
vec_pop_primitive!(hew_vec_pop_ptr, *mut c_void, ptr::null_mut());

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

/// Return whether the vec is empty.
///
/// # Safety
///
/// `v` must be a valid `HewVec` pointer.
#[no_mangle]
pub unsafe extern "C" fn hew_vec_is_empty(v: *mut HewVec) -> bool {
    cabi_guard!(v.is_null(), true);
    // SAFETY: caller guarantees `v` is valid.
    unsafe { (*v).len == 0 }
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
    // SAFETY: caller guarantees the allocation contract.
    unsafe {
        if let Some(owner) = crate::owned_value_budget::current_owner() {
            if !(*v).data.is_null() {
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

        let _code = (*v)
            .layout
            .as_ref()
            .map(|layout| crate::code_owner::CodeRoot::take(layout.code_owner));
        if !(*v).data.is_null() {
            release_buffer(v);
        }
        crate::mem::buf_free(v.cast()); // ALLOCATOR-PAIRING: GlobalAlloc
    }
}

/// Release a whole Vec through the walker.
///
/// `deferred` joins a walk already in progress instead of draining here, which
/// is admitted only where the whole released subtree is ordinary data.
///
/// # Safety
///
/// `v` must be null or a Vec allocation this call exclusively owns.
unsafe fn release_vector(v: *mut HewVec, deferred: bool) {
    // SAFETY: caller guarantees the allocation contract.
    unsafe {
        if v.is_null() {
            return;
        }
        if (*v).len == 0 || !element_needs_drop(v) {
            // Nothing below owns anything: skip the worklist entirely.
            free_vector_storage(v);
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

/// Remove every element while retaining capacity, returning detached owners.
/// # Safety
/// `v` is a live, exclusively borrowed vector. The returned cursor is owned.
#[no_mangle]
pub unsafe extern "C" fn hew_vec_clear_release(v: *mut HewVec) -> *mut HewReleaseCursor {
    // SAFETY: clear shares truncate's storage and ownership contract.
    unsafe { hew_vec_truncate_release(v, 0) }
}

/// Clear a vector whose selected element release cannot suspend.
/// # Safety
/// `v` must be a live, exclusively borrowed vector.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_clear(v: *mut HewVec) {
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

/// Clone a fixed array, releasing any partially copied prefix in index order.
///
/// # Safety
/// `value` must be null or a readable array allocation with a cloneable element descriptor.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_array_clone(value: *const HewVec) -> *mut HewVec {
    // SAFETY: the array shares the vector allocation and element descriptor protocol.
    unsafe { clone_vec_descriptor(value) }
}

/// Drop one boxed closure pair in place.
///
/// Element contract (planted by codegen's closure-pair vec marshalling):
/// the slot holds a `hew_dyn_box_alloc(16, 8)` box containing a copy
/// of the closure pair `{ fn_ptr, env_ptr }`. A non-null `env_ptr` points at
/// the captures region of a heap env box whose slot at `env_ptr - 8` holds
/// the per-closure free thunk (`void (*)(env_ptr)`) the compiler synthesised
/// with the box's static size/align. Null `env_ptr` (named-fn pairs,
/// capture-free closures) owns nothing.
///
/// # Safety
///
/// `slot` must point to one closure-pair pointer slot.
#[no_mangle]
pub unsafe extern "C" fn hew_vec_closure_pair_drop_inplace(slot: *mut c_void) {
    const PAIR_BOX_SIZE: usize = 16;
    const PAIR_BOX_ALIGN: usize = 8;
    // SAFETY: caller guarantees the closure-pair slot contract.
    unsafe {
        if slot.is_null() {
            return;
        }
        let elem = *slot.cast::<*mut u8>();
        if elem.is_null() {
            return;
        }
        let env = *elem.add(8).cast::<*mut u8>();
        if !env.is_null() {
            let thunk = *env.sub(8).cast::<Option<unsafe extern "C" fn(*mut u8)>>();
            if let Some(thunk) = thunk {
                thunk(env);
            }
        }
        crate::trait_object::hew_dyn_box_free(elem, PAIR_BOX_SIZE, PAIR_BOX_ALIGN);
        *slot.cast::<*mut u8>() = ptr::null_mut();
    }
}

// ---------------------------------------------------------------------------
// Sort
// ---------------------------------------------------------------------------

/// Sort an `i32` vec in-place in ascending order.
///
/// # Safety
///
/// `v` must be a valid i32 `HewVec` pointer (or null).
#[no_mangle]
pub unsafe extern "C" fn hew_vec_sort_i32(v: *mut HewVec) {
    cabi_guard!(v.is_null());
    // SAFETY: caller guarantees `v` is a valid i32 HewVec.
    unsafe {
        let len = (*v).len;
        if len <= 1 {
            return;
        }
        hew_vec_make_unique(v);
        let slice = core::slice::from_raw_parts_mut((*v).data.cast::<i32>(), len);
        slice.sort_unstable();
    }
}

/// Sort an `i64` vec in-place in ascending order.
///
/// # Safety
///
/// `v` must be a valid i64 `HewVec` pointer (or null).
#[no_mangle]
pub unsafe extern "C" fn hew_vec_sort_i64(v: *mut HewVec) {
    cabi_guard!(v.is_null());
    // SAFETY: caller guarantees `v` is a valid i64 HewVec.
    unsafe {
        let len = (*v).len;
        if len <= 1 {
            return;
        }
        hew_vec_make_unique(v);
        let slice = core::slice::from_raw_parts_mut((*v).data.cast::<i64>(), len);
        slice.sort_unstable();
    }
}

/// Sort an `f64` vec in-place in ascending order using `total_cmp`.
///
/// # Safety
///
/// `v` must be a valid f64 `HewVec` pointer (or null).
#[no_mangle]
pub unsafe extern "C" fn hew_vec_sort_f64(v: *mut HewVec) {
    cabi_guard!(v.is_null());
    // SAFETY: caller guarantees `v` is a valid f64 HewVec.
    unsafe {
        let len = (*v).len;
        if len <= 1 {
            return;
        }
        hew_vec_make_unique(v);
        let slice = core::slice::from_raw_parts_mut((*v).data.cast::<f64>(), len);
        slice.sort_unstable_by(f64::total_cmp);
    }
}

// ---------------------------------------------------------------------------
// Clone
// ---------------------------------------------------------------------------

/// Clone a Vec through its descriptor-driven recursive protocol.
///
/// # Safety
///
/// `v` must be null or a valid Vec allocation.
unsafe fn clone_vec_descriptor(v: *const HewVec) -> *mut HewVec {
    // SAFETY: caller guarantees `v` is valid.
    unsafe {
        if v.is_null() {
            return ptr::null_mut();
        }
        let src = &*v;
        let new_v = if src.layout.is_null() {
            let out = hew_vec_new_with_elem_size(
                #[expect(clippy::cast_possible_wrap, reason = "elem_size is small, fits in i64")]
                {
                    src.elem_size as i64
                },
            );
            (*out).elem_kind = src.elem_kind;
            out
        } else {
            let layout = &*src.layout;
            if layout.ownership_kind != HewTypeOwnershipKind::Plain && layout.clone_fn.is_none() {
                abort_owned_thunk_missing("clone");
            }
            hew_vec_new_with_elem_layout(src.layout)
        };
        if src.len == 0 {
            return new_v;
        }
        let can_share_cow = if let Some(layout) = src.layout.as_ref() {
            layout.ownership_kind == HewTypeOwnershipKind::Plain
                && layout.clone_fn.is_none()
                && layout.drop_fn.is_none()
                && layout.release_start.is_none()
        } else {
            src.elem_kind == ElemKind::Plain
        };
        if can_share_cow {
            if (*buffer_owner(v)).fetch_add(1, Ordering::Relaxed) >= isize::MAX as usize {
                abort_vector();
            }
            (*new_v).data = src.data;
            (*new_v).len = src.len;
            (*new_v).cap = src.cap;
            (*new_v).front = src.front;
            return new_v;
        }
        allocate_exact_capacity(new_v, src.len);
        if src.layout.is_null() {
            if src.elem_kind == ElemKind::String {
                retain_string_elements_into(
                    src.data.cast::<*const HewString>(),
                    (*new_v).data.cast::<*mut HewString>(),
                    src.len,
                );
            } else {
                let byte_count = src.len * src.elem_size;
                core::ptr::copy_nonoverlapping(src.data, (*new_v).data, byte_count);
            }
            (*new_v).len = src.len;
            return new_v;
        }

        let layout = &*src.layout;
        if let Some(clone_fn) = layout.clone_fn {
            for i in 0..src.len {
                let src_slot = src.data.add(i * layout.size);
                let dst_slot = (*new_v).data.add(i * layout.size);
                core::ptr::copy_nonoverlapping(src_slot, dst_slot, layout.size);
                let status = clone_fn(src_slot.cast::<c_void>(), dst_slot.cast::<c_void>());
                if status != 0 {
                    (*new_v).len = i;
                    release_vector(new_v, false);
                    let msg = b"PANIC: Vec descriptor clone failed\n\0";
                    write_stderr(&msg[..msg.len() - 1]);
                    abort_vector();
                }
                (*new_v).len = i + 1;
            }
        } else {
            let byte_count = src.len * layout.size;
            core::ptr::copy_nonoverlapping(src.data, (*new_v).data, byte_count);
            (*new_v).len = src.len;
        }
        new_v
    }
}

/// Copy a `HewVec` through its stored element descriptor. Callback-free plain
/// elements share immutable storage until mutation; other elements clone now.
///
/// # Safety
///
/// `v` must be a valid `HewVec` pointer (or null, which returns null).
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_clone(v: *const HewVec) -> *mut HewVec {
    // SAFETY: forwarded allocation contract.
    unsafe { clone_vec_descriptor(v) }
}

/// Clone a layout-backed `BitCopy` (Plain ownership) vec by bulk-copying all
/// element bytes into a freshly allocated vec with the same layout descriptor.
///
/// The source vec must have `Plain` ownership; `LayoutManaged` vecs abort
/// fail-closed because their elements require lifecycle callbacks (drop/clone)
/// that are not yet implemented. This mirrors the pattern used by `push`,
/// `get`, `set`, `pop`, and `remove_at` layout operations.
///
/// # Safety
///
/// - `v` must be a valid `HewVec` pointer (or null, which returns null).
/// - `layout` must be a valid `HewTypeLayout` pointer whose `size`, `align`,
///   and `ownership_kind` match the layout stored in `v`.
/// - The returned pointer must eventually be freed via [`hew_vec_free`].
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_clone_layout(
    v: *const HewVec,
    layout: *const HewTypeLayout,
) -> *mut HewVec {
    cabi_guard!(v.is_null() || layout.is_null(), ptr::null_mut());
    // SAFETY: guards reject null pointers; helper validates BitCopy layout semantics.
    unsafe {
        validate_bitcopy_layout_operation(v, layout);
        clone_vec_descriptor(v)
    }
}

// ---------------------------------------------------------------------------
// Append (bulk)
// ---------------------------------------------------------------------------

/// Append an independent copy of every element of `src` to `dst`. `src` keeps
/// its own elements and stays usable afterwards.
///
/// Both vectors must agree on element size, kind and descriptor. A
/// descriptor-backed element is copied through the descriptor's clone thunk,
/// exactly as [`hew_vec_clone`] copies one.
///
/// # Safety
///
/// Both `dst` and `src` must be valid `HewVec` pointers (or null).
#[no_mangle]
pub unsafe extern "C" fn hew_vec_append(dst: *mut HewVec, src: *const HewVec) {
    cabi_guard!(dst.is_null() || src.is_null());
    // SAFETY: caller guarantees both pointers are valid HewVecs with matching elem_size.
    unsafe {
        let src_len = (*src).len;
        if src_len == 0 {
            return;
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
        ensure_cap_raw(dst, new_len);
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
            return;
        }
        let layout = &*(*dst).layout;
        if layout.ownership_kind != HewTypeOwnershipKind::Plain && layout.clone_fn.is_none() {
            abort_owned_thunk_missing("clone");
        }
        let Some(clone_fn) = layout.clone_fn else {
            core::ptr::copy_nonoverlapping((*src).data, dst_ptr, src_len * elem_size);
            (*dst).len += src_len;
            return;
        };
        for i in 0..src_len {
            let src_slot = (*src).data.add(i * layout.size);
            let dst_slot = dst_ptr.add(i * layout.size);
            core::ptr::copy_nonoverlapping(src_slot, dst_slot, layout.size);
            if clone_fn(src_slot.cast::<c_void>(), dst_slot.cast::<c_void>()) != 0 {
                let msg = b"PANIC: Vec descriptor clone failed\n\0";
                write_stderr(&msg[..msg.len() - 1]);
                abort_vector();
            }
            (*dst).len += 1;
        }
    }
}

// ---------------------------------------------------------------------------
// Contains
// ---------------------------------------------------------------------------

macro_rules! vec_contains_primitive {
    ($(#[$meta:meta])* $name:ident, $ty:ty) => {
        $(#[$meta])*
        /// Check whether the vec contains a primitive value. Returns 1 if found, 0 otherwise.
        ///
        /// # Safety
        ///
        /// Non-null `v` must be a valid `HewVec` pointer whose element storage matches this symbol's type.
        #[no_mangle]
        pub unsafe extern "C" fn $name(v: *const HewVec, val: $ty) -> i32 {
            cabi_guard!(v.is_null(), 0);
            // SAFETY: caller guarantees `v` is a valid HewVec for `$ty`.
            unsafe {
                let len = (*v).len;
                let data = (*v).data.cast::<$ty>();
                for i in 0..len {
                    if data.add(i).read() == val {
                        return 1;
                    }
                }
                0
            }
        }
    };
}

macro_rules! vec_remove_primitive {
    ($(#[$meta:meta])* $name:ident, $ty:ty) => {
        $(#[$meta])*
        /// Remove the first occurrence of a primitive value from the vec.
        ///
        /// # Safety
        ///
        /// Non-null `v` must be a valid `HewVec` pointer whose element storage matches this symbol's type.
        #[no_mangle]
        pub unsafe extern "C" fn $name(v: *mut HewVec, val: $ty) {
            cabi_guard!(v.is_null());
            // SAFETY: caller guarantees `v` is a valid HewVec for `$ty`.
            unsafe {
                let len = (*v).len;
                hew_vec_make_unique(v);
                let data = (*v).data.cast::<$ty>();
                for i in 0..len {
                    if data.add(i).read() == val {
                        core::ptr::copy(data.add(i + 1), data.add(i), len - i - 1);
                        (*v).len -= 1;
                        return;
                    }
                }
            }
        }
    };
}

vec_contains_primitive!(hew_vec_contains_i32, i32);
vec_contains_primitive!(hew_vec_contains_i64, i64);
vec_contains_primitive!(
    #[expect(
        clippy::float_cmp,
        reason = "C ABI semantics: exact f64 equality match is intentional"
    )]
    hew_vec_contains_f64,
    f64
);

vec_remove_primitive!(hew_vec_remove_i32, i32);
vec_remove_primitive!(hew_vec_remove_i64, i64);
vec_remove_primitive!(
    #[expect(
        clippy::float_cmp,
        reason = "exact equality is intentional for element removal"
    )]
    hew_vec_remove_f64,
    f64
);
vec_remove_primitive!(hew_vec_remove_ptr, *mut c_void);

/// Remove the `BitCopy` layout-descriptor element at `index`, moving it into
/// `out` and shifting subsequent elements left by one position.
///
/// This is an index-based remove for layout-backed `Vec<T>` where `T` is a
/// Copy record or tuple type with `HewTypeOwnershipKind::Plain`. It does NOT
/// implement remove-by-value/equality.
///
/// The removed element is byte-copied into `out` (move-out): possession of the
/// element transfers to the caller, so NO drop runs on it. The tail is then
/// shifted left over the vacated slot with a raw `memmove` — the remaining
/// elements slide down unchanged, each still owned by exactly one live slot,
/// so there is no double-free. Returns 1 on success.
///
/// Aborts if `index >= len`. Aborts if `elem_size` is zero (would produce
/// zero-stride pointer arithmetic). Validates the layout descriptor against
/// the stored vec layout before any mutation.
///
/// # Safety
///
/// - `v` must be a valid layout-aware `HewVec` pointer created with a
///   matching plain ownership layout.
/// - `out` must point to at least `layout.size` writable bytes.
/// - `layout` must point to a `HewTypeLayout` whose `size`, `align`, and
///   `ownership_kind` match those stored in the vec.
///
/// `HewTypeLayout.size` and the arithmetic below use target-width `usize`;
/// wasm32 therefore carries 32-bit descriptor fields and native 64-bit targets
/// carry 64-bit fields without a host-width assumption in this ABI.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_remove_at_layout(
    v: *mut HewVec,
    index: i64,
    out: *mut core::ffi::c_void,
    layout: *const HewTypeLayout,
) -> i32 {
    cabi_guard!(v.is_null() || out.is_null() || layout.is_null(), 0);
    // SAFETY: guards reject null pointers; helper validates BitCopy layout semantics.
    unsafe {
        validate_bitcopy_layout_operation(v, layout);
        let len = (*v).len;
        let idx = require_index(index, len, "Vec.remove()");
        let elem_size = (*layout).size;
        // Guard against zero-stride pointer arithmetic (layout validation
        // already enforces size > 0 via `validate_type_layout`, but an
        // explicit check here avoids UB in the arithmetic below if that
        // invariant were ever violated).
        if elem_size == 0 {
            abort_layout_aware_operation();
        }
        // Move the removed element OUT into `out` before the shift. No drop —
        // possession transfers to the caller.
        if idx != 0 {
            hew_vec_make_unique(v);
        }
        let removed = (*v).data.add(idx * elem_size);
        core::ptr::copy_nonoverlapping(removed, out.cast::<u8>(), elem_size);
        finish_remove(v, idx);
        1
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

macro_rules! vec_remove_at_primitive {
    ($(#[$meta:meta])* $name:ident, $ty:ty) => {
        $(#[$meta])*
        /// Remove and return the primitive element at `index`, shifting the
        /// tail left by one position. Aborts if `index >= len`.
        ///
        /// # Safety
        ///
        /// Non-null `v` must be a valid `HewVec` pointer whose element storage
        /// matches this symbol's type.
        #[no_mangle]
        pub unsafe extern "C-unwind" fn $name(v: *mut HewVec, index: i64) -> $ty {
            // SAFETY: caller guarantees `v` is a valid HewVec for `$ty`.
            unsafe {
                let len = (*v).len;
                let idx = require_index(index, len, "Vec.remove()");
                if idx != 0 {
            hew_vec_make_unique(v);
        }
                let data = (*v).data.cast::<$ty>();
                let removed = data.add(idx).read();
                finish_remove(v, idx);
                removed
            }
        }
    };
}

vec_remove_at_primitive!(hew_vec_remove_at_bool, bool);
vec_remove_at_primitive!(hew_vec_remove_at_i8, i8);
vec_remove_at_primitive!(hew_vec_remove_at_u8, u8);
vec_remove_at_primitive!(hew_vec_remove_at_i16, i16);
vec_remove_at_primitive!(hew_vec_remove_at_u16, u16);
vec_remove_at_primitive!(hew_vec_remove_at_i32, i32);
vec_remove_at_primitive!(hew_vec_remove_at_i64, i64);
vec_remove_at_primitive!(hew_vec_remove_at_f32, f32);
vec_remove_at_primitive!(hew_vec_remove_at_f64, f64);

/// Remove and return the string pointer at `index`, shifting the tail left.
/// The caller now owns the returned pointer (moved, not cloned). Aborts if
/// `index >= len`.
///
/// # Safety
///
/// `v` must be a valid string `HewVec` pointer.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_remove_at_str(
    v: *mut HewVec,
    index: i64,
) -> *const HewString {
    // SAFETY: caller guarantees `v` is valid.
    unsafe {
        let len = (*v).len;
        let idx = require_index(index, len, "Vec.remove()");
        if idx != 0 {
            hew_vec_make_unique(v);
        }
        let data = (*v).data.cast::<*const HewString>();
        let removed = data.add(idx).read();
        finish_remove(v, idx);
        removed
    }
}

/// Remove and return the pointer element at `index`, shifting the tail left.
/// The caller now owns the returned pointer (moved, not cloned). Aborts if
/// `index >= len`.
///
/// # Safety
///
/// Non-null `v` must be a valid pointer-element `HewVec` pointer.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_remove_at_ptr(v: *mut HewVec, index: i64) -> *mut c_void {
    cabi_guard!(v.is_null(), ptr::null_mut());
    // SAFETY: caller guarantees `v` is valid.
    unsafe {
        // A boxed-element vec (`Vec<fn(..)>` / closure pairs) is
        // layout-managed with pointer-sized slots and a per-element drop
        // thunk; its removal is the same slot motion as the plain ptr vec —
        // ownership of the boxed element transfers to the caller, so no drop
        // runs and the tail shift slides the remaining sole-owner boxes down
        // unchanged. `hew_vec_pop_ptr` already takes exactly this read on the
        // same vecs. Any other layout-managed stride keeps the fail-closed
        // abort: a multi-byte inline element cannot be read as one pointer.
        if !(*v).layout.is_null() && (*(*v).layout).size != core::mem::size_of::<*mut c_void>() {
            abort_layout_aware_operation();
        }
        let len = (*v).len;
        let idx = require_index(index, len, "Vec.remove()");
        if idx != 0 {
            hew_vec_make_unique(v);
        }
        let data = (*v).data.cast::<*mut c_void>();
        let removed = data.add(idx).read();
        finish_remove(v, idx);
        removed
    }
}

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
    v: *mut HewVec,
    index: i64,
    out: *mut core::ffi::c_void,
) -> i32 {
    cabi_guard!(v.is_null() || out.is_null(), 0);
    // SAFETY: guards reject null pointers.
    unsafe {
        // Moving bytes out acquires nothing, so every element class removes the
        // same way and `elem_size` answers for all of them.
        let elem_size = (*v).elem_size;
        let len = (*v).len;
        let idx = require_index(index, len, "Vec.remove()");
        // Move the removed element OUT into `out` before the shift. No drop —
        // possession transfers to the caller.
        if idx != 0 {
            hew_vec_make_unique(v);
        }
        let removed = (*v).data.add(idx * elem_size);
        core::ptr::copy_nonoverlapping(removed, out.cast::<u8>(), elem_size);
        finish_remove(v, idx);
        1
    }
}

/// Set a pointer at `index`. Aborts if out of bounds.
///
/// # Safety
///
/// `v` must be a valid pointer `HewVec` pointer.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_set_ptr(v: *mut HewVec, index: i64, val: *mut c_void) {
    cabi_guard!(v.is_null());
    // SAFETY: caller guarantees `v` is valid.
    unsafe {
        let expected = core::mem::size_of::<*mut c_void>();
        if (*v).elem_size != expected {
            abort_ptr_stride_mismatch((*v).elem_size);
        }
        let index = require_index(index, (*v).len, "Vec.set()");
        hew_vec_make_unique(v);
        let slot = (*v).data.cast::<*mut c_void>().add(index);
        let mut old_val = slot.read();
        // Install the replacement before dropping the old element so any unwind
        // or re-entrant read observes a live slot value rather than a dropped one.
        slot.write(val);
        if !(*v).layout.is_null() {
            if let Some(drop_fn) = (*(*v).layout).drop_fn {
                drop_fn((&raw mut old_val).cast::<c_void>());
            }
        }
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
pub unsafe extern "C-unwind" fn hew_vec_swap(v: *mut HewVec, i: i64, j: i64) {
    cabi_guard!(v.is_null());
    // SAFETY: caller guarantees `v` is valid.
    unsafe {
        let len = (*v).len;
        let i = require_index(i, len, "Vec.swap()");
        let j = require_index(j, len, "Vec.swap()");
        if i == j {
            return;
        }
        hew_vec_make_unique(v);
        let elem_size = (*v).elem_size;
        let pi = (*v).data.add(i * elem_size);
        let pj = (*v).data.add(j * elem_size);
        core::ptr::swap_nonoverlapping(pi, pj, elem_size);
    }
}

// ---------------------------------------------------------------------------
// Truncate
// ---------------------------------------------------------------------------

/// Truncate the vec to `new_len`. If the vec holds string elements, the
/// dropped elements are **released** (VWT `destroy`).
///
/// # Safety
///
/// `v` must be a valid `HewVec` pointer (or null).
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_truncate(v: *mut HewVec, new_len: i64) {
    // SAFETY: the synchronous ABI consumes the same detached owner traversal.
    unsafe { release_walker::hew_release_sync(hew_vec_truncate_release(v, new_len)) };
}

/// Truncate before exposing displaced owners for cooperative release.
/// # Safety
/// `v` is null or an exclusively borrowed vector. The returned cursor is owned.
#[no_mangle]
pub unsafe extern "C" fn hew_vec_truncate_release(
    v: *mut HewVec,
    new_len: i64,
) -> *mut HewReleaseCursor {
    cabi_guard!(v.is_null(), ptr::null_mut());
    // SAFETY: no callback runs while slots move out and the live range changes.
    unsafe {
        let old_len = (*v).len;
        let Some(new_len) = checked_index(new_len, old_len) else {
            return ptr::null_mut();
        };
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

/// Create a new `HewVec` for elements of `elem_size` bytes.
///
/// `elem_kind`: 0 = plain value. `elem_kind == 1` (`String`) is **rejected**:
/// the generic byte-copy push/set/pop path performs no copy-in on ingress and
/// no retain on propagation, so it cannot honour the refcounted `String`
/// element discipline that the shared free/clone paths assume. Refcounted
/// string Vecs must be built through the typed [`hew_vec_new_str`] family.
/// Any other value is treated as `Plain`.
///
/// # Safety
///
/// The returned pointer must eventually be freed with [`hew_vec_free`].
#[no_mangle]
pub unsafe extern "C" fn hew_vec_new_generic(elem_size: i64, elem_kind: i64) -> *mut HewVec {
    // SAFETY: reject String-kind (the generic path cannot own refcounted
    // elements), then forward to `hew_vec_new_with_elem_size`.
    unsafe {
        assert_generic_elem_kind_supported(elem_kind);
        let v = hew_vec_new_with_elem_size(elem_size);
        (*v).elem_kind = ElemKind::Plain;
        v
    }
}

/// Push an element of `vec.elem_size` bytes by copying from `data`.
///
/// # Safety
///
/// `v` must be a valid `HewVec` pointer. `data` must point to at least
/// `elem_size` readable bytes.
#[no_mangle]
pub unsafe extern "C" fn hew_vec_push_generic(v: *mut HewVec, data: *const core::ffi::c_void) {
    cabi_guard!(v.is_null() || data.is_null());
    // SAFETY: caller guarantees `v` and `data` are valid.
    unsafe {
        abort_if_layout_aware(v);
        let len = (*v).len;
        let Some(new_len) = len.checked_add(1) else {
            abort_vector();
        };
        let data = ensure_cap_with_source(v, new_len, data);
        let elem_size = (*v).elem_size;
        let dst = (*v).data.add(len * elem_size);
        core::ptr::copy_nonoverlapping(data.cast::<u8>(), dst, elem_size);
        (*v).len = new_len;
    }
}

/// Push a `BitCopy` layout-descriptor element by copying `layout.size` bytes.
///
/// # Safety
///
/// `v` must be a valid layout-aware `HewVec` pointer created with a matching
/// plain ownership layout. `data` must point to at least `layout.size`
/// readable bytes.
#[no_mangle]
pub unsafe extern "C" fn hew_vec_push_layout(
    v: *mut HewVec,
    data: *const core::ffi::c_void,
    layout: *const HewTypeLayout,
) {
    cabi_guard!(v.is_null() || data.is_null() || layout.is_null());
    // SAFETY: guards reject null pointers; helper validates BitCopy layout semantics.
    unsafe {
        validate_bitcopy_layout_operation(v, layout);
        let len = (*v).len;
        let Some(new_len) = len.checked_add(1) else {
            abort_vector();
        };
        let data = ensure_cap_with_source(v, new_len, data);
        let elem_size = (*layout).size;
        let dst = (*v).data.add(len * elem_size);
        core::ptr::copy_nonoverlapping(data.cast::<u8>(), dst, elem_size);
        (*v).len = new_len;
    }
}

/// Return a pointer to the element at `index`. Aborts if out of bounds.
///
/// # Safety
///
/// `v` must be a valid `HewVec` pointer. The returned pointer is valid only
/// while the vec is not reallocated.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_get_generic(
    v: *const HewVec,
    index: i64,
) -> *const core::ffi::c_void {
    cabi_guard!(v.is_null(), ptr::null());
    // SAFETY: caller guarantees `v` is valid.
    unsafe {
        abort_if_layout_aware(v);
        let index = require_index(index, (*v).len, "Vec.get()");
        (*v).data.add(index * (*v).elem_size).cast()
    }
}

/// Return a pointer to a `BitCopy` layout-descriptor element.
///
/// # Safety
///
/// `v` must be a valid layout-aware `HewVec` pointer created with a matching
/// plain ownership layout. The returned pointer is valid only while the vec is
/// not reallocated.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_get_layout(
    v: *const HewVec,
    index: i64,
    layout: *const HewTypeLayout,
) -> *const core::ffi::c_void {
    cabi_guard!(v.is_null() || layout.is_null(), ptr::null());
    // SAFETY: guards reject null pointers; helper validates BitCopy layout semantics.
    unsafe {
        validate_bitcopy_layout_operation(v, layout);
        let index = require_index(index, (*v).len, "Vec.get()");
        (*v).data.add(index * (*layout).size).cast()
    }
}

/// Overwrite the element at `index` by copying `elem_size` bytes from `data`.
/// Aborts if out of bounds.
///
/// # Safety
///
/// `v` must be a valid `HewVec` pointer. `data` must point to at least
/// `elem_size` readable bytes.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_set_generic(
    v: *mut HewVec,
    index: i64,
    data: *const core::ffi::c_void,
) {
    cabi_guard!(v.is_null() || data.is_null());
    // SAFETY: caller guarantees `v` and `data` are valid.
    unsafe {
        abort_if_layout_aware(v);
        let index = require_index(index, (*v).len, "Vec.set()");
        let elem_size = (*v).elem_size;
        let data = ensure_cap_with_source(v, (*v).len, data);
        let dst = (*v).data.add(index * elem_size);
        // The borrowed replacement may be this element.
        core::ptr::copy(data.cast::<u8>(), dst, elem_size);
    }
}

/// Overwrite a `BitCopy` layout-descriptor element by copying `layout.size` bytes.
///
/// # Safety
///
/// `v` must be a valid layout-aware `HewVec` pointer created with a matching
/// plain ownership layout. `data` must point to at least `layout.size`
/// readable bytes.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_set_layout(
    v: *mut HewVec,
    index: i64,
    data: *const core::ffi::c_void,
    layout: *const HewTypeLayout,
) {
    cabi_guard!(v.is_null() || data.is_null() || layout.is_null());
    // SAFETY: guards reject null pointers; helper validates BitCopy layout semantics.
    unsafe {
        validate_bitcopy_layout_operation(v, layout);
        let index = require_index(index, (*v).len, "Vec.set()");
        let elem_size = (*layout).size;
        let data = ensure_cap_with_source(v, (*v).len, data);
        let dst = (*v).data.add(index * elem_size);
        // The borrowed replacement may be this element.
        core::ptr::copy(data.cast::<u8>(), dst, elem_size);
    }
}

/// Pop the last element, copying it into `out`. Returns 1 on success, 0 if
/// the vec is empty.
///
/// # Safety
///
/// `v` must be a valid `HewVec` pointer. `out` must point to at least
/// `elem_size` writable bytes.
#[no_mangle]
pub unsafe extern "C" fn hew_vec_pop_generic(v: *mut HewVec, out: *mut core::ffi::c_void) -> i32 {
    cabi_guard!(v.is_null() || out.is_null(), 0);
    // SAFETY: caller guarantees `v` and `out` are valid.
    unsafe {
        abort_if_layout_aware(v);
        if (*v).len == 0 {
            return 0;
        }
        (*v).len -= 1;
        let elem_size = (*v).elem_size;
        let src = (*v).data.add((*v).len * elem_size);
        core::ptr::copy_nonoverlapping(src, out.cast::<u8>(), elem_size);
        1
    }
}

/// Pop the last `BitCopy` layout-descriptor element, copying it into `out`.
/// Returns 1 on success, 0 if the vec is empty.
///
/// # Safety
///
/// `v` must be a valid layout-aware `HewVec` pointer created with a matching
/// plain ownership layout. `out` must point to at least `layout.size`
/// writable bytes.
#[no_mangle]
pub unsafe extern "C" fn hew_vec_pop_layout(
    v: *mut HewVec,
    out: *mut core::ffi::c_void,
    layout: *const HewTypeLayout,
) -> i32 {
    cabi_guard!(v.is_null() || out.is_null() || layout.is_null(), 0);
    // SAFETY: guards reject null pointers; helper validates BitCopy layout semantics.
    unsafe {
        validate_bitcopy_layout_operation(v, layout);
        if (*v).len == 0 {
            return 0;
        }
        (*v).len -= 1;
        let elem_size = (*layout).size;
        let src = (*v).data.add((*v).len * elem_size);
        core::ptr::copy_nonoverlapping(src, out.cast::<u8>(), elem_size);
        1
    }
}

// ---------------------------------------------------------------------------
// Owned-element Vec operations (W5.016)
// ---------------------------------------------------------------------------
//
// These ops back `Vec<T>` where `T` owns heap (strings, owned-payload or
// recursive enums, records with owned fields). They are the descriptor-driven
// twin of the HashMap owned-value path. The per-element ownership contract is
// pinned on `HewValueLayout` (`hew-cabi/src/value.rs`):
//
//   * push  — memcpy `src` bytes into the new slot, then `clone_fn(src, slot)`
//             to deep-copy owned heap. The Vec now owns the element.
//   * get   — borrow a pointer into the live buffer; no clone/drop runs.
//   * set   — `drop_fn(old_slot)` to release the replaced element, then memcpy
//             + `clone_fn(new, slot)`.
//   * pop   — memcpy the last slot to `out` (move out), NO drop.
//   * free  — `drop_fn(slot)` on every live slot exactly once, then free.
//   * clone — share callback-free plain bytes; otherwise memcpy + `clone_fn`
//             per element into a fresh buffer.
//
// `clone_fn` REQUIRES the caller to have memcpy'd `dst <- src` first so the
// BitCopy fields and any enum tag/inactive bytes are correct; the thunk
// deep-clones only the owned fields. Every owned op below satisfies this
// precondition before calling `clone_fn` (`container-ingress-ownership-is-
// per-container` / `lifecycle-symmetry` P0).

/// Abort fail-closed when an owned Vec op is reached without a stamped owned
/// descriptor. A null `layout` on an owned op means codegen routed a
/// non-owned vec into the owned path — a substrate invariant violation that
/// must never silently bit-copy owned handles (`boundary-fail-closed` P0).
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
/// channel; reject it at first use (`boundary-fail-closed` P0).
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
        let elem_size = i64::try_from(descriptor.size).unwrap_or_else(|_| {
            let msg = b"PANIC: HewValueLayout size exceeds Hew ABI range\n\0";
            write_stderr(&msg[..msg.len() - 1]);
            abort_vector();
        });
        let v = hew_vec_new_with_elem_size(elem_size);
        // Owned elements use the Plain bulk-buffer kind; ownership is driven by
        // the descriptor thunks, not the legacy `elem_kind` string path.
        (*v).elem_kind = ElemKind::Plain;
        crate::code_owner::CodeRoot::retain_for_carrier(descriptor.code_owner);
        (*v).layout_storage = *descriptor;
        (*v).layout = core::ptr::addr_of!((*v).layout_storage);
        v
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
    // SAFETY: the constructor validates and copies the supplied descriptor.
    unsafe {
        let capacity = usize::try_from(capacity).unwrap_or_else(|_| abort_vector());
        let value = hew_vec_new_with_elem_layout(layout);
        if value.is_null() {
            return value;
        }
        allocate_exact_capacity(value, capacity);
        value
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
    let align = descriptor.align.max(core::mem::align_of::<AtomicUsize>());
    let offset = descriptor.align.max(core::mem::size_of::<AtomicUsize>());
    let Some(bytes) = offset.checked_add(size.max(1)) else {
        return ptr::null_mut();
    };
    let Ok(buffer_layout) = Layout::from_size_align(bytes, align) else {
        return ptr::null_mut();
    };
    // SAFETY: the compiler emits a fully described element layout.
    unsafe { validate_elem_layout(layout) };
    let value = crate::mem::buf_try_alloc(core::mem::size_of::<HewVec>()).cast::<HewVec>();
    if value.is_null() {
        return ptr::null_mut();
    }
    // SAFETY: the computed layout is non-zero and valid for this allocation.
    let base = if capacity == 0 {
        ptr::null_mut()
    } else {
        // SAFETY: the computed layout is non-zero and valid.
        unsafe { alloc(buffer_layout) }
    };
    if capacity != 0 && base.is_null() {
        // SAFETY: no element or descriptor owner has been published yet.
        unsafe { crate::mem::buf_free(value.cast()) };
        return ptr::null_mut();
    }
    // SAFETY: the fresh header and optional aligned buffer are uniquely owned.
    unsafe {
        let data = if base.is_null() {
            ptr::null_mut()
        } else {
            let data = base.add(offset);
            data.sub(core::mem::size_of::<AtomicUsize>())
                .cast::<AtomicUsize>()
                .write(AtomicUsize::new(1));
            data
        };
        (*value).data = data;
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
pub unsafe extern "C" fn hew_vec_push_owned(v: *mut HewVec, data: *const core::ffi::c_void) {
    cabi_guard!(v.is_null());
    // SAFETY: guards reject null `v`; descriptor presence is validated.
    unsafe {
        let layout = owned_descriptor(v);
        if data.is_null() && layout_needs_slot(layout) {
            return;
        }
        let elem_size = layout.size;
        let clone_fn = owned_clone_fn(layout);
        let len = (*v).len;
        let Some(new_len) = len.checked_add(1) else {
            abort_vector();
        };
        let data = ensure_cap_with_source(v, new_len, data);
        let dst = (*v).data.add(len * elem_size);
        // Memcpy first so BitCopy fields / enum tag bytes are correct, then run
        // the clone thunk to deep-copy the owned heap (clone-fn contract).
        if elem_size > 0 {
            core::ptr::copy_nonoverlapping(data.cast::<u8>(), dst, elem_size);
        }
        let status = clone_fn.map_or(0, |clone_fn| {
            clone_fn(data, dst.cast::<core::ffi::c_void>())
        });
        if status != 0 {
            // The clone thunk rolled back its own partial work; the slot is not
            // live. Fail closed rather than admit a half-cloned element.
            let msg = b"PANIC: Vec owned element clone failed\n\0";
            write_stderr(&msg[..msg.len() - 1]);
            abort_vector();
        }
        (*v).len = new_len;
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
pub unsafe extern "C" fn hew_vec_push_owned_move(v: *mut HewVec, data: *const core::ffi::c_void) {
    cabi_guard!(v.is_null());
    // SAFETY: guards reject null `v`; descriptor presence is validated.
    unsafe {
        let layout = owned_descriptor(v);
        if data.is_null() && layout_needs_slot(layout) {
            return;
        }
        let elem_size = layout.size;
        let len = (*v).len;
        let Some(new_len) = len.checked_add(1) else {
            abort_vector();
        };
        let data = ensure_cap_with_source(v, new_len, data);
        let dst = (*v).data.add(len * elem_size);
        // Move-in: byte-copy transfers the element (BitCopy fields, enum tag
        // bytes, AND owned-heap pointers) into the slot. No `clone_fn` — the
        // source's heap is now owned by the Vec; the source is dead.
        if elem_size > 0 {
            core::ptr::copy_nonoverlapping(data.cast::<u8>(), dst, elem_size);
        }
        (*v).len = new_len;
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
/// double-frees the element the Vec still holds (`by-value-heap-params-are-borrows`
/// P0 — the whole reason this implementation exists).
///
/// Element-class dispatch (exhaustive, fail-closed — GAP-2):
/// - `String` → `retain_string_element` (refcount bump), write the retained ptr.
/// - owned (`elem_layout` non-null) → memcpy the slot bytes then run `clone_fn`
///   (deep-copy the owned heap; the clone-fn contract requires the memcpy first
///   so `BitCopy` fields / enum tag bytes are correct before the deep copy).
/// - otherwise (scalar / `BitCopy` `layout` / `Copy` handle) → memcpy
///   `elem_size` bytes (the bits ARE a fresh owner for these classes; no
///   borrowing `hew_vec_get_ptr` ever participates).
///
/// # Safety
///
/// `v` must be a valid `HewVec`. `out` must point to at least the element's
/// size in writable, properly aligned bytes (the `Option` payload slot).
#[no_mangle]
pub unsafe extern "C" fn hew_vec_get_clone(
    v: *const HewVec,
    index: i64,
    out: *mut core::ffi::c_void,
) -> bool {
    cabi_guard!(v.is_null() || out.is_null(), false);
    // SAFETY: guards reject null pointers.
    unsafe {
        let Some(idx) = checked_index(index, (*v).len) else {
            return false;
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
                    // owned element: memcpy then deep-clone the owned heap.
                    let layout = owned_descriptor(v);
                    let elem_size = layout.size;
                    let clone_fn = owned_clone_fn(layout);
                    let src = (*v).data.add(idx * elem_size);
                    core::ptr::copy_nonoverlapping(src, out.cast::<u8>(), elem_size);
                    let status = clone_fn
                        .map_or(0, |clone_fn| clone_fn(src.cast::<core::ffi::c_void>(), out));
                    if status != 0 {
                        // The clone thunk rolled back its partial work; the
                        // payload is not live. Fail closed rather than hand a
                        // half-cloned element to `Some`.
                        let msg = b"PANIC: Vec owned element clone failed (get)\n\0";
                        write_stderr(&msg[..msg.len() - 1]);
                        abort_vector();
                    }
                }
            }
        }
        true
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

/// Move one descriptor-owned element into `out` without changing Vec length.
///
/// This is the consuming-iterator choke for drop-only elements. The slot bytes
/// are copied to `out`, then zeroed so the Vec's later descriptor walk observes
/// a moved-from value. Bounds misses leave `out` untouched and return `false`.
///
/// # Safety
///
/// `v` must be an owned-element Vec and `out` must point to at least
/// `descriptor.size` writable bytes.
#[no_mangle]
pub unsafe extern "C" fn hew_vec_take_owned(
    v: *mut HewVec,
    index: i64,
    out: *mut core::ffi::c_void,
) -> bool {
    cabi_guard!(v.is_null() || out.is_null(), false);
    // SAFETY: null pointers were rejected and owned_descriptor validates the
    // descriptor-backed representation.
    unsafe {
        let Some(index) = checked_index(index, (*v).len) else {
            return false;
        };
        let layout = owned_descriptor(v);
        hew_vec_make_unique(v);
        let src = (*v).data.add(index * layout.size);
        core::ptr::copy_nonoverlapping(src, out.cast::<u8>(), layout.size);
        core::ptr::write_bytes(src, 0, layout.size);
        true
    }
}

/// Copy a replacement into a vector and synchronously consume its old owner.
/// # Safety
/// `v` has an owned descriptor, `data` matches it, and release cannot suspend.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_set_owned(v: *mut HewVec, index: i64, data: *const c_void) {
    // SAFETY: forwarded vector and source contracts.
    unsafe { release_walker::hew_release_sync(hew_vec_set_owned_release(v, index, data)) };
}

/// Move a replacement into a vector and synchronously consume its old owner.
/// # Safety
/// `data` transfers one independent initialized owner matching `v`'s descriptor.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_set_owned_move(
    v: *mut HewVec,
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
    v: *mut HewVec,
    index: i64,
    data: *const c_void,
) -> *mut HewReleaseCursor {
    // SAFETY: the copying variant retains ownership of the borrowed input.
    unsafe { set_owned_release(v, index, data, true) }
}

/// Install a moved replacement before detaching the displaced owner for release.
/// # Safety
/// `v` is exclusively borrowed; `data` transfers an independent matching owner.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_set_owned_move_release(
    v: *mut HewVec,
    index: i64,
    data: *const c_void,
) -> *mut HewReleaseCursor {
    // SAFETY: the moving variant transfers the independent input owner.
    unsafe { set_owned_release(v, index, data, false) }
}

/// Release an owned value that was never installed into a destination slot
/// (for example on an out-of-bounds trap unwind).
///
/// Synchronous layouts drain through [`release_walker::hew_release_sync`].
/// Resumable `release_start` destructors must never enter `hew_release_sync`
/// (which aborts the process); during an actor dispatch unwind they enqueue onto
/// the actor's native cleanup queue so scheduler teardown drives
/// `release_start` asynchronously, with a local `ReleaseDriver` fallback when
/// no open native cleanup inbox is attached.
///
/// # Safety
///
/// `ptr` must be non-null and hold an initialized value matching `layout` whose
/// sole ownership was transferred to this cleanup path.
unsafe fn release_abandoned_value(ptr: *const c_void, layout: HewValueLayout) {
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
    let owner = crate::owned_value_budget::current_owner();
    let actor = crate::actor::hew_actor_self();
    if !actor.is_null() {
        // SAFETY: `hew_actor_self()` returns the live actor currently installed
        // on this dispatch thread's execution context.
        if let Some(completion) = unsafe { (*actor).native_completion.as_ref() } {
            if completion.cleanup.register() {
                let cleanup_owner = owner.or_else(|| completion.cleanup.value_owner.clone());
                // SAFETY: `cursor` was detached above and is exclusively owned here.
                unsafe { (*cursor).set_value_owner(cleanup_owner) };
                completion.cleanup.enqueue(cursor);
                return;
            }
        }
    }
    // Fallback for test or non-native unwind contexts without an open native
    // cleanup inbox: drive the detached cursor via a local `ReleaseDriver` so
    // `release_start` completes without aborting the process or leaking.
    let (readiness, waker) = crate::wake::blocking::Readiness::new();
    let mut driver = release_walker::ReleaseDriver::with_value_owner(cursor, owner);
    // SAFETY: `waker.descriptor()` stays valid until `state` is freed below.
    let state =
        unsafe { crate::coro_state::hew_coro_state_new(waker.descriptor(), ptr::null_mut()) };
    if state.is_null() {
        std::process::abort();
    }
    // SAFETY: `driver` and `state` remain exclusively owned until completion.
    unsafe {
        while !driver.poll(state) {
            readiness.wait();
        }
        let fault = driver.take_fault();
        crate::fault::hew_fault_drop(fault);
        crate::coro_state::hew_coro_state_free(state);
    }
}

struct OwnedScratchGuard {
    ptr: *mut u8,
    layout: HewValueLayout,
    scratch_size: usize,
    live: bool,
}

impl Drop for OwnedScratchGuard {
    fn drop(&mut self) {
        if !self.ptr.is_null() {
            if self.live {
                // SAFETY: `self.ptr` holds an initialized value matching `self.layout`.
                unsafe { release_abandoned_value(self.ptr.cast(), self.layout) };
            }
            // SAFETY: allocated with hew_alloc(scratch_size, layout.align) for this scratch slot.
            unsafe {
                crate::mem::hew_dealloc(
                    self.ptr,
                    self.scratch_size as u64,
                    self.layout.align as u64,
                );
            }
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
    v: *mut HewVec,
    index: i64,
    data: *const c_void,
    copy: bool,
) -> *mut HewReleaseCursor {
    cabi_guard!(v.is_null(), ptr::null_mut());
    // SAFETY: the caller supplies initialized, correctly laid out slots.
    unsafe {
        let layout = *owned_descriptor(v);
        if data.is_null() && layout_needs_slot(&layout) {
            return ptr::null_mut();
        }
        let mut moved_guard = MovedValueGuard {
            ptr: data,
            layout,
            armed: !copy,
        };
        let index = require_index(index, (*v).len, "Vec.set()");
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
            return ptr::null_mut();
        }
        let scratch_size = layout.size.max(1);
        let scratch = crate::mem::hew_alloc(scratch_size as u64, layout.align as u64);
        let mut scratch_guard = OwnedScratchGuard {
            ptr: scratch,
            layout,
            scratch_size,
            live: false,
        };
        ptr::copy_nonoverlapping(data.cast::<u8>(), scratch, layout.size);
        if copy {
            let status = owned_clone_fn(&layout).map_or(0, |clone| clone(data, scratch.cast()));
            if status != 0 {
                write_stderr(b"PANIC: Vec owned element clone failed\n");
                abort_vector();
            }
            scratch_guard.live = true;
        } else {
            scratch_guard.live = true;
            moved_guard.armed = false;
        }
        let displaced = HewReleaseCursor::detached(slot.cast(), layout);
        ptr::copy_nonoverlapping(scratch, slot, layout.size);
        scratch_guard.live = false;
        displaced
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
pub unsafe extern "C" fn hew_vec_pop_owned(v: *mut HewVec, out: *mut core::ffi::c_void) -> i32 {
    cabi_guard!(v.is_null() || out.is_null(), 0);
    // SAFETY: guards reject null pointers; descriptor presence is validated.
    unsafe {
        let layout = owned_descriptor(v);
        let elem_size = layout.size;
        if (*v).len == 0 {
            return 0;
        }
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

/// Clone a Vec through the same descriptor-driven recursive protocol as
/// [`hew_vec_clone`].
///
/// # Safety
///
/// `v` must be an owned-element `HewVec` (or null, which returns null). The
/// result must eventually be freed with [`hew_vec_free_owned`].
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_vec_clone_owned(v: *const HewVec) -> *mut HewVec {
    // SAFETY: forwarded allocation contract.
    unsafe { clone_vec_descriptor(v) }
}

/// Stage 1 fail-closed stub for layout-descriptor equality/contains.
///
/// # Safety
///
/// This C-ABI entry point always aborts until layout-aware Vec comparison
/// semantics are implemented.
#[no_mangle]
pub unsafe extern "C" fn hew_vec_contains_layout(
    _v: *const HewVec,
    _data: *const core::ffi::c_void,
    _layout: *const HewTypeLayout,
) -> i32 {
    // SAFETY: the staged layout-aware operation must fail closed.
    unsafe { abort_layout_aware_operation() }
}

/// Compare elements of a layout-backed Vec using a caller-provided equality
/// function. Returns 1 if any element is equal to `val`, 0 otherwise.
///
/// The equality thunk is generated for the concrete element type and returns
/// non-zero when equal. This runtime entry point deliberately never compares
/// raw bytes, because padding bytes in aggregate values are not semantic.
///
/// # Safety
///
/// - `v` may be null; null returns 0.
/// - `val` may be null; null returns 0. Otherwise it must point to
///   `(*v).elem_size` readable bytes.
/// - `eq_fn` must be a valid non-null function pointer matching
///   [`HewVecEqThunk`]. A null callback aborts with a named diagnostic.
/// - `v` must be a layout-backed `HewVec` whose stored layout is `Plain`, whose
///   `elem_kind` is [`ElemKind::Plain`], and whose `elem_size` matches the
///   stored layout size. Layout-managed or mismatched vectors abort fail-closed.
/// - The backing buffer must not be modified concurrently.
#[no_mangle]
pub unsafe extern "C" fn hew_vec_contains_thunk(
    v: *const HewVec,
    val: *const core::ffi::c_void,
    eq_fn: Option<HewVecEqThunk>,
) -> i32 {
    cabi_guard!(v.is_null() || val.is_null(), 0);
    let Some(eq_fn) = eq_fn else {
        // SAFETY: abort path is safe at the C ABI boundary.
        unsafe { abort_null_eq_fn() }
    };
    // SAFETY: null pointers were rejected above; helper validates the stored
    // layout descriptor and BitCopy invariants before any element is inspected.
    unsafe {
        let layout = (*v).layout;
        if layout.is_null() {
            abort_layout_aware_operation();
        }
        validate_elem_layout(layout);
        if (*layout).ownership_kind != HewTypeOwnershipKind::Plain
            || (*v).elem_size != (*layout).size
            || (*v).elem_kind != ElemKind::Plain
        {
            abort_layout_aware_operation();
        }
        let len = (*v).len;
        if (*v).front > (*v).cap || len > (*v).cap - (*v).front || (len > 0 && (*v).data.is_null())
        {
            abort_layout_aware_operation();
        }
        let elem_size = (*v).elem_size;
        let data = (*v).data;
        for i in 0..len {
            let elem_ptr = data.add(i * elem_size).cast::<core::ffi::c_void>();
            if eq_fn(elem_ptr, val) != 0 {
                return 1;
            }
        }
        0
    }
}

/// Compare two Vec handles element-by-element using a caller-provided equality
/// function. Returns 1 when both vectors have the same length and every
/// corresponding element compares equal, 0 otherwise.
///
/// The equality thunk is generated for the concrete element type and returns
/// non-zero when equal. This runtime entry point deliberately never compares raw
/// bytes, because padding bytes in aggregate values are not semantic.
///
/// # Safety
///
/// - `lhs`/`rhs` may be null; null returns 0.
/// - `eq_fn` must be a valid non-null function pointer matching
///   [`HewVecEqThunk`]. A null callback aborts with a named diagnostic.
/// - Both vector headers must describe readable backing buffers for their live
///   lengths. Mismatched element sizes/kinds return 0; malformed headers abort
///   through the same fail-closed layout-aware trap used by other generic Vec
///   operations.
/// - The backing buffers must not be modified concurrently.
#[no_mangle]
pub unsafe extern "C" fn hew_vec_equals_thunk(
    lhs: *const HewVec,
    rhs: *const HewVec,
    eq_fn: Option<HewVecEqThunk>,
) -> i32 {
    cabi_guard!(lhs.is_null() || rhs.is_null(), 0);
    let Some(eq_fn) = eq_fn else {
        // SAFETY: abort path is safe at the C ABI boundary.
        unsafe { abort_null_eq_fn() }
    };
    // SAFETY: null pointers were rejected above. Header invariants are checked
    // before any element address is formed.
    unsafe {
        let lhs_len = (*lhs).len;
        let rhs_len = (*rhs).len;
        if (*lhs).front > (*lhs).cap
            || (*rhs).front > (*rhs).cap
            || lhs_len > (*lhs).cap - (*lhs).front
            || rhs_len > (*rhs).cap - (*rhs).front
        {
            abort_layout_aware_operation();
        }
        if (lhs_len > 0 && (*lhs).data.is_null()) || (rhs_len > 0 && (*rhs).data.is_null()) {
            abort_layout_aware_operation();
        }
        if lhs_len != rhs_len {
            return 0;
        }
        if (*lhs).elem_size != (*rhs).elem_size || (*lhs).elem_kind != (*rhs).elem_kind {
            return 0;
        }
        let elem_size = (*lhs).elem_size;
        let lhs_data = (*lhs).data;
        let rhs_data = (*rhs).data;
        for i in 0..lhs_len {
            let lhs_elem = lhs_data.add(i * elem_size).cast::<core::ffi::c_void>();
            let rhs_elem = rhs_data.add(i * elem_size).cast::<core::ffi::c_void>();
            if eq_fn(lhs_elem, rhs_elem) == 0 {
                return 0;
            }
        }
        1
    }
}

/// Compare elements of an owned-element Vec using a caller-provided equality
/// thunk. The comparison borrows each live slot; it does not clone or drop
/// elements and therefore preserves the owned Vec's descriptor discipline.
///
/// # Safety
///
/// - `v` may be null; null returns 0.
/// - `val` may be null; null returns 0. Otherwise it must point to one
///   readable element blob.
/// - `eq_fn` must be a valid non-null function pointer matching
///   [`HewVecEqThunk`]. A null callback aborts with a named diagnostic.
/// - `v` must be an owned-element `HewVec` created with
///   [`hew_vec_new_with_elem_layout`].
#[no_mangle]
pub unsafe extern "C" fn hew_vec_contains_owned(
    v: *const HewVec,
    val: *const core::ffi::c_void,
    eq_fn: Option<HewVecEqThunk>,
) -> i32 {
    cabi_guard!(v.is_null() || val.is_null(), 0);
    let Some(eq_fn) = eq_fn else {
        // SAFETY: abort path is safe at the C ABI boundary.
        unsafe { abort_null_eq_fn() }
    };
    // SAFETY: null pointers were rejected above; owned_descriptor validates the
    // stamped descriptor before we inspect slots.
    unsafe {
        let layout = owned_descriptor(v);
        let len = (*v).len;
        if (*v).front > (*v).cap || len > (*v).cap - (*v).front || (len > 0 && (*v).data.is_null())
        {
            abort_layout_aware_operation();
        }
        let elem_size = layout.size;
        let data = (*v).data;
        for i in 0..len {
            let elem_ptr = data.add(i * elem_size).cast::<core::ffi::c_void>();
            if eq_fn(elem_ptr, val) != 0 {
                return 1;
            }
        }
        0
    }
}

/// Test membership using the selected element equality without taking either
/// input's ownership. Equality may fail; its exact status and fault propagate
/// without reading its output or publishing a membership result.
///
/// # Safety
///
/// `v` must be a live descriptor-backed vector and `val` must point to a value
/// of its element type. `eq_fn` must compare borrowed elements using the checked
/// equality ABI. Neither input may be mutated during the call. Result and fault
/// outputs must be non-null, aligned, writable and disjoint from all inputs.
/// Status zero initializes `present_out` and clears `fault_out`; nonzero status
/// leaves `present_out` untouched and transfers the callback's fault owner.
#[no_mangle]
pub unsafe extern "C" fn hew_vec_contains_checked(
    v: *const HewVec,
    val: *const c_void,
    eq_fn: hew_cabi::map::HewMapKeyEqThunk,
    present_out: *mut bool,
    fault_out: *mut *mut c_void,
) -> i32 {
    cabi_guard!(
        v.is_null() || val.is_null() || present_out.is_null() || fault_out.is_null(),
        hew_cabi::managed::UNDESCRIBED
    );
    // SAFETY: the caller provides a live vector and readable element storage.
    unsafe {
        let layout = owned_descriptor(v);
        let len = (*v).len;
        if (*v).elem_size != layout.size
            || (*v).front > (*v).cap
            || len > (*v).cap - (*v).front
            || (len > 0 && (*v).data.is_null())
        {
            abort_layout_aware_operation();
        }
        for index in 0..len {
            let element = (*v).data.add(index * layout.size).cast::<c_void>();
            let mut equal = false;
            let status = eq_fn(element, val, &raw mut equal, fault_out);
            if status != 0 {
                return status;
            }
            if equal {
                *present_out = true;
                *fault_out = ptr::null_mut();
                return 0;
            }
        }
        *present_out = false;
        *fault_out = ptr::null_mut();
        0
    }
}

// ---------------------------------------------------------------------------
// Reverse
// ---------------------------------------------------------------------------

/// Reverse an i32 vec in place.
///
/// # Safety
///
/// `v` must be a valid i32 `HewVec` pointer (or null).
#[no_mangle]
pub unsafe extern "C" fn hew_vec_reverse_i32(v: *mut HewVec) {
    cabi_guard!(v.is_null());
    // SAFETY: caller guarantees `v` is a valid i32 HewVec.
    unsafe {
        let len = (*v).len;
        if len <= 1 {
            return;
        }
        hew_vec_make_unique(v);
        let slice = core::slice::from_raw_parts_mut((*v).data.cast::<i32>(), len);
        slice.reverse();
    }
}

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
    fn test_vec_new_and_len() {
        // SAFETY: FFI calls use valid vec pointer returned by hew_vec_new.
        unsafe {
            let v = hew_vec_new();
            assert!(!v.is_null());
            assert_eq!(hew_vec_len(v), 0);
            assert!(hew_vec_is_empty(v));
            hew_vec_free(v);
        }
    }

    #[test]
    fn test_vec_bool_stores_one_byte_values() {
        // SAFETY: FFI calls use valid vec pointer returned by hew_vec_new_bool.
        unsafe {
            let v = hew_vec_new_bool();
            hew_vec_push_bool(v, true);
            hew_vec_push_bool(v, false);
            hew_vec_push_bool(v, true);

            assert_eq!((*v).elem_size, 1);
            assert_eq!(hew_vec_len(v), 3);
            assert!(hew_vec_get_bool(v, 0));
            assert!(!hew_vec_get_bool(v, 1));
            assert!(hew_vec_get_bool(v, 2));

            let bytes = core::slice::from_raw_parts((*v).data.cast::<u8>(), (*v).len);
            assert_eq!(bytes, &[1, 0, 1]);

            hew_vec_set_bool(v, 1, true);
            let bytes = core::slice::from_raw_parts((*v).data.cast::<u8>(), (*v).len);
            assert_eq!(bytes, &[1, 1, 1]);
            assert!(hew_vec_pop_bool(v));
            assert_eq!(hew_vec_len(v), 2);
            hew_vec_free(v);
        }
    }

    #[test]
    fn narrow_width_vecs_round_trip_exact_values() {
        // SAFETY: FFI calls use valid vec pointers returned by typed constructors.
        unsafe {
            let i8s = hew_vec_new_i8();
            hew_vec_push_i8(i8s, -128);
            hew_vec_push_i8(i8s, -1);
            hew_vec_push_i8(i8s, 127);
            assert_eq!((*i8s).elem_size, 1);
            assert_eq!(hew_vec_get_i8(i8s, 0), -128);
            assert_eq!(hew_vec_get_i8(i8s, 1), -1);
            hew_vec_set_i8(i8s, 1, 42);
            assert_eq!(hew_vec_get_i8(i8s, 1), 42);
            assert_eq!(hew_vec_pop_i8(i8s), 127);
            hew_vec_free(i8s);

            let u8s = hew_vec_new_u8();
            hew_vec_push_u8(u8s, 0);
            hew_vec_push_u8(u8s, 200);
            hew_vec_push_u8(u8s, u8::MAX);
            assert_eq!((*u8s).elem_size, 1);
            assert_eq!(hew_vec_get_u8(u8s, 1), 200);
            hew_vec_set_u8(u8s, 0, 255);
            assert_eq!(hew_vec_get_u8(u8s, 0), 255);
            assert_eq!(hew_vec_pop_u8(u8s), u8::MAX);
            hew_vec_free(u8s);

            let i16s = hew_vec_new_i16();
            hew_vec_push_i16(i16s, -32_768);
            hew_vec_push_i16(i16s, -1234);
            hew_vec_push_i16(i16s, 32_767);
            assert_eq!((*i16s).elem_size, 2);
            assert_eq!(hew_vec_get_i16(i16s, 0), -32_768);
            assert_eq!(hew_vec_get_i16(i16s, 1), -1234);
            hew_vec_set_i16(i16s, 1, 1234);
            assert_eq!(hew_vec_get_i16(i16s, 1), 1234);
            assert_eq!(hew_vec_pop_i16(i16s), 32_767);
            hew_vec_free(i16s);

            let u16s = hew_vec_new_u16();
            hew_vec_push_u16(u16s, 0);
            hew_vec_push_u16(u16s, 50_000);
            hew_vec_push_u16(u16s, u16::MAX);
            assert_eq!((*u16s).elem_size, 2);
            assert_eq!(hew_vec_get_u16(u16s, 1), 50_000);
            hew_vec_set_u16(u16s, 0, 65_535);
            assert_eq!(hew_vec_get_u16(u16s, 0), 65_535);
            assert_eq!(hew_vec_pop_u16(u16s), u16::MAX);
            hew_vec_free(u16s);

            let f32s = hew_vec_new_f32();
            hew_vec_push_f32(f32s, -1.5);
            hew_vec_push_f32(f32s, 2.5);
            hew_vec_push_f32(f32s, 3.25);
            assert_eq!((*f32s).elem_size, 4);
            assert!((hew_vec_get_f32(f32s, 0) - -1.5).abs() < f32::EPSILON);
            assert!((hew_vec_get_f32(f32s, 1) - 2.5).abs() < f32::EPSILON);
            hew_vec_set_f32(f32s, 1, 4.5);
            assert!((hew_vec_get_f32(f32s, 1) - 4.5).abs() < f32::EPSILON);
            assert!((hew_vec_pop_f32(f32s) - 3.25).abs() < f32::EPSILON);
            hew_vec_free(f32s);
        }
    }

    #[test]
    fn test_vec_push_get_and_set_typed() {
        // SAFETY: FFI calls use valid vec pointers and header-aware C strings.
        unsafe {
            let v32 = hew_vec_new();
            hew_vec_push_i32(v32, 10);
            hew_vec_push_i32(v32, 20);
            hew_vec_push_i32(v32, 30);
            assert_eq!(hew_vec_len(v32), 3);
            assert_eq!(hew_vec_get_i32(v32, 0), 10);
            assert_eq!(hew_vec_get_i32(v32, 1), 20);
            assert_eq!(hew_vec_get_i32(v32, 2), 30);
            hew_vec_free(v32);

            let v32_set = hew_vec_new();
            hew_vec_push_i32(v32_set, 10);
            hew_vec_push_i32(v32_set, 20);
            hew_vec_push_i32(v32_set, 30);
            hew_vec_set_i32(v32_set, 0, 99);
            assert_eq!(hew_vec_get_i32(v32_set, 0), 99);
            assert_eq!(hew_vec_get_i32(v32_set, 1), 20);
            assert_eq!(hew_vec_get_i32(v32_set, 2), 30);
            hew_vec_free(v32_set);

            let v64 = hew_vec_new_i64();
            hew_vec_push_i64(v64, 100);
            hew_vec_push_i64(v64, 200);
            assert_eq!(hew_vec_len(v64), 2);
            assert_eq!(hew_vec_get_i64(v64, 0), 100);
            assert_eq!(hew_vec_get_i64(v64, 1), 200);
            hew_vec_free(v64);

            let doubles = hew_vec_new_f64();
            hew_vec_push_f64(doubles, 1.5);
            hew_vec_push_f64(doubles, 2.5);
            assert_eq!(hew_vec_len(doubles), 2);
            assert!((hew_vec_get_f64(doubles, 0) - 1.5).abs() < f64::EPSILON);
            assert!((hew_vec_get_f64(doubles, 1) - 2.5).abs() < f64::EPSILON);
            hew_vec_free(doubles);

            let vs = hew_vec_new_str();
            let s1 = hew_string("hello");
            let s2 = hew_string("world");
            hew_vec_push_str(vs, s1);
            hew_vec_push_str(vs, s2);
            release_string_element(s1);
            release_string_element(s2);
            assert_eq!(hew_vec_len(vs), 2);
            for (idx, expected) in [(0, "hello"), (1, "world")] {
                let r = hew_vec_get_str(vs, idx);
                assert!(!r.is_null());
                assert_eq!(string_as_str(r), expected);
                release_string_element(r.cast_mut());
            }
            hew_vec_free(vs);
        }
    }

    #[test]
    fn test_vec_pop_typed() {
        // SAFETY: FFI calls use valid vec pointers and header-aware C strings.
        unsafe {
            let v32 = hew_vec_new();
            hew_vec_push_i32(v32, 10);
            hew_vec_push_i32(v32, 20);
            assert_eq!(hew_vec_pop_i32(v32), 20);
            assert_eq!(hew_vec_len(v32), 1);
            hew_vec_free(v32);

            let v64 = hew_vec_new_i64();
            hew_vec_push_i64(v64, 100);
            hew_vec_push_i64(v64, 200);
            assert_eq!(hew_vec_pop_i64(v64), 200);
            assert_eq!(hew_vec_len(v64), 1);
            hew_vec_free(v64);

            let vs = hew_vec_new_str();
            let s1 = hew_string("hello");
            let s2 = hew_string("world");
            hew_vec_push_str(vs, s1);
            hew_vec_push_str(vs, s2);
            release_string_element(s1);
            release_string_element(s2);
            let popped = hew_vec_pop_str(vs);
            assert!(!popped.is_null());
            assert_eq!(string_as_str(popped), "world");
            assert_eq!(hew_vec_len(vs), 1);
            release_string_element(popped.cast_mut());
            hew_vec_free(vs);

            let doubles = hew_vec_new_f64();
            hew_vec_push_f64(doubles, 1.5);
            hew_vec_push_f64(doubles, 2.5);
            assert!((hew_vec_pop_f64(doubles) - 2.5).abs() < f64::EPSILON);
            assert_eq!(hew_vec_len(doubles), 1);
            hew_vec_free(doubles);

            let vptr = hew_vec_new_ptr();
            let ptr1 = 0x1234usize as *mut core::ffi::c_void;
            let ptr2 = 0x5678usize as *mut core::ffi::c_void;
            hew_vec_push_ptr(vptr, ptr1);
            hew_vec_push_ptr(vptr, ptr2);
            assert_eq!(hew_vec_pop_ptr(vptr), ptr2);
            assert_eq!(hew_vec_len(vptr), 1);
            hew_vec_free(vptr);
        }
    }

    #[test]
    fn test_vec_push_get_generic() {
        #[repr(C)]
        struct Payload {
            a: u64,
            b: u64,
        }

        // SAFETY: FFI calls use valid vec pointer and stack-allocated payloads.
        unsafe {
            let v = hew_vec_new_generic(i64::try_from(core::mem::size_of::<Payload>()).unwrap(), 0);
            let payload = Payload {
                a: 0x0123_4567_89ab_cdef,
                b: 0xfedc_ba98_7654_3210,
            };
            hew_vec_push_generic(v, (&raw const payload).cast());

            let raw = hew_vec_get_generic(v, 0);
            assert!(!raw.is_null());

            let expected = core::slice::from_raw_parts(
                (&raw const payload).cast::<u8>(),
                core::mem::size_of::<Payload>(),
            );
            let mut out = [0u8; core::mem::size_of::<Payload>()];
            core::ptr::copy_nonoverlapping(raw.cast::<u8>(), out.as_mut_ptr(), out.len());
            assert_eq!(out.as_slice(), expected);
            hew_vec_free(v);
        }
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
        // SAFETY: FFI calls use a valid vec; the set is intentionally OOB.
        unsafe {
            let v = hew_vec_new();
            hew_vec_push_i32(v, 7);
            hew_vec_set_i32(v, 1, 9);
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
            let v = hew_vec_new();
            let _ = hew_vec_pop_i32(v);
        }
    }

    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    #[cfg_attr(
        miri,
        ignore = "spawns a subprocess to observe the trap exit; Miri cannot posix_spawn"
    )]
    fn test_vec_remove_i32_oob_traps_main_context() {
        let output = run_vec_death_helper("vec::tests::_helper_vec_remove_i32_oob");
        assert_eq!(
            output.status.code(),
            Some(1),
            "out-of-bounds Vec.remove() must exit 1 without actor context"
        );
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            stderr.contains("PANIC: Vec.remove() index 1 out of bounds (len 1)"),
            "out-of-bounds Vec.remove() must report index and len; got: {stderr}"
        );
        assert!(
            stderr.contains("hew: failure: IndexOutOfBounds (205)"),
            "out-of-bounds Vec.remove() must route through the trap code; got: {stderr}"
        );
    }

    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    fn _helper_vec_remove_i32_oob() {
        if std::env::var("HEW_DEATH_TEST").map_or(true, |value| {
            value != "vec::tests::_helper_vec_remove_i32_oob"
        }) {
            return;
        }
        // SAFETY: FFI calls use a valid vec; the remove is intentionally OOB.
        unsafe {
            let v = hew_vec_new();
            hew_vec_push_i32(v, 7);
            hew_vec_remove_at_i32(v, 1);
        }
    }

    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    #[cfg_attr(
        miri,
        ignore = "spawns a subprocess to observe the trap exit; Miri cannot posix_spawn"
    )]
    fn test_vec_get_generic_oob() {
        let status = std::process::Command::new(std::env::current_exe().unwrap())
            .args(["--exact", "vec::tests::_helper_vec_get_generic_oob"])
            .env("RUST_TEST_THREADS", "1")
            .env("HEW_DEATH_TEST", "_helper_vec_get_generic_oob")
            .output()
            .unwrap();
        assert!(
            !status.status.success(),
            "out-of-bounds get must terminate abnormally"
        );
        assert!(
            String::from_utf8_lossy(&status.stderr)
                .contains("PANIC: Vec.get() index 1 out of bounds (len 1)"),
            "out-of-bounds get must report the vec bounds panic"
        );
    }

    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    fn _helper_vec_get_generic_oob() {
        #[repr(C)]
        struct Payload {
            a: u64,
            b: u64,
        }
        if std::env::var("HEW_DEATH_TEST").map_or(true, |v| v != "_helper_vec_get_generic_oob") {
            return;
        }
        // SAFETY: FFI calls use valid vec pointer and stack-allocated payload.
        unsafe {
            let v = hew_vec_new_generic(i64::try_from(core::mem::size_of::<Payload>()).unwrap(), 0);
            let payload = Payload { a: 1, b: 2 };
            hew_vec_push_generic(v, (&raw const payload).cast());
            let _ = hew_vec_get_generic(v, 1);
        }
    }

    #[test]
    fn test_vec_clear() {
        // SAFETY: FFI calls use valid vec pointer returned by hew_vec_new.
        unsafe {
            let v = hew_vec_new();
            hew_vec_push_i32(v, 1);
            hew_vec_push_i32(v, 2);
            hew_vec_push_i32(v, 3);
            hew_vec_clear(v);
            assert_eq!(hew_vec_len(v), 0);
            assert!(hew_vec_is_empty(v));
            hew_vec_free(v);
        }
    }

    #[test]
    fn test_vec_sort_i32() {
        // SAFETY: FFI calls use valid vec pointer returned by hew_vec_new.
        unsafe {
            let v = hew_vec_new();
            hew_vec_push_i32(v, 3);
            hew_vec_push_i32(v, 1);
            hew_vec_push_i32(v, 2);
            hew_vec_sort_i32(v);
            assert_eq!(hew_vec_get_i32(v, 0), 1);
            assert_eq!(hew_vec_get_i32(v, 1), 2);
            assert_eq!(hew_vec_get_i32(v, 2), 3);
            hew_vec_free(v);
        }
    }

    #[test]
    fn test_vec_contains_i32() {
        // SAFETY: FFI calls use valid vec pointer returned by hew_vec_new.
        unsafe {
            let v = hew_vec_new();
            hew_vec_push_i32(v, 10);
            hew_vec_push_i32(v, 20);
            assert_eq!(hew_vec_contains_i32(v, 10), 1);
            assert_eq!(hew_vec_contains_i32(v, 20), 1);
            assert_eq!(hew_vec_contains_i32(v, 30), 0);
            hew_vec_free(v);
        }
    }

    #[test]
    fn test_vec_remove_i32() {
        // SAFETY: FFI calls use valid vec pointer returned by hew_vec_new.
        unsafe {
            let v = hew_vec_new();
            hew_vec_push_i32(v, 10);
            hew_vec_push_i32(v, 20);
            hew_vec_push_i32(v, 30);
            hew_vec_remove_i32(v, 20);
            assert_eq!(hew_vec_len(v), 2);
            assert_eq!(hew_vec_get_i32(v, 0), 10);
            assert_eq!(hew_vec_get_i32(v, 1), 30);
            hew_vec_free(v);
        }
    }

    #[test]
    fn test_vec_clone() {
        // SAFETY: FFI calls use valid vec pointers returned by hew_vec_new/hew_vec_clone.
        unsafe {
            let v = hew_vec_new();
            hew_vec_push_i32(v, 1);
            hew_vec_push_i32(v, 2);
            let cloned = hew_vec_clone(v);
            assert_eq!(hew_vec_len(cloned), 2);
            assert_eq!(hew_vec_get_i32(cloned, 0), 1);
            assert_eq!(hew_vec_get_i32(cloned, 1), 2);
            // Mutating original doesn't affect clone
            hew_vec_set_i32(v, 0, 99);
            assert_eq!(hew_vec_get_i32(cloned, 0), 1);
            hew_vec_free(v);
            hew_vec_free(cloned);
        }
    }

    #[test]
    fn test_vec_swap() {
        // SAFETY: FFI calls use valid vec pointer returned by hew_vec_new.
        unsafe {
            let v = hew_vec_new();
            hew_vec_push_i32(v, 10);
            hew_vec_push_i32(v, 20);
            hew_vec_push_i32(v, 30);
            hew_vec_swap(v, 0, 2);
            assert_eq!(hew_vec_get_i32(v, 0), 30);
            assert_eq!(hew_vec_get_i32(v, 2), 10);
            hew_vec_free(v);
        }
    }

    #[test]
    fn test_vec_truncate() {
        // SAFETY: FFI calls use valid vec pointer returned by hew_vec_new.
        unsafe {
            let v = hew_vec_new();
            hew_vec_push_i32(v, 1);
            hew_vec_push_i32(v, 2);
            hew_vec_push_i32(v, 3);
            hew_vec_push_i32(v, 4);
            hew_vec_truncate(v, 2);
            assert_eq!(hew_vec_len(v), 2);
            assert_eq!(hew_vec_get_i32(v, 0), 1);
            assert_eq!(hew_vec_get_i32(v, 1), 2);
            hew_vec_free(v);
        }
    }

    #[test]
    fn test_vec_many_pushes() {
        // SAFETY: FFI calls use valid vec pointer returned by hew_vec_new.
        unsafe {
            let v = hew_vec_new();
            for i in 0..100 {
                hew_vec_push_i32(v, i);
            }
            assert_eq!(hew_vec_len(v), 100);
            assert_eq!(hew_vec_get_i32(v, 0), 0);
            assert_eq!(hew_vec_get_i32(v, 99), 99);
            hew_vec_free(v);
        }
    }

    #[test]
    fn test_vec_reverse_i32() {
        // SAFETY: FFI calls use valid vec pointer returned by hew_vec_new.
        unsafe {
            let v = hew_vec_new();
            hew_vec_push_i32(v, 1);
            hew_vec_push_i32(v, 2);
            hew_vec_push_i32(v, 3);
            let saved = hew_vec_clone(v);
            hew_vec_reverse_i32(v);
            assert_eq!(hew_vec_get_i32(v, 0), 3);
            assert_eq!(hew_vec_get_i32(v, 1), 2);
            assert_eq!(hew_vec_get_i32(v, 2), 1);
            assert_eq!(hew_vec_get_i32(saved, 0), 1);
            assert_eq!(hew_vec_get_i32(saved, 2), 3);
            hew_vec_free(saved);
            hew_vec_free(v);
        }
    }

    // ------------------------------------------------------------------
    // Range-slice (C-3): hew_vec_slice_range_T
    // ------------------------------------------------------------------

    #[test]
    fn slice_range_bytesize_preserves_one_two_and_four_byte_elements() {
        // SAFETY: FFI calls use valid plain vec pointers returned by typed constructors.
        unsafe {
            let i8s = hew_vec_new_i8();
            hew_vec_push_i8(i8s, -5);
            hew_vec_push_i8(i8s, -1);
            hew_vec_push_i8(i8s, 7);
            let i8_sub = hew_vec_slice_range_bytesize(i8s, 1, 3);
            assert_eq!((*i8_sub).elem_size, 1);
            assert_eq!(hew_vec_len(i8_sub), 2);
            assert_eq!(hew_vec_get_i8(i8_sub, 0), -1);
            assert_eq!(hew_vec_get_i8(i8_sub, 1), 7);
            hew_vec_free(i8_sub);
            hew_vec_free(i8s);

            let u16s = hew_vec_new_u16();
            hew_vec_push_u16(u16s, 10);
            hew_vec_push_u16(u16s, 50_000);
            hew_vec_push_u16(u16s, 65_535);
            let u16_sub = hew_vec_slice_range_bytesize(u16s, 0, 2);
            assert_eq!((*u16_sub).elem_size, 2);
            assert_eq!(hew_vec_len(u16_sub), 2);
            assert_eq!(hew_vec_get_u16(u16_sub, 0), 10);
            assert_eq!(hew_vec_get_u16(u16_sub, 1), 50_000);
            hew_vec_free(u16_sub);
            hew_vec_free(u16s);

            let f32s = hew_vec_new_f32();
            hew_vec_push_f32(f32s, 1.25);
            hew_vec_push_f32(f32s, 2.5);
            hew_vec_push_f32(f32s, 4.75);
            let f32_sub = hew_vec_slice_range_bytesize(f32s, 1, 2);
            assert_eq!((*f32_sub).elem_size, 4);
            assert_eq!(hew_vec_len(f32_sub), 1);
            assert!((hew_vec_get_f32(f32_sub, 0) - 2.5).abs() < f32::EPSILON);
            hew_vec_free(f32_sub);
            hew_vec_free(f32s);
        }
    }

    #[test]
    fn slice_range_bytesize_empty_keeps_element_stride() {
        // SAFETY: FFI calls use valid plain vec pointers returned by typed constructors.
        unsafe {
            let v = hew_vec_new_i16();
            hew_vec_push_i16(v, 12);
            let sub = hew_vec_slice_range_bytesize(v, 1, 1);
            assert_eq!(hew_vec_len(sub), 0);
            assert_eq!((*sub).elem_size, 2);
            hew_vec_free(sub);
            hew_vec_free(v);
        }
    }

    #[test]
    fn slice_range_i64_returns_fresh_vec_with_subrange_elements() {
        // SAFETY: FFI calls use valid vec pointer returned by hew_vec_new_i64.
        unsafe {
            let v = hew_vec_new_i64();
            for i in 0..5_i64 {
                hew_vec_push_i64(v, 10 * (i + 1));
            }
            // [10, 20, 30, 40, 50]
            let sub = hew_vec_slice_range_i64(v, 1, 4); // [20, 30, 40]
            assert!(!sub.is_null());
            assert_ne!(sub, v, "slice must allocate a fresh Vec, not alias");
            assert_eq!(hew_vec_len(sub), 3);
            assert_eq!(hew_vec_get_i64(sub, 0), 20);
            assert_eq!(hew_vec_get_i64(sub, 1), 30);
            assert_eq!(hew_vec_get_i64(sub, 2), 40);
            hew_vec_free(sub);
            // Original vec must be untouched.
            assert_eq!(hew_vec_len(v), 5);
            hew_vec_free(v);
        }
    }

    #[test]
    fn slice_range_i64_empty_range_returns_empty_vec() {
        // SAFETY: FFI calls use valid vec pointer.
        unsafe {
            let v = hew_vec_new_i64();
            hew_vec_push_i64(v, 1);
            hew_vec_push_i64(v, 2);
            let sub = hew_vec_slice_range_i64(v, 1, 1);
            assert!(!sub.is_null());
            assert_eq!(hew_vec_len(sub), 0);
            hew_vec_free(sub);
            hew_vec_free(v);
        }
    }

    #[test]
    fn slice_range_i64_full_range_clones_all_elements() {
        // SAFETY: FFI calls use valid vec pointer.
        unsafe {
            let v = hew_vec_new_i64();
            hew_vec_push_i64(v, 7);
            hew_vec_push_i64(v, 11);
            let sub = hew_vec_slice_range_i64(v, 0, 2);
            assert_eq!(hew_vec_len(sub), 2);
            assert_eq!(hew_vec_get_i64(sub, 0), 7);
            assert_eq!(hew_vec_get_i64(sub, 1), 11);
            hew_vec_free(sub);
            hew_vec_free(v);
        }
    }

    #[test]
    fn slice_range_f64_returns_fresh_vec() {
        // SAFETY: FFI calls use valid vec pointer.
        unsafe {
            let v = hew_vec_new_f64();
            hew_vec_push_f64(v, 1.5);
            hew_vec_push_f64(v, 2.5);
            hew_vec_push_f64(v, 3.5);
            let sub = hew_vec_slice_range_f64(v, 0, 2);
            assert_eq!(hew_vec_len(sub), 2);
            assert!((hew_vec_get_f64(sub, 0) - 1.5).abs() < f64::EPSILON);
            assert!((hew_vec_get_f64(sub, 1) - 2.5).abs() < f64::EPSILON);
            hew_vec_free(sub);
            hew_vec_free(v);
        }
    }

    #[test]
    fn slice_range_i32_returns_fresh_vec() {
        // SAFETY: FFI calls use valid vec pointer.
        unsafe {
            let v = hew_vec_new();
            hew_vec_push_i32(v, 100);
            hew_vec_push_i32(v, 200);
            hew_vec_push_i32(v, 300);
            let sub = hew_vec_slice_range_i32(v, 1, 3);
            assert_eq!(hew_vec_len(sub), 2);
            assert_eq!(hew_vec_get_i32(sub, 0), 200);
            assert_eq!(hew_vec_get_i32(sub, 1), 300);
            hew_vec_free(sub);
            hew_vec_free(v);
        }
    }

    // ------------------------------------------------------------------
    // Layout-backed Vec::remove (hew_vec_remove_at_layout)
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
    unsafe fn push_point(v: *mut HewVec, x: i64, y: i64, layout: &HewTypeLayout) {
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
        // SAFETY: caller guarantees v, index, and layout are valid.
        let ptr =
            unsafe { hew_vec_get_layout(v, index, (&raw const *layout).cast()).cast::<Point>() };
        // SAFETY: hew_vec_get_layout returns a valid pointer to the element.
        let p = unsafe { &*ptr };
        (p.x, p.y)
    }

    #[test]
    fn vec_remove_at_layout_removes_middle_element() {
        let layout = point_layout();
        // SAFETY: all FFI calls use valid layout-backed HewVec and Plain Point layout.
        unsafe {
            let v = hew_vec_new_with_layout(&raw const layout);
            push_point(v, 1, 2, &layout);
            push_point(v, 3, 4, &layout);
            push_point(v, 5, 6, &layout);

            let mut out: (i64, i64) = (0, 0);
            let status = hew_vec_remove_at_layout(v, 1, (&raw mut out).cast(), &raw const layout);
            assert_eq!(status, 1, "remove should report success");
            // The removed element is MOVED into `out` (Point { x: 3, y: 4 }).
            assert_eq!(out, (3, 4), "moved-out element must be the removed Point");

            assert_eq!(hew_vec_len(v), 2, "len should be 2 after removing middle");
            assert_eq!(get_point(v, 0, &layout), (1, 2), "first element unchanged");
            assert_eq!(
                get_point(v, 1, &layout),
                (5, 6),
                "last element shifted left"
            );

            hew_vec_free(v);
        }
    }

    #[test]
    fn vec_remove_at_layout_removes_first_element() {
        let layout = point_layout();
        // SAFETY: all FFI calls use valid layout-backed HewVec and Plain Point layout.
        unsafe {
            let v = hew_vec_new_with_layout(&raw const layout);
            push_point(v, 10, 20, &layout);
            push_point(v, 30, 40, &layout);
            push_point(v, 50, 60, &layout);

            let mut out: (i64, i64) = (0, 0);
            let status = hew_vec_remove_at_layout(v, 0, (&raw mut out).cast(), &raw const layout);
            assert_eq!(status, 1, "remove should report success");
            assert_eq!(out, (10, 20), "moved-out element must be the removed Point");

            assert_eq!(hew_vec_len(v), 2, "len should be 2 after removing first");
            assert_eq!(
                get_point(v, 0, &layout),
                (30, 40),
                "second element now first"
            );
            assert_eq!(
                get_point(v, 1, &layout),
                (50, 60),
                "third element now second"
            );

            hew_vec_free(v);
        }
    }

    #[test]
    fn vec_remove_at_layout_removes_last_element() {
        let layout = point_layout();
        // SAFETY: all FFI calls use valid layout-backed HewVec and Plain Point layout.
        unsafe {
            let v = hew_vec_new_with_layout(&raw const layout);
            push_point(v, 7, 8, &layout);
            push_point(v, 9, 10, &layout);

            let mut out: (i64, i64) = (0, 0);
            let status = hew_vec_remove_at_layout(v, 1, (&raw mut out).cast(), &raw const layout);
            assert_eq!(status, 1, "remove should report success");
            assert_eq!(out, (9, 10), "moved-out element must be the removed Point");

            assert_eq!(hew_vec_len(v), 1, "len should be 1 after removing last");
            assert_eq!(get_point(v, 0, &layout), (7, 8), "first element unchanged");

            hew_vec_free(v);
        }
    }

    #[test]
    fn vec_remove_at_layout_single_element_leaves_empty_vec() {
        let layout = point_layout();
        // SAFETY: all FFI calls use valid layout-backed HewVec and Plain Point layout.
        unsafe {
            let v = hew_vec_new_with_layout(&raw const layout);
            push_point(v, 42, 99, &layout);

            let mut out: (i64, i64) = (0, 0);
            let status = hew_vec_remove_at_layout(v, 0, (&raw mut out).cast(), &raw const layout);
            assert_eq!(status, 1, "remove should report success");
            assert_eq!(out, (42, 99), "moved-out element must be the removed Point");

            assert_eq!(
                hew_vec_len(v),
                0,
                "vec should be empty after removing sole element"
            );
            assert!(hew_vec_is_empty(v));

            hew_vec_free(v);
        }
    }

    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    #[cfg_attr(
        miri,
        ignore = "spawns a subprocess to observe the trap exit; Miri cannot posix_spawn"
    )]
    fn vec_remove_at_layout_oob_aborts() {
        let status = std::process::Command::new(std::env::current_exe().unwrap())
            .args(["--exact", "vec::tests::_helper_vec_remove_at_layout_oob"])
            .env("RUST_TEST_THREADS", "1")
            .env("HEW_DEATH_TEST", "_helper_vec_remove_at_layout_oob")
            .output()
            .unwrap();
        assert!(
            !status.status.success(),
            "out-of-bounds layout remove must terminate abnormally"
        );
        let stderr = String::from_utf8_lossy(&status.stderr);
        assert!(
            stderr.contains("PANIC: Vec.remove() index 1 out of bounds (len 1)"),
            "out-of-bounds remove must report the vec bounds panic; got: {stderr}"
        );
    }

    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    fn _helper_vec_remove_at_layout_oob() {
        if std::env::var("HEW_DEATH_TEST").map_or(true, |v| v != "_helper_vec_remove_at_layout_oob")
        {
            return;
        }
        let layout = point_layout();
        // SAFETY: FFI calls use valid layout-backed HewVec and Plain Point layout.
        unsafe {
            let v = hew_vec_new_with_layout(&raw const layout);
            push_point(v, 1, 2, &layout);
            let mut out: (i64, i64) = (0, 0);
            // index 1 is out of bounds for a single-element vec
            hew_vec_remove_at_layout(v, 1, (&raw mut out).cast(), &raw const layout);
        }
    }

    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    #[cfg_attr(
        miri,
        ignore = "spawns a subprocess to observe the trap exit; Miri cannot posix_spawn"
    )]
    fn vec_remove_at_layout_layout_managed_aborts() {
        // Non-Plain (LayoutManaged) layout must fail closed — the BitCopy
        // operation gate must abort rather than corrupt ownership.
        let status = std::process::Command::new(std::env::current_exe().unwrap())
            .args([
                "--exact",
                "vec::tests::_helper_vec_remove_at_layout_managed",
            ])
            .env("RUST_TEST_THREADS", "1")
            .env("HEW_DEATH_TEST", "_helper_vec_remove_at_layout_managed")
            .output()
            .unwrap();
        assert!(
            !status.status.success(),
            "LayoutManaged remove must terminate abnormally"
        );
        let stderr = String::from_utf8_lossy(&status.stderr);
        assert!(
            stderr.contains("HewTypeLayout LayoutManaged requires HewValueLayout thunks"),
            "LayoutManaged remove must report the fail-closed diagnostic; got: {stderr}"
        );
    }

    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    fn _helper_vec_remove_at_layout_managed() {
        if std::env::var("HEW_DEATH_TEST")
            .map_or(true, |v| v != "_helper_vec_remove_at_layout_managed")
        {
            return;
        }
        let layout = HewTypeLayout {
            size: 16,
            align: 8,
            ownership_kind: HewTypeOwnershipKind::LayoutManaged,
        };
        // SAFETY: FFI calls use a valid layout pointer; the abort is expected.
        unsafe {
            let v = hew_vec_new_with_layout(&raw const layout);
            let mut out: (i64, i64) = (0, 0);
            hew_vec_remove_at_layout(v, 0, (&raw mut out).cast(), &raw const layout);
        }
    }

    #[test]
    fn slice_range_str_retains_each_element_so_drops_are_refcount_independent() {
        // SAFETY: FFI calls use valid vec pointer and header-aware C strings.
        unsafe {
            let v = hew_vec_new_str();
            let s1 = hew_string("alpha");
            let s2 = hew_string("beta");
            let s3 = hew_string("gamma");
            hew_vec_push_str(v, s1);
            hew_vec_push_str(v, s2);
            hew_vec_push_str(v, s3);
            release_string_element(s1);
            release_string_element(s2);
            release_string_element(s3);

            let sub = hew_vec_slice_range_str(v, 0, 2);
            assert_eq!(hew_vec_len(sub), 2);
            // Freeing the slice must NOT invalidate strings in the original vec:
            // the slice holds independent *owners* (retained refs); refcounting
            // keeps each shared buffer alive until the original also releases it.
            hew_vec_free(sub);

            let r0 = hew_vec_get_str(v, 0);
            assert_eq!(string_as_str(r0), "alpha");
            release_string_element(r0.cast_mut());
            hew_vec_free(v);
        }
    }

    // ------------------------------------------------------------------
    // String-element COW ownership (W5.011 P2b-vec)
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
    unsafe fn element_refcount(data: *const HewString) -> u32 {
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

    /// Push then clone: the element is copied into the vec (header-aware) and the
    /// clone retains a second owner of that element. Freeing one vec releases one
    /// owner; the element remains readable through the other vec. Freeing the
    /// second vec releases the last owner. The refcount ladder (1→2→1→…→0) is
    /// asserted directly, and `ASan` confirms exactly-once frees with no UAF.
    #[test]
    fn vec_string_element_survives_until_last_owner_freed() {
        // SAFETY: FFI calls use a valid string HewVec and header-aware strings.
        unsafe {
            let v = hew_vec_new_str();
            let s = hew_string("shared");
            hew_vec_push_str(v, s); // vec stores an independent header-aware copy
            release_string_element(s); // caller frees its own buffer

            // The vec is the sole owner of its element copy: rc == 1.
            let e = vec_str_slot(v, 0);
            assert_eq!(element_refcount(e), 1, "vec is the only owner after push");

            // Clone retains a second owner of the SAME element buffer (COW alias).
            let cloned = hew_vec_clone(v);
            assert_eq!(
                vec_str_slot(cloned, 0),
                e,
                "clone aliases the same element buffer (COW), not a deep copy",
            );
            assert_eq!(
                element_refcount(e),
                2,
                "clone must retain: rc 1→2 (fails if hew_string_clone were inert)",
            );

            // Freeing the first vec releases one owner; the element survives at rc 1.
            hew_vec_free(v);
            assert_eq!(
                element_refcount(e),
                1,
                "free releases exactly one owner: rc 2→1 (fails if drop were inert)",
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
            let v = hew_vec_new_str();
            let original = hew_string("original");
            hew_vec_push_str(v, original);
            release_string_element(original);

            let orig_elem = vec_str_slot(v, 0);
            assert_eq!(element_refcount(orig_elem), 1, "sole owner after push");

            let cloned = hew_vec_clone(v); // v and clone share the element owner
            assert_eq!(
                vec_str_slot(cloned, 0),
                orig_elem,
                "clone shares the original element buffer",
            );
            assert_eq!(
                element_refcount(orig_elem),
                2,
                "v and clone co-own the element: rc 1→2",
            );

            // Overwrite the clone's slot 0 — releases its shared owner of the
            // original (rc 2→1, original NOT freed: v still owns it) and stores a
            // freshly copied-in element.
            let replacement = hew_string("replacement");
            hew_vec_set_str(cloned, 0, replacement);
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
            let v = hew_vec_new_str();
            let a = hew_string("a");
            let b = hew_string("b");
            hew_vec_push_str(v, a);
            hew_vec_push_str(v, b);
            release_string_element(a);
            release_string_element(b);

            let elem_b = vec_str_slot(v, 1);
            assert_eq!(element_refcount(elem_b), 1, "sole owner of 'b' before pop");

            let popped = hew_vec_pop_str(v); // ownership transferred to caller
            assert_eq!(popped, elem_b, "pop hands back the vec's buffer");
            // Ownership *moved* — no retain, no release at the pop site: rc stays 1.
            assert_eq!(
                element_refcount(popped),
                1,
                "pop transfers the owner without a retain or release: rc stays 1",
            );
            assert_eq!(string_as_str(popped), "b");
            assert_eq!(hew_vec_len(v), 1);
            // Releasing the popped owner frees it; the vec no longer references it.
            release_string_element(popped.cast_mut());
            // Freeing the vec releases the remaining element "a" exactly once.
            hew_vec_free(v);
        }
    }

    /// Truncate releases each dropped string element exactly once. A clone holds
    /// a co-owner of every element, so the dropped elements' refcounts fall 2→1
    /// (proving release fired without freeing a still-shared buffer); the
    /// surviving prefix is untouched and readable. `ASan` confirms no
    /// double-free or UAF, and free-at-zero when the clone is freed.
    #[test]
    fn vec_truncate_releases_dropped_string_elements() {
        // SAFETY: FFI calls use a valid string HewVec and header-aware strings.
        unsafe {
            let v = hew_vec_new_str();
            let keep = hew_string("keep");
            let drop1 = hew_string("drop1");
            let drop2 = hew_string("drop2");
            hew_vec_push_str(v, keep);
            hew_vec_push_str(v, drop1);
            hew_vec_push_str(v, drop2);
            release_string_element(keep);
            release_string_element(drop1);
            release_string_element(drop2);

            let e_drop1 = vec_str_slot(v, 1);
            let e_drop2 = vec_str_slot(v, 2);

            // Clone retains a co-owner of every element so the dropped ones
            // survive truncation and we can read their refcount afterwards.
            let cloned = hew_vec_clone(v);
            assert_eq!(element_refcount(e_drop1), 2, "v + clone co-own drop1");
            assert_eq!(element_refcount(e_drop2), 2, "v + clone co-own drop2");

            hew_vec_truncate(v, 1); // releases the vec's owners of drop1, drop2
            assert_eq!(hew_vec_len(v), 1);
            assert_eq!(
                element_refcount(e_drop1),
                1,
                "truncate releases v's owner of drop1: rc 2→1 (fails if release inert)",
            );
            assert_eq!(
                element_refcount(e_drop2),
                1,
                "truncate releases v's owner of drop2: rc 2→1 (fails if release inert)",
            );

            let r = hew_vec_get_str(v, 0);
            assert_eq!(string_as_str(r), "keep");
            release_string_element(r.cast_mut());
            hew_vec_free(v);
            // The clone still owns keep, drop1, drop2; freeing it drops each to
            // zero (ASan proves exactly-once frees, no leak of the truncated pair).
            hew_vec_free(cloned);
        }
    }

    /// Fail-closed gate: the untyped generic constructor rejects `String`-kind
    /// (`elem_kind == 1`). The generic byte-copy path performs no copy-in on
    /// ingress and no retain on propagation, but the shared free/clone paths
    /// release `String` elements — accepting a generic string vec would release
    /// owners that were never acquired (refcount underflow → UAF/double-free).
    /// We observe the panic at the `pub(crate)` gate; reached through the
    /// `extern "C"` constructor it is a non-unwinding abort under
    /// `panic = "abort"`.
    #[test]
    #[should_panic(expected = "does not support string elements")]
    fn vec_new_generic_rejects_string_elem_kind() {
        assert_generic_elem_kind_supported(1);
    }

    /// The generic constructor still accepts `Plain` (`elem_kind == 0`) and any
    /// non-string kind, yielding a `Plain` vec — the gate is scoped to `String`.
    #[test]
    fn vec_new_generic_accepts_plain_elem_kind() {
        // SAFETY: Plain-kind generic vec; freed below.
        unsafe {
            let v = hew_vec_new_generic(i64::try_from(core::mem::size_of::<u64>()).unwrap(), 0);
            assert_eq!((*v).elem_kind, ElemKind::Plain);
            hew_vec_free(v);
        }
    }

    // ------------------------------------------------------------------

    #[test]
    fn vec_clone_layout_preserves_metadata_empty_and_independence() {
        #[repr(C)]
        struct Point {
            x: i64,
            y: i64,
        }
        let layout = point_layout();
        // SAFETY: layout is valid and outlives both vecs.
        unsafe {
            let empty = hew_vec_new_with_layout(&raw const layout);
            let cloned_empty = hew_vec_clone_layout(empty, &raw const layout);
            assert!(!cloned_empty.is_null());
            assert_eq!(hew_vec_len(cloned_empty), 0);
            assert_eq!((*cloned_empty).elem_size, layout.size);
            assert!(!(*cloned_empty).layout.is_null());
            hew_vec_free(cloned_empty);
            hew_vec_free(empty);

            let v = hew_vec_new_with_layout(&raw const layout);
            push_point(v, 10, 20, &layout);
            push_point(v, 30, 40, &layout);
            push_point(v, 50, 60, &layout);

            let cloned = hew_vec_clone_layout(v, &raw const layout);
            assert!(!cloned.is_null());
            assert_eq!(hew_vec_len(cloned), 3);
            assert_eq!((*cloned).elem_size, layout.size);
            assert_eq!((*cloned).elem_kind, ElemKind::Plain);
            assert!(!(*cloned).layout.is_null());
            assert_eq!(get_point(cloned, 0, &layout), (10, 20));
            assert_eq!(get_point(cloned, 1, &layout), (30, 40));
            assert_eq!(get_point(cloned, 2, &layout), (50, 60));

            let new_p = Point { x: 99, y: 99 };
            hew_vec_set_layout(v, 0, (&raw const new_p).cast(), (&raw const layout).cast());
            assert_eq!(get_point(cloned, 0, &layout), (10, 20));

            hew_vec_free(cloned);
            hew_vec_free(v);
        }
    }

    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    #[cfg_attr(
        miri,
        ignore = "spawns a subprocess to observe the trap exit; Miri cannot posix_spawn"
    )]
    fn vec_clone_layout_layout_managed_aborts() {
        let status = std::process::Command::new(std::env::current_exe().unwrap())
            .args(["--exact", "vec::tests::_helper_vec_clone_layout_managed"])
            .env("RUST_TEST_THREADS", "1")
            .env("HEW_DEATH_TEST", "_helper_vec_clone_layout_managed")
            .output()
            .unwrap();
        assert!(
            !status.status.success(),
            "LayoutManaged clone must terminate abnormally"
        );
        let stderr = String::from_utf8_lossy(&status.stderr);
        assert!(
            stderr.contains("HewTypeLayout LayoutManaged requires HewValueLayout thunks"),
            "LayoutManaged clone must report the fail-closed diagnostic; got: {stderr}"
        );
    }

    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    fn _helper_vec_clone_layout_managed() {
        if std::env::var("HEW_DEATH_TEST").map_or(true, |v| v != "_helper_vec_clone_layout_managed")
        {
            return;
        }
        let layout = HewTypeLayout {
            size: 16,
            align: 8,
            ownership_kind: HewTypeOwnershipKind::LayoutManaged,
        };
        // SAFETY: FFI calls use a valid layout pointer; the abort is expected.
        unsafe {
            let v = hew_vec_new_with_layout(&raw const layout);
            hew_vec_clone_layout(v, &raw const layout);
        }
    }

    #[test]
    fn vec_clone_owned_plain_primitive_roundtrip() {
        // SAFETY: FFI calls use a valid i64 HewVec (layout absent).
        unsafe {
            let v = hew_vec_new_i64();
            hew_vec_push_i64(v, 11);
            hew_vec_push_i64(v, 22);
            hew_vec_push_i64(v, 33);

            let cloned = hew_vec_clone_owned(v);
            assert!(!cloned.is_null());
            assert_eq!(hew_vec_len(cloned), 3);
            assert_eq!(hew_vec_get_i64(cloned, 0), 11);
            assert_eq!(hew_vec_get_i64(cloned, 1), 22);
            assert_eq!(hew_vec_get_i64(cloned, 2), 33);

            // Independence: mutating the source leaves the clone intact.
            hew_vec_set_i64(v, 0, 99);
            assert_eq!(hew_vec_get_i64(cloned, 0), 11);

            hew_vec_free_owned(cloned);
            hew_vec_free_owned(v);
        }
    }

    #[test]
    fn vec_clone_owned_string_elements_are_independent() {
        // SAFETY: FFI calls use a valid string HewVec and header-aware C strings.
        unsafe {
            let v = hew_vec_new_str();
            let a = hew_string("alpha");
            let b = hew_string("beta");
            hew_vec_push_str(v, a);
            hew_vec_push_str(v, b);
            release_string_element(a);
            release_string_element(b);

            let cloned = hew_vec_clone_owned(v);
            assert!(!cloned.is_null());
            assert_eq!(hew_vec_len(cloned), 2);

            let c0 = hew_vec_get_str(cloned, 0);
            assert_eq!(string_as_str(c0), "alpha");
            release_string_element(c0.cast_mut());

            // Freeing the clone (per-slot retained owners) must not invalidate
            // the source strings — refcounting keeps each buffer alive.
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
            let v = hew_vec_new_with_layout(&raw const layout);
            push_point(v, 10, 20, &layout);
            push_point(v, 30, 40, &layout);

            let cloned = hew_vec_clone_owned(v);
            assert!(!cloned.is_null());
            assert_eq!(hew_vec_len(cloned), 2);
            assert!(!(*cloned).layout.is_null());
            assert_eq!((*cloned).elem_size, layout.size);
            assert_eq!(get_point(cloned, 0, &layout), (10, 20));
            assert_eq!(get_point(cloned, 1, &layout), (30, 40));

            // Independence across the layout-backed copy.
            let mutated = Point { x: 7, y: 8 };
            hew_vec_set_layout(
                v,
                0,
                (&raw const mutated).cast(),
                (&raw const layout).cast(),
            );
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
// Owned-element op tests (W5.016) — substrate-level no-leak / no-double-free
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
            clone_fn: None,
            drop_fn: None,
        };
        let input = ();
        let mut output = 0xa5_u8;
        // SAFETY: unit has no payload bytes; input/output are non-null aligned
        // slots. Each created vector is released exactly once.
        unsafe {
            let original = hew_vec_new_with_elem_layout(&raw const layout);
            for _ in 0..10 {
                hew_vec_push_owned(original, (&raw const input).cast());
            }
            assert_eq!(hew_vec_len(original), 10);
            assert_eq!((*original).elem_size, 0);
            let copy = hew_vec_clone_owned(original);
            let slice = hew_vec_slice_range_owned(original, 2, 5);
            hew_vec_set_owned(copy, 0, (&raw const input).cast());
            assert!(hew_vec_get_clone(copy, 9, (&raw mut output).cast()));
            assert_eq!(hew_vec_pop_owned(copy, (&raw mut output).cast()), 1);
            assert_eq!(hew_vec_len(copy), 9);
            assert_eq!(
                hew_vec_remove_at_owned(copy, 0, (&raw mut output).cast()),
                1
            );
            assert_eq!(hew_vec_len(copy), 8);
            assert_eq!(hew_vec_len(original), 10);
            assert_eq!(hew_vec_len(slice), 3);
            assert_eq!(
                output, 0xa5,
                "zero-sized results do not initialize any byte"
            );
            hew_vec_clear(copy);
            assert_eq!(hew_vec_len(copy), 0);
            assert_eq!(hew_vec_pop_owned(copy, (&raw mut output).cast()), 0);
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
            clone_fn: None,
            drop_fn: None,
        };
        // SAFETY: the descriptor matches every input/output; source values are
        // separate from both vector buffers, and each vector is released once.
        unsafe {
            let original = hew_vec_new_with_elem_layout(&raw const layout);
            let first = (11_i64, 12_i64);
            let second = (21_i64, 22_i64);
            hew_vec_push_owned(original, (&raw const first).cast());
            hew_vec_push_owned_move(original, (&raw const second).cast());
            let copy = hew_vec_clone_owned(original);

            let replacement = (31_i64, 32_i64);
            hew_vec_set_owned(copy, 0, (&raw const replacement).cast());
            hew_vec_set_owned_move(copy, 1, (&raw const replacement).cast());
            let mut value = (0_i64, 0_i64);
            assert!(hew_vec_get_clone(original, 0, (&raw mut value).cast()));
            assert_eq!(value, first);
            assert!(hew_vec_get_clone(original, 1, (&raw mut value).cast()));
            assert_eq!(value, second);
            let slice = hew_vec_slice_range_owned(original, 1, 2);
            hew_vec_free_owned(original);
            assert_eq!(hew_vec_len(slice), 1);
            assert!(hew_vec_get_clone(slice, 0, (&raw mut value).cast()));
            assert_eq!(value, second);
            hew_vec_free_owned(slice);

            assert_eq!(hew_vec_pop_owned(copy, (&raw mut value).cast()), 1);
            assert_eq!(value, replacement);
            assert_eq!(hew_vec_len(copy), 1);
            assert!(hew_vec_get_clone(copy, 0, (&raw mut value).cast()));
            assert_eq!(value, replacement);
            hew_vec_clear(copy);
            value = (-1, -2);
            assert_eq!(hew_vec_pop_owned(copy, (&raw mut value).cast()), 0);
            assert!(!hew_vec_get_clone(copy, 0, (&raw mut value).cast()));
            assert_eq!(value, (-1, -2), "empty results leave output untouched");
            hew_vec_free_owned(copy);
        }
    }

    // The thunk counters are process-global, so the counter-using tests must run
    // serially. This mutex serialises them; each test holds the guard for its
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

    /// Acquire the serialisation lock and zero every counter. The returned guard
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

    /// Drop-only aggregate callback used for moved-from slots. A null payload
    /// is the descriptor-level moved state, matching the trait-object callback.
    unsafe extern "C-unwind" fn drop_thunk_if_live(slot: *mut c_void) {
        // SAFETY: the descriptor supplies an OwnedElem-sized slot.
        let elem = unsafe { &*slot.cast::<OwnedElem>() };
        if elem.payload.is_null() {
            return;
        }
        // SAFETY: a non-null payload is still the sole live owner.
        unsafe { drop_thunk(slot) };
    }

    fn owned_layout() -> HewValueLayout {
        HewValueLayout {
            code_owner: core::ptr::null(),
            managed: core::ptr::null(),
            release_start: None,
            size: core::mem::size_of::<OwnedElem>(),
            align: core::mem::align_of::<OwnedElem>(),
            ownership_kind: HewTypeOwnershipKind::LayoutManaged,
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
            let vector = hew_vec_try_new_with_elem_layout_capacity(&raw const layout, 1);
            assert!(!vector.is_null());
            let value = make_source(41);
            hew_vec_push_owned_move(vector, (&raw const value).cast());
            hew_vec_free_owned(vector);
            assert_eq!(DROP_CALLS.load(Ordering::SeqCst), 1);
        }
    }

    /// push clones each element in exactly once; free drops each exactly once;
    /// no element leaks and none is double-freed.
    #[test]
    fn push_clones_in_and_free_drops_each_once() {
        let _guard = reset_counters();
        // SAFETY: owned ops use a valid descriptor + valid element pointers.
        unsafe {
            let layout = owned_layout();
            let v = hew_vec_new_with_elem_layout(&raw const layout);

            let s0 = make_source(10);
            let s1 = make_source(20);
            let s2 = make_source(30);
            hew_vec_push_owned(v, (&raw const s0).cast());
            hew_vec_push_owned(v, (&raw const s1).cast());
            hew_vec_push_owned(v, (&raw const s2).cast());

            assert_eq!(hew_vec_len(v), 3);
            assert_eq!(CLONE_CALLS.load(Ordering::SeqCst), 3, "one clone per push");
            // 3 sources + 3 cloned-in elements live = 6 allocations outstanding.
            assert_eq!(live_allocations(), 6);

            // Free the caller's sources (the deep-copy left them independent).
            free_source(s0);
            free_source(s1);
            free_source(s2);
            assert_eq!(live_allocations(), 3, "only the vec's copies remain");

            hew_vec_free_owned(v);
            assert_eq!(DROP_CALLS.load(Ordering::SeqCst), 3, "one drop per element");
            assert_eq!(live_allocations(), 0, "no leak, no double-free after free");
        }
    }

    /// A clone-null descriptor is a valid drop-only Vec lane: MOVE-in must not
    /// touch the missing clone thunk, and the later descriptor free must still
    /// run the one slot drop exactly once. This is the runtime contract used by
    /// `Vec<channel.Receiver<T>>`.
    #[test]
    fn push_move_release_only_descriptor_drops_once_without_clone() {
        let _guard = reset_counters();
        // SAFETY: the release-only descriptor has a valid drop thunk; MOVE-in
        // transfers `source`'s heap pointer into the Vec slot, so source is not
        // freed separately afterwards.
        unsafe {
            let layout = HewValueLayout {
                code_owner: core::ptr::null(),
                managed: core::ptr::null(),
                release_start: None,
                size: core::mem::size_of::<OwnedElem>(),
                align: core::mem::align_of::<OwnedElem>(),
                ownership_kind: HewTypeOwnershipKind::LayoutManaged,
                clone_fn: None,
                drop_fn: Some(drop_thunk),
            };
            let v = hew_vec_new_with_elem_layout(&raw const layout);
            let source = make_source(73);

            hew_vec_push_owned_move(v, (&raw const source).cast());
            assert_eq!(hew_vec_len(v), 1);
            assert_eq!(
                CLONE_CALLS.load(Ordering::SeqCst),
                0,
                "release-only move-in must not require a clone thunk"
            );
            assert_eq!(
                live_allocations(),
                1,
                "the sole source heap is now owned by the Vec slot"
            );

            hew_vec_free_owned(v);
            assert_eq!(
                DROP_CALLS.load(Ordering::SeqCst),
                1,
                "descriptor free drops the moved-in slot exactly once"
            );
            assert_eq!(live_allocations(), 0, "drop-only slot must not leak");
        }
    }

    /// Consuming iteration moves slot bytes into the caller, nulls the source,
    /// and leaves exactly one later drop authority in the output value.
    #[test]
    fn take_owned_moves_and_nulls_a_drop_only_slot() {
        let _guard = reset_counters();
        // SAFETY: every pointer and descriptor below names a live value of the
        // declared layout. The output owns the payload after `take` returns.
        unsafe {
            let layout = HewValueLayout {
                code_owner: core::ptr::null(),
                managed: core::ptr::null(),
                release_start: None,
                size: core::mem::size_of::<OwnedElem>(),
                align: core::mem::align_of::<OwnedElem>(),
                ownership_kind: HewTypeOwnershipKind::LayoutManaged,
                clone_fn: None,
                drop_fn: Some(drop_thunk_if_live),
            };
            let v = hew_vec_new_with_elem_layout(&raw const layout);
            let source = make_source(91);
            hew_vec_push_owned_move(v, (&raw const source).cast());

            let mut output = OwnedElem {
                payload: core::ptr::null_mut(),
            };
            assert!(hew_vec_take_owned(v, 0, (&raw mut output).cast::<c_void>()));
            assert_eq!(*output.payload, 91, "the output receives the live owner");

            let moved_from = hew_vec_get_owned(v, 0).cast::<OwnedElem>();
            assert!(
                (*moved_from).payload.is_null(),
                "the source slot must be the null moved state"
            );
            hew_vec_free_owned(v);
            assert_eq!(
                DROP_CALLS.load(Ordering::SeqCst),
                0,
                "freeing the cursor skips the moved-from slot"
            );

            drop_thunk_if_live((&raw mut output).cast());
            assert_eq!(
                DROP_CALLS.load(Ordering::SeqCst),
                1,
                "the moved output supplies the sole release"
            );
            assert_eq!(live_allocations(), 0, "the moved owner must not leak");
        }
    }

    /// get returns a borrow: no clone, no drop, and the borrowed value reads the
    /// live buffer.
    #[test]
    fn get_borrows_without_clone_or_drop() {
        let _guard = reset_counters();
        // SAFETY: owned ops use a valid descriptor.
        unsafe {
            let layout = owned_layout();
            let v = hew_vec_new_with_elem_layout(&raw const layout);
            let s0 = make_source(42);
            hew_vec_push_owned(v, (&raw const s0).cast());
            free_source(s0);

            let clones_before = CLONE_CALLS.load(Ordering::SeqCst);
            let drops_before = DROP_CALLS.load(Ordering::SeqCst);
            let borrowed = hew_vec_get_owned(v, 0).cast::<OwnedElem>();
            assert_eq!(*(*borrowed).payload, 42, "borrow reads live buffer");
            assert_eq!(
                CLONE_CALLS.load(Ordering::SeqCst),
                clones_before,
                "get must not clone"
            );
            assert_eq!(
                DROP_CALLS.load(Ordering::SeqCst),
                drops_before,
                "get must not drop"
            );

            hew_vec_free_owned(v);
            assert_eq!(live_allocations(), 0);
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
            clone_fn: None,
            drop_fn: None,
            release_start: None,
        };
        // SAFETY: each source names an initialized i64. Replacement must keep
        // its input valid even when detachment changes the buffer address.
        unsafe {
            let vector = hew_vec_new_with_elem_layout(&raw const layout);
            for value in [11_i64, 22] {
                hew_vec_push_owned(vector, (&raw const value).cast());
            }
            let snapshot = hew_vec_clone_owned(vector);
            let second = hew_vec_get_owned(vector, 1);
            hew_vec_set_owned(vector, 0, second);
            let first = hew_vec_get_owned(vector, 0);
            assert_eq!(*first.cast::<i64>(), 22);
            hew_vec_set_owned(vector, 0, first);
            assert_eq!(*hew_vec_get_owned(vector, 0).cast::<i64>(), 22);
            assert_eq!(*hew_vec_get_owned(vector, 1).cast::<i64>(), 22);
            assert_eq!(*hew_vec_get_owned(snapshot, 0).cast::<i64>(), 11);
            assert_eq!(*hew_vec_get_owned(snapshot, 1).cast::<i64>(), 22);
            hew_vec_free_owned(snapshot);
            hew_vec_free_owned(vector);
        }
    }

    #[test]
    fn set_by_layout_or_size_accepts_its_own_element() {
        let layout = HewTypeLayout {
            size: size_of::<i64>(),
            align: align_of::<i64>(),
            ownership_kind: HewTypeOwnershipKind::Plain,
        };
        // SAFETY: each source is the live slot the set replaces.
        unsafe {
            let described = hew_vec_new_with_layout(&raw const layout);
            let sized = hew_vec_new_generic(8, 0);
            let value = 11_i64;
            hew_vec_push_layout(described, (&raw const value).cast(), &raw const layout);
            hew_vec_push_generic(sized, (&raw const value).cast());
            let own = hew_vec_get_layout(described, 0, &raw const layout);
            hew_vec_set_layout(described, 0, own, &raw const layout);
            hew_vec_set_generic(sized, 0, hew_vec_get_generic(sized, 0));
            let own = hew_vec_get_layout(described, 0, &raw const layout);
            assert_eq!(*own.cast::<i64>(), 11);
            assert_eq!(*hew_vec_get_generic(sized, 0).cast::<i64>(), 11);
            hew_vec_free(described);
            hew_vec_free(sized);
        }
    }

    #[test]
    fn plain_truncate_releases_without_element_cursors() {
        let layout = HewValueLayout {
            size: size_of::<i64>(),
            align: align_of::<i64>(),
            ownership_kind: HewTypeOwnershipKind::Plain,
            clone_fn: None,
            drop_fn: None,
            release_start: None,
            code_owner: ptr::null(),
            managed: core::ptr::null(),
        };
        // SAFETY: initialized i64 values match the plain descriptor.
        unsafe {
            let vector = hew_vec_new_with_elem_layout(&raw const layout);
            for value in [11_i64, 22, 33] {
                hew_vec_push_owned(vector, (&raw const value).cast());
            }
            let capacity = (*vector).cap;

            assert!(hew_vec_truncate_release(vector, 1).is_null());
            assert_eq!((*vector).len, 1);
            assert_eq!((*vector).cap, capacity);
            assert_eq!(*hew_vec_get_owned(vector, 0).cast::<i64>(), 11);

            assert!(hew_vec_clear_release(vector).is_null());
            assert_eq!((*vector).len, 0);
            assert_eq!((*vector).cap, capacity);
            hew_vec_free_owned(vector);
        }
    }

    #[test]
    fn plain_snapshot_survives_each_buffer_mutation() {
        // SAFETY: every operation receives a separately owned i64 vector;
        // borrowed source pointers are used only by the immediately following call.
        unsafe {
            let saved = hew_vec_new_i64();
            for value in [30, 10, 20] {
                hew_vec_push_i64(saved, value);
            }
            hew_vec_push_i64(saved, 40);
            assert_eq!(hew_vec_remove_at_i64(saved, 0), 30);
            hew_vec_set_i64(saved, 0, 30);
            hew_vec_set_i64(saved, 1, 10);
            hew_vec_set_i64(saved, 2, 20);
            for operation in 0..11 {
                let value = hew_vec_clone_owned(saved);
                match operation {
                    0 => hew_vec_set_i64(value, 0, 99),
                    1 => hew_vec_push_i64(value, 99),
                    2 => {
                        hew_vec_remove_at_i64(value, 0);
                    }
                    3 => hew_vec_swap(value, 0, 2),
                    4 => hew_vec_sort_i64(value),
                    5 => hew_vec_append(value, saved),
                    6 => {
                        let mut taken = 0_i64;
                        assert!(hew_vec_take_owned(value, 0, (&raw mut taken).cast()));
                        assert_eq!(taken, 30);
                    }
                    7 => {
                        assert_eq!(hew_vec_pop_i64(value), 20);
                        hew_vec_push_i64(value, 99);
                    }
                    8 => {
                        hew_vec_clear(value);
                        hew_vec_push_i64(value, 99);
                    }
                    9 => {
                        crate::random::hew_random_seed(42);
                        crate::random::hew_random_shuffle_i64(value);
                        assert_eq!(hew_vec_get_i64(value, 0), 10);
                    }
                    10 => {
                        let first = hew_vec_get_owned(value, 0);
                        hew_vec_push_owned(value, first);
                        assert_eq!(hew_vec_get_i64(value, 3), 30);
                    }
                    _ => unreachable!(),
                }
                assert_eq!(hew_vec_len(saved), 3, "mutation {operation}");
                for (index, expected) in (0_i64..).zip([30, 10, 20]) {
                    assert_eq!(
                        hew_vec_get_i64(saved, index),
                        expected,
                        "mutation {operation}"
                    );
                }
                hew_vec_free_owned(value);
            }
            hew_vec_free_owned(saved);
        }
    }

    #[test]
    fn shared_plain_front_moves_preserve_the_backing_until_mutation() {
        // SAFETY: every header owns a reference to a valid i64 buffer; only
        // mutating the remaining elements requires a private backing.
        unsafe {
            let original = hew_vec_new_i64();
            for value in [10, 20, 30, 40] {
                hew_vec_push_i64(original, value);
            }
            let cursor = hew_vec_clone_owned(original);
            let backing = buffer_start(original);
            assert_eq!(hew_vec_remove_at_i64(cursor, 0), 10);
            assert_eq!(buffer_start(cursor), backing);
            assert_eq!(hew_vec_pop_i64(cursor), 40);
            assert_eq!(hew_vec_get_i64(original, 0), 10);
            assert_eq!(hew_vec_get_i64(original, 3), 40);
            hew_vec_set_i64(cursor, 0, 99);
            assert_ne!(buffer_start(cursor), backing);
            assert_eq!(hew_vec_get_i64(original, 1), 20);
            assert_eq!(hew_vec_get_i64(cursor, 0), 99);
            assert_eq!(hew_vec_get_i64(cursor, 1), 30);
            hew_vec_free_owned(original);
            hew_vec_free_owned(cursor);
        }
    }

    #[test]
    fn plain_descriptor_callbacks_remain_immediate() {
        let _guard = reset_counters();
        let mut layout = owned_layout();
        layout.ownership_kind = HewTypeOwnershipKind::Plain;
        // SAFETY: the callbacks still own and clone the declared OwnedElem;
        // the Plain classification alone must not bypass those callbacks.
        unsafe {
            let value = hew_vec_new_with_elem_layout(&raw const layout);
            let source = make_source(7);
            hew_vec_push_owned_move(value, (&raw const source).cast());
            let snapshot = hew_vec_clone_owned(value);
            assert_eq!(CLONE_CALLS.load(Ordering::SeqCst), 1);
            hew_vec_free_owned(value);
            assert_eq!(DROP_CALLS.load(Ordering::SeqCst), 1);
            assert_eq!(
                *(*hew_vec_get_owned(snapshot, 0).cast::<OwnedElem>()).payload,
                7
            );
            hew_vec_free_owned(snapshot);
            assert_eq!(DROP_CALLS.load(Ordering::SeqCst), 2);
            assert_eq!(live_allocations(), 0);
        }
    }

    #[test]
    fn shared_plain_buffer_preserves_overaligned_elements() {
        #[repr(C, align(64))]
        struct Aligned([u8; 64]);
        let layout = HewValueLayout {
            code_owner: core::ptr::null(),
            managed: core::ptr::null(),
            size: size_of::<Aligned>(),
            align: align_of::<Aligned>(),
            ownership_kind: HewTypeOwnershipKind::Plain,
            clone_fn: None,
            drop_fn: None,
            release_start: None,
        };
        // SAFETY: descriptor and initialized inputs use the same aligned type.
        unsafe {
            let value = hew_vec_new_with_elem_layout(&raw const layout);
            let original = Aligned([7; 64]);
            let replacement = Aligned([9; 64]);
            hew_vec_push_owned(value, (&raw const original).cast());
            hew_vec_push_owned(value, (&raw const original).cast());
            let mut removed = Aligned([0; 64]);
            assert_eq!(
                hew_vec_remove_at_owned(value, 0, (&raw mut removed).cast()),
                1
            );
            assert_eq!(removed.0, [7; 64]);
            let snapshot = hew_vec_clone_owned(value);
            hew_vec_set_owned(value, 0, (&raw const replacement).cast());
            assert_eq!((*value).data.addr() % 64, 0);
            assert_eq!((*snapshot).data.addr() % 64, 0);
            assert_eq!((*hew_vec_get_owned(value, 0).cast::<Aligned>()).0, [9; 64]);
            hew_vec_free_owned(value);
            assert_eq!(
                (*hew_vec_get_owned(snapshot, 0).cast::<Aligned>()).0,
                [7; 64]
            );
            hew_vec_free_owned(snapshot);
        }
    }

    /// set drops the old element exactly once and clones the new one in; the
    /// replaced element's heap is freed, not leaked.
    #[test]
    fn set_drops_old_once_and_clones_new() {
        let _guard = reset_counters();
        // SAFETY: owned ops use a valid descriptor.
        unsafe {
            let layout = owned_layout();
            let v = hew_vec_new_with_elem_layout(&raw const layout);
            let s0 = make_source(1);
            hew_vec_push_owned(v, (&raw const s0).cast());
            free_source(s0);
            // 1 element live (the vec's copy).
            assert_eq!(live_allocations(), 1);

            let s1 = make_source(99);
            hew_vec_set_owned(v, 0, (&raw const s1).cast());
            assert_eq!(
                DROP_CALLS.load(Ordering::SeqCst),
                1,
                "old element dropped once"
            );
            // s1 source + vec's new copy = 2 live (old copy was freed by set).
            assert_eq!(live_allocations(), 2);
            free_source(s1);

            let borrowed = hew_vec_get_owned(v, 0).cast::<OwnedElem>();
            assert_eq!(*(*borrowed).payload, 99, "set replaced the value");

            hew_vec_free_owned(v);
            assert_eq!(live_allocations(), 0, "no leak after set + free");
        }
    }

    /// set-move drops the old element exactly once and MOVES the new one in
    /// WITHOUT a clone: the source temp's heap transfers into the slot, so the
    /// caller must NOT free the source (it is dead after the move). The moved-in
    /// element is freed exactly once by `hew_vec_free_owned`. This is the fix for
    /// the unbound-temp COPY-IN leak: with `hew_vec_set_owned` the source temp's
    /// heap would leak (deep-clone allocates a second copy, source never freed);
    /// the move-in transfers the single owner and leaks nothing.
    #[test]
    fn set_move_drops_old_once_and_moves_new_without_clone() {
        let _guard = reset_counters();
        // SAFETY: owned ops use a valid descriptor.
        unsafe {
            let layout = owned_layout();
            let v = hew_vec_new_with_elem_layout(&raw const layout);
            let s0 = make_source(1);
            hew_vec_push_owned(v, (&raw const s0).cast());
            free_source(s0);
            // 1 element live (the vec's cloned copy).
            assert_eq!(live_allocations(), 1);

            let clones_before = CLONE_CALLS.load(Ordering::SeqCst);
            // The source temp owning a fresh heap box (2 live: vec copy + source).
            let s1 = make_source(99);
            assert_eq!(live_allocations(), 2);

            hew_vec_set_owned_move(v, 0, (&raw const s1).cast());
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

    /// pop moves the element out (no drop); the caller becomes the owner and
    /// frees it. After pop, free drops only the remaining live elements.
    #[test]
    fn pop_moves_out_without_drop() {
        let _guard = reset_counters();
        // SAFETY: owned ops use a valid descriptor.
        unsafe {
            let layout = owned_layout();
            let v = hew_vec_new_with_elem_layout(&raw const layout);
            let s0 = make_source(7);
            let s1 = make_source(8);
            hew_vec_push_owned(v, (&raw const s0).cast());
            hew_vec_push_owned(v, (&raw const s1).cast());
            free_source(s0);
            free_source(s1);
            assert_eq!(live_allocations(), 2);

            let mut out = OwnedElem {
                payload: core::ptr::null_mut(),
            };
            let ok = hew_vec_pop_owned(v, (&raw mut out).cast());
            assert_eq!(ok, 1);
            assert_eq!(hew_vec_len(v), 1);
            assert_eq!(DROP_CALLS.load(Ordering::SeqCst), 0, "pop must not drop");
            assert_eq!(*out.payload, 8, "popped value moved out intact");
            // The caller now owns `out`; still 2 live (1 in vec, 1 in out).
            assert_eq!(live_allocations(), 2);

            free_source(out); // caller drops the moved-out element.
            hew_vec_free_owned(v); // drops the 1 remaining element.
            assert_eq!(
                DROP_CALLS.load(Ordering::SeqCst),
                1,
                "free drops the survivor"
            );
            assert_eq!(live_allocations(), 0);
        }
    }

    /// clone deep-copies every element; the two vecs own independent heap and
    /// each frees its own elements once.
    #[test]
    fn clone_deep_copies_and_both_free_independently() {
        let _guard = reset_counters();
        // SAFETY: owned ops use a valid descriptor.
        unsafe {
            let layout = owned_layout();
            let v = hew_vec_new_with_elem_layout(&raw const layout);
            let s0 = make_source(100);
            let s1 = make_source(200);
            hew_vec_push_owned(v, (&raw const s0).cast());
            hew_vec_push_owned(v, (&raw const s1).cast());
            free_source(s0);
            free_source(s1);
            assert_eq!(live_allocations(), 2);

            let cloned = hew_vec_clone_owned(v);
            assert_eq!(hew_vec_len(cloned), 2);
            assert_eq!(live_allocations(), 4, "clone allocated independent heap");

            // Mutate the original via set; the clone must be unaffected
            // (independent heap).
            let s2 = make_source(999);
            hew_vec_set_owned(v, 0, (&raw const s2).cast());
            free_source(s2);
            let copied_elem = hew_vec_get_owned(cloned, 0).cast::<OwnedElem>();
            assert_eq!(
                *(*copied_elem).payload,
                100,
                "clone is independent of original"
            );

            hew_vec_free_owned(v);
            hew_vec_free_owned(cloned);
            assert_eq!(live_allocations(), 0, "both vecs freed their own heap once");
        }
    }

    #[test]
    fn moved_prefix_is_excluded_from_clone_growth_and_cleanup() {
        let _guard = reset_counters();
        // SAFETY: every input transfers a distinct heap owner through the
        // matching descriptor; the removed owner is released separately.
        unsafe {
            let layout = owned_layout();
            let value = hew_vec_new_with_elem_layout(&raw const layout);
            for id in 0..4 {
                let item = make_source(id);
                hew_vec_push_owned_move(value, (&raw const item).cast());
            }
            let mut removed = OwnedElem {
                payload: ptr::null_mut(),
            };
            assert_eq!(
                hew_vec_remove_at_owned(value, 0, (&raw mut removed).cast()),
                1
            );
            assert_eq!(*removed.payload, 0);
            assert_eq!(CLONE_CALLS.load(Ordering::SeqCst), 0);
            let copied = hew_vec_clone_owned(value);
            assert_eq!(CLONE_CALLS.load(Ordering::SeqCst), 3);
            for id in 4..10 {
                let item = make_source(id);
                hew_vec_push_owned_move(value, (&raw const item).cast());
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
            hew_vec_clear(value);
            assert_eq!(DROP_CALLS.load(Ordering::SeqCst), 9);
            hew_vec_free_owned(value);
            hew_vec_free_owned(copied);
            free_source(removed);
            assert_eq!(DROP_CALLS.load(Ordering::SeqCst), 12);
            assert_eq!(live_allocations(), 0);
        }
    }

    #[test]
    fn truncate_and_clear_drop_exact_live_ranges() {
        let _guard = reset_counters();
        // SAFETY: owned ops use a valid descriptor and stack element sources.
        unsafe {
            let layout = owned_layout();
            let v = hew_vec_new_with_elem_layout(&raw const layout);
            let sources = [
                make_source(1),
                make_source(2),
                make_source(3),
                make_source(4),
            ];
            for source in sources {
                hew_vec_push_owned(v, (&raw const source).cast());
                free_source(source);
            }

            hew_vec_truncate(v, 2);
            assert_eq!(DROP_CALLS.load(Ordering::SeqCst), 2);
            hew_vec_clear(v);
            assert_eq!(DROP_CALLS.load(Ordering::SeqCst), 4);
            hew_vec_free_owned(v);
            assert_eq!(
                DROP_CALLS.load(Ordering::SeqCst),
                4,
                "free after clear must not re-drop dead slots"
            );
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
            let v =
                hew_vec_new_with_elem_size(core::mem::size_of::<OwnedElem>().try_into().unwrap());
            let s0 = OwnedElem {
                payload: core::ptr::null_mut(),
            };
            hew_vec_push_owned(v, (&raw const s0).cast());
        }
    }

    #[test]
    fn wave3_null_guards_and_set_ptr_installs_before_drop() {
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
                    let live_replacement = hew_vec_get_ptr(vec_ptr, 0).cast::<i64>();
                    OBSERVED_DURING_DROP.store(*live_replacement, Ordering::SeqCst);
                }
            }
        }

        // SAFETY: exercises C ABI null guards and hew_vec_set_ptr replacement-before-drop order.
        unsafe {
            hew_vec_make_unique(core::ptr::null_mut());
            hew_vec_push_i32(core::ptr::null_mut(), 7);
            hew_vec_push_str(core::ptr::null_mut(), core::ptr::null());
            hew_vec_push_ptr(core::ptr::null_mut(), core::ptr::null_mut());
            assert_eq!(hew_vec_get_i32(core::ptr::null_mut(), 0), 0);
            assert!(hew_vec_get_str(core::ptr::null_mut(), 0).is_null());
            assert!(hew_vec_get_ptr(core::ptr::null_mut(), 0).is_null());
            assert_eq!(hew_vec_len(core::ptr::null_mut()), 0);
            assert!(hew_vec_is_empty(core::ptr::null_mut()));
            hew_vec_push_generic(core::ptr::null_mut(), core::ptr::null());
            assert!(hew_vec_get_generic(core::ptr::null(), 0).is_null());
            hew_vec_set_generic(core::ptr::null_mut(), 0, core::ptr::null());
            assert_eq!(
                hew_vec_pop_generic(core::ptr::null_mut(), core::ptr::null_mut()),
                0
            );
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
                clone_fn: None,
                drop_fn: Some(drop_ptr_checks_live_slot),
            };
            let v = hew_vec_new_with_elem_layout(&raw const layout);
            let first = Box::into_raw(Box::new(111_i64));
            let second = Box::into_raw(Box::new(222_i64));
            hew_vec_push_ptr(v, first.cast());
            LIVE_VEC.store(v, Ordering::SeqCst);
            OBSERVED_DURING_DROP.store(0, Ordering::SeqCst);
            hew_vec_set_ptr(v, 0, second.cast());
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
            clone_fn: None,
            drop_fn: Some(noop_drop),
            release_start: None,
            code_owner: core::ptr::null(),
            managed: &raw const DROP_ZST_MANAGED,
        };

        // SAFETY: exercises plain ZST null data acceptance vs callback ZST refusal.
        unsafe {
            let v_unit = hew_vec_new_with_elem_layout(
                &raw const crate::layout_intrinsics::hew_layout_val_unit,
            );
            assert_eq!(
                hew_vec_push_managed(v_unit, core::ptr::null(), 0, core::ptr::null()),
                0
            );
            assert_eq!(hew_vec_len(v_unit), 1);
            let mut cleanup = core::ptr::null_mut();
            assert_eq!(
                super::managed::hew_vec_set_managed(
                    v_unit,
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

            let v_drop = hew_vec_new_with_elem_layout(&raw const DROP_ZST_LAYOUT);
            assert_eq!(
                hew_vec_push_managed(v_drop, core::ptr::null(), 0, core::ptr::null()),
                hew_cabi::managed::UNDESCRIBED
            );
            assert_eq!(
                super::managed::hew_vec_set_managed(
                    v_drop,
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
        // `MovedValueGuard` cleanly via `release_abandoned_value`'s fallback driver.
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
    #[cfg_attr(
        miri,
        ignore = "OOB trap inspects C symtab shims (hew_debug_has_debug_info), which Miri cannot call"
    )]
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
        // installed execution context and drops `MovedValueGuard` via the fallback driver.
        let unwound = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| unsafe {
            let v = hew_vec_new_with_elem_layout(layout);
            let _vec_guard = VecDropGuard(v);
            let replacement = make_source(55);
            let _ = hew_vec_set_owned_move_release(v, 0, (&raw const replacement).cast());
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
    #[cfg_attr(
        miri,
        ignore = "OOB trap inspects C symtab shims (hew_debug_has_debug_info), which Miri cannot call"
    )]
    #[test]
    fn supervised_actor_oob_set_move_release_with_resumable_destructor_cleans_up_and_restarts() {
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
                let v = hew_vec_new_with_elem_layout(resumable_test_layout());
                let _vec_guard = VecDropGuard(v);
                let replacement = make_source(77);
                let _ = hew_vec_set_owned_move_release(v, 5, (&raw const replacement).cast());
            }
            ptr::null_mut()
        }

        let _rt = crate::runtime_test_guard();
        let _sched = crate::scheduler::NoWorkerSchedulerForTest::install();
        let _guard = reset_counters();
        RESUMABLE_TEST_POLLS.store(0, Ordering::SeqCst);

        // SAFETY: `hew_supervisor_new` initializes a valid supervisor handle.
        let sup = unsafe {
            crate::supervisor::hew_supervisor_new(crate::supervisor::STRATEGY_ONE_FOR_ONE, 3, 60)
        };
        assert!(!sup.is_null());

        let spec = crate::supervisor::HewChildSpec {
            name: ptr::null(),
            init_state: ptr::null_mut(),
            init_state_size: 0,
            dispatch: Some(oob_child_dispatch),
            restart_policy: crate::supervisor::RESTART_PERMANENT,
            mailbox_capacity: -1,
            overflow: crate::internal::types::HewOverflowPolicy::DropNew as i32,
            coalesce_match_fn: None,
            coalesce_fallback: crate::internal::types::HewOverflowPolicy::DropNew as i32,
            message_drop_fn: None,
            cycle_capable: 0,
            lifecycle_fn: None,
            init_fn: None,
            config: ptr::null_mut(),
            config_size: 0,
            sys_dispatch: None,
        };
        // SAFETY: `sup` and `spec` remain valid until `hew_supervisor_stop`.
        unsafe {
            assert_eq!(
                crate::supervisor::hew_supervisor_add_child_spec(sup, &raw const spec),
                0
            );
            assert_eq!(crate::supervisor::hew_supervisor_start(sup), 0);
            let child = crate::supervisor::hew_supervisor_get_child(sup, 0);
            assert!(!child.is_null());
            (*child).native_completion = Some(std::sync::Arc::new(
                crate::actor_native::NativeActorCompletion::default(),
            ));
            let initial_child_id = (*child).id;
            assert_eq!(
                crate::mailbox::hew_mailbox_send((*child).mailbox.cast(), 1, ptr::null_mut(), 0),
                0
            );
            (*child).actor_state.store(
                crate::internal::types::HewActorState::Runnable as i32,
                Ordering::Release,
            );
            // Activation 1: handler traps OOB, unwinds, enqueues `MovedValueGuard` cursor
            // onto `native_completion.cleanup`, and begins terminal cleanup.
            crate::scheduler::activate_actor_for_test(child);
            assert_eq!(
                (*child).error_code.load(Ordering::Acquire),
                HEW_TRAP_INDEX_OUT_OF_BOUNDS
            );
            assert_eq!(live_allocations(), 1);
            // Activation 2 & 3: `drive_actor_cleanup` starts the resumable release frame,
            // resumes it after its self-wake, frees the replacement, and notifies `sup`.
            crate::scheduler::activate_actor_for_test(child);
            crate::scheduler::activate_actor_for_test(child);
            assert_eq!(RESUMABLE_TEST_POLLS.load(Ordering::SeqCst), 1);
            assert_eq!(DROP_CALLS.load(Ordering::SeqCst), 1);
            assert_eq!(live_allocations(), 0);

            // Drive supervisor's system message so it restarts the crashed child.
            let sup_actor = (*sup).self_actor();
            assert!(!sup_actor.is_null());
            crate::scheduler::activate_actor_for_test(sup_actor);
            let restarted = crate::supervisor::hew_supervisor_get_child(sup, 0);
            assert!(!restarted.is_null());
            assert_ne!((*restarted).id, initial_child_id);
            crate::supervisor::hew_supervisor_stop(sup);
        }
    }
}
