//! Hew runtime: `bytes` module.
//!
//! Reference-counted byte buffer with copy-on-write semantics.
//!
//! ## Heap layout
//!
//! ```text
//! [refcount:u32(atomic) | capacity:u32 | data[0..cap]]
//!  \___________ HEADER (8 bytes) ___________/
//! ```
//!
//! The pointer returned by [`hew_bytes_new`] points to `data[0]`;
//! the header lives at `ptr - HEADER_SIZE`.
//!
//! ## Value representation
//!
//! A `Bytes` value in Hew is represented as a [`BytesTriple`]: a data pointer,
//! an offset into the buffer, and a length. Multiple triples can share the same
//! underlying allocation (slicing is O(1)). Mutations (`push`, `append`) use
//! copy-on-write: if the refcount is > 1 the active region is copied to a fresh
//! buffer before mutating.

use crate::internal::types::HEW_TRAP_INDEX_OUT_OF_BOUNDS;
use crate::trap_code::{fmt_decimal_i64, fmt_decimal_u64, runtime_bounds_trap};
use hew_cabi::hash_policy::hash_bytes;
use std::sync::atomic::{AtomicU32, Ordering};

/// Size of the header preceding the data region, in bytes.
const HEADER_SIZE: usize = 8;

/// Minimum capacity for new or grown buffers.
const MIN_CAPACITY: u32 = 16;

use crate::trap_code::write_stderr;

// ---------------------------------------------------------------------------
// BytesTriple — the C-ABI value type
// ---------------------------------------------------------------------------

#[path = "bytes_value.rs"]
mod value;
pub use value::BytesTriple;

// ---------------------------------------------------------------------------
// Header accessors
// ---------------------------------------------------------------------------

/// Read the atomic refcount from the header preceding `data_ptr`.
///
/// # Safety
///
/// `data_ptr` must have been returned by [`hew_bytes_new`] (non-null).
#[inline]
#[expect(
    clippy::cast_ptr_alignment,
    reason = "header is 8-byte aligned from malloc, AtomicU32 needs 4"
)]
unsafe fn refcount(data_ptr: *mut u8) -> &'static AtomicU32 {
    // SAFETY: The header is at data_ptr - HEADER_SIZE. The first 4 bytes are
    // the AtomicU32 refcount. Caller guarantees data_ptr is valid.
    unsafe { &*data_ptr.sub(HEADER_SIZE).cast::<AtomicU32>() }
}

#[cfg(test)]
pub(crate) unsafe fn owner_count(data_ptr: *mut u8) -> u32 {
    // SAFETY: the test retains a live backing while reading its count.
    unsafe { refcount(data_ptr) }.load(Ordering::Acquire)
}

/// Read the capacity (u32) stored in the header preceding `data_ptr`.
///
/// # Safety
///
/// `data_ptr` must have been returned by [`hew_bytes_new`] (non-null).
#[inline]
#[expect(
    clippy::cast_ptr_alignment,
    reason = "header is 8-byte aligned from malloc, u32 needs 4"
)]
pub(crate) unsafe fn capacity(data_ptr: *mut u8) -> u32 {
    // SAFETY: Capacity is at offset 4 within the header (data_ptr - 4).
    // Caller guarantees data_ptr is valid.
    unsafe { data_ptr.sub(4).cast::<u32>().read() }
}

/// Write the capacity (u32) into the header preceding `data_ptr`.
///
/// # Safety
///
/// `data_ptr` must have been returned by [`hew_bytes_new`] (non-null).
#[inline]
#[expect(
    clippy::cast_ptr_alignment,
    reason = "header is 8-byte aligned from malloc, u32 needs 4"
)]
unsafe fn set_capacity(data_ptr: *mut u8, cap: u32) {
    // SAFETY: Capacity field is at data_ptr - 4. Caller guarantees data_ptr is
    // a valid bytes allocation.
    unsafe { data_ptr.sub(4).cast::<u32>().write(cap) };
}

// ---------------------------------------------------------------------------
// Internal helpers
// ---------------------------------------------------------------------------

fn buffer_allocation_size(capacity: usize) -> Option<usize> {
    HEADER_SIZE
        .checked_add(capacity)
        .filter(|size| isize::try_from(*size).is_ok())
}

/// Allocate a new buffer with the given capacity. Returns a pointer to `data[0]`.
/// The refcount is initialized to 1.
///
/// # Safety
///
/// `cap` must be > 0.
#[expect(
    clippy::cast_ptr_alignment,
    reason = "header is 8-byte aligned from malloc, u32 needs 4"
)]
unsafe fn alloc_buf(cap: u32) -> *mut u8 {
    let alloc_size = buffer_allocation_size(cap as usize).unwrap_or_else(|| std::process::abort());
    // SAFETY: alloc_size > 0 (cap > 0 plus header).
    let base = crate::mem::buf_try_alloc(alloc_size).cast::<u8>();
    if base.is_null() {
        // SAFETY: abort is always safe.
        unsafe { libc::abort() };
    }
    // Write refcount = 1
    // SAFETY: base is freshly allocated with at least HEADER_SIZE bytes.
    unsafe { base.cast::<u32>().write(1) };
    // Write capacity
    // SAFETY: base + 4 is within the allocation.
    unsafe { base.add(4).cast::<u32>().write(cap) };
    // Return pointer to data region
    // SAFETY: base + HEADER_SIZE is within the allocation.
    unsafe { base.add(HEADER_SIZE) }
}

/// Copy-on-write: if the buffer at `ptr` has refcount > 1, allocate a new
/// buffer containing only the active region `[offset..offset+len]`, decrement
/// the old refcount, and return the new data pointer (with offset reset to 0).
///
/// If the buffer is uniquely owned (refcount == 1), returns `ptr` unchanged.
///
/// The decrement on the fork path CONSUMES one owner of `ptr`: the caller is
/// understood to be moving its own reference forward onto the returned buffer.
/// A caller that keeps a separate live triple aimed at `ptr` must retain it
/// again.
///
/// # Safety
///
/// `ptr` must be a valid bytes data pointer (non-null).
unsafe fn ensure_unique(ptr: *mut u8, offset: u32, len: u32) -> *mut u8 {
    // SAFETY: Caller guarantees ptr is valid.
    let rc = unsafe { refcount(ptr) };
    if rc.load(Ordering::Acquire) == 1 {
        return ptr;
    }

    // Shared — need to clone the active region.
    let new_cap = if len < MIN_CAPACITY {
        MIN_CAPACITY
    } else {
        len
    };
    // SAFETY: new_cap > 0.
    let new_ptr = unsafe { alloc_buf(new_cap) };

    if len > 0 {
        // SAFETY: ptr + offset is valid for len bytes; new_ptr is freshly
        // allocated with at least new_cap >= len bytes.
        unsafe {
            std::ptr::copy_nonoverlapping(ptr.add(offset as usize), new_ptr, len as usize);
        }
    }

    // Drop old ref.
    // SAFETY: ptr is valid per caller contract.
    unsafe { hew_bytes_drop(ptr) };

    new_ptr
}

/// Compute the grown capacity: double the current, but at least `min_needed`,
/// and at least `MIN_CAPACITY`.
fn grow_capacity(current_cap: u32, min_needed: u32) -> u32 {
    let doubled = current_cap.saturating_mul(2);
    doubled.max(min_needed).max(MIN_CAPACITY)
}

/// The same detach and growth decisions used by the native byte operations.
#[derive(Clone, Copy)]
enum ManagedMutation {
    Push,
    Append { count: u32, aliases_receiver: bool },
    Detach,
}

unsafe fn prepare_mutation(
    value: &BytesTriple,
    mutation: ManagedMutation,
) -> Result<Option<crate::owned_value_budget::BackingChange>, i32> {
    use crate::owned_value_budget::{current_owner, ManagedStorage};
    let Some(owner) = current_owner() else {
        return Ok(None);
    };
    if matches!(mutation, ManagedMutation::Append { count: 0, .. })
        || (matches!(mutation, ManagedMutation::Detach) && value.len == 0)
    {
        return Ok(None);
    }
    // SAFETY: the checked boundary retains the original allocation unchanged.
    let unique = value.ptr.is_null()
        || (unsafe { refcount(value.ptr) }.load(Ordering::Acquire) == 1
            && !matches!(
                mutation,
                ManagedMutation::Append {
                    aliases_receiver: true,
                    ..
                }
            ));
    let old = if value.ptr.is_null() {
        None
    } else {
        Some(ManagedStorage {
            identity: value.ptr as usize,
            // SAFETY: the same header is retained throughout preflight.
            bytes: u64::from(unsafe { capacity(value.ptr) }),
        })
    };
    let detached = !unique || value.ptr.is_null();
    let cap = if detached {
        value.len.max(MIN_CAPACITY)
    } else {
        u32::try_from(old.expect("non-null unique bytes have a backing").bytes)
            .map_err(|_| hew_cabi::managed::HEAP_EXCEEDED)?
    };
    let offset = if detached { 0 } else { value.offset };
    let fail = || hew_cabi::managed::HEAP_EXCEEDED;
    let cap = match mutation {
        ManagedMutation::Push => {
            let needed = value.len.checked_add(1).ok_or_else(fail)?;
            if offset.checked_add(value.len).ok_or_else(fail)? >= cap {
                grow_capacity(cap, needed)
            } else {
                cap
            }
        }
        ManagedMutation::Append { count, .. } => {
            let needed = value.len.checked_add(count).ok_or_else(fail)?;
            if value.ptr.is_null() {
                needed.max(MIN_CAPACITY)
            } else if needed > cap {
                grow_capacity(cap, needed)
            } else {
                cap
            }
        }
        ManagedMutation::Detach => cap,
    };
    owner
        .prepare_backing_change(old, u64::from(cap), unique)
        .map(Some)
        .map_err(|_| hew_cabi::managed::HEAP_EXCEEDED)
}

/// Release a source-language byte owner at its actual disposal boundary.
/// # Safety
/// The pointer is null or one initialized, accounted byte backing owner.
#[no_mangle]
pub unsafe extern "C" fn hew_bytes_drop_managed(pointer: *mut u8) {
    let owner = crate::owned_value_budget::current_owner();
    // SAFETY: forwarded from this function's contract.
    unsafe { release_owned(pointer, owner.as_ref()) };
}

/// Release a language byte buffer charged to `owner`, the current account.
///
/// # Safety
/// As [`hew_bytes_drop_managed`].
#[inline]
pub(crate) unsafe fn release_owned(
    pointer: *mut u8,
    owner: Option<&crate::owned_value_budget::ValueOwner>,
) {
    if !pointer.is_null() {
        if let Some(owner) = owner {
            // SAFETY: the backing remains allocated until the physical drop below.
            owner.release_backing(pointer.cast(), u64::from(unsafe { capacity(pointer) }));
        }
    }
    // SAFETY: the caller transfers this physical reference.
    unsafe { hew_bytes_drop(pointer) };
}

/// Clear one accounted owner while leaving other byte aliases intact.
/// # Safety
/// The triple contains one initialized source-language owner.
#[no_mangle]
pub unsafe extern "C" fn hew_bytes_clear_managed(value: &mut BytesTriple) {
    // SAFETY: clear transfers exactly the receiver's backing reference.
    unsafe { hew_bytes_drop_managed(value.ptr) };
    *value = BytesTriple {
        ptr: core::ptr::null_mut(),
        offset: 0,
        len: 0,
    };
}

/// Checked compiler-private byte push; refusal preserves the original triple.
/// # Safety
/// `old` owns a live triple and `out` is distinct uninitialized storage.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_bytes_push_checked(
    old: *mut BytesTriple,
    byte: u8,
    out: *mut BytesTriple,
) -> i32 {
    cabi_guard!(
        old.is_null() || out.is_null(),
        hew_cabi::managed::UNDESCRIBED
    );
    // SAFETY: the original owner remains initialized throughout reservation.
    unsafe {
        let permit = match prepare_mutation(&*old, ManagedMutation::Push) {
            Ok(permit) => permit,
            Err(status) => return status,
        };
        hew_bytes_push_owned(old, byte, out);
        if let Some(permit) = permit {
            permit.commit((*out).ptr as usize);
        }
        0
    }
}

/// Checked compiler-private byte append; refusal preserves both inputs.
/// # Safety
/// Inputs are live, `old` owns its reference, and `out` is distinct storage.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_bytes_append_checked(
    old: *mut BytesTriple,
    source: *const BytesTriple,
    out: *mut BytesTriple,
) -> i32 {
    cabi_guard!(
        old.is_null() || source.is_null() || out.is_null(),
        hew_cabi::managed::UNDESCRIBED
    );
    // SAFETY: both headers remain initialized until reservation succeeds.
    unsafe {
        let permit = match prepare_mutation(
            &*old,
            ManagedMutation::Append {
                count: (*source).len,
                aliases_receiver: !(*old).ptr.is_null() && (*old).ptr == (*source).ptr,
            },
        ) {
            Ok(permit) => permit,
            Err(status) => return status,
        };
        hew_bytes_append_owned(old, source, out);
        if let Some(permit) = permit {
            permit.commit((*out).ptr as usize);
        }
        0
    }
}

/// Checked byte pop, including an exact COW reservation before mutation.
/// # Safety
/// The receiver and status pointer are live and uniquely writable.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_bytes_pop_checked(v: &mut BytesTriple, st: *mut i32) -> i64 {
    cabi_guard!(st.is_null(), -1);
    // SAFETY: the caller retains the initialized source until success.
    unsafe {
        st.write(0);
        let permit = match prepare_mutation(v, ManagedMutation::Detach) {
            Ok(permit) => permit,
            Err(failure) => {
                st.write(failure);
                return -1;
            }
        };
        let result = hew_bytes_pop(v);
        if let Some(permit) = permit {
            permit.commit(v.ptr as usize);
        }
        result
    }
}

/// Checked byte replacement after the compiler's ordinary bounds checks.
/// # Safety
/// The receiver contains `index`; its owner remains initialized on refusal.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_bytes_set_checked(
    value: &mut BytesTriple,
    index: i64,
    byte: u8,
) -> i32 {
    // SAFETY: source bounds and ownership are supplied by checked lowering.
    unsafe {
        let permit = match prepare_mutation(value, ManagedMutation::Detach) {
            Ok(permit) => permit,
            Err(failure) => return failure,
        };
        hew_bytes_set(value, index, byte);
        if let Some(permit) = permit {
            permit.commit(value.ptr as usize);
        }
        0
    }
}

/// Reallocate a uniquely-owned buffer to a new capacity, preserving `used`
/// bytes of data from the start. Returns the new data pointer.
///
/// # Safety
///
/// - `ptr` must be a valid bytes data pointer with refcount == 1.
/// - `used` must be <= current capacity.
/// - `new_cap` must be >= `used`.
unsafe fn realloc_buf(ptr: *mut u8, _used: u32, new_cap: u32) -> *mut u8 {
    // SAFETY: ptr - HEADER_SIZE is the base of the allocation.
    let base = unsafe { ptr.sub(HEADER_SIZE) };
    let alloc_size =
        buffer_allocation_size(new_cap as usize).unwrap_or_else(|| std::process::abort());
    // SAFETY: base was allocated by alloc_buf (via the sized-block allocator). alloc_size > 0.
    let new_base = unsafe { crate::mem::buf_realloc(base.cast(), alloc_size) }.cast::<u8>();
    if new_base.is_null() {
        // SAFETY: abort is always safe.
        unsafe { libc::abort() };
    }
    // SAFETY: new_base is valid for at least HEADER_SIZE + new_cap bytes.
    let new_data = unsafe { new_base.add(HEADER_SIZE) };
    // SAFETY: new_base is valid for at least HEADER_SIZE + new_cap bytes.
    unsafe { set_capacity(new_data, new_cap) };
    new_data
}

// ---------------------------------------------------------------------------
// Public C ABI
// ---------------------------------------------------------------------------

/// Allocate a new byte buffer with the given capacity. The refcount is set to 1.
/// Returns a pointer to `data[0]`.
///
/// If `capacity` is 0, a minimum capacity of [`MIN_CAPACITY`] is used.
///
/// # Safety
///
/// Caller must eventually call [`hew_bytes_drop`] to free the allocation.
#[no_mangle]
pub extern "C" fn hew_bytes_new(capacity: u32) -> *mut u8 {
    let cap = if capacity == 0 {
        MIN_CAPACITY
    } else {
        capacity
    };
    // SAFETY: cap > 0.
    unsafe { alloc_buf(cap) }
}

/// Refcount saturation threshold, mirroring `std::sync::Arc`'s `MAX_REFCOUNT`
/// discipline and `hew-cabi`'s `CSTRING_RC_MAX`. A retain that observes an old
/// count above this is one step from wrapping the `u32`; a later drop would
/// then free a still-aliased buffer (use-after-free), so we abort first.
const BYTES_RC_MAX: u32 = u32::MAX / 2;

/// Pure predicate: would retaining a buffer whose current (pre-increment)
/// refcount is `old` push the count past [`BYTES_RC_MAX`]? Extracted so the
/// abort condition is unit-testable without `2^31` real retains. Mirrors
/// `hew-cabi`'s `cstring_rc_would_overflow`.
#[inline]
#[must_use]
fn bytes_rc_would_overflow(old: u32) -> bool {
    old > BYTES_RC_MAX
}

/// Atomically increment the refcount of a byte buffer. No-op if `data_ptr` is null.
///
/// Overflow is fail-closed: if the pre-increment count is already past
/// [`BYTES_RC_MAX`] the refcount is about to wrap, so we abort rather than let
/// a future drop free a buffer that still has live aliases (the
/// `std::sync::Arc` `MAX_REFCOUNT` discipline).
///
/// # Safety
///
/// `data_ptr` must have been returned by [`hew_bytes_new`] or be null.
#[no_mangle]
pub unsafe extern "C" fn hew_bytes_clone_ref(data_ptr: *mut u8) {
    if data_ptr.is_null() {
        return;
    }
    // SAFETY: Caller guarantees data_ptr is a valid bytes allocation.
    let rc = unsafe { refcount(data_ptr) };
    let old = rc.fetch_add(1, Ordering::Relaxed);
    if bytes_rc_would_overflow(old) {
        eprintln!(
            "hew-runtime: hew_bytes_clone_ref refcount overflow (old={old} > {BYTES_RC_MAX}); \
             aborting to avoid a use-after-free when the count wraps."
        );
        // SAFETY: abort is always safe; it does not return.
        unsafe { libc::abort() };
    }
}

/// Atomically decrement the refcount. If it reaches zero, free the allocation.
/// No-op if `data_ptr` is null.
///
/// # Safety
///
/// `data_ptr` must have been returned by [`hew_bytes_new`] or be null.
#[no_mangle]
pub unsafe extern "C" fn hew_bytes_drop(data_ptr: *mut u8) {
    if data_ptr.is_null() {
        return;
    }
    // SAFETY: Caller guarantees data_ptr is a valid bytes allocation.
    let rc = unsafe { refcount(data_ptr) };
    if rc.fetch_sub(1, Ordering::Release) == 1 {
        // Every other owner's use happens before the free. This is a load and
        // not a fence, which ThreadSanitizer does not model.
        rc.load(Ordering::Acquire);
        // SAFETY: Refcount reached zero; we have exclusive access.
        let base = unsafe { data_ptr.sub(HEADER_SIZE) };
        // SAFETY: base was allocated by alloc_buf's sized-block allocation.
        unsafe { crate::mem::buf_free(base.cast()) };
    }
}

/// Push a single byte onto the buffer, using copy-on-write if shared.
///
/// On the copy-on-write path this CONSUMES `triple`'s reference to the old
/// buffer and leaves `triple` owning the fork instead — the ordinary move
/// semantics of a Hew `bytes` value. A caller holding a second triple that
/// still points at the old buffer must retain it before pushing.
///
/// # Safety
///
/// `triple` must point to a valid `BytesTriple`. `triple.ptr` may be null (empty
/// bytes), in which case a new buffer is allocated.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_bytes_push(triple: &mut BytesTriple, byte: u8) {
    if triple.ptr.is_null() {
        // Allocate a fresh buffer.
        // SAFETY: MIN_CAPACITY > 0.
        let ptr = unsafe { alloc_buf(MIN_CAPACITY) };
        // SAFETY: ptr is freshly allocated with MIN_CAPACITY bytes.
        unsafe { *ptr = byte };
        triple.ptr = ptr;
        triple.offset = 0;
        triple.len = 1;
        return;
    }

    // Ensure unique ownership (CoW).
    // SAFETY: triple.ptr is non-null and valid per caller contract.
    let ptr = unsafe { ensure_unique(triple.ptr, triple.offset, triple.len) };
    if ptr != triple.ptr {
        // CoW happened — offset is now 0.
        triple.ptr = ptr;
        triple.offset = 0;
    }

    let Some(end) = triple.offset.checked_add(triple.len) else {
        // SAFETY: a wrapped active-region end would address invalid memory.
        unsafe { bytes_offset_overflow_trap("bytes.push()") };
    };
    // SAFETY: ptr is valid per ensure_unique.
    let cap = unsafe { capacity(ptr) };

    if end >= cap {
        let needed = triple
            .len
            .checked_add(1)
            .unwrap_or_else(|| std::process::abort());
        let new_cap = grow_capacity(cap, needed);
        // If offset > 0, compact first by moving data to start.
        if triple.offset > 0 {
            // SAFETY: ptr is uniquely owned; src and dst may overlap.
            unsafe {
                std::ptr::copy(ptr.add(triple.offset as usize), ptr, triple.len as usize);
            }
            triple.offset = 0;
        }
        // SAFETY: ptr is uniquely owned, triple.len <= cap, new_cap >= triple.len + 1.
        let ptr = unsafe { realloc_buf(ptr, triple.len, new_cap) };
        triple.ptr = ptr;
        // SAFETY: ptr has capacity new_cap >= triple.len + 1.
        unsafe { *ptr.add(triple.len as usize) = byte };
        triple.len += 1;
    } else {
        // Room available.
        // SAFETY: end < cap, so ptr + end is within the allocation.
        unsafe { *triple.ptr.add(end as usize) = byte };
        triple.len += 1;
    }
}

/// Transfer bytes into an output owner after appending a byte.
///
/// This compiler-private entry point implements the semantic receiver
/// transformation without returning a C aggregate or mutating a borrowed
/// value. Shared buffers retain the existing copy-on-write behaviour.
/// Allocation exhaustion follows the ordinary push operation's abort policy.
///
/// # Safety
///
/// `old` must point to a uniquely writable, initialized owning `BytesTriple`.
/// `out` must point to distinct, aligned, uniquely writable uninitialized
/// storage. Both pointers must remain valid throughout the call. The old
/// header is cleared and its owner is transferred to `out` on return.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_bytes_push_owned(
    old: *mut BytesTriple,
    byte: u8,
    out: *mut BytesTriple,
) {
    struct MovedBytesGuard(BytesTriple);
    impl MovedBytesGuard {
        fn into_inner(mut self) -> BytesTriple {
            let value = self.0;
            self.0.ptr = std::ptr::null_mut();
            std::mem::forget(self);
            value
        }
    }
    impl Drop for MovedBytesGuard {
        fn drop(&mut self) {
            if !self.0.ptr.is_null() {
                // SAFETY: `self.0` owns one reference taken from `old`.
                unsafe { hew_bytes_drop(self.0.ptr) };
            }
        }
    }

    cabi_guard!(old.is_null() || out.is_null());
    // SAFETY: old is initialized and uniquely writable by the caller's contract.
    let mut value = MovedBytesGuard(unsafe {
        old.replace(BytesTriple {
            ptr: std::ptr::null_mut(),
            offset: 0,
            len: 0,
        })
    });
    // SAFETY: value now owns the reference taken from old.
    unsafe { hew_bytes_push(&mut value.0, byte) };
    // SAFETY: out is distinct, uninitialized storage for the transferred owner.
    unsafe { out.write(value.into_inner()) };
}

/// Transfer bytes into an output owner after appending a borrowed buffer.
///
/// Shared source storage stays alive while copy-on-write or growth replaces
/// the receiver's allocation. Allocation exhaustion follows append's abort policy.
///
/// # Safety
///
/// `old` must point to a uniquely writable, initialized owning `BytesTriple`.
/// `source` must point to an initialized valid header and may alias `old`.
/// `out` must point to distinct, aligned, uniquely writable uninitialized
/// storage. All header pointers must remain valid throughout the call.
pub unsafe extern "C-unwind" fn hew_bytes_append_owned(
    old: *mut BytesTriple,
    source: *const BytesTriple,
    out: *mut BytesTriple,
) {
    struct MovedBytesGuard(BytesTriple);
    impl MovedBytesGuard {
        fn into_inner(mut self) -> BytesTriple {
            let value = self.0;
            self.0.ptr = std::ptr::null_mut();
            std::mem::forget(self);
            value
        }
    }
    impl Drop for MovedBytesGuard {
        fn drop(&mut self) {
            if !self.0.ptr.is_null() {
                // SAFETY: `self.0` owns one reference taken from `old`.
                unsafe { hew_bytes_drop(self.0.ptr) };
            }
        }
    }
    struct PinnedBytesGuard(*mut u8);
    impl Drop for PinnedBytesGuard {
        fn drop(&mut self) {
            if !self.0.is_null() {
                // SAFETY: releases the temporary reference retained before append.
                unsafe { hew_bytes_drop(self.0) };
            }
        }
    }

    cabi_guard!(old.is_null() || source.is_null() || out.is_null());
    // SAFETY: source is initialized; copy its header before clearing old,
    // because source may be the receiver itself.
    let source = unsafe { source.read() };
    // SAFETY: old is initialized and uniquely writable by the caller's contract.
    let mut value = MovedBytesGuard(unsafe {
        old.replace(BytesTriple {
            ptr: std::ptr::null_mut(),
            offset: 0,
            len: 0,
        })
    });
    let shared_source = !source.ptr.is_null() && source.ptr == value.0.ptr;
    let source_pin = PinnedBytesGuard(if shared_source {
        // SAFETY: the receiver still owns the live shared allocation. Pin it
        // so append cannot invalidate the source through growth or compaction.
        unsafe { hew_bytes_clone_ref(source.ptr) };
        source.ptr
    } else {
        std::ptr::null_mut()
    });
    // SAFETY: value owns the receiver and the borrowed source remains valid.
    unsafe { hew_bytes_append(&mut value.0, source.ptr, source.offset, source.len) };
    drop(source_pin);
    // SAFETY: out is distinct uninitialized storage for the transferred owner.
    unsafe { out.write(value.into_inner()) };
}

/// Remove and return the last byte, using copy-on-write if shared.
///
/// Returns `-1` when the buffer is empty. `bytes.pop()` is `Option<u8>` at the
/// source level, and `-1` is outside the byte range, so codegen wraps the
/// sentinel as `None` and every real byte — including `0` and `255` — as
/// `Some`. On a shared buffer (refcount > 1) the active region is forked
/// before the in-place length decrement so co-owners observe the original
/// buffer unchanged. The receiver keeps its single reference afterward.
///
/// # Safety
///
/// `triple` must point to a valid `BytesTriple`. If its `len > 0`,
/// `ptr + offset` must be valid for `len` bytes.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_bytes_pop(triple: &mut BytesTriple) -> i64 {
    if triple.len == 0 || triple.ptr.is_null() {
        return -1;
    }

    // Ensure unique ownership (CoW) before mutating the length: a shared buffer
    // must not observe the pop through a co-owner's triple.
    // SAFETY: triple.ptr is non-null and valid per caller contract.
    let ptr = unsafe { ensure_unique(triple.ptr, triple.offset, triple.len) };
    if ptr != triple.ptr {
        // CoW happened — offset is now 0.
        triple.ptr = ptr;
        triple.offset = 0;
    }

    let Some(last_index) = triple.offset.checked_add(triple.len - 1) else {
        // SAFETY: a wrapped active-region index would address invalid memory.
        unsafe { bytes_offset_overflow_trap("bytes.pop()") };
    };
    // SAFETY: last_index < offset + len <= capacity per caller contract.
    let byte = unsafe { *ptr.add(last_index as usize) };
    triple.len -= 1;
    i64::from(byte)
}

/// Overwrite the byte at `index`, using copy-on-write if shared.
///
/// Aborts via [`hew_bytes_abort_index_oob`] when `index < 0` or
/// `index >= len`, matching `b[i]`. On a shared buffer
/// the active region is forked before the in-place write so co-owners are
/// unaffected. The receiver keeps its single reference afterward.
///
/// # Safety
///
/// `triple` must point to a valid `BytesTriple`. If its `len > 0`,
/// `ptr + offset` must be valid for `len` bytes.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_bytes_set(triple: &mut BytesTriple, index: i64, byte: u8) {
    if index < 0 || index >= i64::from(triple.len) || triple.ptr.is_null() {
        // SAFETY: this is the terminal set bounds path.
        unsafe {
            let mut index_buf = [0u8; 20];
            let mut len_buf = [0u8; 20];
            write_stderr(b"PANIC: bytes.set() index ");
            write_stderr(fmt_decimal_i64(index, &mut index_buf));
            write_stderr(b" out of bounds (len ");
            write_stderr(fmt_decimal_u64(u64::from(triple.len), &mut len_buf));
            write_stderr(b")\n");
            runtime_bounds_trap(HEW_TRAP_INDEX_OUT_OF_BOUNDS);
        };
    }

    // Ensure unique ownership (CoW) before the in-place write.
    // SAFETY: triple.ptr is non-null and valid per caller contract.
    let ptr = unsafe { ensure_unique(triple.ptr, triple.offset, triple.len) };
    if ptr != triple.ptr {
        // CoW happened — offset is now 0.
        triple.ptr = ptr;
        triple.offset = 0;
    }

    #[expect(
        clippy::cast_sign_loss,
        reason = "index is bounds-checked >= 0 before cast to u32"
    )]
    #[expect(
        clippy::cast_possible_truncation,
        reason = "index is bounds-checked < len (u32) before cast"
    )]
    let idx = index as u32;
    // Checked `offset + idx`: a triple derived from a slice near `u32::MAX`
    // capacity could overflow here; in release mode `+` wraps silently and
    // would mis-point the write. Abort explicitly.
    let Some(byte_off) = triple.offset.checked_add(idx) else {
        // SAFETY: this is the terminal set offset-overflow path.
        unsafe { bytes_offset_overflow_trap("bytes.set()") };
    };
    // SAFETY: byte_off < offset + len <= capacity per the bounds check above;
    // the checked_add proved the u32 add did not wrap.
    unsafe { *ptr.add(byte_off as usize) = byte };
}

/// Return whether the active byte region is empty.
///
/// # Safety
///
/// `triple` must point to a valid `BytesTriple` (a null `ptr` with `len == 0`,
/// or a `ptr` into a `hew_bytes_*` allocation). The buffer itself is not
/// dereferenced — only the `len` field is read.
#[no_mangle]
pub unsafe extern "C" fn hew_bytes_is_empty(triple: *const BytesTriple) -> bool {
    if triple.is_null() {
        return true;
    }
    // SAFETY: `triple` points to the caller's valid BytesTriple slot.
    unsafe { (*triple).len == 0 }
}

/// Return whether the active byte region contains `byte` (linear scan).
///
/// # Safety
///
/// `triple` must point to a valid `BytesTriple`. If its `len > 0`,
/// `ptr + offset` must be valid for `len` bytes.
#[no_mangle]
pub unsafe extern "C" fn hew_bytes_contains(triple: *const BytesTriple, byte: u8) -> bool {
    if triple.is_null() {
        return false;
    }
    // SAFETY: `triple` points to the caller's valid BytesTriple slot.
    let triple = unsafe { *triple };
    if triple.len == 0 || triple.ptr.is_null() {
        return false;
    }
    // SAFETY: ptr + offset is valid for len bytes per caller contract.
    let data = unsafe {
        std::slice::from_raw_parts(triple.ptr.add(triple.offset as usize), triple.len as usize)
    };
    data.contains(&byte)
}

/// Return the index of the first occurrence of `byte` in `triple[start..end]`,
/// or `-1` if not found. Bounds are clamped to `[0, triple.len]`.
///
/// # Safety
///
/// `triple` must be null or point to a valid [`BytesTriple`] whose non-empty
/// data slice is live for the duration of the call.
#[no_mangle]
pub unsafe extern "C" fn hew_bytes_find_byte_in(
    triple: *const BytesTriple,
    byte: u8,
    start: i64,
    end: i64,
) -> i64 {
    if triple.is_null() {
        return -1;
    }
    // SAFETY: `triple` points to the caller's valid BytesTriple slot.
    let triple = unsafe { *triple };
    if triple.len == 0 || triple.ptr.is_null() {
        return -1;
    }
    let len = i64::from(triple.len);
    let lo = usize::try_from(start.clamp(0, len)).unwrap_or(0);
    let hi = usize::try_from(end.clamp(0, len)).unwrap_or(0);
    if lo >= hi {
        return -1;
    }
    // SAFETY: ptr + offset is valid for len bytes per caller contract, and lo < hi <= len.
    let slice =
        unsafe { std::slice::from_raw_parts(triple.ptr.add(triple.offset as usize + lo), hi - lo) };
    memchr::memchr(byte, slice)
        .and_then(|pos| i64::try_from(lo + pos).ok())
        .unwrap_or(-1)
}

/// Reset the buffer to empty, releasing the receiver's reference to its backing
/// allocation.
///
/// On a shared buffer (refcount > 1) the co-owners' allocation is left intact —
/// only this receiver's reference is released ([`hew_bytes_drop`] on the data
/// pointer). After this call the triple is the canonical empty value
/// (`ptr: null, offset: 0, len: 0`), so a subsequent `push`/`append` allocates
/// a fresh buffer (the binding is reusable). No-op on an already-empty triple.
///
/// # Safety
///
/// `triple` must point to a valid `BytesTriple`. If `triple.ptr` is non-null it
/// must be a `hew_bytes_*` allocation whose reference this triple owns.
#[no_mangle]
pub unsafe extern "C" fn hew_bytes_clear(triple: &mut BytesTriple) {
    if !triple.ptr.is_null() {
        // Release this receiver's reference; refcount-aware, so a shared
        // backing buffer survives for its co-owners and is freed only when the
        // last reference drops.
        // SAFETY: triple.ptr is a valid bytes allocation per caller contract.
        unsafe { hew_bytes_drop(triple.ptr) };
    }
    triple.ptr = std::ptr::null_mut();
    triple.offset = 0;
    triple.len = 0;
}

/// Append `src_len` bytes from `src_ptr + src_offset` onto the destination buffer.
/// Uses copy-on-write if the destination is shared.
///
/// # Safety
///
/// - `dst` must point to a valid `BytesTriple` (ptr may be null for empty).
/// - If `src_len > 0`, `src_ptr + src_offset` must be valid for `src_len` bytes.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_bytes_append(
    dst: &mut BytesTriple,
    src_ptr: *const u8,
    src_offset: u32,
    src_len: u32,
) {
    if src_len == 0 || src_ptr.is_null() {
        return;
    }

    if dst.ptr.is_null() {
        let cap = if src_len < MIN_CAPACITY {
            MIN_CAPACITY
        } else {
            src_len
        };
        // SAFETY: cap > 0.
        let ptr = unsafe { alloc_buf(cap) };
        // SAFETY: src_ptr + src_offset is valid for src_len bytes; ptr is freshly
        // allocated with cap >= src_len bytes.
        unsafe {
            std::ptr::copy_nonoverlapping(src_ptr.add(src_offset as usize), ptr, src_len as usize);
        }
        dst.ptr = ptr;
        dst.offset = 0;
        dst.len = src_len;
        return;
    }

    // CoW.
    // SAFETY: dst.ptr is non-null and valid.
    let ptr = unsafe { ensure_unique(dst.ptr, dst.offset, dst.len) };
    if ptr != dst.ptr {
        dst.ptr = ptr;
        dst.offset = 0;
    }

    let Some(end) = dst.offset.checked_add(dst.len) else {
        // SAFETY: a wrapped active-region end would make the copy target invalid.
        unsafe { bytes_offset_overflow_trap("bytes append") };
    };
    let Some(new_len) = dst.len.checked_add(src_len) else {
        // SAFETY: Hew byte lengths cannot represent the append result.
        unsafe { bytes_offset_overflow_trap("bytes append") };
    };
    // SAFETY: ptr is valid.
    let cap = unsafe { capacity(ptr) };
    let mut write_offset = end;

    let ptr = if end.checked_add(src_len).is_none_or(|tail| tail > cap) {
        // Compact first so growth is based on the active length rather than
        // retaining unused prefix capacity.
        if dst.offset > 0 {
            // SAFETY: ptr is uniquely owned; regions may overlap.
            unsafe {
                std::ptr::copy(ptr.add(dst.offset as usize), ptr, dst.len as usize);
            }
            dst.offset = 0;
            write_offset = dst.len;
        }
        if new_len > cap {
            let new_cap = grow_capacity(cap, new_len);
            // SAFETY: ptr is uniquely owned, dst.len <= cap, new_cap >= new_len.
            let ptr = unsafe { realloc_buf(ptr, dst.len, new_cap) };
            dst.ptr = ptr;
            ptr
        } else {
            ptr
        }
    } else {
        ptr
    };

    // SAFETY: write_offset + src_len <= capacity (ensured above).
    unsafe {
        std::ptr::copy_nonoverlapping(
            src_ptr.add(src_offset as usize),
            ptr.add(write_offset as usize),
            src_len as usize,
        );
    }
    dst.len = new_len;
}

/// The active bytes of a triple; empty for the null/0/0 value.
///
/// # Safety
///
/// `triple` must be a valid `BytesTriple`: when `len > 0`, `ptr + offset`
/// is readable for `len` bytes and stays live for the returned borrow.
pub(crate) unsafe fn active<'a>(triple: &BytesTriple) -> &'a [u8] {
    if triple.len == 0 || triple.ptr.is_null() {
        return &[];
    }
    // SAFETY: the caller guarantees the active region is readable.
    unsafe {
        std::slice::from_raw_parts(triple.ptr.add(triple.offset as usize), triple.len as usize)
    }
}

/// Write `a` followed by `b` into `out` as a fresh owner with offset 0. Both
/// inputs stay borrowed and unchanged. This backs the source `a + b`.
///
/// # Safety
///
/// `a` and `b` must point to valid `BytesTriple`s (they may alias). `out`
/// must point to distinct, aligned, writable uninitialized storage.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_bytes_concat_owned(
    a: *const BytesTriple,
    b: *const BytesTriple,
    out: *mut BytesTriple,
) {
    cabi_guard!(a.is_null() || b.is_null() || out.is_null());
    // SAFETY: both inputs are valid borrowed triples per the contract.
    let (a, b) = unsafe { (active(&*a), active(&*b)) };
    let Some(total) = a
        .len()
        .checked_add(b.len())
        .and_then(|total| u32::try_from(total).ok())
    else {
        // SAFETY: this is the terminal length-overflow path.
        unsafe { bytes_offset_overflow_trap("bytes concatenation") };
    };
    let value = if total == 0 {
        BytesTriple {
            ptr: std::ptr::null_mut(),
            offset: 0,
            len: 0,
        }
    } else {
        // SAFETY: the capacity is non-zero.
        let ptr = unsafe { alloc_buf(total.max(MIN_CAPACITY)) };
        // SAFETY: `ptr` is a fresh allocation of at least `total` bytes, and
        // neither input overlaps it.
        unsafe {
            std::ptr::copy_nonoverlapping(a.as_ptr(), ptr, a.len());
            std::ptr::copy_nonoverlapping(b.as_ptr(), ptr.add(a.len()), b.len());
        }
        BytesTriple {
            ptr,
            offset: 0,
            len: total,
        }
    };
    // SAFETY: out is distinct writable storage for the fresh owner.
    unsafe { out.write(value) };
}

/// Whether the active bytes of `triple` begin with those of `prefix`.
///
/// # Safety
///
/// Both pointers must point to valid `BytesTriple`s; they may alias.
#[no_mangle]
pub unsafe extern "C" fn hew_bytes_starts_with(
    triple: *const BytesTriple,
    prefix: *const BytesTriple,
) -> bool {
    cabi_guard!(triple.is_null() || prefix.is_null(), false);
    // SAFETY: both are valid borrowed triples per the contract.
    unsafe { active(&*triple).starts_with(active(&*prefix)) }
}

/// Whether the active bytes of `triple` end with those of `suffix`.
///
/// # Safety
///
/// Both pointers must point to valid `BytesTriple`s; they may alias.
#[no_mangle]
pub unsafe extern "C" fn hew_bytes_ends_with(
    triple: *const BytesTriple,
    suffix: *const BytesTriple,
) -> bool {
    cabi_guard!(triple.is_null() || suffix.is_null(), false);
    // SAFETY: both are valid borrowed triples per the contract.
    unsafe { active(&*triple).ends_with(active(&*suffix)) }
}

/// Create a `BytesTriple` by copying `len` bytes from a static (or stack) pointer.
///
/// # Safety
///
/// `data` must be valid for `len` bytes (or null if `len == 0`).
/// # Panics
/// Panics if literal capacity no longer fits the runtime's u32 buffer ABI.
#[must_use]
pub unsafe extern "C" fn hew_bytes_from_static(data: *const u8, len: u32) -> BytesTriple {
    if len == 0 || data.is_null() {
        return BytesTriple {
            ptr: std::ptr::null_mut(),
            offset: 0,
            len: 0,
        };
    }

    let cap = u32::try_from(hew_bytes_literal_capacity(len)).expect("literal capacity fits u32");
    // SAFETY: cap > 0.
    let ptr = unsafe { alloc_buf(cap) };
    // SAFETY: data is valid for len bytes; ptr is freshly allocated with cap >= len.
    unsafe { std::ptr::copy_nonoverlapping(data, ptr, len as usize) };

    BytesTriple {
        ptr,
        offset: 0,
        len,
    }
}

/// Exact backing capacity selected by the bytes literal constructor.
#[no_mangle]
pub extern "C" fn hew_bytes_literal_capacity(len: u32) -> u64 {
    u64::from(if len == 0 { 0 } else { len.max(MIN_CAPACITY) })
}

/// Initialize a compiler literal's output with one owned byte value.
/// Allocation failure aborts; this private entry point does not unwind.
///
/// # Safety
///
/// `data` must contain `len` readable bytes, or be null when `len` is zero.
/// `out` must be aligned, uniquely writable storage for an uninitialized
/// `BytesTriple`. Release the resulting owner's pointer with [`hew_bytes_drop`].
#[no_mangle]
pub unsafe extern "C" fn hew_bytes_literal_new(data: *const u8, len: u32, out: *mut BytesTriple) {
    cabi_guard!(out.is_null());
    let len = if data.is_null() { 0 } else { len };
    // SAFETY: the compiler supplies a valid input range and unique output storage.
    unsafe { out.write(hew_bytes_from_static(data, len)) };
}

/// Compare two byte regions for equality.
///
/// # Safety
///
/// If `a_len > 0`, `a_ptr + a_off` must be valid for `a_len` bytes.
/// If `b_len > 0`, `b_ptr + b_off` must be valid for `b_len` bytes.
/// Null pointers with len == 0 are valid (empty bytes).
#[no_mangle]
pub unsafe extern "C" fn hew_bytes_eq(
    a_ptr: *const u8,
    a_off: u32,
    a_len: u32,
    b_ptr: *const u8,
    b_off: u32,
    b_len: u32,
) -> bool {
    if a_len != b_len {
        return false;
    }
    if a_len == 0 {
        return true;
    }
    if a_ptr.is_null() || b_ptr.is_null() {
        return false;
    }
    // SAFETY: a_ptr + a_off is valid for a_len bytes per caller contract.
    let a_slice = unsafe { std::slice::from_raw_parts(a_ptr.add(a_off as usize), a_len as usize) };
    // SAFETY: b_ptr + b_off is valid for b_len bytes per caller contract.
    let b_slice = unsafe { std::slice::from_raw_parts(b_ptr.add(b_off as usize), b_len as usize) };
    a_slice == b_slice
}

/// Hash a byte region, starting from `state`.
///
/// # Safety
///
/// If `len > 0`, `ptr + offset` must be valid for `len` bytes.
#[no_mangle]
pub unsafe extern "C" fn hew_bytes_hash(state: u64, ptr: *const u8, offset: u32, len: u32) -> u64 {
    let bytes = if len == 0 || ptr.is_null() {
        &[]
    } else {
        // SAFETY: the caller vouches for a nonempty region.
        unsafe { std::slice::from_raw_parts(ptr.add(offset as usize), len as usize) }
    };
    hash_bytes(state, bytes)
}

/// Convert a `Bytes` value to a managed UTF-8 string (lossy).
///
/// This is the canonical `Bytes -> String` runtime conversion. It takes a
/// POINTER to the caller's `BytesTriple` (the address of the `bytes` value's
/// stack slot). By-pointer (not by-value): a `{ptr,i32,i32}` passed by value is
/// not reliably ABI-portable at the LLVM↔Rust C boundary (LLVM's three-register
/// small-struct classification vs Rust's repr(C) two-register pair), so codegen
/// passes the triple's address (the uniform by-pointer bytes-param convention).
///
/// Invalid UTF-8 sequences are replaced with U+FFFD. The caller owns the
/// returned managed string handle and releases it with `hew_string_drop`.
///
/// # Safety
///
/// `triple` must point to a valid `BytesTriple`. If its `len > 0`,
/// `ptr + offset` must be valid for `len` bytes. A null `ptr` (or a null
/// `triple` pointer) is treated as the empty byte region.
#[no_mangle]
pub unsafe extern "C" fn hew_bytes_decode_utf8_lossy(
    triple: *const BytesTriple,
) -> *mut hew_cabi::string::HewString {
    let triple = if triple.is_null() {
        BytesTriple {
            ptr: std::ptr::null_mut(),
            offset: 0,
            len: 0,
        }
    } else {
        // SAFETY: `triple` is non-null and points to the caller's valid
        // BytesTriple slot per the fn contract; BytesTriple is Copy.
        unsafe { *triple }
    };
    if triple.len == 0 || triple.ptr.is_null() {
        return std::ptr::null_mut();
    }

    // SAFETY: ptr + offset is valid for len bytes per caller contract.
    let data = unsafe {
        std::slice::from_raw_parts(triple.ptr.add(triple.offset as usize), triple.len as usize)
    };
    let s = String::from_utf8_lossy(data);
    hew_cabi::string::string_from_str(&s)
}

/// Validate a byte region as UTF-8 and initialize either a managed string or
/// the exact [`std::str::Utf8Error`] position facts.
///
/// Returns `0` after initializing `value_out`. Returns `1` after setting
/// `value_out` to the canonical empty pointer and initializing the two error
/// outputs. `error_len_out == 0` represents an incomplete trailing sequence;
/// otherwise it is the invalid sequence length. Invalid data is a value-level
/// result, never a native fault.
///
/// # Safety
///
/// `triple` must be null (empty) or point to a valid [`BytesTriple`]. Every
/// output pointer must be aligned, uniquely writable, and distinct.
#[no_mangle]
pub unsafe extern "C" fn hew_bytes_decode_utf8(
    triple: *const BytesTriple,
    value_out: *mut *mut hew_cabi::string::HewString,
    valid_up_to_out: *mut usize,
    error_len_out: *mut usize,
) -> u8 {
    if value_out.is_null() || valid_up_to_out.is_null() || error_len_out.is_null() {
        std::process::abort();
    }
    let triple = if triple.is_null() {
        BytesTriple {
            ptr: std::ptr::null_mut(),
            offset: 0,
            len: 0,
        }
    } else {
        // SAFETY: the caller supplies a readable initialized triple.
        unsafe { *triple }
    };
    let bytes = if triple.len == 0 {
        &[][..]
    } else {
        if triple.ptr.is_null() {
            std::process::abort();
        }
        // SAFETY: the triple contract covers the active byte range.
        unsafe {
            std::slice::from_raw_parts(triple.ptr.add(triple.offset as usize), triple.len as usize)
        }
    };
    match hew_cabi::string::string_from_utf8(bytes) {
        Ok(value) => {
            // SAFETY: all outputs are uniquely writable by contract.
            unsafe {
                value_out.write(value);
                valid_up_to_out.write(0);
                error_len_out.write(0);
            }
            0
        }
        Err(error) => {
            // SAFETY: all outputs are uniquely writable by contract.
            unsafe {
                value_out.write(std::ptr::null_mut());
                valid_up_to_out.write(error.valid_up_to());
                error_len_out.write(error.error_len().unwrap_or(0));
            }
            1
        }
    }
}

/// Create a `BytesTriple` from a NUL-terminated C string.
///
/// The bytes of the string (excluding the NUL terminator) are copied into a
/// new allocation.
///
/// # Safety
///
/// `str_ptr` must be a valid NUL-terminated C string or null.
#[no_mangle]
pub unsafe extern "C" fn hew_bytes_from_str(str_ptr: *const u8) -> BytesTriple {
    if str_ptr.is_null() {
        return BytesTriple {
            ptr: std::ptr::null_mut(),
            offset: 0,
            len: 0,
        };
    }

    // SAFETY: str_ptr is a valid NUL-terminated C string per caller contract.
    let len = unsafe { libc::strlen(str_ptr.cast()) };

    let len32 = u32::try_from(len).unwrap_or_else(|_| std::process::abort());

    if len32 == 0 {
        return BytesTriple {
            ptr: std::ptr::null_mut(),
            offset: 0,
            len: 0,
        };
    }

    let cap = if len32 < MIN_CAPACITY {
        MIN_CAPACITY
    } else {
        len32
    };
    // SAFETY: cap > 0.
    let ptr = unsafe { alloc_buf(cap) };
    // SAFETY: str_ptr is valid for len bytes; ptr is freshly allocated with cap >= len32.
    unsafe { std::ptr::copy_nonoverlapping(str_ptr, ptr, len) };

    BytesTriple {
        ptr,
        offset: 0,
        len: len32,
    }
}

/// Return the active length of a `bytes` value.
///
/// This is the canonical `bytes.len()` runtime entry. It takes a POINTER to the
/// caller's `BytesTriple` (the address of the `bytes` value's stack slot) and
/// reads the `len` field. By-pointer (not by-value): a `{ptr,i32,i32}` passed by
/// value is not reliably ABI-portable at the LLVM↔Rust C boundary (LLVM's
/// three-register small-struct classification vs Rust's repr(C) two-register
/// pair), so codegen passes the triple's address (the uniform by-pointer
/// bytes-param convention).
///
/// # Safety
///
/// `triple` must point to a valid `BytesTriple` (either its `ptr` null with
/// `len == 0`, or `ptr` pointing to a `hew_bytes_*` allocation). The buffer
/// itself is not dereferenced — only the `len` field is read.
#[no_mangle]
pub unsafe extern "C" fn hew_bytes_len(triple: *const BytesTriple) -> i64 {
    if triple.is_null() {
        return 0;
    }
    // SAFETY: `triple` points to the caller's valid BytesTriple slot.
    i64::from(unsafe { (*triple).len })
}

// ---------------------------------------------------------------------------
// W3 collections-sugar S2 — fail-closed byte indexing / slicing
// ---------------------------------------------------------------------------
//
// These two runtime entries back the compiler-emitted `b[i]` and `b[a..b]`
// sugar:
//
// - `b[i]`    -> `u8` at byte offset, O(1), abort on OOB.
// - `b[a..b]` -> `bytes` slice (refcount bump on shared buffer), O(1),
//   abort on invalid bounds.
//
// There is no sentinel byte and no empty-slice clamp. Codegen passes the
// receiver as a `BytesTriple` (ptr/offset/len) and the endpoints as i64.

unsafe fn bytes_index_oob_trap(operation: &str, index: i64, len: u32) -> ! {
    // SAFETY: this is a terminal index bounds path.
    unsafe {
        let mut index_buf = [0u8; 20];
        let mut len_buf = [0u8; 20];
        write_stderr(b"PANIC: ");
        write_stderr(operation.as_bytes());
        write_stderr(b" index ");
        write_stderr(fmt_decimal_i64(index, &mut index_buf));
        write_stderr(b" out of bounds (len ");
        write_stderr(fmt_decimal_u64(u64::from(len), &mut len_buf));
        write_stderr(b")\n");
        runtime_bounds_trap(HEW_TRAP_INDEX_OUT_OF_BOUNDS);
    }
}

unsafe fn bytes_slice_oob_trap(start: i64, end: i64, len: u32) -> ! {
    // SAFETY: this is a terminal slice bounds path.
    unsafe {
        let mut start_buf = [0u8; 20];
        let mut end_buf = [0u8; 20];
        let mut len_buf = [0u8; 20];
        write_stderr(b"PANIC: bytes slice range ");
        write_stderr(fmt_decimal_i64(start, &mut start_buf));
        write_stderr(b"..");
        write_stderr(fmt_decimal_i64(end, &mut end_buf));
        write_stderr(b" out of bounds (len ");
        write_stderr(fmt_decimal_u64(u64::from(len), &mut len_buf));
        write_stderr(b")\n");
        runtime_bounds_trap(HEW_TRAP_INDEX_OUT_OF_BOUNDS);
    }
}

unsafe fn bytes_offset_overflow_trap(operation: &str) -> ! {
    // SAFETY: this is a terminal offset-overflow path.
    unsafe {
        write_stderr(b"PANIC: ");
        write_stderr(operation.as_bytes());
        write_stderr(b" offset arithmetic overflow (u32)\n");
        runtime_bounds_trap(HEW_TRAP_INDEX_OUT_OF_BOUNDS);
    }
}

/// Return the byte at byte offset `index` in the bytes value
/// `(ptr, offset, len)`.
///
/// Semantics (Q-CS2):
/// - O(1) load.
/// - Aborts if `index < 0` or `index >= len`. No sentinel return value.
/// - A null `ptr` is only valid when `len == 0`, in which case any index
///   is OOB and aborts.
///
/// # Safety
///
/// `(ptr, offset, len)` must be a valid `BytesTriple` representation: either
/// `ptr` is null and `len == 0`, or `ptr` points to a `hew_bytes_*`
/// allocation whose active region `[offset, offset+len)` is in bounds.
#[expect(
    clippy::cast_sign_loss,
    reason = "index is bounds-checked >= 0 before cast to u32"
)]
#[expect(
    clippy::cast_possible_truncation,
    reason = "index is bounds-checked < len (u32) before cast"
)]
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_bytes_index(
    ptr: *mut u8,
    offset: u32,
    len: u32,
    index: i64,
) -> u8 {
    if index < 0 || index >= i64::from(len) || ptr.is_null() {
        // SAFETY: this is the terminal index bounds path.
        unsafe { bytes_index_oob_trap("bytes[i]", index, len) };
    }
    let idx = index as u32;
    // Checked `offset + idx`: a triple constructed via `hew_bytes_slice`
    // on a buffer near `u32::MAX` capacity (or a malformed externally-
    // supplied triple) could overflow here. In `--release` Rust does
    // NOT panic on `+` overflow — it wraps — which would silently shift
    // the read pointer to a wrong place in the allocation. Abort
    // explicitly.
    let Some(byte_off) = offset.checked_add(idx) else {
        // SAFETY: this is the terminal index offset-overflow path.
        unsafe { bytes_offset_overflow_trap("bytes[i]") };
    };
    // SAFETY: ptr is non-null and byte_off < offset+len <= allocation
    // capacity per caller contract; the checked_add above proved the
    // u32 add did not wrap.
    let read_at = unsafe { ptr.add(byte_off as usize) };
    // SAFETY: read_at is within the buffer per the bounds check above.
    unsafe { *read_at }
}

/// Slice the bytes value `(ptr, offset, len)` by byte range `[start, end)`.
///
/// Semantics (Q-CS2):
/// - O(1): no copy. The returned `BytesTriple` shares the same allocation,
///   with `offset` advanced by `start` and `len` set to `end - start`.
/// - Increments the underlying refcount when the result is non-empty so the
///   shared allocation survives independently of the input handle (drop
///   safety: caller of the slice releases their reference via
///   `hew_bytes_drop` on `result.ptr`).
/// - Aborts if `start < 0`, `end < 0`, `start > end`, or `end > len`.
///
/// # Safety
///
/// `(ptr, offset, len)` must be a valid `BytesTriple` representation as for
/// [`hew_bytes_index`].
#[expect(
    clippy::cast_sign_loss,
    reason = "start and end are bounds-checked >= 0 before cast to u32"
)]
#[expect(
    clippy::cast_possible_truncation,
    reason = "start and end are bounds-checked <= len (u32) before cast"
)]
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_bytes_slice(
    ptr: *mut u8,
    offset: u32,
    len: u32,
    start: i64,
    end: i64,
) -> BytesTriple {
    if start < 0 || end < 0 || start > end || end > i64::from(len) {
        // SAFETY: this is the terminal slice bounds path.
        unsafe { bytes_slice_oob_trap(start, end, len) };
    }
    let s = start as u32;
    let e = end as u32;
    let new_len = e - s;
    if new_len == 0 {
        // Empty slice — represent as a null/0/0 triple so drop is a no-op
        // and we do not retain a reference to the underlying buffer.
        return BytesTriple {
            ptr: std::ptr::null_mut(),
            offset: 0,
            len: 0,
        };
    }
    if ptr.is_null() {
        // SAFETY: a non-empty slice requires a non-null backing buffer.
        unsafe { bytes_slice_oob_trap(start, end, len) };
    }
    // Non-empty slice shares the underlying allocation.
    // Compute the new offset FIRST so a checked-add failure aborts
    // BEFORE the refcount bump (no leak on the overflow path; release
    // mode would otherwise wrap silently and produce a triple pointing
    // at the wrong place in the allocation).
    let Some(new_offset) = offset.checked_add(s) else {
        // SAFETY: this is the terminal slice offset-overflow path.
        unsafe { bytes_offset_overflow_trap("bytes slice") };
    };
    // Bump the refcount so the slice owner can independently drop
    // their handle (drop-safety triad: sync/async-cancel/actor-
    // shutdown all release exactly once).
    // SAFETY: ptr is non-null (len > 0 above means ptr was non-null per
    // the bounds check `end > i64::from(len)` plus `new_len > 0`).
    unsafe { hew_bytes_clone_ref(ptr) };
    BytesTriple {
        ptr,
        offset: new_offset,
        len: new_len,
    }
}

/// Write `src[start..end)` into `out` as an independently droppable
/// `BytesTriple`.
///
/// This is the entry the compiler emits for `b[a..b]`, `b[a..]`, `b[..b]` and
/// `b[..]`. It exists alongside [`hew_bytes_slice`] because generated code
/// passes and receives byte triples through pointers rather than by value.
/// Bounds are proved by the caller's own guard before this is reached; the
/// checks in [`hew_bytes_slice`] remain as defence in depth.
///
/// # Safety
///
/// `src` and `out` must be valid, suitably aligned `BytesTriple` pointers, and
/// `src` must describe a live bytes allocation.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_bytes_slice_owned(
    src: *const BytesTriple,
    start: i64,
    end: i64,
    out: *mut BytesTriple,
) {
    cabi_guard!(src.is_null() || out.is_null());
    // SAFETY: the caller guarantees both pointers address valid triples.
    unsafe {
        let source = &*src;
        *out = hew_bytes_slice(source.ptr, source.offset, source.len, start, end);
    }
}

// ---------------------------------------------------------------------------
// Tests
// ---------------------------------------------------------------------------

#[cfg(test)]
#[expect(
    clippy::cast_possible_truncation,
    reason = "test data: byte buffer sizes are small enough to fit in u32"
)]
mod tests {
    use super::*;

    #[test]
    fn checked_mutation_preserves_inputs_on_refused_growth_and_refunds_aliases() {
        use crate::owned_value_budget::{with_value_owner, ManagedStorage, ValueOwner};
        // SAFETY: the test owns both physical aliases and accounts both edges.
        unsafe {
            let mut value = hew_bytes_from_static(b"0123456789abcdef".as_ptr(), 16);
            let alias = value;
            hew_bytes_clone_ref(alias.ptr);
            let owner = ValueOwner::new(Some(47));
            owner
                .acquire(
                    &[ManagedStorage {
                        identity: value.ptr as usize,
                        bytes: 16,
                    }; 2],
                )
                .unwrap()
                .commit();
            with_value_owner(&Some(owner.clone()), || {
                assert_eq!(hew_bytes_set_checked(&mut value, 0, b'x'), 0);
                assert_ne!(value.ptr, alias.ptr);
                assert_eq!(*value.ptr, b'x');
                assert_eq!(*alias.ptr, b'0');
                assert_eq!(owner.live_bytes(), 32);
                let original = value.ptr;
                let mut out = core::mem::MaybeUninit::uninit();
                assert_eq!(
                    hew_bytes_push_checked(&raw mut value, b'y', out.as_mut_ptr()),
                    hew_cabi::managed::HEAP_EXCEEDED
                );
                assert_eq!(value.ptr, original);
                assert_eq!(value.len, 16);
                assert_eq!(owner.live_bytes(), 32);
                let mut status = -1;
                assert_eq!(
                    hew_bytes_pop_checked(&mut value, &raw mut status),
                    i64::from(b'f')
                );
                assert_eq!(status, 0);
                hew_bytes_clear_managed(&mut value);
                assert_eq!(owner.live_bytes(), 16);
                hew_bytes_drop_managed(alias.ptr);
                assert_eq!(owner.live_bytes(), 0);
            });
        }
    }

    #[cfg(not(target_arch = "wasm32"))]
    mod properties {
        use super::*;
        use proptest::prelude::*;

        #[derive(Clone, Debug)]
        enum Op {
            Push(u8),
            Append(Vec<u8>),
            Pop,
            Set(u8, u8),
            Clear,
            Clone,
            Slice(u8, u8),
            Concat,
        }

        fn operation() -> impl Strategy<Value = Op> {
            prop_oneof![
                any::<u8>().prop_map(Op::Push),
                prop::collection::vec(any::<u8>(), 0..33).prop_map(Op::Append),
                Just(Op::Pop),
                (any::<u8>(), any::<u8>()).prop_map(|(i, b)| Op::Set(i, b)),
                Just(Op::Clear),
                Just(Op::Clone),
                (any::<u8>(), any::<u8>()).prop_map(|(a, b)| Op::Slice(a, b)),
                Just(Op::Concat),
            ]
        }

        struct Owner {
            value: BytesTriple,
            model: Vec<u8>,
        }

        impl Drop for Owner {
            fn drop(&mut self) {
                // SAFETY: each Owner holds one retained reference or the empty triple.
                unsafe { hew_bytes_drop(self.value.ptr) };
            }
        }

        impl Owner {
            fn copy_ref(&self) -> Self {
                // SAFETY: value owns the reference we retain for the new header.
                unsafe { hew_bytes_clone_ref(self.value.ptr) };
                Self {
                    value: self.value,
                    model: self.model.clone(),
                }
            }

            fn check(&self, other: &Self) {
                let value = &self.value;
                assert_eq!(value.len as usize, self.model.len());
                // SAFETY: both headers are live. The model supplies only indices
                // below the active length checked above.
                unsafe {
                    assert_eq!(hew_bytes_len(value), i64::from(value.len));
                    assert_eq!(active(value), self.model);
                    for (index, byte) in (0_i64..).zip(&self.model) {
                        assert_eq!(
                            hew_bytes_index(value.ptr, value.offset, value.len, index),
                            *byte
                        );
                    }
                    if !value.ptr.is_null() {
                        let owners = if value.ptr == other.value.ptr { 2 } else { 1 };
                        assert_eq!(refcount(value.ptr).load(Ordering::Relaxed), owners);
                    }
                    assert_eq!(
                        hew_bytes_starts_with(value, &raw const other.value),
                        self.model.starts_with(&other.model)
                    );
                    assert_eq!(
                        hew_bytes_ends_with(value, &raw const other.value),
                        self.model.ends_with(&other.model)
                    );
                }
            }

            fn apply(&mut self, other: &mut Self, op: Op) {
                let value = &mut self.value;
                let model = &mut self.model;
                let must_detach = !value.ptr.is_null()
                    && value.ptr == other.value.ptr
                    && match &op {
                        Op::Push(_) => true,
                        Op::Append(bytes) => !bytes.is_empty(),
                        Op::Set(_, _) | Op::Pop => !model.is_empty(),
                        _ => false,
                    };
                // SAFETY: both owners stay live throughout the operation. Bounds
                // come from the independently checked model, and append uses
                // separate initialized source storage.
                unsafe {
                    match op {
                        Op::Push(byte) => {
                            hew_bytes_push(value, byte);
                            model.push(byte);
                        }
                        Op::Append(bytes) => {
                            hew_bytes_append(value, bytes.as_ptr(), 0, bytes.len() as u32);
                            model.extend(bytes);
                        }
                        Op::Pop => {
                            let expected = model.pop().map_or(-1, i64::from);
                            assert_eq!(hew_bytes_pop(value), expected);
                        }
                        Op::Set(index, byte) if !model.is_empty() => {
                            let i = usize::from(index) % model.len();
                            hew_bytes_set(value, i64::try_from(i).unwrap(), byte);
                            model[i] = byte;
                        }
                        Op::Set(_, _) => {}
                        Op::Clear => {
                            hew_bytes_clear(value);
                            model.clear();
                            assert!(value.ptr.is_null());
                            assert_eq!(value.offset, 0);
                        }
                        Op::Clone => *other = self.copy_ref(),
                        Op::Slice(a, b) => {
                            let a = usize::from(a) % (model.len() + 1);
                            let b = usize::from(b) % (model.len() + 1);
                            let range = a.min(b)..a.max(b);
                            let slice = hew_bytes_slice(
                                value.ptr,
                                value.offset,
                                value.len,
                                i64::try_from(range.start).unwrap(),
                                i64::try_from(range.end).unwrap(),
                            );
                            if range.is_empty() {
                                assert!(slice.ptr.is_null());
                            } else {
                                assert_eq!(slice.ptr, value.ptr);
                                assert_eq!(slice.offset, value.offset + range.start as u32);
                            }
                            *other = Self {
                                value: slice,
                                model: model[range].to_vec(),
                            };
                        }
                        Op::Concat => {
                            let mut out = std::mem::MaybeUninit::uninit();
                            hew_bytes_concat_owned(value, &raw const other.value, out.as_mut_ptr());
                            let result = Self {
                                value: out.assume_init(),
                                model: [model.as_slice(), &other.model].concat(),
                            };
                            assert_eq!(result.value.offset, 0);
                            if result.model.is_empty() {
                                assert!(result.value.ptr.is_null());
                            } else {
                                assert_ne!(result.value.ptr, value.ptr);
                                assert_ne!(result.value.ptr, other.value.ptr);
                            }
                            result.check(self);
                        }
                    }
                }
                if must_detach {
                    assert_ne!(
                        self.value.ptr, other.value.ptr,
                        "mutation must detach a shared owner"
                    );
                }
            }
        }

        proptest! {
            #![proptest_config(ProptestConfig::with_cases(if cfg!(miri) { 8 } else { 64 }))]
            #[test]
            fn bytes_histories_match_vec(
                initial in prop::collection::vec(any::<u8>(), 0..33),
                steps in prop::collection::vec((any::<bool>(), operation()), 1..41),
            ) {
                // SAFETY: the source owns all bytes passed to the constructor.
                let value = unsafe { hew_bytes_from_static(initial.as_ptr(), initial.len() as u32) };
                assert_eq!(value.offset, 0);
                let mut current = Owner { value, model: initial };
                let mut other = current.copy_ref();
                current.check(&other);
                for (swap, op) in steps {
                    if swap {
                        std::mem::swap(&mut current, &mut other);
                    }
                    current.apply(&mut other, op);
                    current.check(&other);
                    other.check(&current);
                }
            }
        }
    }

    #[test]
    fn new_and_drop() {
        let ptr = hew_bytes_new(32);
        assert!(!ptr.is_null());
        // SAFETY: ptr is a valid bytes allocation.
        unsafe {
            assert_eq!(refcount(ptr).load(Ordering::Relaxed), 1);
            assert_eq!(capacity(ptr), 32);
            hew_bytes_drop(ptr);
        }
    }

    #[test]
    fn push_owned_transfers_empty_input_into_initialized_output() {
        let mut old = BytesTriple {
            ptr: std::ptr::null_mut(),
            offset: 0,
            len: 0,
        };
        let mut out = std::mem::MaybeUninit::<BytesTriple>::uninit();
        // SAFETY: old owns empty bytes; out is distinct uninitialized storage.
        unsafe { hew_bytes_push_owned(&raw mut old, b'A', out.as_mut_ptr()) };
        // SAFETY: the operation initializes out on return.
        let updated = unsafe { out.assume_init() };
        assert!(old.ptr.is_null());
        assert_eq!((old.offset, old.len), (0, 0));
        assert_eq!(updated.len, 1);
        // SAFETY: updated owns one initialized byte, then is released once.
        unsafe {
            assert_eq!(*updated.ptr.add(updated.offset as usize), b'A');
            hew_bytes_drop(updated.ptr);
        }
    }

    #[test]
    fn append_owned_self_alias_survives_growth_and_clears_moved_header() {
        let input = b"0123456789abcdef";
        // SAFETY: input contains input.len() readable bytes.
        let mut old = unsafe { hew_bytes_from_static(input.as_ptr(), input.len() as u32) };
        let mut out = std::mem::MaybeUninit::<BytesTriple>::uninit();
        let old_ptr = &raw mut old;
        // SAFETY: the source may alias the initialized receiver; out is distinct.
        unsafe { hew_bytes_append_owned(old_ptr, old_ptr, out.as_mut_ptr()) };
        // SAFETY: append initializes the output owner on return.
        let updated = unsafe { out.assume_init() };
        assert!(old.ptr.is_null());
        assert_eq!((old.offset, old.len), (0, 0));
        assert_eq!(updated.len, 32);
        // SAFETY: updated owns its initialized region, then is released once.
        unsafe {
            assert_eq!(
                std::slice::from_raw_parts(updated.ptr.add(updated.offset as usize), 32),
                b"0123456789abcdef0123456789abcdef"
            );
            hew_bytes_drop(updated.ptr);
        }
    }

    #[test]
    fn push_owned_preserves_shared_slice_and_clears_moved_header() {
        // SAFETY: the source literal has two readable bytes.
        let original = unsafe { hew_bytes_from_static(b"xA".as_ptr(), 2) };
        let mut old = BytesTriple {
            ptr: original.ptr,
            offset: 1,
            len: 1,
        };
        // SAFETY: retain the shared allocation for the slice's owning header.
        unsafe { hew_bytes_clone_ref(original.ptr) };
        let mut out = std::mem::MaybeUninit::<BytesTriple>::uninit();
        // SAFETY: old owns its retained reference; out is distinct and uninitialized.
        unsafe { hew_bytes_push_owned(&raw mut old, b'B', out.as_mut_ptr()) };
        // SAFETY: the operation initializes out on return.
        let updated = unsafe { out.assume_init() };
        assert!(old.ptr.is_null());
        assert_eq!((old.offset, old.len), (0, 0));
        assert_eq!(original.len, 2);
        assert_eq!(updated.len, 2);
        // SAFETY: both values own their active regions and are released once.
        unsafe {
            assert_eq!(std::slice::from_raw_parts(original.ptr, 2), b"xA");
            assert_eq!(
                std::slice::from_raw_parts(updated.ptr.add(updated.offset as usize), 2),
                b"AB"
            );
            hew_bytes_drop(original.ptr);
            hew_bytes_drop(updated.ptr);
        }
    }

    #[test]
    fn literal_new_copies_exact_bytes_into_independent_owner() {
        let mut source = *b"a\0bc";
        let mut output = std::mem::MaybeUninit::<BytesTriple>::uninit();
        // SAFETY: source has three readable bytes; output is aligned writable storage.
        unsafe { hew_bytes_literal_new(source.as_ptr(), 3, output.as_mut_ptr()) };
        // SAFETY: literal_new initialized output.
        let value = unsafe { output.assume_init() };
        source[0] = b'z';
        assert_eq!(value.len, 3);
        assert_eq!(value.offset, 0);
        assert!(!value.ptr.is_null());
        // SAFETY: value owns three initialized bytes.
        unsafe {
            assert_eq!(std::slice::from_raw_parts(value.ptr, 3), b"a\0b");
            hew_bytes_drop(value.ptr);
        }
        assert_eq!(source, *b"z\0bc");
    }

    #[test]
    fn literal_new_empty_input_initializes_empty_bytes() {
        let mut output = std::mem::MaybeUninit::<BytesTriple>::uninit();
        // SAFETY: zero length permits null input; output is aligned writable storage.
        unsafe { hew_bytes_literal_new(std::ptr::null(), 0, output.as_mut_ptr()) };
        // SAFETY: literal_new initialized output.
        let value = unsafe { output.assume_init() };
        assert!(value.ptr.is_null());
        assert_eq!(value.offset, 0);
        assert_eq!(value.len, 0);
        // SAFETY: dropping empty bytes is permitted.
        unsafe { hew_bytes_drop(value.ptr) };
    }

    #[test]
    fn byte_allocation_size_refuses_header_and_pointer_range_overflow() {
        let largest_capacity = isize::MAX as usize - HEADER_SIZE;
        assert_eq!(
            buffer_allocation_size(largest_capacity),
            Some(isize::MAX as usize)
        );
        assert_eq!(buffer_allocation_size(largest_capacity + 1), None);
        assert_eq!(buffer_allocation_size(usize::MAX), None);
    }

    #[test]
    fn eq_check() {
        let a = b"hello";
        let b_data = b"hello";
        let c = b"world";

        // SAFETY: All pointers valid for their lengths.
        unsafe {
            assert!(hew_bytes_eq(
                a.as_ptr(),
                0,
                a.len() as u32,
                b_data.as_ptr(),
                0,
                b_data.len() as u32,
            ));

            assert!(!hew_bytes_eq(
                a.as_ptr(),
                0,
                a.len() as u32,
                c.as_ptr(),
                0,
                c.len() as u32,
            ));

            assert!(!hew_bytes_eq(
                a.as_ptr(),
                0,
                a.len() as u32,
                a.as_ptr(),
                0,
                3,
            ));

            assert!(hew_bytes_eq(std::ptr::null(), 0, 0, std::ptr::null(), 0, 0,));
        }
    }

    #[test]
    fn null_safety() {
        // SAFETY: Null is a valid input for all these functions.
        unsafe {
            hew_bytes_clone_ref(std::ptr::null_mut());
            hew_bytes_drop(std::ptr::null_mut());

            let mut triple = BytesTriple {
                ptr: std::ptr::null_mut(),
                offset: 0,
                len: 0,
            };
            hew_bytes_push(&mut triple, b'x');
            assert!(!triple.ptr.is_null());
            assert_eq!(triple.len, 1);
            hew_bytes_drop(triple.ptr);

            let mut dst = BytesTriple {
                ptr: std::ptr::null_mut(),
                offset: 0,
                len: 0,
            };
            let src = b"abc";
            hew_bytes_append(&mut dst, src.as_ptr(), 0, 3);
            assert!(!dst.ptr.is_null());
            assert_eq!(dst.len, 3);
            hew_bytes_drop(dst.ptr);

            let result = hew_bytes_from_static(std::ptr::null(), 0);
            assert!(result.ptr.is_null());

            let result = hew_bytes_from_str(std::ptr::null());
            assert!(result.ptr.is_null());

            let empty_triple = BytesTriple {
                ptr: std::ptr::null_mut(),
                offset: 0,
                len: 0,
            };
            let s = hew_bytes_decode_utf8_lossy(std::ptr::addr_of!(empty_triple));
            assert!(s.is_null());

            assert!(hew_bytes_eq(std::ptr::null(), 0, 0, std::ptr::null(), 0, 0,));
        }
    }

    /// A copy-on-write push CONSUMES the pusher's reference to the original.
    ///
    /// `ensure_unique` forks a private copy and then releases the shared
    /// reference, because the triple it was handed now points at the fork and
    /// has no further use for the old buffer. A caller that keeps a separate
    /// triple aimed at the original must retain its own reference.
    ///
    /// Otherwise the buffer reaches zero one release early and the next
    /// release writes into freed memory.
    #[test]
    fn cow_push_consumes_the_pushers_reference_to_the_original() {
        let data = b"original";
        // SAFETY: data is valid for its length.
        let base = unsafe { hew_bytes_from_static(data.as_ptr(), data.len() as u32) };
        // SAFETY: base.ptr is valid; this is the second owner.
        unsafe { hew_bytes_clone_ref(base.ptr) };
        // SAFETY: base.ptr is a live buffer with two owners.
        unsafe { assert_eq!(refcount(base.ptr).load(Ordering::Relaxed), 2) };

        let mut pusher = base;
        // SAFETY: pusher is a valid triple aimed at the shared buffer.
        unsafe { hew_bytes_push(&mut pusher, b'!') };
        assert_ne!(pusher.ptr, base.ptr, "a shared push must fork");

        // The push released one owner of the ORIGINAL on the pusher's behalf.
        // SAFETY: base.ptr is still live — one owner remains.
        unsafe { assert_eq!(refcount(base.ptr).load(Ordering::Relaxed), 1) };
        // SAFETY: the fork is uniquely owned by `pusher`.
        unsafe { assert_eq!(refcount(pusher.ptr).load(Ordering::Relaxed), 1) };

        // SAFETY: one balancing release each.
        unsafe {
            hew_bytes_drop(pusher.ptr);
            hew_bytes_drop(base.ptr);
        }
    }

    #[test]
    fn to_string_and_from_string() {
        let data = b"hello world";
        // SAFETY: data is valid.
        let triple = unsafe { hew_bytes_from_static(data.as_ptr(), data.len() as u32) };

        // SAFETY: triple.ptr + offset is valid for triple.len bytes.
        let string = unsafe { hew_bytes_decode_utf8_lossy(std::ptr::addr_of!(triple)) };
        assert!(!string.is_null());

        // SAFETY: `string` remains a live managed string handle.
        let decoded = unsafe { hew_cabi::string::string_as_str(string) };
        assert_eq!(decoded, "hello world");

        // SAFETY: `string` is a live managed string handle.
        let round_trip = unsafe { crate::string::hew_string_to_bytes(string) };
        assert_eq!(round_trip.len, 11);

        // SAFETY: round_trip.ptr + offset is valid for round_trip.len bytes.
        let rt_data = unsafe {
            std::slice::from_raw_parts(
                round_trip.ptr.add(round_trip.offset as usize),
                round_trip.len as usize,
            )
        };
        assert_eq!(rt_data, b"hello world");

        // SAFETY: All pointers are valid.
        unsafe {
            hew_cabi::string::string_release(string);
            hew_bytes_drop(triple.ptr);
            hew_bytes_drop(round_trip.ptr);
        }
    }

    #[test]
    fn decode_utf8_preserves_multibyte_and_embedded_nul() {
        let data = b"A\0\xc3\xa9\xf0\x9f\xa6\x80";
        // SAFETY: test bytes remain readable and the result is released below.
        let triple = unsafe { hew_bytes_from_static(data.as_ptr(), data.len() as u32) };
        let mut value = std::ptr::null_mut();
        let mut valid_up_to = usize::MAX;
        let mut error_len = usize::MAX;

        // SAFETY: triple is valid and outputs are distinct writable slots.
        let status = unsafe {
            hew_bytes_decode_utf8(
                std::ptr::addr_of!(triple),
                std::ptr::addr_of_mut!(value),
                std::ptr::addr_of_mut!(valid_up_to),
                std::ptr::addr_of_mut!(error_len),
            )
        };
        assert_eq!(status, 0);
        assert_eq!(valid_up_to, 0);
        assert_eq!(error_len, 0);
        // SAFETY: successful decode initialized one live managed string.
        assert_eq!(unsafe { hew_cabi::string::string_as_bytes(value) }, data);

        // SAFETY: release both independent owners.
        unsafe {
            hew_cabi::string::string_release(value);
            hew_bytes_drop(triple.ptr);
        }
    }

    #[test]
    fn decode_utf8_reports_invalid_and_incomplete_sequences() {
        for (data, expected_valid, expected_len) in
            [(&b"a\xff"[..], 1, 1), (&b"a\xf0\x9f"[..], 1, 0)]
        {
            // SAFETY: test bytes remain readable and the result is released below.
            let triple = unsafe { hew_bytes_from_static(data.as_ptr(), data.len() as u32) };
            let mut value = std::ptr::without_provenance_mut(1);
            let mut valid_up_to = usize::MAX;
            let mut error_len = usize::MAX;

            // SAFETY: triple is valid and outputs are distinct writable slots.
            let status = unsafe {
                hew_bytes_decode_utf8(
                    std::ptr::addr_of!(triple),
                    std::ptr::addr_of_mut!(value),
                    std::ptr::addr_of_mut!(valid_up_to),
                    std::ptr::addr_of_mut!(error_len),
                )
            };
            assert_eq!(status, 1);
            assert!(value.is_null());
            assert_eq!(valid_up_to, expected_valid);
            assert_eq!(error_len, expected_len);

            // SAFETY: the invalid path creates no string owner; release bytes only.
            unsafe { hew_bytes_drop(triple.ptr) };
        }
    }

    #[test]
    fn decode_utf8_lossy_is_explicit() {
        let data = b"a\xffb";
        // SAFETY: test bytes remain readable and both results are released below.
        let triple = unsafe { hew_bytes_from_static(data.as_ptr(), data.len() as u32) };
        // SAFETY: `triple` owns a readable active byte range.
        let value = unsafe { hew_bytes_decode_utf8_lossy(std::ptr::addr_of!(triple)) };
        // SAFETY: lossy decode initialized one live managed string.
        let decoded = unsafe { hew_cabi::string::string_as_str(value) };
        assert_eq!(decoded, "a\u{fffd}b");

        // SAFETY: release both independent owners.
        unsafe {
            hew_cabi::string::string_release(value);
            hew_bytes_drop(triple.ptr);
        }
    }

    #[test]
    #[allow(
        clippy::undocumented_unsafe_blocks,
        reason = "test code: inline FFI invocations"
    )]
    fn bytes_slice_empty_returns_null_triple() {
        let triple = unsafe { hew_bytes_from_static(b"abc".as_ptr(), 3) };
        let empty = unsafe { hew_bytes_slice(triple.ptr, triple.offset, triple.len, 1, 1) };
        assert!(empty.ptr.is_null());
        assert_eq!(empty.len, 0);
        // Refcount on the original must NOT have been bumped for an empty slice.
        unsafe {
            assert_eq!(refcount(triple.ptr).load(Ordering::Relaxed), 1);
        }
        unsafe { hew_bytes_drop(triple.ptr) };
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    #[cfg_attr(
        miri,
        ignore = "spawns a subprocess to observe abort(); Miri cannot posix_spawn"
    )]
    fn bytes_index_oob_aborts() {
        run_aborting_subprocess("bytes_index_oob_aborts");
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    #[cfg_attr(
        miri,
        ignore = "spawns a subprocess to observe abort(); Miri cannot posix_spawn"
    )]
    fn bytes_index_negative_aborts() {
        run_aborting_subprocess("bytes_index_negative_aborts");
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    #[cfg_attr(
        miri,
        ignore = "spawns a subprocess to observe abort(); Miri cannot posix_spawn"
    )]
    fn bytes_slice_oob_aborts() {
        run_aborting_subprocess("bytes_slice_oob_aborts");
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    #[cfg_attr(
        miri,
        ignore = "spawns a subprocess to observe abort(); Miri cannot posix_spawn"
    )]
    fn bytes_slice_inverted_aborts() {
        run_aborting_subprocess("bytes_slice_inverted_aborts");
    }

    // Offset-arithmetic overflow guards.  A malformed (or hostile)
    // `BytesTriple` with `offset` near `u32::MAX` could wrap when
    // `offset + start` (slice) or `offset + idx` (index) is computed.
    // In release mode Rust does NOT panic on `+` overflow — the wrap
    // would silently mis-point at the wrong place in the underlying
    // allocation. The new `hew_bytes_abort_offset_overflow` path
    // catches it; these tests exercise the abort.
    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    #[cfg_attr(
        miri,
        ignore = "spawns a subprocess to observe abort(); Miri cannot posix_spawn"
    )]
    fn bytes_index_offset_overflow_aborts() {
        run_aborting_subprocess("bytes_index_offset_overflow_aborts");
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    #[cfg_attr(
        miri,
        ignore = "spawns a subprocess to observe abort(); Miri cannot posix_spawn"
    )]
    fn bytes_slice_offset_overflow_aborts() {
        run_aborting_subprocess("bytes_slice_offset_overflow_aborts");
    }

    #[test]
    #[allow(
        clippy::undocumented_unsafe_blocks,
        reason = "test code: inline FFI invocations"
    )]
    fn bytes_pop_empty_reports_absence() {
        // `bytes.pop()` is `Option<u8>`: an empty buffer answers with the
        // out-of-byte-range `-1` sentinel, distinct from every real byte.
        let mut empty = BytesTriple {
            ptr: std::ptr::null_mut(),
            offset: 0,
            len: 0,
        };
        unsafe {
            assert_eq!(hew_bytes_pop(&mut empty), -1);
            assert_eq!(empty.len, 0);
            // Zero and 255 stay distinguishable from absence.
            hew_bytes_push(&mut empty, 0);
            hew_bytes_push(&mut empty, 255);
            assert_eq!(hew_bytes_pop(&mut empty), 255);
            assert_eq!(hew_bytes_pop(&mut empty), 0);
            assert_eq!(hew_bytes_pop(&mut empty), -1);
            hew_bytes_drop(empty.ptr);
        }
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    #[cfg_attr(
        miri,
        ignore = "spawns a subprocess to observe abort(); Miri cannot posix_spawn"
    )]
    fn bytes_set_oob_aborts() {
        run_aborting_subprocess("bytes_set_oob_aborts");
    }

    /// The refcount-overflow guard in `hew_bytes_clone_ref` actually aborts
    /// when a retain observes a count already past the saturation threshold —
    /// proving the wrap guard is wired into the real path (mirrors
    /// `hew-cabi`'s `cstring_retain_aborts_on_refcount_overflow`).
    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    #[cfg_attr(
        miri,
        ignore = "spawns a subprocess to observe abort(); Miri cannot posix_spawn"
    )]
    fn bytes_clone_ref_overflow_aborts() {
        run_aborting_subprocess("bytes_clone_ref_overflow_aborts");
    }

    #[test]
    #[allow(
        clippy::undocumented_unsafe_blocks,
        reason = "test code: inline FFI invocations"
    )]
    fn bytes_is_empty_fresh_loaded_and_sliced() {
        // Fresh empty triple.
        let empty = BytesTriple {
            ptr: std::ptr::null_mut(),
            offset: 0,
            len: 0,
        };
        assert!(unsafe { hew_bytes_is_empty(std::ptr::addr_of!(empty)) });

        // Loaded buffer is not empty.
        let loaded = unsafe { hew_bytes_from_static(b"abc".as_ptr(), 3) };
        assert!(!unsafe { hew_bytes_is_empty(std::ptr::addr_of!(loaded)) });

        // A non-empty slice with offset > 0 is NOT empty — the aliasing bug in
        // the Vec-backed shim mis-read `(triple.len << 32) | offset`; the
        // dedicated entry reads `len` directly.
        let slice = unsafe { hew_bytes_slice(loaded.ptr, loaded.offset, loaded.len, 1, 3) };
        assert!(slice.offset > 0);
        assert!(!unsafe { hew_bytes_is_empty(std::ptr::addr_of!(slice)) });
        unsafe {
            hew_bytes_drop(slice.ptr);
            hew_bytes_drop(loaded.ptr);
        }
    }

    #[test]
    #[allow(
        clippy::undocumented_unsafe_blocks,
        reason = "test code: inline FFI invocations"
    )]
    fn bytes_contains_present_and_absent() {
        let data: [u8; 3] = [7, 8, 9];
        let triple = unsafe { hew_bytes_from_static(data.as_ptr(), 3) };
        assert!(unsafe { hew_bytes_contains(std::ptr::addr_of!(triple), 7) });
        assert!(unsafe { hew_bytes_contains(std::ptr::addr_of!(triple), 9) });
        // The absent case is the one that SIGBUSed through the Vec ABI.
        assert!(!unsafe { hew_bytes_contains(std::ptr::addr_of!(triple), 99) });
        unsafe { hew_bytes_drop(triple.ptr) };

        // Empty buffer never contains anything.
        let empty = BytesTriple {
            ptr: std::ptr::null_mut(),
            offset: 0,
            len: 0,
        };
        assert!(!unsafe { hew_bytes_contains(std::ptr::addr_of!(empty), 0) });
    }

    #[test]
    #[allow(
        clippy::undocumented_unsafe_blocks,
        reason = "test code: inline FFI invocations"
    )]
    fn bytes_find_byte_in_handles_ranges_slices_and_bounds() {
        assert_eq!(
            unsafe { hew_bytes_find_byte_in(std::ptr::null(), b'\n', 0, 10) },
            -1
        );

        let empty = BytesTriple {
            ptr: std::ptr::null_mut(),
            offset: 0,
            len: 0,
        };
        assert_eq!(
            unsafe { hew_bytes_find_byte_in(std::ptr::addr_of!(empty), b'\n', 0, 10) },
            -1
        );

        let raw = b"alpha\nbeta\r\ngamma\n";
        let len = i64::try_from(raw.len()).expect("short literal");
        let triple =
            unsafe { hew_bytes_from_static(raw.as_ptr(), u32::try_from(raw.len()).unwrap()) };
        let ptr = std::ptr::addr_of!(triple);

        assert_eq!(unsafe { hew_bytes_find_byte_in(ptr, b'\n', 0, len) }, 5);
        assert_eq!(unsafe { hew_bytes_find_byte_in(ptr, b'\n', 6, len) }, 11);
        assert_eq!(unsafe { hew_bytes_find_byte_in(ptr, b'\n', 12, len) }, 17);
        assert_eq!(unsafe { hew_bytes_find_byte_in(ptr, b'\n', 18, len) }, -1);
        // Exclusive end and clamped bounds.
        assert_eq!(unsafe { hew_bytes_find_byte_in(ptr, b'\n', 0, 5) }, -1);
        assert_eq!(unsafe { hew_bytes_find_byte_in(ptr, b'\n', 0, 6) }, 5);
        assert_eq!(unsafe { hew_bytes_find_byte_in(ptr, b'\n', -5, 100) }, 5);
        assert_eq!(unsafe { hew_bytes_find_byte_in(ptr, b'\n', 10, 5) }, -1);
        assert_eq!(unsafe { hew_bytes_find_byte_in(ptr, b'z', 0, len) }, -1);

        // Non-zero slice offset.
        let slice = unsafe { hew_bytes_slice(triple.ptr, triple.offset, triple.len, 6, len) };
        let slice_len = i64::from(slice.len);
        assert!(slice.offset > 0);
        assert_eq!(
            unsafe { hew_bytes_find_byte_in(std::ptr::addr_of!(slice), b'\n', 0, slice_len) },
            5
        );
        assert_eq!(
            unsafe { hew_bytes_find_byte_in(std::ptr::addr_of!(slice), b'\n', 6, slice_len) },
            11
        );

        unsafe {
            hew_bytes_drop(slice.ptr);
            hew_bytes_drop(triple.ptr);
        }
    }

    /// The overflow predicate trips exactly above the saturation threshold and
    /// nowhere below it. Covers the abort condition without `2^31` retains.
    #[test]
    fn bytes_rc_would_overflow_predicate_boundaries() {
        assert!(!bytes_rc_would_overflow(0), "no owners never overflows");
        assert!(!bytes_rc_would_overflow(1), "a single owner is safe");
        assert!(
            !bytes_rc_would_overflow(BYTES_RC_MAX),
            "at the threshold the count is still representable"
        );
        assert!(
            bytes_rc_would_overflow(BYTES_RC_MAX + 1),
            "one past the threshold must trip"
        );
        assert!(
            bytes_rc_would_overflow(u32::MAX - 1),
            "near the wrap must trip"
        );
        assert!(bytes_rc_would_overflow(u32::MAX), "at the wrap must trip");
    }

    /// A retain whose pre-increment count is just below the threshold does NOT
    /// abort — it bumps the count normally. Seeds the rc directly to avoid the
    /// `2^31` retains a natural climb would require.
    #[test]
    fn bytes_clone_ref_below_threshold_does_not_abort() {
        // SAFETY: ptr is a fresh header-aware allocation; we seed then restore
        // the rc and drop the single owner.
        unsafe {
            let ptr = hew_bytes_new(16);
            refcount(ptr).store(BYTES_RC_MAX, Ordering::Relaxed);
            hew_bytes_clone_ref(ptr); // old == BYTES_RC_MAX → must NOT abort
            assert_eq!(
                refcount(ptr).load(Ordering::Relaxed),
                BYTES_RC_MAX + 1,
                "retain incremented"
            );
            // Restore a sane refcount and free the single owner.
            refcount(ptr).store(1, Ordering::Relaxed);
            hew_bytes_drop(ptr);
        }
    }

    // Spawn ourself with HEW_BYTES_ABORT_CASE set; the matching env-driven
    // test below runs the FFI call that aborts. The parent test asserts
    // (via `should_panic`) that the child exited non-zero (i.e. aborted).
    #[cfg(not(target_arch = "wasm32"))]
    fn run_aborting_subprocess(case: &str) {
        let exe = std::env::current_exe().expect("current_exe");
        let status = std::process::Command::new(exe)
            .args([
                "--quiet",
                "--exact",
                "--nocapture",
                "bytes::tests::bytes_abort_helper",
            ])
            .env("HEW_BYTES_ABORT_CASE", case)
            .stderr(std::process::Stdio::null())
            .stdout(std::process::Stdio::null())
            .status()
            .expect("spawn");
        // If the child aborted, status.success() is false — the test passes
        // by NOT panicking here. If the child returned cleanly, we panic so
        // the `should_panic` parent test fails loudly.
        assert!(!status.success(), "child did not abort");
    }

    /// In-process helper: when invoked with `HEW_BYTES_ABORT_CASE` set,
    /// trigger the corresponding aborting FFI call. Without the env var,
    /// this test is a no-op (so plain `cargo test` runs the parent tests
    /// which then spawn this helper).
    #[test]
    #[allow(
        clippy::undocumented_unsafe_blocks,
        reason = "test helper: every unsafe call is an FFI invocation that intentionally \
                  aborts the process; the abort path is the documented behaviour under test"
    )]
    fn bytes_abort_helper() {
        let Ok(case) = std::env::var("HEW_BYTES_ABORT_CASE") else {
            return;
        };
        let triple = unsafe { hew_bytes_from_static(b"abc".as_ptr(), 3) };
        match case.as_str() {
            "bytes_index_oob_aborts" => unsafe {
                let _ = hew_bytes_index(triple.ptr, triple.offset, triple.len, 3);
            },
            "bytes_index_negative_aborts" => unsafe {
                let _ = hew_bytes_index(triple.ptr, triple.offset, triple.len, -1);
            },
            "bytes_slice_oob_aborts" => unsafe {
                let _ = hew_bytes_slice(triple.ptr, triple.offset, triple.len, 0, 4);
            },
            "bytes_slice_inverted_aborts" => unsafe {
                let _ = hew_bytes_slice(triple.ptr, triple.offset, triple.len, 2, 1);
            },
            // Construct a synthetic triple with `offset` near u32::MAX.
            // We do NOT dereference the resulting "ptr" — both abort
            // paths trip on the checked-add BEFORE any pointer read.
            // The triple's `ptr` is the real heap allocation; the
            // `offset` field is a forged near-max value (the kind of
            // value a long chain of slice operations on a buffer at
            // capacity could converge on, or that a malformed
            // externally-supplied triple could carry).
            "bytes_index_offset_overflow_aborts" => unsafe {
                // offset = u32::MAX - 4, len = 5. Indexing past 0 will
                // exercise `offset + idx`. Specifically idx=4 makes
                // `offset + 4 = u32::MAX`, which does not overflow;
                // idx=5 would be OOB (caught first); so we need offset
                // such that `offset + idx` overflows BEFORE the OOB
                // check fires. Set offset = u32::MAX, len = 1: idx in
                // [0,1) means idx=0; `u32::MAX + 0` is fine. Need
                // index >= 1 to trigger overflow — but the OOB check
                // fires first. Use a higher `len` so the OOB check
                // passes but the add overflows:
                //   offset = u32::MAX - 2, len = 5
                //   valid index in [0,5); idx=3 -> u32::MAX+1 wraps.
                let bad_triple = BytesTriple {
                    ptr: triple.ptr,
                    offset: u32::MAX - 2,
                    len: 5,
                };
                let _ = hew_bytes_index(bad_triple.ptr, bad_triple.offset, bad_triple.len, 3);
            },
            "bytes_slice_offset_overflow_aborts" => unsafe {
                // offset = u32::MAX - 2, len = 10. Slice [0..10) is in
                // range w.r.t. `end > len`; `offset + 3` then wraps.
                // We use start=3, end=10 so the bounds check passes
                // (start<=end, end<=len) before the checked add fires.
                let bad_triple = BytesTriple {
                    ptr: triple.ptr,
                    offset: u32::MAX - 2,
                    len: 10,
                };
                let _ = hew_bytes_slice(bad_triple.ptr, bad_triple.offset, bad_triple.len, 3, 10);
            },
            "bytes_clone_ref_overflow_aborts" => unsafe {
                // A real header-aware allocation whose refcount we seed one
                // past the saturation threshold; the next retain must abort
                // before the count wraps (Arc MAX_REFCOUNT discipline).
                let ptr = hew_bytes_new(16);
                refcount(ptr).store(BYTES_RC_MAX + 1, Ordering::Relaxed);
                hew_bytes_clone_ref(ptr); // must abort, never returns
            },
            "bytes_set_oob_aborts" => unsafe {
                // set() past the end fails closed via the index-OOB trap.
                let mut t = triple;
                hew_bytes_set(&mut t, 99, 1);
            },
            other => panic!("unknown abort case: {other}"),
        }
        // Unreachable on the abort-paths.
        unreachable!("abort case {case} should have terminated the process");
    }

    #[test]
    fn wave3_null_guards_fail_closed_safely() {
        // SAFETY: tests verify fail-closed null handling on all guarded C ABI entry points.
        unsafe {
            let mut out = BytesTriple {
                ptr: std::ptr::null_mut(),
                offset: 0,
                len: 0,
            };
            hew_bytes_literal_new(std::ptr::null(), 5, &raw mut out);
            assert!(out.ptr.is_null());
            assert_eq!(out.len, 0);
            hew_bytes_literal_new(std::ptr::null(), 0, std::ptr::null_mut());

            assert!(!hew_bytes_eq(std::ptr::null(), 0, 3, b"abc".as_ptr(), 0, 3));
            assert!(!hew_bytes_eq(b"abc".as_ptr(), 0, 3, std::ptr::null(), 0, 3));
            assert!(hew_bytes_eq(std::ptr::null(), 0, 0, std::ptr::null(), 0, 0));

            let mut dst = BytesTriple {
                ptr: std::ptr::null_mut(),
                offset: 0,
                len: 0,
            };
            hew_bytes_append(&mut dst, std::ptr::null(), 0, 4);
            assert!(dst.ptr.is_null());

            assert_ne!(
                hew_bytes_push_checked(std::ptr::null_mut(), 1, &raw mut out),
                0
            );
            assert_ne!(
                hew_bytes_append_checked(std::ptr::null_mut(), &raw const out, &raw mut out),
                0
            );
            assert_eq!(hew_bytes_pop_checked(&mut dst, std::ptr::null_mut()), -1);

            hew_bytes_push_owned(std::ptr::null_mut(), 1, std::ptr::null_mut());
            hew_bytes_append_owned(std::ptr::null_mut(), &raw const dst, std::ptr::null_mut());
            hew_bytes_concat_owned(std::ptr::null(), &raw const dst, std::ptr::null_mut());
            assert!(!hew_bytes_starts_with(std::ptr::null(), &raw const dst));
            assert!(!hew_bytes_ends_with(std::ptr::null(), &raw const dst));
            hew_bytes_slice_owned(std::ptr::null(), 0, 1, std::ptr::null_mut());
        }
    }

    #[test]
    fn bytes_owned_push_and_append_aliasing_manage_refcounts_cleanly() {
        // SAFETY: exercises moved-triple ownership and aliased CoW source pinning.
        unsafe {
            let mut empty = BytesTriple {
                ptr: std::ptr::null_mut(),
                offset: 0,
                len: 0,
            };
            let mut pushed = empty;
            hew_bytes_push_owned(&raw mut empty, b'a', &raw mut pushed);
            assert!(empty.ptr.is_null());
            assert_eq!(pushed.len, 1);

            let mut doubled = BytesTriple {
                ptr: std::ptr::null_mut(),
                offset: 0,
                len: 0,
            };
            // Self-append (`old` and `source` share the same buffer).
            hew_bytes_append_owned(&raw mut pushed, &raw const pushed, &raw mut doubled);
            assert!(pushed.ptr.is_null());
            assert_eq!(doubled.len, 2);
            assert_eq!(
                std::slice::from_raw_parts(doubled.ptr.add(doubled.offset as usize), 2),
                b"aa"
            );
            hew_bytes_drop(doubled.ptr);
        }
    }
}
