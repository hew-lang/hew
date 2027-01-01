//! Hew runtime: `hashmap` module.
//!
//! Layout-backed open-addressing hash map (`HewLayoutHashMap`) with C ABI.
//! Stores opaque key/value blobs whose identity is delegated to
//! caller-supplied hash and equality thunks; uses linear probing with
//! tombstones. Each mutator takes an in/out handle slot. The slot must own
//! the probed map until commit. A detach replaces only this handle.
#![expect(
    clippy::cast_possible_wrap,
    reason = "hew_hashmap_len_layout casts usize→i64; workspace caps len well below i64::MAX so the cast is lossless"
)]

use core::ffi::c_void;
use core::ptr;
use std::sync::atomic::{AtomicUsize, Ordering};

use crate::release_walker::{self, HewReleaseCursor, ReleaseItem};
use hew_cabi::hash_policy::HASH_STATE;
pub(crate) use hew_cabi::hash_policy::INITIAL_CAPACITY as LAYOUT_INIT_CAP;
use hew_cabi::map::{HewMapKeyEqThunk, HewMapKeyHashThunk, HewMapKeyLayout, HewValueLayout};
use hew_cabi::vec::{HewTypeOwnershipKind, HewVec};

#[cfg(test)]
#[path = "hashmap_zero_sized_tests.rs"]
mod zero_sized_tests;

/// Invoke a borrowed hash callback without reading its result on failure.
unsafe fn key_hash(
    hash: HewMapKeyHashThunk,
    state: u64,
    key: *const c_void,
    fault_out: *mut *mut c_void,
) -> Result<u64, i32> {
    let mut out = state;
    // SAFETY: Caller supplies a writable fault output with no live fault owner.
    unsafe { fault_out.write(ptr::null_mut()) };
    // SAFETY: Key matches the descriptor; both callback outputs are writable.
    let status = unsafe { hash(key, &raw mut out, fault_out) };
    if status != 0 {
        return Err(status);
    }
    Ok(out)
}

/// Invoke borrowed equality without reading its result on failure.
unsafe fn key_eq(
    eq: HewMapKeyEqThunk,
    lhs: *const c_void,
    rhs: *const c_void,
    fault_out: *mut *mut c_void,
) -> Result<bool, i32> {
    let mut out = core::mem::MaybeUninit::uninit();
    // SAFETY: Caller supplies a writable fault output with no live fault owner.
    unsafe { fault_out.write(ptr::null_mut()) };
    // SAFETY: Both keys match the descriptor; callback outputs are writable.
    let status = unsafe { eq(lhs, rhs, out.as_mut_ptr(), fault_out) };
    if status != 0 {
        return Err(status);
    }
    // SAFETY: status zero initializes the callback's scalar result.
    Ok(unsafe { out.assume_init() })
}

/// Publish a successful scalar result after all fallible work completes.
unsafe fn complete<T>(out: *mut T, value: T, fault_out: *mut *mut c_void) -> i32 {
    // SAFETY: Caller supplies disjoint writable scalar and fault output slots.
    unsafe {
        out.write(value);
        fault_out.write(ptr::null_mut());
    }
    0
}

/// Entry states, stored in each slot's first byte. Debug metadata names them,
/// so a debugger selects occupied slots without knowing these values.
pub const EMPTY: u8 = 0;
pub const OCCUPIED: u8 = 1;
pub const TOMBSTONE: u8 = 2;

// Each occupied slot stores a state byte followed by aligned key and value
// blobs. Key identity callbacks borrow those blobs. Both fields carry the same
// semantic copy/drop protocol used by descriptor-backed vectors.

/// Test-only linker anchor: gives dev-dependency users (e.g.
/// `hew-types/tests/resolved_call_kernel_symbols`) a Rust symbol to reference
/// so the linker pulls in this archive and its `#[no_mangle]` layout
/// descriptor statics, which the test then resolves via `dlsym`.
/// `#[inline(never)]` keeps LTO from folding the reference away.
#[inline(never)]
#[doc(hidden)]
#[must_use]
pub fn layout_init_capacity_for_link_anchor() -> u64 {
    LAYOUT_INIT_CAP as u64
}

/// Layout-backed open-addressing hash map with variable-stride slots.
///
/// The struct shape is fixed by the C ABI; codegen synthesizes against its
/// field order and types.
///
/// # Concurrency
///
/// Multiple owners may read the table. Mutators borrow one owning handle
/// slot exclusively, detaching before changing shared contents. Interior
/// borrows remain valid only until the owning handle is mutated or released.
#[repr(C)]
#[derive(Debug)]
pub struct HewLayoutHashMap {
    /// `cap * stride` bytes.
    pub entries: *mut u8,
    /// Number of `OCCUPIED` slots.
    pub len: usize,
    /// Total slot count; always a power of two.
    pub cap: usize,
    /// Byte offset of the key blob inside a slot (after the `state` byte and
    /// any padding required to reach `key_layout.value.align`).
    pub key_offset: usize,
    /// Byte offset of the value blob inside a slot.
    pub val_offset: usize,
    /// Total slot size in bytes (already padded to `max(key_align, val_align)`).
    pub stride: usize,
    /// Key descriptor, snapshotted by value at construction so later caller
    /// mutation of the original cannot invalidate the constructor's
    /// consistency check for the map's lifetime.
    pub key_layout: HewMapKeyLayout,
    /// Value descriptor, snapshotted the same way.
    pub val_layout: HewValueLayout,
    /// Owners of this complete backing, including iteration snapshots.
    pub owners: AtomicUsize,
    /// Number of `TOMBSTONE` slots.
    pub tombstones: usize,
    /// Where the hash of every key in this table starts: the public
    /// `HASH_STATE`, or this process's secret once keys crowded the table.
    pub hash_state: u64,
}

impl HewLayoutHashMap {
    /// Borrow the typed live payload in one slot, excluding probe metadata.
    /// # Safety
    /// The map remains live and unmodified; `index` is below its capacity.
    pub(crate) unsafe fn managed_slot(
        &self,
        index: usize,
    ) -> Option<(*const c_void, *const c_void)> {
        // SAFETY: the caller retains the validated map and bounds the index.
        unsafe {
            if *slot_state(self.entries, index, self.stride) != OCCUPIED {
                return None;
            }
            Some((
                slot_key(self.entries, index, self.stride, self.key_offset).cast(),
                self.entries
                    .add(index * self.stride + self.val_offset)
                    .cast(),
            ))
        }
    }
}

/// Opaque cursor for borrowing occupied entries from a layout-backed map.
///
/// The cursor pins its own snapshot until released.
#[repr(C)]
#[derive(Debug)]
pub struct HewLayoutHashMapIter {
    pub(crate) map: *const HewLayoutHashMap,
    pub(crate) next_slot: usize,
}

mod cursor;
pub use cursor::*;
mod probe;
pub use probe::*;
pub(crate) mod managed;
pub use managed::*;

/// Create an iterator over the occupied entries in `m`.
///
/// In a bounded actor the cursor's interest is charged to its account. A map
/// the account cannot describe faults that actor, and the cursor yields
/// nothing.
///
/// # Safety
///
/// `m` must point to a live map with cloneable entries.
#[no_mangle]
pub unsafe extern "C" fn hew_hashmap_iter_new_layout(
    m: *const HewLayoutHashMap,
) -> *mut HewLayoutHashMapIter {
    // SAFETY: m is a live map per this fn's contract.
    unsafe { validate_op_map(m) };
    if let Some(owner) = crate::owned_value_budget::current_owner() {
        // SAFETY: the caller pins the map; freeing the cursor releases this
        // edge through the ordinary shared release.
        if unsafe { crate::owned_value_budget::retain_map_share(&owner, m) }.is_err() {
            // The account cannot count the cursor's interest. Fault the
            // iterating actor and hand back a cursor that yields nothing.
            owner.heap_exceeded();
            return Box::into_raw(Box::new(HewLayoutHashMapIter {
                map: ptr::null(),
                next_slot: 0,
            }));
        }
    }
    Box::into_raw(Box::new(HewLayoutHashMapIter {
        // SAFETY: the caller lends a live map through construction.
        map: unsafe { hew_hashmap_clone_layout(m) },
        next_slot: 0,
    }))
}

/// Advance an iterator, returning borrowed pointers to its next key and value.
///
/// # Safety
///
/// `iter`, `out_key` and `out_value` must be non-null. The iterator retains
/// the backing and the returned pointers borrow it until the cursor is freed.
#[no_mangle]
pub unsafe extern "C" fn hew_hashmap_iter_next_layout(
    iter: *mut HewLayoutHashMapIter,
    out_key: *mut *const c_void,
    out_value: *mut *const c_void,
) -> bool {
    if iter.is_null() || out_key.is_null() || out_value.is_null() {
        crate::set_last_error("HewLayoutHashMap iterator: null argument");
        std::process::abort();
    }
    // SAFETY: all three pointers were checked above; the caller guarantees the
    // iterator and its source map remain live and unmodified.
    let cursor = unsafe { &mut *iter };
    // A cursor its account refused holds no map and yields nothing.
    if cursor.map.is_null() {
        return false;
    }
    // SAFETY: cursor.map is the live source map captured by the constructor.
    unsafe { validate_op_map(cursor.map) };
    // SAFETY: validate_op_map just established that cursor.map is live.
    let map = unsafe { &*cursor.map };
    while cursor.next_slot < map.cap {
        let index = cursor.next_slot;
        cursor.next_slot += 1;
        crate::observe::record_collection_traversal(1);
        // SAFETY: index is below map.cap and validate_op_map established the
        // backing allocation and layout invariants.
        if unsafe { *slot_state(map.entries, index, map.stride) } != OCCUPIED {
            continue;
        }
        // SAFETY: this is an occupied in-bounds slot. The returned pointers
        // borrow its initialized key/value storage for the iterator lifetime.
        unsafe {
            *out_key = slot_key(map.entries, index, map.stride, map.key_offset)
                .cast_const()
                .cast();
            *out_value = slot_val(map.entries, index, map.stride, map.val_offset)
                .cast_const()
                .cast();
        }
        return true;
    }
    false
}

/// Free a map iterator. A null pointer is a no-op.
///
/// # Safety
///
/// `iter` must be null or a pointer returned by
/// [`hew_hashmap_iter_new_layout`] that has not already been freed.
#[no_mangle]
pub unsafe extern "C" fn hew_hashmap_iter_free_layout(iter: *mut HewLayoutHashMapIter) {
    if !iter.is_null() {
        // SAFETY: iter has unique ownership from Box::into_raw per the contract.
        let cursor = unsafe { Box::from_raw(iter) };
        // SAFETY: the iterator owns one independent backing interest.
        unsafe { hew_hashmap_free_layout(cursor.map.cast_mut()) };
    }
}

/// Round `offset` up to the next multiple of `align`. `align` must be a
/// non-zero power of two. Returns `None` on overflow.
#[inline]
fn align_up(offset: usize, align: usize) -> Option<usize> {
    debug_assert!(
        align.is_power_of_two(),
        "align_up requires power-of-two alignment"
    );
    let mask = align - 1;
    offset.checked_add(mask).map(|sum| sum & !mask)
}

/// Compute `(key_offset, val_offset, stride, entries_align)` for a given key
/// and value layout. Returns `None` on any overflow.
///
/// The one slot layout: maps use it at construction and debug metadata uses it
/// to describe each slot's members.
#[must_use]
pub fn compute_slot_layout(
    key_size: usize,
    key_align: usize,
    val_size: usize,
    val_align: usize,
) -> Option<(usize, usize, usize, usize)> {
    // State byte sits at offset 0; key blob follows after padding to key_align.
    let key_offset = align_up(1, key_align)?;
    let after_key = key_offset.checked_add(key_size)?;
    let val_offset = align_up(after_key, val_align)?;
    let after_val = val_offset.checked_add(val_size)?;
    let entries_align = core::cmp::max(key_align, val_align);
    let stride = align_up(after_val, entries_align)?;
    // Guard total table size against isize::MAX/4.
    // Caller will multiply stride * cap; pre-check stride alone now and recheck
    // after multiplying by capacity at allocation time.
    if stride > (isize::MAX as usize) / 4 {
        return None;
    }
    Some((key_offset, val_offset, stride, entries_align))
}

/// Allocate the entries byte array for a layout map with `cap` slots of size
/// `stride`, zero-initialized. Aborts on overflow or allocation failure.
///
/// # Safety
///
/// `stride > 0`, `cap > 0`, `entries_align` is a power of two.
unsafe fn alloc_layout_entries(cap: usize, stride: usize, entries_align: usize) -> *mut u8 {
    let total = match cap.checked_mul(stride) {
        Some(n) if n <= (isize::MAX as usize) / 4 => n,
        Some(_) | None => {
            crate::set_last_error("HewLayoutHashMap: entries allocation size overflow");
            std::process::abort();
        }
    };
    let Ok(layout) = std::alloc::Layout::from_size_align(total, entries_align) else {
        crate::set_last_error("HewLayoutHashMap: invalid entries Layout");
        std::process::abort();
    };
    // SAFETY: layout has non-zero size (stride > 0, cap > 0).
    let ptr = unsafe { std::alloc::alloc_zeroed(layout) };
    if ptr.is_null() {
        std::alloc::handle_alloc_error(layout);
    }
    ptr
}

/// Free the entries byte array allocated by `alloc_layout_entries`.
///
/// # Safety
///
/// `entries` must have been returned by `alloc_layout_entries` with the same
/// `cap`, `stride`, and `entries_align`.
unsafe fn dealloc_layout_entries(
    entries: *mut u8,
    cap: usize,
    stride: usize,
    entries_align: usize,
) {
    if entries.is_null() || cap == 0 || stride == 0 {
        return;
    }
    let total = cap.saturating_mul(stride);
    if let Ok(layout) = std::alloc::Layout::from_size_align(total, entries_align) {
        // SAFETY: pointer came from alloc_zeroed with this exact layout.
        unsafe { std::alloc::dealloc(entries, layout) };
    }
}

/// Slot view helpers — pure pointer arithmetic; never reads through the layout
/// pointers, so safe to call during resize while layout fields are mid-update.
#[inline]
unsafe fn slot_state(entries: *mut u8, idx: usize, stride: usize) -> *mut u8 {
    // SAFETY: caller guarantees idx < cap and stride matches allocation.
    unsafe { entries.add(idx * stride) }
}

#[inline]
unsafe fn slot_key(entries: *mut u8, idx: usize, stride: usize, key_offset: usize) -> *mut u8 {
    // SAFETY: caller guarantees idx < cap and offsets match allocation.
    unsafe { entries.add(idx * stride + key_offset) }
}

#[inline]
unsafe fn slot_val(entries: *mut u8, idx: usize, stride: usize, val_offset: usize) -> *mut u8 {
    // SAFETY: caller guarantees idx < cap and offsets match allocation.
    unsafe { entries.add(idx * stride + val_offset) }
}

/// Validate a `HewMapKeyLayout` at constructor time. Aborts fail-closed on any
/// violation.
///
/// Exposed `pub` so `should_panic` tests can target the validator directly:
/// panics cannot unwind across the `extern "C"` boundary under
/// `panic = "abort"`, so test coverage of the abort gates lives at this
/// layer.
///
/// # Panics
///
/// Panics if `key_layout` is null or `align`
/// is not a power of two. Zero-sized keys retain their logical descriptor:
/// the state byte provides nonzero slot stride, and callbacks receive aligned,
/// non-null key addresses even when no payload bytes exist.
///
/// Ownership/drop-thunk consistency is checked separately by
/// [`validate_descriptor_ownership`].
///
/// # Safety
///
/// `key_layout` must be non-null and point to a valid `HewMapKeyLayout`.
pub unsafe fn validate_key_layout(key_layout: *const HewMapKeyLayout) {
    if key_layout.is_null() {
        crate::set_last_error("HewLayoutHashMap: key_layout is null");
        panic!("HewLayoutHashMap: key_layout is null");
    }
    // SAFETY: caller guarantees non-null + valid.
    let kl = unsafe { &*key_layout };
    if !kl.value.align.is_power_of_two() {
        crate::set_last_error("HewLayoutHashMap: key_layout.value.align is not a power of two");
        panic!("HewLayoutHashMap: key_layout.value.align is not a power of two");
    }
}

/// Validate a `HewValueLayout` at constructor time.
///
/// Exposed `pub` for the same reason as [`validate_key_layout`].
///
/// # Panics
///
/// Panics if `val_layout` is null, `align` is not a power of two, or a
/// zero-size value layout has `align != 1`.
///
/// # Safety
///
/// `val_layout` must be non-null and point to a valid `HewValueLayout`.
pub unsafe fn validate_val_layout(val_layout: *const HewValueLayout) {
    if val_layout.is_null() {
        crate::set_last_error("HewLayoutHashMap: val_layout is null");
        panic!("HewLayoutHashMap: val_layout is null");
    }
    // SAFETY: caller guarantees non-null + valid.
    let vl = unsafe { &*val_layout };
    if !vl.align.is_power_of_two() {
        crate::set_last_error("HewLayoutHashMap: val_layout.align is not a power of two");
        panic!("HewLayoutHashMap: val_layout.align is not a power of two");
    }
    if vl.size == 0 && vl.align != 1 {
        crate::set_last_error(
            "HewLayoutHashMap: zero-size value layout must have align == 1 (HashSet ZST contract)",
        );
        panic!("HewLayoutHashMap: zero-size value layout must have align == 1");
    }
}

/// Fail-closed descriptor-consistency check.
///
/// Rejects descriptors that declare owned-ownership semantics without a
/// matching drop thunk. The four enumerated rejection cases are asserted
/// by `hashmap_layout_descriptor_rejection.rs`.
///
/// Allowed: `Plain` ownership with `drop_fn = Some(_)` (no-op cleanup
/// is harmless; the relaxed-direction does not violate fail-closed
/// because extra cleanup is safe and missing cleanup is the leak hazard).
///
/// # Panics
///
/// Panics with message
/// `"HewLayoutHashMap: {key_layout|val_layout} ownership_kind={String|Bytes|LayoutManaged} requires drop_fn"`
/// when an owning descriptor has no drop thunk.
///
/// # Safety
///
/// Both pointers must be non-null and point to valid descriptors (call
/// `validate_key_layout` / `validate_val_layout` first).
pub unsafe fn validate_descriptor_ownership(
    key_layout: *const HewMapKeyLayout,
    val_layout: *const HewValueLayout,
) {
    // SAFETY: caller-guaranteed non-null + valid.
    let kl = unsafe { &*key_layout };
    // SAFETY: same.
    let vl = unsafe { &*val_layout };
    match kl.value.ownership_kind {
        HewTypeOwnershipKind::Plain => {}
        HewTypeOwnershipKind::String => {
            if kl.value.drop_fn.is_none() && kl.value.release_start.is_none() {
                crate::set_last_error(
                    "HewLayoutHashMap: key_layout ownership_kind=String requires drop_fn",
                );
                panic!("HewLayoutHashMap: key_layout ownership_kind=String requires drop_fn");
            }
        }
        HewTypeOwnershipKind::LayoutManaged => {
            if kl.value.drop_fn.is_none() && kl.value.release_start.is_none() {
                crate::set_last_error(
                    "HewLayoutHashMap: key_layout ownership_kind=LayoutManaged requires drop_fn",
                );
                panic!(
                    "HewLayoutHashMap: key_layout ownership_kind=LayoutManaged requires drop_fn"
                );
            }
        }
        HewTypeOwnershipKind::Bytes => {
            if kl.value.drop_fn.is_none() && kl.value.release_start.is_none() {
                crate::set_last_error(
                    "HewLayoutHashMap: key_layout ownership_kind=Bytes requires drop_fn",
                );
                panic!("HewLayoutHashMap: key_layout ownership_kind=Bytes requires drop_fn");
            }
        }
    }
    match vl.ownership_kind {
        HewTypeOwnershipKind::Plain => {}
        HewTypeOwnershipKind::String => {
            if vl.drop_fn.is_none() && vl.release_start.is_none() {
                crate::set_last_error(
                    "HewLayoutHashMap: val_layout ownership_kind=String requires drop_fn",
                );
                panic!("HewLayoutHashMap: val_layout ownership_kind=String requires drop_fn");
            }
        }
        HewTypeOwnershipKind::LayoutManaged => {
            if vl.drop_fn.is_none() && vl.release_start.is_none() {
                crate::set_last_error(
                    "HewLayoutHashMap: val_layout ownership_kind=LayoutManaged requires drop_fn",
                );
                panic!(
                    "HewLayoutHashMap: val_layout ownership_kind=LayoutManaged requires drop_fn"
                );
            }
        }
        HewTypeOwnershipKind::Bytes => {
            if vl.drop_fn.is_none() && vl.release_start.is_none() {
                crate::set_last_error(
                    "HewLayoutHashMap: val_layout ownership_kind=Bytes requires drop_fn",
                );
                panic!("HewLayoutHashMap: val_layout ownership_kind=Bytes requires drop_fn");
            }
        }
    }
}

/// Validate both layouts and return the slot geometry. Panics on overflow.
///
/// Exposed `pub` so `should_panic` tests can drive the full constructor-side
/// gate chain without crossing an `extern "C"` frame.
///
/// # Panics
///
/// Panics under any condition documented by [`validate_key_layout`] and
/// [`validate_val_layout`], plus on slot stride overflow.
///
/// # Safety
///
/// Both pointers must be non-null and point to valid descriptors.
#[must_use]
pub unsafe fn validate_and_compute_slot_layout(
    key_layout: *const HewMapKeyLayout,
    val_layout: *const HewValueLayout,
) -> (usize, usize, usize, usize) {
    // SAFETY: forwarded; the validator itself null-checks.
    unsafe { validate_key_layout(key_layout) };
    // SAFETY: same.
    unsafe { validate_val_layout(val_layout) };
    // SAFETY: both pointers validated non-null above.
    unsafe { validate_descriptor_ownership(key_layout, val_layout) };
    // SAFETY: validated non-null above.
    let kl = unsafe { &*key_layout };
    // SAFETY: validated non-null above.
    let vl = unsafe { &*val_layout };
    let Some(t) = compute_slot_layout(kl.value.size, kl.value.align, vl.size, vl.align) else {
        crate::set_last_error("HewLayoutHashMap: slot stride overflow");
        panic!("HewLayoutHashMap: slot stride overflow");
    };
    t
}

/// Fail-closed gate for operational entry points (`insert`/`get`/`contains`/
/// `remove`). Centralizes the null checks so both the `extern "C"` boundary
/// and `should_panic` tests drive the same code path — under `panic = "abort"`
/// the panics on this path abort the process (matching the precedent set by
/// `hew_vtable_dispatch_panic_on_oob` in `trait_object.rs`), while under the
/// test profile they unwind so the negative gates can be observed.
///
/// `val` carries insert semantics: `Some(v)` means "the caller is performing
/// an insert with payload `v`"; the gate then consults `(*m).val_layout.size`
/// and rejects `v.is_null()` when `size > 0`. `None` means the op carries no
/// value payload (get / contains / remove).
///
/// # Panics
///
/// Panics if `m` is null, `key` is null, or `val` is `Some(null)` while the
/// registered value layout has non-zero size.
///
/// # Safety
///
/// When `val` is `Some(_)` and `m` is non-null, the function dereferences
/// `(*m).val_layout` to read its size; the layout pointer must remain valid
/// for the duration of the call (it is caller-stable per the ownership
/// contract documented on [`HewLayoutHashMap`]).
pub unsafe fn validate_op_inputs(
    m: *const HewLayoutHashMap,
    key: *const c_void,
    val: Option<*const c_void>,
) {
    if m.is_null() {
        crate::set_last_error("HewLayoutHashMap op: m is null");
        panic!("HewLayoutHashMap op: m is null");
    }
    if key.is_null() {
        crate::set_last_error("HewLayoutHashMap op: key is null");
        panic!("HewLayoutHashMap op: key is null");
    }
    if let Some(v) = val {
        // SAFETY: m non-null per check above; val_layout is a by-value field.
        let val_size = unsafe { (*m).val_layout.size };
        if val_size > 0 && v.is_null() {
            crate::set_last_error("HewLayoutHashMap op: val is null but value size > 0");
            panic!("HewLayoutHashMap op: val is null but value size > 0");
        }
    }
}

/// Fail-closed null check for the single-pointer ops (`len`). Exposed `pub`
/// so `should_panic` tests can drive the gate directly.
///
/// # Panics
///
/// Panics if `m` is null.
///
/// # Safety
///
/// Performs only a null check; safe to call with any `*const`.
pub unsafe fn validate_op_map(m: *const HewLayoutHashMap) {
    if m.is_null() {
        crate::set_last_error("HewLayoutHashMap op: m is null");
        panic!("HewLayoutHashMap op: m is null");
    }
}

// ---------------------------------------------------------------------------
// Constructor (layout-backed)
// ---------------------------------------------------------------------------

/// Create a new layout-backed `HewLayoutHashMap`.
///
/// Aborts on null layout pointers, non-power-of-two alignment, malformed ZST
/// value layout, owned ownership without a matching `drop_fn`, or stride
/// overflow. The descriptors are copied into the map after validation.
///
/// # Safety
///
/// `key_layout` and `val_layout` must point to valid descriptors **at
/// constructor entry**. After this call returns, the caller may free or
/// mutate the descriptor bytes; the map no longer reads through the
/// original pointers. The returned pointer must be freed with
/// [`hew_hashmap_free_layout`].
#[no_mangle]
pub unsafe extern "C" fn hew_hashmap_new_with_layout(
    key_layout: *const HewMapKeyLayout,
    val_layout: *const HewValueLayout,
) -> *mut HewLayoutHashMap {
    if key_layout.is_null() {
        crate::set_last_error("hew_hashmap_new_with_layout: key_layout is null");
        // SAFETY: extern "C" cannot unwind; abort the process. Tests cover the
        // null-layout case via the testable `validate_key_layout` helper.
        std::process::abort();
    }
    if val_layout.is_null() {
        crate::set_last_error("hew_hashmap_new_with_layout: val_layout is null");
        // SAFETY: same — abort across the C boundary.
        std::process::abort();
    }
    // SAFETY: non-null checked above; validator panics fail-closed on any
    // gate violation.
    // Under `panic = "abort"` the panic aborts the process before unwinding
    // crosses this frame, preserving the C ABI contract.
    let (key_offset, val_offset, stride, entries_align) =
        unsafe { validate_and_compute_slot_layout(key_layout, val_layout) };

    // SAFETY: validated non-null + valid by the call above; descriptors are
    // `#[repr(C)] Copy` PODs, so `read` is a fixed-size memcpy with no drop
    // glue. After this point the map no longer reads through the caller's
    // pointer.
    let key_layout_snapshot = unsafe { ptr::read(key_layout) };
    // SAFETY: same — see comment above.
    let val_layout_snapshot = unsafe { ptr::read(val_layout) };

    // SAFETY: both layouts and the slot geometry were validated together.
    unsafe {
        allocate_map(
            key_layout_snapshot,
            val_layout_snapshot,
            LAYOUT_INIT_CAP,
            (key_offset, val_offset, stride, entries_align),
        )
    }
}

unsafe fn allocate_map(
    key_layout: HewMapKeyLayout,
    val_layout: HewValueLayout,
    cap: usize,
    (key_offset, val_offset, stride, entries_align): (usize, usize, usize, usize),
) -> *mut HewLayoutHashMap {
    // SAFETY: cap > 0, stride > 0, entries_align is power of two.
    let entries = unsafe { alloc_layout_entries(cap, stride, entries_align) };

    // The runtime header allocator preserves pointer alignment.
    let raw: *mut HewLayoutHashMap =
        crate::mem::buf_try_alloc(core::mem::size_of::<HewLayoutHashMap>()).cast(); // ALLOCATOR-PAIRING: GlobalAlloc
    if raw.is_null() {
        // SAFETY: entries just allocated with these params.
        unsafe { dealloc_layout_entries(entries, cap, stride, entries_align) };
        std::process::abort();
    }
    // SAFETY: raw is a fresh allocation of HewLayoutHashMap size.
    unsafe {
        crate::code_owner::CodeRoot::retain_for_carrier(key_layout.value.code_owner);
        crate::code_owner::CodeRoot::retain_for_carrier(val_layout.code_owner);
        ptr::write(
            raw,
            HewLayoutHashMap {
                owners: AtomicUsize::new(1),
                entries,
                len: 0,
                cap,
                key_offset,
                val_offset,
                stride,
                key_layout,
                val_layout,
                tombstones: 0,
                hash_state: HASH_STATE,
            },
        );
    }
    raw
}

fn abort_layout_clone(reason: impl Into<String>) -> ! {
    crate::set_last_error(reason);
    std::process::abort();
}

fn require_clone(layout: &HewValueLayout, label: &str) {
    if layout.ownership_kind != HewTypeOwnershipKind::Plain && layout.clone_fn.is_none() {
        abort_layout_clone(format!("{label}: clone callback is unavailable"));
    }
}

/// Copy one value where the caller has no status to return.
unsafe fn clone_layout_blob(layout: HewValueLayout, src: *const u8, dst: *mut u8, label: &str) {
    // SAFETY: the caller supplies a readable source and an uninitialized destination.
    if let Err(status) = unsafe { try_clone_blob(layout, src, dst, label) } {
        abort_layout_clone(format!("{label}: clone callback returned {status}"));
    }
}

/// Copy `len` value bytes without calling into libc `memcpy` for common scalar
/// and handle widths. Safe even if `src` and `dst` overlap.
///
/// # Safety
/// `src` is readable for `len` bytes and `dst` is writable for `len` bytes.
#[inline]
pub(super) unsafe fn copy_slot_bytes(src: *const u8, dst: *mut u8, len: usize) {
    // SAFETY: caller guarantees `src` is readable and `dst` is writable for `len` bytes.
    unsafe {
        match len {
            0 => {}
            8 => dst
                .cast::<u64>()
                .write_unaligned(src.cast::<u64>().read_unaligned()),
            4 => dst
                .cast::<u32>()
                .write_unaligned(src.cast::<u32>().read_unaligned()),
            1 => dst.write(src.read()),
            2 => dst
                .cast::<u16>()
                .write_unaligned(src.cast::<u16>().read_unaligned()),
            _ => ptr::copy(src, dst, len),
        }
    }
}

/// Copy one value through the shared descriptor. The callback replaces owning
/// leaves after the complete representation is seeded, exactly as for vectors.
/// A refused copy leaves `dst` without an owner.
unsafe fn try_clone_blob(
    layout: HewValueLayout,
    src: *const u8,
    dst: *mut u8,
    label: &str,
) -> Result<(), i32> {
    require_clone(&layout, label);
    if layout.size > 0 {
        // SAFETY: the caller supplies live value slots of this layout.
        unsafe { copy_slot_bytes(src, dst, layout.size) };
    }
    if let Some(clone) = layout.clone_fn {
        // SAFETY: the descriptor's callback accepts the two concrete value slots.
        let status = unsafe { clone(src.cast(), dst.cast()) };
        if status != 0 {
            return Err(status);
        }
    }
    Ok(())
}

/// Copy an entry's key and value, or neither.
unsafe fn try_clone_pair(
    map: &HewLayoutHashMap,
    (key, value): (*const u8, *const u8),
    (key_out, value_out): (*mut u8, *mut u8),
) -> Result<(), i32> {
    let key_layout = map.key_layout.value;
    // SAFETY: the caller lends one live entry and disjoint writable outputs.
    unsafe {
        try_clone_blob(key_layout, key, key_out, "map key")?;
        try_clone_blob(map.val_layout, value, value_out, "map value").inspect_err(|_| {
            crate::owned_value_budget::copying::abandon_value(key_out.cast(), key_layout);
        })
    }
}

/// Retain one independent owner of the map without copying any slots.
///
/// # Safety
///
/// `m` must have been returned by [`hew_hashmap_new_with_layout`] (or be null).
/// The returned pointer must eventually be freed with
/// [`hew_hashmap_free_layout`].
#[no_mangle]
pub unsafe extern "C" fn hew_hashmap_clone_layout(
    m: *const HewLayoutHashMap,
) -> *mut HewLayoutHashMap {
    if m.is_null() {
        return ptr::null_mut();
    }
    // SAFETY: shared fail-closed gate (map-only variant).
    unsafe { validate_op_map(m) };

    // SAFETY: m non-null and constructed via hew_hashmap_new_with_layout.
    let src = unsafe { &*m };
    require_clone(&src.key_layout.value, "map key");
    require_clone(&src.val_layout, "map value");

    crate::observe::record_collection_retain();
    if src.owners.fetch_add(1, Ordering::Relaxed) >= isize::MAX as usize {
        std::process::abort();
    }
    m.cast_mut()
}

pub(crate) unsafe fn handle(slot: *mut *mut HewLayoutHashMap) -> *mut HewLayoutHashMap {
    // SAFETY: each non-null receiver slot contains one live map handle.
    unsafe { slot.as_ref().copied().unwrap_or(ptr::null_mut()) }
}

/// Detach from the original table or from the probe's borrowed rehash. Each
/// field is cloned exactly once into its final position without re-probing.
/// A field that refuses its copy releases the entries copied before it.
unsafe fn copy_map(
    src: &HewLayoutHashMap,
    entries: *mut u8,
    cap: usize,
    hash_state: u64,
) -> Result<*mut HewLayoutHashMap, i32> {
    crate::observe::record_collection_detach(
        src.len,
        src.key_layout.value.size + src.val_layout.size,
        cap,
    );
    let entries_align = src.key_layout.value.align.max(src.val_layout.align);
    // SAFETY: the original table validates both descriptors and all offsets.
    unsafe {
        let cloned = allocate_map(
            src.key_layout,
            src.val_layout,
            cap,
            (src.key_offset, src.val_offset, src.stride, entries_align),
        );
        (*cloned).hash_state = hash_state;
        let output = (*cloned).entries;
        for idx in 0..cap {
            let state = *slot_state(entries, idx, src.stride);
            if state == OCCUPIED {
                let src_key = slot_key(entries, idx, src.stride, src.key_offset);
                let dst_key = slot_key(output, idx, src.stride, src.key_offset);
                let src_val = slot_val(entries, idx, src.stride, src.val_offset);
                let dst_val = slot_val(output, idx, src.stride, src.val_offset);
                // Publish occupancy only after both owners are initialized.
                // The walker then sees exactly the successfully copied prefix.
                if let Err(status) = try_clone_pair(src, (src_key, src_val), (dst_key, dst_val)) {
                    abandon_map(cloned);
                    return Err(status);
                }
                (*cloned).len += 1;
            } else if state == TOMBSTONE {
                (*cloned).tombstones += 1;
            }
            *slot_state(output, idx, src.stride) = state;
        }
        Ok(cloned)
    }
}

/// Release a map whose copy was never charged, entries and all.
///
/// # Safety
/// The caller transfers the map's only owner.
unsafe fn abandon_map(map: *mut HewLayoutHashMap) {
    // SAFETY: forwarded exclusive ownership.
    unsafe {
        if let Some(owner) = crate::owned_value_budget::current_owner() {
            crate::owned_value_budget::charge_built_map(&owner, map);
        }
        let layouts = [(*map).key_layout.value, (*map).val_layout];
        crate::owned_value_budget::copying::outside_copy(|| {
            if layouts.iter().any(|layout| layout.release_start.is_some()) {
                let cursor = HewReleaseCursor::new(vec![ReleaseItem::Map { map }]);
                crate::abandoned_release::release_abandoned(cursor);
            } else {
                release_map(map, false);
            }
        });
    }
}

// ---------------------------------------------------------------------------
// Insert / Get / Contains / Remove / Len (layout-backed)
// ---------------------------------------------------------------------------

/// Insert an independent copy of a borrowed key and value.
///
/// On success, writes true for a new key and false for replacement. Both
/// caller-owned inputs remain unchanged, including on callback failure. Inputs may borrow slots in this map:
/// the complete copies are staged before resizing or releasing an old value.
///
/// Status zero initializes the scalar output and clears `fault_out`. A callback
/// failure returns its exact nonzero status and fault owner, leaving all result
/// outputs untouched and retaining the receiver with the caller.
///
/// # Safety
///
/// Scalar and fault outputs must be non-null, aligned, writable and disjoint
/// from the receiver and input storage.
///
/// `m` must be a live map. `key` and `val` must borrow initialized slots matching
/// its descriptors. A zero-sized plain value may use a null `val`; a value
/// requiring a clone callback must supply a non-null slot even when zero-sized.
pub unsafe extern "C-unwind" fn hew_hashmap_insert_clone_layout(
    slot: *mut *mut HewLayoutHashMap,
    key: *const c_void,
    val: *const c_void,
    present_out: *mut bool,
    fault_out: *mut *mut c_void,
) -> i32 {
    // SAFETY: the caller exclusively lends the receiver slot.
    let m = unsafe { handle(slot) };
    cabi_guard!(
        m.is_null() || key.is_null() || present_out.is_null() || fault_out.is_null(),
        hew_cabi::managed::UNDESCRIBED
    );
    // SAFETY: `m` is verified non-null above.
    if unsafe {
        (*m).val_layout.size > 0
            || (*m).val_layout.clone_fn.is_some()
            || (*m).val_layout.drop_fn.is_some()
            || (*m).val_layout.release_start.is_some()
    } && val.is_null()
    {
        // SAFETY: `fault_out` was verified non-null above.
        unsafe { *fault_out = ptr::null_mut() };
        return hew_cabi::managed::UNDESCRIBED;
    }
    // SAFETY: the caller lends initialized operands matching the descriptors.
    unsafe { validate_op_inputs(m, key, Some(val)) };
    let mut probe = HewLayoutMapProbe::empty();
    // SAFETY: all loans remain live while the shared probe drives C callbacks.
    if let Err(status) = unsafe { probe::drive(&mut probe, m, key, true, fault_out) } {
        return status;
    }
    let mut cursor = ptr::null_mut();
    // SAFETY: callbacks completed; commit follows this entry's copy/take contract.
    let inserted =
        unsafe { hew_hashmap_probe_insert_clone(&raw mut probe, slot, val, &raw mut cursor) };
    // SAFETY: C callers use synchronous descriptors and own the returned cursor.
    unsafe { release_walker::hew_release_sync(cursor) };
    // SAFETY: the caller supplies writable result/fault output slots.
    unsafe { complete(present_out, inserted, fault_out) }
}

/// Insert an independent copy of a borrowed key and take the caller's value.
///
/// This is the ingress for a value with no semantic clone: the caller's owner
/// moves into the slot the map keeps, while the key is cloned exactly as
/// [`hew_hashmap_insert_clone_layout`] does. On success, writes true for a new
/// key and false for replacement, and a replacement releases the value the map
/// held. A callback failure transfers nothing: the caller keeps its value.
///
/// Status zero initializes the scalar output and clears `fault_out`. A callback
/// failure returns its exact nonzero status and fault owner, leaving all result
/// outputs untouched and retaining the receiver with the caller.
///
/// # Safety
///
/// Scalar and fault outputs must be non-null, aligned, writable and disjoint
/// from the receiver and input storage.
///
/// `m` must be a live map. `key` must borrow an initialized slot matching its
/// descriptor. `val` must be an independent owner of a value blob matching the
/// value descriptor; the caller must not release it after a zero status.
pub unsafe extern "C-unwind" fn hew_hashmap_insert_take_layout(
    slot: *mut *mut HewLayoutHashMap,
    key: *const c_void,
    val: *const c_void,
    present_out: *mut bool,
    fault_out: *mut *mut c_void,
) -> i32 {
    // SAFETY: the caller exclusively lends the receiver slot.
    let m = unsafe { handle(slot) };
    cabi_guard!(
        m.is_null() || key.is_null() || present_out.is_null() || fault_out.is_null(),
        hew_cabi::managed::UNDESCRIBED
    );
    // SAFETY: `m` is verified non-null above.
    if unsafe {
        (*m).val_layout.size > 0
            || (*m).val_layout.clone_fn.is_some()
            || (*m).val_layout.drop_fn.is_some()
            || (*m).val_layout.release_start.is_some()
    } && val.is_null()
    {
        // SAFETY: `fault_out` was verified non-null above.
        unsafe { *fault_out = ptr::null_mut() };
        return hew_cabi::managed::UNDESCRIBED;
    }
    // SAFETY: the caller lends initialized operands matching the descriptors.
    unsafe { validate_op_inputs(m, key, Some(val)) };
    let mut probe = HewLayoutMapProbe::empty();
    // SAFETY: all loans remain live while the shared probe drives C callbacks.
    if let Err(status) = unsafe { probe::drive(&mut probe, m, key, true, fault_out) } {
        return status;
    }
    let mut cursor = ptr::null_mut();
    // SAFETY: callbacks completed; commit follows this entry's copy/take contract.
    let inserted =
        unsafe { hew_hashmap_probe_insert_take(&raw mut probe, slot, val, &raw mut cursor) };
    // SAFETY: C callers use synchronous descriptors and own the returned cursor.
    unsafe { release_walker::hew_release_sync(cursor) };
    // SAFETY: the caller supplies writable result/fault output slots.
    unsafe { complete(present_out, inserted, fault_out) }
}

/// Insert or overwrite `key -> val`. On success, `present_out` is true for a
/// new entry and false for replacement.
///
/// `val` may be null only when the value layout's `size` is zero (`HashSet`
/// contract); otherwise null aborts fail-closed.
///
/// The value owner transfers on both successful paths. A new entry also takes the
/// key owner; replacement preserves the stored key and leaves the incoming
/// duplicate key with the caller. The Boolean output identifies which path ran.
/// On callback failure, the caller retains the receiver and both input owners.
/// Transfer-in inputs must be independent owners, not borrowed map slots; use
/// [`hew_hashmap_insert_clone_layout`] for borrowing insertion.
/// Cloning operations and eventual cleanup use the shared value descriptors.
///
/// Status zero initializes the scalar output and clears `fault_out`. A callback
/// failure returns its exact nonzero status and fault owner, leaving all result
/// outputs untouched and retaining the receiver with the caller.
///
/// # Safety
///
/// Scalar and fault outputs must be non-null, aligned, writable and disjoint
/// from the receiver and input storage.
///
/// `m` must be a valid `HewLayoutHashMap`. `key` must point to a readable
/// blob of the registered key layout. `val` likewise for the value layout
/// (when size > 0).
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_hashmap_insert_layout(
    slot: *mut *mut HewLayoutHashMap,
    key: *const c_void,
    val: *const c_void,
    present_out: *mut bool,
    fault_out: *mut *mut c_void,
) -> i32 {
    // SAFETY: the caller exclusively lends the receiver slot.
    let m = unsafe { handle(slot) };
    cabi_guard!(
        m.is_null() || key.is_null() || present_out.is_null() || fault_out.is_null(),
        hew_cabi::managed::UNDESCRIBED
    );
    // SAFETY: `m` is verified non-null above.
    if unsafe {
        (*m).val_layout.size > 0
            || (*m).val_layout.clone_fn.is_some()
            || (*m).val_layout.drop_fn.is_some()
            || (*m).val_layout.release_start.is_some()
    } && val.is_null()
    {
        // SAFETY: `fault_out` was verified non-null above.
        unsafe { *fault_out = ptr::null_mut() };
        return hew_cabi::managed::UNDESCRIBED;
    }
    // SAFETY: caller supplies independent key/value owners of matching layouts.
    unsafe { validate_op_inputs(m, key, Some(val)) };
    let mut probe = HewLayoutMapProbe::empty();
    // SAFETY: all operands remain live through callback completion.
    if let Err(status) = unsafe { probe::drive(&mut probe, m, key, true, fault_out) } {
        return status;
    }
    // SAFETY: ready transfer-in consumes value and a vacant key only.
    let inserted = unsafe { probe::insert_transfer(&raw mut probe, slot, val) };
    // SAFETY: caller supplies writable scalar and fault outputs.
    unsafe { complete(present_out, inserted, fault_out) }
}

/// Look up a key. On success, writes a borrowed value pointer to `value_out`,
/// or null if the key is absent. Callback failure leaves `value_out` untouched.
///
/// **Pointer validity contract.** When the returned pointer is non-null it is
/// valid for reads of exactly `val_layout.size` bytes (the size registered on
/// the value layout descriptor at construction). The pointer remains valid
/// only until the next mutation of `m` (`insert_layout`, `remove_layout`,
/// `free_layout`, or any operation that may trigger a resize) — after such a
/// mutation the pointer is dangling and must not be read.
///
/// **ZST values (`HashSet` contract).** When `val_layout.size == 0` the
/// returned pointer is a *presence token* only: it indicates the key is
/// present but does not point to any readable byte. Dereferencing it is
/// undefined behaviour. Callers that only need a presence answer should use
/// [`hew_hashmap_contains_key_layout`] instead, which writes a Boolean and
/// avoids the misuse hazard.
///
/// The caller must not free the returned pointer or write through it.
///
/// Status zero initializes the scalar output and clears `fault_out`. A callback
/// failure returns its exact nonzero status and fault owner, leaving all result
/// outputs untouched and retaining the receiver with the caller.
///
/// # Safety
///
/// Scalar and fault outputs must be non-null, aligned, writable and disjoint
/// from the receiver and input storage.
///
/// `m` must be a valid `HewLayoutHashMap`. `key` must point to a valid key blob.
#[no_mangle]
pub unsafe extern "C" fn hew_hashmap_get_layout(
    m: *const HewLayoutHashMap,
    key: *const c_void,
    value_out: *mut *const c_void,
    fault_out: *mut *mut c_void,
) -> i32 {
    cabi_guard!(
        m.is_null() || key.is_null() || value_out.is_null() || fault_out.is_null(),
        hew_cabi::managed::UNDESCRIBED
    );
    // SAFETY: the map and key remain live and unmodified during the lookup.
    unsafe { validate_op_inputs(m, key, None) };
    let mut probe = HewLayoutMapProbe::empty();
    // SAFETY: lookup probes only borrow the map; this cast grants no mutation.
    if let Err(status) = unsafe { probe::drive(&mut probe, m.cast_mut(), key, false, fault_out) } {
        return status;
    }
    // SAFETY: the returned pointer remains borrowed from the caller's live map.
    let value = unsafe { probe::get_pointer(&raw mut probe) };
    // SAFETY: caller supplies writable pointer and fault outputs.
    unsafe { complete(value_out, value, fault_out) }
}

/// Look up a key and semantic-clone the stored value into caller-provided
/// storage. On success, writes whether the key was found to `present_out`.
/// An absent lookup leaves the value output untouched.
///
/// This is the owned-return counterpart to [`hew_hashmap_get_layout`]. The
/// borrowed getter remains available for predicates and internal probes; Hew
/// `HashMap::get()` uses this entry so `Option<V>` owns an independent `V`.
///
/// Status zero initializes the scalar output and clears `fault_out`. A callback
/// failure returns its exact nonzero status and fault owner, leaving all result
/// outputs untouched and retaining the receiver with the caller.
///
/// # Safety
///
/// Scalar and fault outputs must be non-null, aligned, writable and disjoint
/// from the receiver and input storage.
///
/// `m` must be a valid `HewLayoutHashMap`. `key` must point to a valid key
/// blob. When the map's value size is non-zero, `out` must point to writable
/// storage for exactly `val_layout.size` bytes at `val_layout.align`.
pub unsafe extern "C" fn hew_hashmap_get_clone_layout(
    m: *const HewLayoutHashMap,
    key: *const c_void,
    out: *mut c_void,
    present_out: *mut bool,
    fault_out: *mut *mut c_void,
) -> i32 {
    cabi_guard!(
        m.is_null() || key.is_null() || present_out.is_null() || fault_out.is_null(),
        hew_cabi::managed::UNDESCRIBED
    );
    // SAFETY: caller provides a live map and matching key.
    unsafe { validate_op_inputs(m, key, None) };
    // SAFETY: the validated map's descriptor determines output storage needs.
    if unsafe { (*m).val_layout.size > 0 || (*m).val_layout.clone_fn.is_some() } && out.is_null() {
        crate::set_last_error("hew_hashmap_get_clone_layout: out must hold the cloned value");
        std::process::abort();
    }
    let mut probe = HewLayoutMapProbe::empty();
    // SAFETY: lookup only borrows the map; its contents stay live throughout.
    if let Err(status) = unsafe { probe::drive(&mut probe, m.cast_mut(), key, false, fault_out) } {
        return status;
    }
    // SAFETY: ready lookup follows this entry's output ownership contract.
    let found = unsafe { hew_hashmap_probe_get_clone(&raw mut probe, out) };
    // SAFETY: caller supplies writable scalar and fault outputs.
    unsafe { complete(present_out, found, fault_out) }
}

/// Look up a key and copy the stored value's bytes into caller-provided
/// storage without cloning them. On success, writes whether the key was found
/// to `present_out`. An absent lookup leaves the value output untouched.
///
/// This is the borrowed-return counterpart to
/// [`hew_hashmap_get_clone_layout`]: the map keeps the only owner of the value
/// and the caller reads the copy for the length of its loan on the map. The
/// caller must not release it, and the copy is dangling after the next
/// mutation of `m`.
///
/// Status zero initializes the scalar output and clears `fault_out`. A callback
/// failure returns its exact nonzero status and fault owner, leaving all result
/// outputs untouched and retaining the receiver with the caller.
///
/// # Safety
///
/// Scalar and fault outputs must be non-null, aligned, writable and disjoint
/// from the receiver and input storage.
///
/// `m` must be a valid `HewLayoutHashMap`. `key` must point to a valid key
/// blob. When the map's value size is non-zero, `out` must point to writable
/// storage for exactly `val_layout.size` bytes at `val_layout.align`.
pub unsafe extern "C" fn hew_hashmap_get_borrow_layout(
    m: *const HewLayoutHashMap,
    key: *const c_void,
    out: *mut c_void,
    present_out: *mut bool,
    fault_out: *mut *mut c_void,
) -> i32 {
    cabi_guard!(
        m.is_null() || key.is_null() || present_out.is_null() || fault_out.is_null(),
        hew_cabi::managed::UNDESCRIBED
    );
    // SAFETY: caller provides a live map and matching key.
    unsafe { validate_op_inputs(m, key, None) };
    // SAFETY: the validated map's descriptor determines output storage needs.
    if unsafe { (*m).val_layout.size > 0 } && out.is_null() {
        crate::set_last_error("hew_hashmap_get_borrow_layout: out must hold the borrowed value");
        std::process::abort();
    }
    let mut probe = HewLayoutMapProbe::empty();
    // SAFETY: lookup only borrows the map; its contents stay live throughout.
    if let Err(status) = unsafe { probe::drive(&mut probe, m.cast_mut(), key, false, fault_out) } {
        return status;
    }
    // SAFETY: ready lookup follows this entry's output ownership contract.
    let found = unsafe { hew_hashmap_probe_get_borrow(&raw mut probe, out) };
    // SAFETY: caller supplies writable scalar and fault outputs.
    unsafe { complete(present_out, found, fault_out) }
}

/// Predicate form of `hew_hashmap_get_layout`.
///
/// Status zero initializes the scalar output and clears `fault_out`. A callback
/// failure returns its exact nonzero status and fault owner, leaving all result
/// outputs untouched and retaining the receiver with the caller.
///
/// # Safety
///
/// Scalar and fault outputs must be non-null, aligned, writable and disjoint
/// from the receiver and input storage.
///
/// Same as [`hew_hashmap_get_layout`].
#[no_mangle]
pub unsafe extern "C" fn hew_hashmap_contains_key_layout(
    m: *const HewLayoutHashMap,
    key: *const c_void,
    present_out: *mut bool,
    fault_out: *mut *mut c_void,
) -> i32 {
    cabi_guard!(
        m.is_null() || key.is_null() || present_out.is_null() || fault_out.is_null(),
        hew_cabi::managed::UNDESCRIBED
    );
    // SAFETY: caller provides a live map and matching borrowed key.
    unsafe { validate_op_inputs(m, key, None) };
    let mut probe = HewLayoutMapProbe::empty();
    // SAFETY: lookup only borrows the map; its contents stay live throughout.
    if let Err(status) = unsafe { probe::drive(&mut probe, m.cast_mut(), key, false, fault_out) } {
        return status;
    }
    // SAFETY: the ready probe is consumed without changing the map.
    let found = unsafe { hew_hashmap_probe_contains(&raw mut probe) };
    // SAFETY: caller supplies writable scalar and fault outputs.
    unsafe { complete(present_out, found, fault_out) }
}

/// Remove a key. On success, writes whether a matching entry was removed.
///
/// Status zero initializes the scalar output and clears `fault_out`. A callback
/// failure returns its exact nonzero status and fault owner, leaving all result
/// outputs untouched and retaining the receiver with the caller.
///
/// # Safety
///
/// Scalar and fault outputs must be non-null, aligned, writable and disjoint
/// from the receiver and input storage.
///
/// Same as [`hew_hashmap_get_layout`].
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_hashmap_remove_layout(
    slot: *mut *mut HewLayoutHashMap,
    key: *const c_void,
    present_out: *mut bool,
    fault_out: *mut *mut c_void,
) -> i32 {
    // SAFETY: the caller exclusively lends the receiver slot.
    let m = unsafe { handle(slot) };
    cabi_guard!(
        m.is_null() || key.is_null() || present_out.is_null() || fault_out.is_null(),
        hew_cabi::managed::UNDESCRIBED
    );
    // SAFETY: caller lends the live map exclusively and a matching query.
    unsafe { validate_op_inputs(m, key, None) };
    let mut probe = HewLayoutMapProbe::empty();
    // SAFETY: no mutation occurs until every callback finishes.
    if let Err(status) = unsafe { probe::drive(&mut probe, m, key, false, fault_out) } {
        return status;
    }
    // SAFETY: the ready removal releases the occupied key and value once.
    let found = unsafe { probe::remove_drop(&raw mut probe, slot) };
    // SAFETY: caller supplies writable scalar and fault outputs.
    unsafe { complete(present_out, found, fault_out) }
}

/// Remove a key, moving its value out into `out`. On success, writes whether
/// it was found to `present_out`; an absent lookup leaves `out` untouched.
/// This is the `Option<V>`-producing twin of [`hew_hashmap_remove_layout`]:
/// the key is dropped, but the value bytes move into `out` without `val_drop`,
/// so the caller becomes its only owner.
///
/// Status zero initializes the scalar output and clears `fault_out`. A callback
/// failure returns its exact nonzero status and fault owner, leaving all result
/// outputs untouched and retaining the receiver with the caller.
///
/// # Safety
///
/// Scalar and fault outputs must be non-null, aligned, writable and disjoint
/// from the receiver and input storage.
///
/// `m` must be a valid `HewLayoutHashMap`. `key` must point to a valid key
/// blob. When the map's value size is non-zero, `out` must point to writable
/// storage for exactly `val_layout.size` bytes at `val_layout.align`.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_hashmap_remove_take_layout(
    slot: *mut *mut HewLayoutHashMap,
    key: *const c_void,
    out: *mut c_void,
    present_out: *mut bool,
    fault_out: *mut *mut c_void,
) -> i32 {
    // SAFETY: the caller exclusively lends the receiver slot.
    let m = unsafe { handle(slot) };
    cabi_guard!(
        m.is_null() || key.is_null() || present_out.is_null() || fault_out.is_null(),
        hew_cabi::managed::UNDESCRIBED
    );
    // SAFETY: caller lends the live map exclusively and a matching query.
    unsafe { validate_op_inputs(m, key, None) };
    // SAFETY: the validated map's value descriptor determines output size.
    if unsafe { (*m).val_layout.size > 0 } && out.is_null() {
        crate::set_last_error("hew_hashmap_remove_take_layout: out is null for non-zero value");
        std::process::abort();
    }
    let mut probe = HewLayoutMapProbe::empty();
    // SAFETY: no mutation occurs until every callback finishes.
    if let Err(status) = unsafe { probe::drive(&mut probe, m, key, false, fault_out) } {
        return status;
    }
    let mut cursor = ptr::null_mut();
    // SAFETY: ready removal transfers the value into disjoint output storage.
    let found =
        unsafe { hew_hashmap_probe_remove_take(&raw mut probe, slot, out, &raw mut cursor) };
    // SAFETY: C callers use synchronous descriptors and own the returned cursor.
    unsafe { release_walker::hew_release_sync(cursor) };
    // SAFETY: caller supplies writable scalar and fault outputs.
    unsafe { complete(present_out, found, fault_out) }
}

/// Number of occupied entries.
///
/// # Safety
///
/// `m` must be a valid `HewLayoutHashMap`.
#[no_mangle]
pub unsafe extern "C" fn hew_hashmap_len_layout(m: *const HewLayoutHashMap) -> i64 {
    cabi_guard!(m.is_null(), 0);
    // SAFETY: shared fail-closed gate (map-only variant).
    unsafe { validate_op_map(m) };
    // SAFETY: m non-null per gate.
    let map = unsafe { &*m };
    // Workspace caps len well below i64::MAX; the cast is documented lossless
    // by the crate-level `cast_possible_wrap` allow above.
    map.len as i64
}

/// Release one map owner, destroying storage on last release. A null `m` is a no-op.
/// Any borrow made through this handle must end before it is released.
///
/// # Safety
///
/// `m` must have been returned by [`hew_hashmap_new_with_layout`] (or be null).
/// This transfers one backing interest to the runtime.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_hashmap_free_layout(m: *mut HewLayoutHashMap) {
    // SAFETY: forwarded allocation contract.
    unsafe { release_map(m, false) }
}

/// Free a layout-backed map through the walker, joining a walk already in
/// progress.
///
/// Codegen emits this where physical MIR proved the whole released subtree is
/// ordinary data, so a map of deep values flattens instead of nesting one
/// native frame per level.
///
/// # Safety
///
/// `m` must have been returned by [`hew_hashmap_new_with_layout`] (or be null).
/// This transfers one backing interest to the runtime.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_hashmap_free_layout_walk(m: *mut HewLayoutHashMap) {
    // SAFETY: forwarded allocation contract.
    unsafe { release_map(m, true) }
}

/// Whether any occupied slot owns something the release protocol must drop.
///
/// `Plain` ownership descriptors carry `drop_fn = None`, so a map of plain keys
/// and values skips the slot walk entirely. The constructor's fail-closed check
/// guarantees owned ownership kinds (`String`/`LayoutManaged`) always have a
/// `drop_fn`, so skipping cannot leak.
///
/// # Safety
///
/// `m` must be a valid map pointer.
unsafe fn map_needs_slot_drop(m: *mut HewLayoutHashMap) -> bool {
    // SAFETY: caller guarantees `m` is valid.
    let map_ref = unsafe { &*m };
    !map_ref.entries.is_null()
        && map_ref.cap != 0
        && (map_ref.key_layout.value.drop_fn.is_some()
            || map_ref.key_layout.value.release_start.is_some()
            || map_ref.val_layout.drop_fn.is_some()
            || map_ref.val_layout.release_start.is_some())
}

/// Whether `layout` is a compiler-certified `DIRECT_DROP` canonical `string`
/// handle whose teardown can call `crate::string::release_owned` directly.
#[inline]
pub(crate) const fn is_direct_drop_string(layout: &HewValueLayout) -> bool {
    layout.can_direct_drop()
        && matches!(layout.ownership_kind, HewTypeOwnershipKind::String)
        && layout.size == core::mem::size_of::<*mut hew_cabi::string::HewString>()
        && layout.release_start.is_none()
}

/// Whether `layout` either owns nothing or is certified to drop synchronously
/// in place without user `close` or recursive walker expansion.
#[inline]
pub(crate) const fn can_direct_drop_or_noop(layout: &HewValueLayout) -> bool {
    layout.release_start.is_none() && (layout.drop_fn.is_none() || layout.can_direct_drop())
}

/// Retire one physical interest using a pre-fetched budget owner.
#[inline]
unsafe fn last_map_with_owner(
    m: *mut HewLayoutHashMap,
    owner: Option<&crate::owned_value_budget::ValueOwner>,
) -> bool {
    // SAFETY: caller transfers a live physical map owner.
    unsafe {
        if (*m).owners.load(Ordering::Acquire) == 1 {
            return true;
        }
        let release =
            owner.map(|owner| crate::owned_value_budget::prepare_shared_map_release(owner, m));
        if (*m).owners.fetch_sub(1, Ordering::Release) == 1 {
            // Every other owner's use happens before the teardown. This is a
            // load and not a fence, which ThreadSanitizer does not model.
            (*m).owners.load(Ordering::Acquire);
            return true;
        }
        if let Some(release) = release {
            release.commit();
        }
        false
    }
}

/// Retire one physical interest. Read accounting data while it is pinned,
/// then let only the terminal release enter the slot walker.
pub(crate) unsafe fn last_map(m: *mut HewLayoutHashMap) -> bool {
    let owner = crate::owned_value_budget::current_owner();
    // SAFETY: caller transfers a live physical map owner.
    unsafe { last_map_with_owner(m, owner.as_ref()) }
}

/// Release every occupied slot of a map whose key and value descriptors are
/// both no-drop or certified `DIRECT_DROP`, in exact key-then-value slot order.
///
/// # Safety
/// `m` is exclusively owned (`last_map` returned `true`) and both descriptors
/// satisfy [`can_direct_drop_or_noop`].
#[expect(
    clippy::cast_ptr_alignment,
    reason = "slot_key/slot_val preserve the element descriptor's declared alignment"
)]
unsafe fn release_direct_drop_map_with_owner(
    m: *mut HewLayoutHashMap,
    owner: Option<&crate::owned_value_budget::ValueOwner>,
) {
    // SAFETY: caller holds exclusive ownership of `m` and its entry buffer;
    // `m`'s retained `CodeRoot`s remain live until `free_map_storage_with_owner`.
    unsafe {
        let map = &*m;
        let entries = map.entries;
        let cap = map.cap;
        let stride = map.stride;
        let key_offset = map.key_offset;
        let val_offset = map.val_offset;
        let key_layout = &map.key_layout.value;
        let val_layout = &map.val_layout;
        let key_is_string = is_direct_drop_string(key_layout);
        let val_is_string = is_direct_drop_string(val_layout);
        let key_drop = if key_is_string {
            None
        } else {
            key_layout.drop_fn
        };
        let val_drop = if val_is_string {
            None
        } else {
            val_layout.drop_fn
        };
        if !entries.is_null() {
            for index in 0..cap {
                let base = entries.add(index * stride);
                if *base != OCCUPIED {
                    continue;
                }
                if key_is_string {
                    let s = base
                        .add(key_offset)
                        .cast::<*mut hew_cabi::string::HewString>()
                        .read();
                    crate::string::release_owned(s, owner);
                } else if let Some(drop_fn) = key_drop {
                    drop_fn(base.add(key_offset).cast());
                }
                if val_is_string {
                    let s = base
                        .add(val_offset)
                        .cast::<*mut hew_cabi::string::HewString>()
                        .read();
                    crate::string::release_owned(s, owner);
                } else if let Some(drop_fn) = val_drop {
                    drop_fn(base.add(val_offset).cast());
                }
            }
        }
        free_map_storage_with_owner(m, owner);
    }
}

/// Release a whole map through the walker.
///
/// `deferred` joins a walk already in progress instead of draining here, which
/// is admitted only where the whole released subtree is ordinary data.
///
/// # Safety
///
/// `m` must be null or a map allocation this call exclusively owns.
pub(crate) unsafe fn release_map(m: *mut HewLayoutHashMap, deferred: bool) {
    if m.is_null() {
        return;
    }
    // SAFETY: caller guarantees the allocation contract.
    unsafe {
        let owner = crate::owned_value_budget::current_owner();
        if !last_map_with_owner(m, owner.as_ref()) {
            return;
        }
        if !map_needs_slot_drop(m) {
            free_map_storage_with_owner(m, owner.as_ref());
            return;
        }
        if can_direct_drop_or_noop(&(*m).key_layout.value)
            && can_direct_drop_or_noop(&(*m).val_layout)
        {
            release_direct_drop_map_with_owner(m, owner.as_ref());
            return;
        }
        let item = ReleaseItem::Map { map: m };
        if deferred {
            release_walker::release_deferred(item);
        } else {
            release_walker::release_now(item);
        }
    }
}

/// Walker step: queue this map's occupied slots, then its own storage beneath
/// them.
///
/// # Safety
///
/// `m` must be a map allocation the walk in progress exclusively owns.
pub(crate) unsafe fn expand_map(m: *mut HewLayoutHashMap, pending: &mut Vec<ReleaseItem>) {
    // The slots sit above the storage step, so the entry buffer outlives every
    // slot the cursor still addresses.
    pending.push(ReleaseItem::MapStorage { map: m });
    pending.push(ReleaseItem::MapSlots { map: m, next: 0 });
}

/// Walker step: release the next chunk of occupied slots at or after `next`,
/// keeping the rest of the scan.
///
/// Tombstoned slots already had their blobs dropped at remove time and must not
/// be dropped again.
///
/// # Safety
///
/// `m` must be a map the walk owns whose entry buffer is still live.
pub(crate) unsafe fn release_slot_chunk(
    m: *mut HewLayoutHashMap,
    next: usize,
    pending: &mut Vec<ReleaseItem>,
) {
    // SAFETY: the walk retains the exact map and entry buffer through its slots.
    let map = unsafe { &*m };
    let mut index = next;
    while index < map.cap {
        // SAFETY: index is within the allocated entry buffer.
        if unsafe { *slot_state(map.entries, index, map.stride) } == OCCUPIED {
            pending.push(ReleaseItem::MapSlots {
                map: m,
                next: index + 1,
            });
            // Stack order preserves key, then value, then the next occupied slot.
            for (layout, offset) in [
                (map.val_layout, map.val_offset),
                (map.key_layout.value, map.key_offset),
            ] {
                if layout.drop_fn.is_some() || layout.release_start.is_some() {
                    // SAFETY: occupied slots initialize both exact descriptor blobs.
                    let slot = unsafe { map.entries.add(index * map.stride + offset) };
                    pending.push(ReleaseItem::Value {
                        slot: slot.cast(),
                        layout,
                    });
                }
            }
            return;
        }
        index += 1;
    }
}

/// Walker step: release the map's entry buffer and its header.
///
/// # Safety
///
/// `m` must be a map allocation whose occupied slots are already released.
pub(crate) unsafe fn free_map_storage(m: *mut HewLayoutHashMap) {
    let owner = crate::owned_value_budget::current_owner();
    // SAFETY: caller guarantees the allocation contract.
    unsafe { free_map_storage_with_owner(m, owner.as_ref()) };
}

/// Release the map's entry buffer and header using a pre-fetched budget owner.
///
/// # Safety
///
/// `m` must be a map allocation whose occupied slots are already released.
unsafe fn free_map_storage_with_owner(
    m: *mut HewLayoutHashMap,
    owner: Option<&crate::owned_value_budget::ValueOwner>,
) {
    // SAFETY: caller guarantees the allocation contract.
    let map_ref = unsafe { &*m };
    if let Some(owner) = owner {
        let bytes =
            managed::backing_bytes(map_ref, map_ref.cap).unwrap_or_else(|_| std::process::abort());
        owner.release_backing(map_ref.entries.cast(), bytes);
    }
    // SAFETY: final storage release transfers both retained descriptor roots.
    let _key_code =
        unsafe { crate::code_owner::CodeRoot::take(map_ref.key_layout.value.code_owner) };
    // SAFETY: the value descriptor has its own independent root.
    let _value_code = unsafe { crate::code_owner::CodeRoot::take(map_ref.val_layout.code_owner) };
    let entries_align = core::cmp::max(map_ref.key_layout.value.align, map_ref.val_layout.align);
    // SAFETY: entries allocated by alloc_layout_entries with these exact params.
    unsafe { dealloc_layout_entries(map_ref.entries, map_ref.cap, map_ref.stride, entries_align) };
    // SAFETY: m allocated via the sized-block allocator in hew_hashmap_new_with_layout or clone.
    unsafe {
        ptr::drop_in_place(m);
        crate::mem::buf_free(m.cast());
    }
}

/// Remove every entry, dropping owned K/V blobs, but keep the `entries`
/// buffer allocated for reuse (mirrors [`hew_vec_clear`](crate::vec::hew_vec_clear)'s
/// retain-capacity contract). Both `OCCUPIED` and stale `TOMBSTONE` slots are
/// reset to `EMPTY`.
///
/// # Safety
///
/// `m` must be a valid `HewLayoutHashMap` pointer (non-null).
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_hashmap_clear_layout(m: *mut *mut HewLayoutHashMap) {
    cabi_guard!(m.is_null());
    // SAFETY: the synchronous ABI consumes the shared detached owner traversal.
    unsafe { release_walker::hew_release_sync(hew_hashmap_clear_release(m)) };
}

/// Empty the map before returning its detached key/value owners for release.
/// A refused capacity reservation leaves the map unchanged and sets the
/// thread's last error. Generated callers use the explicit status below.
/// # Safety
/// `slot` is a live exclusively borrowed map. The returned cursor is owned.
#[no_mangle]
pub unsafe extern "C" fn hew_hashmap_clear_release(
    slot: *mut *mut HewLayoutHashMap,
) -> *mut HewReleaseCursor {
    // SAFETY: the synchronous caller lends the same exclusive handle slot.
    unsafe {
        let mut status = 0;
        let cursor = hew_hashmap_clear_checked(slot, &raw mut status);
        if status == hew_cabi::managed::HEAP_EXCEEDED {
            crate::set_last_error("clearing a shared table exceeds the managed heap budget");
        }
        cursor
    }
}

/// Clear a map or its zero-sized set specialization. A shared table needs
/// only initial capacity. Quota refusal leaves the receiver unchanged.
/// # Safety
/// The caller lends a live owner slot and writable, disjoint status output.
/// On success the caller must drain the returned release cursor.
#[no_mangle]
pub unsafe extern "C" fn hew_hashmap_clear_checked(
    slot: *mut *mut HewLayoutHashMap,
    status: *mut i32,
) -> *mut HewReleaseCursor {
    cabi_guard!(status.is_null(), ptr::null_mut());
    // SAFETY: the slot pins all descriptors and entries until publication.
    unsafe {
        status.write(hew_cabi::managed::UNDESCRIBED);
        let m = handle(slot);
        cabi_guard!(m.is_null(), ptr::null_mut());
        validate_op_map(m);
        if (*m).owners.load(Ordering::Acquire) != 1 {
            let result = managed::empty_replacement(&*m);
            match result {
                Ok(empty) => slot.write(empty),
                Err(error) => {
                    status.write(error);
                    return ptr::null_mut();
                }
            }
            status.write(0);
            return release_walker::hew_hashmap_release_begin(m);
        }
        status.write(0);
        let map = &mut *m;
        let mut cursors = Vec::new();
        for index in 0..map.cap {
            let state = slot_state(map.entries, index, map.stride);
            if *state == OCCUPIED {
                cursors.push(HewReleaseCursor::detached(
                    slot_key(map.entries, index, map.stride, map.key_offset).cast(),
                    map.key_layout.value,
                ));
                cursors.push(HewReleaseCursor::detached(
                    slot_val(map.entries, index, map.stride, map.val_offset).cast(),
                    map.val_layout,
                ));
            }
            *state = EMPTY;
        }
        map.len = 0;
        map.tombstones = 0;
        HewReleaseCursor::join(cursors)
    }
}

// ---------------------------------------------------------------------------
// keys_layout / values_layout — eager Vec snapshot
// ---------------------------------------------------------------------------
//
// Both copy each occupied key or value through its descriptor's clone
// protocol into a new caller-owned `HewVec`; owned types without a clone
// callback abort.
//
// Only explicit projection methods materialize vectors. Iterators keep a
// retained backing and a private next-slot index.

/// Collect one field from each occupied slot using the vector's copy protocol.
/// A field that refuses its copy releases the ones copied before it.
unsafe fn collect_layout_field(
    map: &HewLayoutHashMap,
    layout: HewValueLayout,
    offset: usize,
) -> Result<*mut HewVec, i32> {
    require_clone(&layout, "map projection");
    // SAFETY: the descriptor was validated by the map constructor and is copied by the vector.
    let mut result = unsafe { crate::vec::hew_vec_new_with_elem_layout(&raw const layout) };
    crate::observe::record_collection_traversal(map.cap);
    for index in 0..map.cap {
        // SAFETY: the state byte is inside the live map allocation.
        if unsafe { *slot_state(map.entries, index, map.stride) } != OCCUPIED {
            continue;
        }
        // SAFETY: an occupied slot contains a live value at the supplied field offset.
        let source = unsafe { map.entries.add(index * map.stride + offset) };
        // SAFETY: push borrows the field and creates an independent value through the same descriptor.
        if let Err(status) = unsafe { crate::vec::try_push_owned(&raw mut result, source.cast()) } {
            // SAFETY: the partial projection is this call's own.
            unsafe { crate::vec::abandon_vector(result) };
            return Err(status);
        }
    }
    Ok(result)
}

/// Unwrap a projection whose caller has no status to return.
fn projected(result: Result<*mut HewVec, i32>) -> *mut HewVec {
    result.unwrap_or_else(|status| {
        abort_layout_clone(format!("map projection: clone callback returned {status}"))
    })
}

/// Collect all keys of a layout-backed map into a new `HewVec`.
///
/// Returns an eagerly allocated `*mut HewVec` containing one cloned copy of
/// each occupied key blob.  Order is unspecified (reflects slot-walk order).
///
/// # Ownership
///
/// The caller owns the returned `HewVec` and must free it via
/// `hew_vec_free_owned` when done, for every supported key type.
/// The source map is unchanged.
///
/// A null `m` returns null fail-closed.
///
/// # Safety
///
/// `m` must have been returned by [`hew_hashmap_new_with_layout`] (or be null).
#[no_mangle]
pub unsafe extern "C" fn hew_hashmap_keys_layout(m: *const HewLayoutHashMap) -> *mut HewVec {
    // SAFETY: forwarded map contract.
    projected(unsafe { try_keys(m) })
}

unsafe fn try_keys(m: *const HewLayoutHashMap) -> Result<*mut HewVec, i32> {
    if m.is_null() {
        return Ok(ptr::null_mut());
    }
    // SAFETY: the caller supplies a live map.
    unsafe { validate_op_map(m) };
    // SAFETY: m is non-null and live for the complete projection.
    let map = unsafe { &*m };
    // SAFETY: the descriptor and offset describe an initialized field in every occupied slot.
    unsafe { collect_layout_field(map, map.key_layout.value, map.key_offset) }
}

/// Collect every occupied `(K, V)` pair into an independently owned Vec.
///
/// `pair_layout` is the codegen-synthesized tuple element descriptor, including
/// its composite clone/drop thunks. `v_offset` is the target ABI offset of the
/// tuple's V field; the runtime deliberately does not reproduce tuple layout.
/// Each map element is cloned once into aligned scratch storage, then moved
/// into the Vec so the tuple descriptor owns exactly one copy.
///
/// # Safety
///
/// `m` and `pair_layout` must be valid descriptors produced by Hew codegen,
/// and `v_offset` must identify the V field within `pair_layout.size`.
#[no_mangle]
pub unsafe extern "C" fn hew_hashmap_entries_layout(
    m: *const HewLayoutHashMap,
    pair_layout: *const HewValueLayout,
    v_offset: u64,
) -> *mut HewVec {
    // SAFETY: forwarded map and descriptor contracts.
    projected(unsafe { try_entries(m, pair_layout, v_offset) })
}

unsafe fn try_entries(
    m: *const HewLayoutHashMap,
    pair_layout: *const HewValueLayout,
    v_offset: u64,
) -> Result<*mut HewVec, i32> {
    if m.is_null() || pair_layout.is_null() {
        return Ok(core::ptr::null_mut());
    }
    // SAFETY: m is non-null (checked above) and, per this fn's contract, a
    // valid codegen-produced map descriptor.
    unsafe { validate_op_map(m) };
    // SAFETY: m is non-null and was validated by the gate above.
    let map = unsafe { &*m };
    // SAFETY: pair_layout is non-null (checked above) and, per this fn's
    // contract, a valid codegen-produced element descriptor.
    let pair = unsafe { &*pair_layout };
    let v_offset = usize::try_from(v_offset)
        .unwrap_or_else(|_| abort_layout_clone("hew_hashmap_entries_layout: V offset too large"));
    let Some(v_end) = v_offset.checked_add(map.val_layout.size) else {
        abort_layout_clone("hew_hashmap_entries_layout: V field offset overflow");
    };
    if v_offset < map.key_layout.value.size || v_end > pair.size {
        abort_layout_clone("hew_hashmap_entries_layout: invalid pair field layout");
    }

    // SAFETY: pair_layout is non-null and a valid element descriptor, which is
    // exactly this constructor's precondition.
    let mut vec = unsafe { crate::vec::hew_vec_new_with_elem_layout(pair_layout) };
    if vec.is_null() {
        return Ok(core::ptr::null_mut());
    }
    // Logical empty pairs still need a non-null aligned address for callbacks
    // and the vector's move protocol. Only allocation geometry is enlarged.
    let scratch_layout = std::alloc::Layout::from_size_align(pair.size.max(1), pair.align)
        .unwrap_or_else(|_| abort_layout_clone("hew_hashmap_entries_layout: invalid pair layout"));

    crate::observe::record_collection_traversal(map.cap);
    for idx in 0..map.cap {
        // SAFETY: idx < map.cap, so this addresses a slot inside the live
        // entries allocation at the map's own stride.
        let state = unsafe { *slot_state(map.entries, idx, map.stride) };
        if state != OCCUPIED {
            continue;
        }
        // SAFETY: scratch_layout has nonzero allocation size and preserves the
        // pair's alignment, including when both logical fields are zero-sized.
        let scratch = unsafe { std::alloc::alloc_zeroed(scratch_layout) };
        if scratch.is_null() {
            std::alloc::handle_alloc_error(scratch_layout);
        }
        // SAFETY: idx addresses an OCCUPIED slot, so its key field is live and
        // initialized at the map's recorded key offset.
        let key = unsafe { slot_key(map.entries, idx, map.stride, map.key_offset) };
        // SAFETY: as above for the value field at the recorded value offset.
        let val = unsafe { slot_val(map.entries, idx, map.stride, map.val_offset) };
        // SAFETY: key/val point at live initialized blobs; scratch is a fresh
        // zeroed allocation of pair.size with v_offset..v_end validated to lie
        // inside it, so both clones write within bounds. The push then moves
        // that single owned copy into the Vec, after which the scratch storage
        // holds no owning references and is deallocated with its own layout.
        unsafe {
            let copied = try_clone_pair(map, (key, val), (scratch, scratch.add(v_offset)));
            if copied.is_ok() {
                crate::vec::hew_vec_push_owned_move(&raw mut vec, scratch.cast::<c_void>());
            }
            std::alloc::dealloc(scratch, scratch_layout);
            if let Err(status) = copied {
                crate::vec::abandon_vector(vec);
                return Err(status);
            }
        }
    }
    Ok(vec)
}

/// Collect all values of a layout-backed map into a new `HewVec`.
///
/// Returns an eagerly allocated `*mut HewVec` containing one cloned copy of
/// each occupied value blob.  Order is unspecified (reflects slot-walk order).
///
/// # Ownership
///
/// The caller owns the returned `HewVec` and must free it via
/// `hew_vec_free_owned` when done, for every supported value type.
/// The source map is unchanged.
///
/// A null `m` returns null fail-closed.
///
/// # Safety
///
/// `m` must have been returned by [`hew_hashmap_new_with_layout`] (or be null).
#[no_mangle]
pub unsafe extern "C" fn hew_hashmap_values_layout(m: *const HewLayoutHashMap) -> *mut HewVec {
    // SAFETY: forwarded map contract.
    projected(unsafe { try_values(m) })
}

unsafe fn try_values(m: *const HewLayoutHashMap) -> Result<*mut HewVec, i32> {
    if m.is_null() {
        return Ok(ptr::null_mut());
    }
    // SAFETY: the caller supplies a live map.
    unsafe { validate_op_map(m) };
    // SAFETY: m is non-null and live for the complete projection.
    let map = unsafe { &*m };
    // SAFETY: the descriptor and offset describe an initialized field in every occupied slot.
    unsafe { collect_layout_field(map, map.val_layout, map.val_offset) }
}

#[cfg(test)]
mod review_tests {
    use super::*;
    use crate::layout_intrinsics::{hew_layout_key_i64, hew_layout_val_i64};

    #[test]
    fn refused_cursor_faults_only_the_iterating_actor() {
        use crate::internal::types::{HewActorState, HEW_TRAP_HEAP_EXCEEDED};
        use crate::owned_value_budget::{with_value_owner, ValueOwner};
        use crate::test_actor::{stub_actor, TrackedTestActor};

        let _runtime = crate::runtime_test_guard();
        // A value layout with no managed descriptor, which no account can count.
        let undescribed = HewValueLayout {
            managed: ptr::null(),
            ..hew_layout_val_i64
        };
        let actor = TrackedTestActor::install(stub_actor());
        let bystander = TrackedTestActor::install(stub_actor());
        let owner = ValueOwner::new(Some(32 * 1024));
        // SAFETY: the tracked actors outlive the account and every map pointer
        // below stays live until it is freed at the end.
        unsafe {
            owner.bind_incarnation(actor.ptr());
            let map =
                hew_hashmap_new_with_layout(&raw const hew_layout_key_i64, &raw const undescribed);
            let before = (*map).owners.load(Ordering::Acquire);
            with_value_owner(&Some(owner.clone()), || {
                let iter = hew_hashmap_iter_new_layout(map);
                let (mut key, mut value) = (ptr::null(), ptr::null());
                assert!(!hew_hashmap_iter_next_layout(
                    iter,
                    &raw mut key,
                    &raw mut value
                ));
                hew_hashmap_iter_free_layout(iter);
            });
            assert_eq!((*map).owners.load(Ordering::Acquire), before);
            assert_eq!(owner.live_bytes(), 0);
            assert_eq!(
                actor.actor_state.load(Ordering::Acquire),
                HewActorState::Crashed as i32
            );
            assert_eq!(
                actor.error_code.load(Ordering::Acquire),
                HEW_TRAP_HEAP_EXCEEDED
            );
            assert_ne!(
                bystander.actor_state.load(Ordering::Acquire),
                HewActorState::Crashed as i32
            );
            hew_hashmap_free_layout(map);
        }
    }

    #[test]
    fn insert_layout_null_val_clears_fault_out_before_returning_undescribed() {
        // SAFETY: map, key, and output pointers are valid stack locals owned by test.
        unsafe {
            let mut map = hew_hashmap_new_with_layout(
                &raw const hew_layout_key_i64,
                &raw const hew_layout_val_i64,
            );
            let key = 1_i64;
            let mut present = false;
            let sentinel = core::ptr::without_provenance_mut::<c_void>(0x1234);

            let mut fault_clone = sentinel;
            assert_eq!(
                hew_hashmap_insert_clone_layout(
                    &raw mut map,
                    (&raw const key).cast(),
                    ptr::null(),
                    &raw mut present,
                    &raw mut fault_clone,
                ),
                hew_cabi::managed::UNDESCRIBED
            );
            assert!(fault_clone.is_null());

            let mut fault_take = sentinel;
            assert_eq!(
                hew_hashmap_insert_take_layout(
                    &raw mut map,
                    (&raw const key).cast(),
                    ptr::null(),
                    &raw mut present,
                    &raw mut fault_take,
                ),
                hew_cabi::managed::UNDESCRIBED
            );
            assert!(fault_take.is_null());

            let mut fault_raw = sentinel;
            assert_eq!(
                hew_hashmap_insert_layout(
                    &raw mut map,
                    (&raw const key).cast(),
                    ptr::null(),
                    &raw mut present,
                    &raw mut fault_raw,
                ),
                hew_cabi::managed::UNDESCRIBED
            );
            assert!(fault_raw.is_null());

            hew_hashmap_free_layout(map);
        }
    }

    unsafe fn assert_slot_counts_exact(map: *const HewLayoutHashMap) {
        // SAFETY: caller provides a live map.
        unsafe {
            let m = &*map;
            let mut occupied = 0;
            let mut tombstones = 0;
            for idx in 0..m.cap {
                match *slot_state(m.entries, idx, m.stride) {
                    EMPTY => {}
                    OCCUPIED => occupied += 1,
                    TOMBSTONE => tombstones += 1,
                    other => panic!("unexpected slot state {other}"),
                }
            }
            assert_eq!(m.len, occupied, "tracked len must match OCCUPIED slots");
            assert_eq!(
                m.tombstones, tombstones,
                "tracked tombstones must match TOMBSTONE slots"
            );
            assert!(
                m.len + m.tombstones < m.cap,
                "table must always retain at least one EMPTY slot"
            );
        }
    }

    unsafe extern "C" fn const_hash(
        _key: *const c_void,
        out: *mut u64,
        fault: *mut *mut c_void,
    ) -> i32 {
        // SAFETY: test supplies valid output pointers.
        unsafe {
            *out = 7;
            *fault = ptr::null_mut();
        }
        0
    }

    unsafe fn insert_i64(map: &mut *mut HewLayoutHashMap, k: i64, v: i64) -> bool {
        let mut present = false;
        let mut fault = ptr::null_mut();
        // SAFETY: caller owns a valid i64->i64 map.
        let status = unsafe {
            hew_hashmap_insert_layout(
                map,
                (&raw const k).cast(),
                (&raw const v).cast(),
                &raw mut present,
                &raw mut fault,
            )
        };
        assert_eq!(status, 0);
        present
    }

    unsafe fn remove_i64(map: &mut *mut HewLayoutHashMap, k: i64) -> bool {
        let mut present = false;
        let mut fault = ptr::null_mut();
        // SAFETY: caller owns a valid i64->i64 map.
        let status = unsafe {
            hew_hashmap_remove_layout(map, (&raw const k).cast(), &raw mut present, &raw mut fault)
        };
        assert_eq!(status, 0);
        present
    }

    #[test]
    fn tombstone_churn_rehashes_at_same_capacity_and_bounds_load() {
        // SAFETY: all map handles, keys, values, and output pointers are valid stack locals.
        unsafe {
            let mut map = hew_hashmap_new_with_layout(
                &raw const hew_layout_key_i64,
                &raw const hew_layout_val_i64,
            );
            // Seed 6 live keys (< cap / 2 = 8 for cap = 16).
            for k in 0_i64..6 {
                assert!(insert_i64(&mut map, k, k * 10));
            }
            assert_eq!((*map).cap, LAYOUT_INIT_CAP);
            assert_eq!((*map).len, 6);
            assert_eq!((*map).tombstones, 0);

            let mut same_cap_rehashes = 0_usize;
            for step in 0_i64..500 {
                assert!(remove_i64(&mut map, step));
                assert_slot_counts_exact(map);

                let prev_tombstones = (*map).tombstones;
                assert!(insert_i64(&mut map, step + 6, (step + 6) * 10));
                if prev_tombstones > 1 && (*map).tombstones == 0 {
                    same_cap_rehashes += 1;
                }
                assert_eq!(
                    (*map).cap,
                    LAYOUT_INIT_CAP,
                    "constant low-occupancy churn must rehash in place instead of growing"
                );
                assert_eq!((*map).len, 6);
                assert_slot_counts_exact(map);
            }
            assert!(
                same_cap_rehashes > 20,
                "expected repeated same-capacity rehashes during churn, saw {same_cap_rehashes}"
            );

            // Verify every surviving key resolves and evicted keys are absent.
            let mut fault = ptr::null_mut();
            for k in 500_i64..506 {
                let mut val_ptr = ptr::null();
                assert_eq!(
                    hew_hashmap_get_layout(
                        map,
                        (&raw const k).cast(),
                        &raw mut val_ptr,
                        &raw mut fault,
                    ),
                    0
                );
                assert!(!val_ptr.is_null());
                assert_eq!(val_ptr.cast::<i64>().read(), k * 10);
            }
            let evicted = 0_i64;
            let mut exists = true;
            assert_eq!(
                hew_hashmap_contains_key_layout(
                    map,
                    (&raw const evicted).cast(),
                    &raw mut exists,
                    &raw mut fault,
                ),
                0
            );
            assert!(!exists);

            // High occupancy (>= cap / 2) with tombstones must double capacity at threshold.
            hew_hashmap_clear_layout(&raw mut map);
            assert_eq!(((*map).len, (*map).tombstones), (0, 0));
            for k in 0_i64..10 {
                assert!(insert_i64(&mut map, k, k));
            }
            for k in 0_i64..2 {
                assert!(remove_i64(&mut map, k));
            }
            // len=8, tombstones=2 -> the insertion that finds 11 slots used doubles
            // to 32. A key may reuse a tombstone, so up to three more fit first.
            let mut next = 10;
            while (*map).cap == LAYOUT_INIT_CAP {
                assert!((*map).len + (*map).tombstones <= 11);
                assert!(insert_i64(&mut map, next, next));
                next += 1;
            }
            assert_eq!((*map).cap, LAYOUT_INIT_CAP * 2);
            assert_eq!((*map).tombstones, 0);
            assert_slot_counts_exact(map);

            hew_hashmap_free_layout(map);
        }
    }

    #[test]
    fn tombstones_invariant_across_cow_open_refill_reuse_and_clear() {
        let colliding_key_layout = HewMapKeyLayout {
            hash_fn: Some(const_hash),
            ..hew_layout_key_i64
        };
        // SAFETY: all descriptors, keys, values, and outputs are valid locals owned by test.
        unsafe {
            let mut map = hew_hashmap_new_with_layout(
                &raw const colliding_key_layout,
                &raw const hew_layout_val_i64,
            );
            for k in 0_i64..6 {
                assert!(insert_i64(&mut map, k, k));
            }
            for k in [1_i64, 2] {
                assert!(remove_i64(&mut map, k));
            }
            assert_eq!(((*map).len, (*map).tombstones), (4, 2));
            assert_slot_counts_exact(map);

            // Inserting a colliding key reuses a TOMBSTONE slot -> tombstones decrements.
            assert!(insert_i64(&mut map, 100, 100));
            assert_eq!(((*map).len, (*map).tombstones), (5, 1));
            assert_slot_counts_exact(map);

            // Clone (COW), then open_slot on key 3 detaches and converts its slot to TOMBSTONE.
            let snapshot = hew_hashmap_clone_layout(map);
            let k_open = 3_i64;
            let mut fault = ptr::null_mut();
            let mut probe = HewLayoutMapProbe::empty();
            probe::drive(
                &mut probe,
                map,
                (&raw const k_open).cast(),
                false,
                &raw mut fault,
            )
            .expect("probe drive");
            let (mut pos, mut out_k, mut out_v, mut status) = (-1_i64, 0_i64, 0_i64, -1_i32);
            assert!(hew_hashmap_probe_open_slot_checked_layout(
                &raw mut probe,
                &raw mut map,
                &raw mut pos,
                (&raw mut out_k).cast(),
                (&raw mut out_v).cast(),
                &raw mut status,
            ));
            assert_eq!(status, 0);
            assert_ne!(map, snapshot);
            assert_eq!(((*snapshot).len, (*snapshot).tombstones), (5, 1));
            assert_slot_counts_exact(snapshot);
            assert_eq!(((*map).len, (*map).tombstones), (4, 2));
            assert_slot_counts_exact(map);

            // Refill restores OCCUPIED and decrements tombstones.
            hew_hashmap_refill_slot_layout(
                map,
                pos,
                (&raw const out_k).cast(),
                (&raw const out_v).cast(),
            );
            assert_eq!(((*map).len, (*map).tombstones), (5, 1));
            assert_slot_counts_exact(map);

            // Reach threshold (len=5, tombstones=6) on a shared map, then trigger COW + same-cap rehash.
            for k in 200_i64..206 {
                assert!(insert_i64(&mut map, k, k));
            }
            for k in 200_i64..206 {
                assert!(remove_i64(&mut map, k));
            }
            assert_eq!(((*map).cap, (*map).len, (*map).tombstones), (16, 5, 6));
            assert_slot_counts_exact(map);

            let shared_before_rehash = hew_hashmap_clone_layout(map);
            assert!(insert_i64(&mut map, 300, 300));
            assert_ne!(map, shared_before_rehash);
            assert_eq!(
                (
                    (*shared_before_rehash).cap,
                    (*shared_before_rehash).len,
                    (*shared_before_rehash).tombstones
                ),
                (16, 5, 6)
            );
            assert_slot_counts_exact(shared_before_rehash);
            assert_eq!(((*map).cap, (*map).len, (*map).tombstones), (16, 6, 0));
            assert_slot_counts_exact(map);

            // Clear resets both len and tombstones on shared and unique maps.
            let shared_for_clear = hew_hashmap_clone_layout(shared_before_rehash);
            let mut shared_mut = shared_before_rehash;
            hew_hashmap_clear_layout(&raw mut shared_mut);
            assert_eq!(((*shared_mut).len, (*shared_mut).tombstones), (0, 0));
            assert_slot_counts_exact(shared_mut);
            assert_eq!((*shared_for_clear).tombstones, 6);

            let mut unique_with_tombstones = shared_for_clear;
            hew_hashmap_clear_layout(&raw mut unique_with_tombstones);
            assert_eq!(
                (
                    (*unique_with_tombstones).len,
                    (*unique_with_tombstones).tombstones
                ),
                (0, 0)
            );
            assert_slot_counts_exact(unique_with_tombstones);

            hew_hashmap_free_layout(map);
            hew_hashmap_free_layout(snapshot);
            hew_hashmap_free_layout(shared_mut);
            hew_hashmap_free_layout(unique_with_tombstones);
        }
    }

    #[test]
    #[expect(
        clippy::too_many_lines,
        reason = "exercises custom direct-drop key/value callbacks across insert, tombstone remove, and teardown"
    )]
    fn release_direct_drop_map_preserves_key_then_value_order() {
        use hew_cabi::map::HewMapKeyLayout;
        use std::sync::Mutex;

        static EVENTS: Mutex<Vec<(&'static str, i64)>> = Mutex::new(Vec::new());

        unsafe extern "C" fn hash_id(
            slot: *const c_void,
            out: *mut u64,
            fault: *mut *mut c_void,
        ) -> i32 {
            // SAFETY: slot holds an initialized i64 and outputs are writable.
            unsafe {
                let id = slot.cast::<i64>().read();
                out.write(id.cast_unsigned());
                fault.write(ptr::null_mut());
            }
            0
        }
        unsafe extern "C" fn eq_id(
            a: *const c_void,
            b: *const c_void,
            out: *mut bool,
            fault: *mut *mut c_void,
        ) -> i32 {
            // SAFETY: both slots hold i64s and outputs are writable.
            unsafe {
                out.write(a.cast::<i64>().read() == b.cast::<i64>().read());
                fault.write(ptr::null_mut());
            }
            0
        }
        unsafe extern "C" fn clone_id(src: *const c_void, dst: *mut c_void) -> i32 {
            // SAFETY: src and dst are valid i64 slots.
            unsafe { dst.cast::<i64>().write(src.cast::<i64>().read()) };
            0
        }
        unsafe extern "C-unwind" fn drop_key(slot: *mut c_void) {
            // SAFETY: slot holds an initialized i64.
            let id = unsafe { slot.cast::<i64>().read() };
            EVENTS.lock().unwrap().push(("key", id));
        }
        unsafe extern "C-unwind" fn drop_val(slot: *mut c_void) {
            // SAFETY: slot holds an initialized i64.
            let id = unsafe { slot.cast::<i64>().read() };
            EVENTS.lock().unwrap().push(("val", id));
        }

        let key_layout = HewMapKeyLayout {
            value: HewValueLayout {
                code_owner: ptr::null(),
                managed: ptr::null(),
                release_start: None,
                size: core::mem::size_of::<i64>(),
                align: core::mem::align_of::<i64>(),
                ownership_kind: HewTypeOwnershipKind::LayoutManaged,
                release_flags: HewValueLayout::DIRECT_DROP,
                clone_fn: Some(clone_id),
                drop_fn: Some(drop_key),
            },
            hash_fn: Some(hash_id),
            eq_fn: Some(eq_id),
        };
        let val_layout = HewValueLayout {
            code_owner: ptr::null(),
            managed: ptr::null(),
            release_start: None,
            size: core::mem::size_of::<i64>(),
            align: core::mem::align_of::<i64>(),
            ownership_kind: HewTypeOwnershipKind::LayoutManaged,
            release_flags: HewValueLayout::DIRECT_DROP,
            clone_fn: Some(clone_id),
            drop_fn: Some(drop_val),
        };

        EVENTS.lock().unwrap().clear();
        // SAFETY: map and descriptors are owned by this test.
        unsafe {
            let mut map = hew_hashmap_new_with_layout(&raw const key_layout, &raw const val_layout);
            for (k, v) in [(1_i64, 10_i64), (2, 20), (3, 30)] {
                let mut probe = HewLayoutMapProbe::empty();
                assert!(hew_hashmap_probe_begin(
                    &raw mut probe,
                    map,
                    (&raw const k).cast(),
                    1,
                ));
                loop {
                    match hew_hashmap_probe_step(&raw mut probe) {
                        0 => break,
                        1 => {
                            let mut h = 0;
                            let mut f = ptr::null_mut();
                            assert_eq!(
                                hash_id(
                                    hew_hashmap_probe_left(&raw const probe),
                                    &raw mut h,
                                    &raw mut f
                                ),
                                0
                            );
                            hew_hashmap_probe_submit_hash(&raw mut probe, h);
                        }
                        2 => {
                            let mut eq = false;
                            let mut f = ptr::null_mut();
                            assert_eq!(
                                eq_id(
                                    hew_hashmap_probe_left(&raw const probe),
                                    hew_hashmap_probe_right(&raw const probe),
                                    &raw mut eq,
                                    &raw mut f
                                ),
                                0
                            );
                            hew_hashmap_probe_submit_eq(&raw mut probe, eq);
                        }
                        other => panic!("unexpected status {other}"),
                    }
                }
                let (mut rel, mut status) = (ptr::null_mut(), 0);
                assert!(hew_hashmap_probe_insert_take_checked(
                    &raw mut probe,
                    &raw mut map,
                    (&raw const v).cast(),
                    &raw mut rel,
                    &raw mut status,
                ));
                assert_eq!(status, 0);
                release_walker::hew_release_sync(rel);
            }
            let k2 = 2_i64;
            let mut p_rem = HewLayoutMapProbe::empty();
            assert!(hew_hashmap_probe_begin(
                &raw mut p_rem,
                map,
                (&raw const k2).cast(),
                0,
            ));
            loop {
                match hew_hashmap_probe_step(&raw mut p_rem) {
                    0 => break,
                    1 => {
                        let mut h = 0;
                        let mut f = ptr::null_mut();
                        assert_eq!(
                            hash_id(
                                hew_hashmap_probe_left(&raw const p_rem),
                                &raw mut h,
                                &raw mut f
                            ),
                            0
                        );
                        hew_hashmap_probe_submit_hash(&raw mut p_rem, h);
                    }
                    2 => {
                        let mut eq = false;
                        let mut f = ptr::null_mut();
                        assert_eq!(
                            eq_id(
                                hew_hashmap_probe_left(&raw const p_rem),
                                hew_hashmap_probe_right(&raw const p_rem),
                                &raw mut eq,
                                &raw mut f
                            ),
                            0
                        );
                        hew_hashmap_probe_submit_eq(&raw mut p_rem, eq);
                    }
                    other => panic!("unexpected status {other}"),
                }
            }
            let (mut removed_v, mut rel) = (0_i64, ptr::null_mut());
            assert!(hew_hashmap_probe_remove_take(
                &raw mut p_rem,
                &raw mut map,
                (&raw mut removed_v).cast(),
                &raw mut rel,
            ));
            release_walker::hew_release_sync(rel);
            EVENTS.lock().unwrap().clear();

            hew_hashmap_free_layout_walk(map);
        }
        let log = EVENTS.lock().unwrap().clone();
        assert_eq!(
            log.len(),
            4,
            "must drop exactly 2 live entries (key+val each)"
        );
        assert_eq!(log[0].0, "key");
        assert_eq!(log[1].0, "val");
        assert_eq!(log[1].1, log[0].1 * 10);
        assert_eq!(log[2].0, "key");
        assert_eq!(log[3].0, "val");
        assert_eq!(log[3].1, log[2].1 * 10);
        let mut keys_dropped = vec![log[0].1, log[2].1];
        keys_dropped.sort_unstable();
        assert_eq!(keys_dropped, vec![1, 3]);
    }

    #[test]
    fn release_direct_drop_map_refunds_managed_budget() {
        use crate::layout_intrinsics::{hew_layout_key_string, hew_layout_val_string};
        use crate::owned_value_budget::{with_value_owner, ValueOwner};
        use hew_cabi::managed::HewManagedValueDescriptor;
        use hew_cabi::string::string_from_str;

        static MAP_DESC: HewManagedValueDescriptor = HewManagedValueDescriptor {
            slot_bytes: 8,
            visit: Some(crate::owned_value_budget::visit::hew_managed_visit_map),
        };
        let handle_layout = HewValueLayout {
            managed: &raw const MAP_DESC,
            ..crate::layout_intrinsics::hew_layout_val_i64
        };
        let owner = ValueOwner::new(Some(4096));
        with_value_owner(&Some(owner.clone()), || {
            // SAFETY: map and strings are charged and freed under `owner`.
            unsafe {
                let mut status = 0;
                let mut map = hew_hashmap_new_with_layout_checked(
                    &raw const hew_layout_key_string,
                    &raw const hew_layout_val_string,
                    &raw const handle_layout,
                    &raw mut status,
                );
                assert_eq!(status, 0);
                for i in 0..6 {
                    let k = string_from_str(&format!("key-{i}"));
                    let v = string_from_str(&format!("value-{i}"));
                    let mut p = HewLayoutMapProbe::empty();
                    assert!(hew_hashmap_probe_ready(
                        &raw mut p,
                        map,
                        (&raw const k).cast(),
                        hew_cabi::map::HewMapDirectKeyKind::String as i32,
                        1,
                    ));
                    let mut rel = ptr::null_mut();
                    assert!(hew_hashmap_probe_insert_clone_checked(
                        &raw mut p,
                        &raw mut map,
                        (&raw const v).cast(),
                        &raw mut rel,
                        &raw mut status,
                    ));
                    assert_eq!(status, 0);
                    release_walker::hew_release_sync(rel);
                    crate::string::hew_string_drop(k);
                    crate::string::hew_string_drop(v);
                }
                assert!(owner.live_bytes() > 0);
                let shared = hew_hashmap_clone_layout_checked(
                    map,
                    &raw const handle_layout,
                    &raw mut status,
                );
                assert_eq!(status, 0);
                let live_shared = owner.live_bytes();
                hew_hashmap_free_layout(map);
                assert_eq!(owner.live_bytes(), live_shared);
                hew_hashmap_free_layout_walk(shared);
                assert_eq!(owner.live_bytes(), 0);
            }
        });
    }
}
