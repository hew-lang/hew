//! Hew runtime: `hashset` module.
//!
//! Layout-backed hash set (`HewLayoutHashSet`): a specialization of
//! `HewLayoutHashMap` that fixes the value layout to the ZST (`size=0, align=1`)
//! marker. Element identity is delegated to the caller-supplied
//! `HewMapKeyLayout` thunks; no probe logic is duplicated here.

use core::ffi::c_void;
use core::ptr;

use hew_cabi::map::{HewMapKeyLayout, HewValueLayout};
use hew_cabi::vec::HewTypeOwnershipKind;

use crate::hashmap::{
    hew_hashmap_clear_layout, hew_hashmap_clone_layout, hew_hashmap_contains_key_layout,
    hew_hashmap_insert_layout, hew_hashmap_iter_free_layout, hew_hashmap_iter_new_layout,
    hew_hashmap_iter_next_layout, hew_hashmap_keys_layout, hew_hashmap_len_layout,
    hew_hashmap_new_with_layout, hew_hashmap_remove_layout, release_map, HewLayoutHashMap,
    HewLayoutHashMapIter,
};
use crate::vec::HewVec;

// Null `set` or `elem` aborts fail-closed; the `pub` validators below exist so
// `should_panic` tests can observe the same gates. A null `set` passed to
// `hew_hashset_free_layout` is a no-op.

/// ZST value layout shared by all `HewLayoutHashSet` instances.
static VALUE_LAYOUT: HewValueLayout = HewValueLayout {
    code_owner: core::ptr::null(),
    managed: &hew_cabi::managed::HewManagedValueDescriptor {
        slot_bytes: 0,
        visit: None,
    },
    release_start: None,
    size: 0,
    align: 1,
    ownership_kind: HewTypeOwnershipKind::Plain,
    release_flags: 0,
    drop_fn: None,
    clone_fn: None,
};

/// Layout-backed hash set over [`HewLayoutHashMap`] with a ZST value layout.
/// Allocated by `hew_hashset_new_with_layout`; free with
/// `hew_hashset_free_layout`.
pub type HewLayoutHashSet = HewLayoutHashMap;

/// Begin a borrowed set lookup or insertion using the map's shared probe.
///
/// # Safety
/// Set and query are live and remain borrowed until commit/free. A callback
/// must be completed or cancelled and drained before those loans end.
#[no_mangle]
pub unsafe extern "C" fn hew_hashset_probe_begin(
    probe: *mut crate::hashmap::HewLayoutMapProbe,
    set: *mut HewLayoutHashSet,
    elem: *const c_void,
    inserting: i32,
) -> bool {
    require_set_elem(set.cast_const(), elem, "hew_hashset_probe_begin");
    // SAFETY: the caller lends a writable probe slot, live set, and matching element.
    unsafe { crate::hashmap::hew_hashmap_probe_begin(probe, set, elem, inserting) }
}

/// A set cursor retains the same backing as a map cursor.
pub type HewLayoutHashSetIter = HewLayoutHashMapIter;

/// Create an iterator over `set`'s elements.
///
/// # Safety
///
/// `set` must lend a live, cloneable backing through construction.
#[no_mangle]
pub unsafe extern "C" fn hew_hashset_iter_new_layout(
    set: *const HewLayoutHashSet,
) -> *mut HewLayoutHashSetIter {
    require_set(set, "hew_hashset_iter_new_layout");
    // SAFETY: the constructor retains the validated set as a map.
    unsafe { hew_hashmap_iter_new_layout(set) }
}

/// Advance a set iterator, returning a borrowed pointer to its next element.
///
/// # Safety
///
/// `iter` and `out_elem` must be non-null. The output borrows the cursor's
/// snapshot until the cursor is freed.
#[no_mangle]
pub unsafe extern "C" fn hew_hashset_iter_next_layout(
    iter: *mut HewLayoutHashSetIter,
    out_elem: *mut *const c_void,
) -> bool {
    if iter.is_null() || out_elem.is_null() {
        crate::set_last_error("HewLayoutHashSet iterator: null argument");
        std::process::abort();
    }
    let mut ignored_value = ptr::null();
    // SAFETY: the arguments were checked above, and the constructor captured a
    // live map iterator whose source remains unmodified by contract.
    unsafe { hew_hashmap_iter_next_layout(iter, out_elem, &raw mut ignored_value) }
}

/// Free a set iterator. A null pointer is a no-op.
///
/// # Safety
///
/// `iter` must be null or a live iterator returned by
/// [`hew_hashset_iter_new_layout`].
#[no_mangle]
pub unsafe extern "C" fn hew_hashset_iter_free_layout(iter: *mut HewLayoutHashSetIter) {
    // SAFETY: a set cursor is exactly a retained map cursor.
    unsafe { hew_hashmap_iter_free_layout(iter) }
}

// ---------------------------------------------------------------------------
// Fail-closed validators (pub so `should_panic` tests can drive them)
// ---------------------------------------------------------------------------

fn require_set(set: *const HewLayoutHashSet, op: &str) {
    if set.is_null() {
        crate::set_last_error(format!("{op}: set is null"));
        std::process::abort();
    }
}

fn require_set_elem(set: *const HewLayoutHashSet, elem: *const c_void, op: &str) {
    require_set(set, op);
    if elem.is_null() {
        crate::set_last_error(format!("{op}: elem is null"));
        std::process::abort();
    }
}

/// Fail-closed null-set check for single-pointer `HewLayoutHashSet` operations
/// (e.g. `len_layout`).
///
/// # Panics
///
/// Panics if `set` is null.
pub fn validate_set_op(set: *const HewLayoutHashSet) {
    if set.is_null() {
        crate::set_last_error("HewLayoutHashSet op: set is null");
        panic!("HewLayoutHashSet op: set is null");
    }
}

/// Fail-closed null-set and null-elem check for element operations
/// (`insert_layout` / `contains_layout` / `remove_layout`).
///
/// # Panics
///
/// Panics if `set` or `elem` is null.
pub fn validate_set_op_elem(set: *const HewLayoutHashSet, elem: *const c_void) {
    if set.is_null() {
        crate::set_last_error("HewLayoutHashSet op: set is null");
        panic!("HewLayoutHashSet op: set is null");
    }
    if elem.is_null() {
        crate::set_last_error("HewLayoutHashSet op: elem is null");
        panic!("HewLayoutHashSet op: elem is null");
    }
}

// ---------------------------------------------------------------------------
// Constructor
// ---------------------------------------------------------------------------

/// Create a new, empty `HewLayoutHashSet` with the given element layout.
///
/// A null `elem_layout` aborts. The layout is validated and snapshotted by
/// `hew_hashmap_new_with_layout`, whose invariants also apply.
///
/// # Returns
///
/// A heap-allocated `HewLayoutHashSet`. Free with [`hew_hashset_free_layout`].
///
/// # Safety
///
/// `elem_layout` must be a valid, non-null pointer to a `HewMapKeyLayout`
/// satisfying the map constructor's validator invariants.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_hashset_new_with_layout(
    elem_layout: *const HewMapKeyLayout,
) -> *mut HewLayoutHashSet {
    if elem_layout.is_null() {
        crate::set_last_error("hew_hashset_new_with_layout: elem_layout is null");
        // Fail closed: null elem_layout aborts the process.
        std::process::abort();
    }
    // SAFETY: elem_layout non-null (checked above); VALUE_LAYOUT is 'static and
    // satisfies the ZST contract (size=0, align=1, Plain).
    unsafe { hew_hashmap_new_with_layout(elem_layout, &raw const VALUE_LAYOUT) }
}

/// Construct a set after reserving its ordinary initial element capacity.
/// # Safety
/// Descriptors match the source set and status is a writable compiler output.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_hashset_new_with_layout_checked(
    element: *const HewMapKeyLayout,
    layout: *const HewValueLayout,
    status: *mut i32,
) -> *mut HewLayoutHashSet {
    // SAFETY: the source descriptor remains live through construction.
    unsafe {
        crate::hashmap::managed::result(
            layout,
            status,
            || {
                let Some(element_ref) = element.as_ref() else {
                    return Err(hew_cabi::managed::UNDESCRIBED);
                };
                let width = element_ref
                    .value
                    .managed
                    .as_ref()
                    .ok_or(hew_cabi::managed::UNDESCRIBED)?
                    .slot_bytes;
                let bytes = width
                    .checked_mul(crate::hashmap::LAYOUT_INIT_CAP as u64)
                    .ok_or(hew_cabi::managed::HEAP_EXCEEDED)?;
                Ok((bytes, Vec::new()))
            },
            || Ok(hew_hashset_new_with_layout(element)),
        )
    }
}

// ---------------------------------------------------------------------------
// Insert
// ---------------------------------------------------------------------------

/// Insert an element into the set.
///
/// On success, `present_out` is true for a newly inserted element and false
/// when the element was already present.
///
/// # String-element ownership: inherits the map key MOVE contract
///
/// A `HashSet<T>` is a map specialization whose element is the map key
/// (the value layout is the ZST marker). It therefore inherits
/// `hew_hashmap_insert_layout`'s String-element contract verbatim: for a
/// `String` element codegen wires the header-aware `hew_layout_key_string`
/// descriptor, and ingress is an ownership-transfer **MOVE** — the caller's
/// sole-owned, already-header-aware string is relocated into the slot and
/// consumed (no retain, no `strdup`). On the vacant path the element is
/// consumed; on the already-present path the stored element is reused and the
/// caller's duplicate is NOT consumed here (the map's conditional-key
/// asymmetry — see `hew_hashmap_insert_layout`). The matched release side is
/// `hew_hashset_clone_layout` (retain backing) /
/// `hew_hashset_free_layout` / `hew_hashset_remove_layout` (release via the
/// descriptor `drop_fn`), preserving the clone-retains / drop-releases
/// symmetry.
///
/// `set` and `elem` must be non-null; either being null panics fail-closed.
///
/// Status zero initializes `present_out` and clears `fault_out`. Nonzero status
/// forwards the callback fault unchanged and leaves the result untouched. The
/// receiver and incoming element owners remain with the caller on failure.
///
/// # Safety
///
/// Result and fault outputs must be non-null, aligned, writable and disjoint
/// from the receiver and input storage.
///
/// `set` must be a valid `HewLayoutHashSet` pointer obtained from
/// `hew_hashset_new_with_layout`.  `elem` must point to a readable blob whose
/// size and alignment match the `elem_layout` registered at construction.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_hashset_insert_layout(
    set: *mut *mut HewLayoutHashSet,
    elem: *const c_void,
    present_out: *mut bool,
    fault_out: *mut *mut c_void,
) -> i32 {
    // SAFETY: a non-null receiver slot contains the caller's live set.
    let receiver = unsafe { crate::hashmap::handle(set) };
    require_set_elem(receiver, elem, "hew_hashset_insert_layout");
    // SAFETY: set non-null per check; map is a valid HewLayoutHashMap pointer.
    // ZST value contract: pass ptr::null() — validate_op_inputs inside
    // hew_hashmap_insert_layout allows null val when val_size == 0.
    unsafe { hew_hashmap_insert_layout(set, elem, ptr::null(), present_out, fault_out) }
}

/// Insert an independent copy of a borrowed element.
///
/// On success, writes whether the element was absent to `present_out`. The
/// caller retains its element on insertion, duplicate and callback failure paths.
///
/// Status zero initializes `present_out` and clears `fault_out`. Nonzero status
/// forwards the callback fault unchanged and leaves the result untouched. The
/// receiver and incoming element owners remain with the caller on failure.
///
/// # Safety
///
/// Result and fault outputs must be non-null, aligned, writable and disjoint
/// from the receiver and input storage.
///
/// `set` must be live and `elem` must borrow a slot matching its element descriptor.
pub unsafe extern "C-unwind" fn hew_hashset_insert_clone_layout(
    set: *mut *mut HewLayoutHashSet,
    elem: *const c_void,
    present_out: *mut bool,
    fault_out: *mut *mut c_void,
) -> i32 {
    // SAFETY: a non-null receiver slot contains the caller's live set.
    let receiver = unsafe { crate::hashmap::handle(set) };
    require_set_elem(receiver, elem, "hew_hashset_insert_clone_layout");
    // SAFETY: the set is a live map with a plain zero-sized value descriptor.
    unsafe {
        crate::hashmap::hew_hashmap_insert_clone_layout(
            set,
            elem,
            ptr::null(),
            present_out,
            fault_out,
        )
    }
}

// ---------------------------------------------------------------------------
// Contains
// ---------------------------------------------------------------------------

/// Check whether the set contains an element.
///
/// `set` and `elem` must be non-null.
///
/// Status zero initializes `present_out` and clears `fault_out`. Nonzero status
/// forwards the callback fault unchanged and leaves the result untouched. The
/// receiver and incoming element owners remain with the caller on failure.
///
/// # Safety
///
/// Result and fault outputs must be non-null, aligned, writable and disjoint
/// from the receiver and input storage.
///
/// Same as [`hew_hashset_insert_layout`].
#[no_mangle]
pub unsafe extern "C" fn hew_hashset_contains_layout(
    set: *const HewLayoutHashSet,
    elem: *const c_void,
    present_out: *mut bool,
    fault_out: *mut *mut c_void,
) -> i32 {
    require_set_elem(set, elem, "hew_hashset_contains_layout");
    // SAFETY: set non-null per check; map pointer valid.
    unsafe { hew_hashmap_contains_key_layout(set, elem, present_out, fault_out) }
}

// ---------------------------------------------------------------------------
// Remove
// ---------------------------------------------------------------------------

/// Remove an element from the set.
///
/// On success, writes whether the element was present and removed.
///
/// `set` and `elem` must be non-null.
///
/// Status zero initializes `present_out` and clears `fault_out`. Nonzero status
/// forwards the callback fault unchanged and leaves the result untouched. The
/// receiver and incoming element owners remain with the caller on failure.
///
/// # Safety
///
/// Result and fault outputs must be non-null, aligned, writable and disjoint
/// from the receiver and input storage.
///
/// Same as [`hew_hashset_insert_layout`].
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_hashset_remove_layout(
    set: *mut *mut HewLayoutHashSet,
    elem: *const c_void,
    present_out: *mut bool,
    fault_out: *mut *mut c_void,
) -> i32 {
    // SAFETY: a non-null receiver slot contains the caller's live set.
    let receiver = unsafe { crate::hashmap::handle(set) };
    require_set_elem(receiver, elem, "hew_hashset_remove_layout");
    // SAFETY: set non-null per check; map pointer valid.
    unsafe { hew_hashmap_remove_layout(set, elem, present_out, fault_out) }
}

// ---------------------------------------------------------------------------
// Clear
// ---------------------------------------------------------------------------

/// Remove every element from the set, keeping the underlying storage
/// allocated for reuse.
///
/// `set` must be non-null.
///
/// # Safety
///
/// `set` must be a valid `HewLayoutHashSet` pointer.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_hashset_clear_layout(set: *mut *mut HewLayoutHashSet) {
    // SAFETY: a non-null receiver slot contains the caller's live set.
    let receiver = unsafe { crate::hashmap::handle(set) };
    require_set(receiver, "hew_hashset_clear_layout");
    // SAFETY: set non-null per check; map pointer valid.
    unsafe { hew_hashmap_clear_layout(set) }
}

// ---------------------------------------------------------------------------
// Len
// ---------------------------------------------------------------------------

/// Empty the set and transfer removed owners to checked release.
/// # Safety
/// `set` is a live exclusively borrowed set. The returned cursor is owned.
#[no_mangle]
pub unsafe extern "C" fn hew_hashset_clear_release(
    set: *mut *mut HewLayoutHashSet,
) -> *mut crate::release_walker::HewReleaseCursor {
    // SAFETY: a non-null receiver slot contains the caller's live set.
    let receiver = unsafe { crate::hashmap::handle(set) };
    require_set(receiver, "hew_hashset_clear_release");
    // SAFETY: set validation proves the backing map is live.
    unsafe { crate::hashmap::hew_hashmap_clear_release(set) }
}

/// Return the number of elements in the set.
///
/// `set` must be non-null.
///
/// # Safety
///
/// `set` must be a valid `HewLayoutHashSet` pointer.
#[no_mangle]
pub unsafe extern "C" fn hew_hashset_len_layout(set: *const HewLayoutHashSet) -> i64 {
    require_set(set, "hew_hashset_len_layout");
    // SAFETY: set non-null per check; map pointer valid.
    unsafe { hew_hashmap_len_layout(set) }
}

/// Return `true` when the layout-backed set has no elements.
///
/// `set` must be non-null.
///
/// # Safety
///
/// `set` must be a valid `HewLayoutHashSet` pointer.
#[no_mangle]
pub unsafe extern "C" fn hew_hashset_is_empty_layout(set: *const HewLayoutHashSet) -> bool {
    // SAFETY: hew_hashset_len_layout performs the null/handle validation.
    unsafe { hew_hashset_len_layout(set) == 0 }
}

/// Collect all elements of a layout-backed set into a new `HewVec`.
///
/// Elements are the keys of the inner map, so this delegates to
/// [`hew_hashmap_keys_layout`], which clones each element into the owned Vec
/// using the element layout's clone discipline (the same fresh-owner
/// clone-on-read the map accessor establishes). The caller owns the returned
/// `HewVec`. Order is unspecified (slot-walk order).
///
/// A null `set` returns null fail-closed.
///
/// # Safety
///
/// `set` must have been returned by [`hew_hashset_new_with_layout`] (or be
/// null). The returned pointer must eventually be freed via the matching Vec
/// free entry for the element class.
#[no_mangle]
pub unsafe extern "C" fn hew_hashset_to_vec_layout(set: *const HewLayoutHashSet) -> *mut HewVec {
    if set.is_null() {
        return core::ptr::null_mut();
    }
    // SAFETY: set checked non-null above; map was constructed via
    // hew_hashmap_new_with_layout, so keys_layout reads its occupied slots.
    unsafe { hew_hashmap_keys_layout(set) }
}

/// Snapshot set elements through the checked map projection authority.
/// # Safety
/// Set and result descriptor are live and status is writable.
#[no_mangle]
pub unsafe extern "C" fn hew_hashset_to_vec_layout_checked(
    set: *const HewLayoutHashSet,
    layout: *const HewValueLayout,
    status: *mut i32,
) -> *mut HewVec {
    // SAFETY: a set uniquely owns this same layout-backed map.
    unsafe {
        let map = set;
        crate::hashmap::hew_hashmap_keys_layout_checked(map, layout, status)
    }
}

// ---------------------------------------------------------------------------
// Clone (layout-backed)
// ---------------------------------------------------------------------------

/// Retain one independent set owner without visiting any key.
/// Release the independent result with [`hew_hashset_free_layout`].
///
/// # Safety
///
/// `set` must have been returned by [`hew_hashset_new_with_layout`] (or be
/// null, which returns null). The returned pointer must eventually be freed
/// with [`hew_hashset_free_layout`].
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_hashset_clone_layout(
    set: *const HewLayoutHashSet,
) -> *mut HewLayoutHashSet {
    // SAFETY: a set has the map's exact backing representation.
    unsafe { hew_hashmap_clone_layout(set) }
}

/// Check admission before retaining the set backing.
/// # Safety
/// Set and matching result descriptor remain live; status is writable.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_hashset_clone_layout_checked(
    set: *const HewLayoutHashSet,
    layout: *const HewValueLayout,
    status: *mut i32,
) -> *mut HewLayoutHashSet {
    // SAFETY: the map and set use the same carrier and alias protocol.
    unsafe { crate::hashmap::hew_hashmap_clone_layout_checked(set, layout, status) }
}

// ---------------------------------------------------------------------------
// Free
// ---------------------------------------------------------------------------

/// Free the set and its underlying storage.
///
/// A null `set` is a no-op.
///
/// # Safety
///
/// `set` must have been returned by [`hew_hashset_new_with_layout`] (or be
/// null). After this call, `set` is invalid and must not be used.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_hashset_free_layout(set: *mut HewLayoutHashSet) {
    // SAFETY: forwarded allocation contract.
    unsafe { release_map(set, false) }
}

/// Free a layout-backed set through the walker, joining a walk already in
/// progress.
///
/// Codegen emits this where physical MIR proved the whole released subtree is
/// ordinary data.
///
/// # Safety
///
/// `set` must have been returned by [`hew_hashset_new_with_layout`] (or be
/// null). After this call, `set` is invalid.
#[no_mangle]
pub unsafe extern "C-unwind" fn hew_hashset_free_layout_walk(set: *mut HewLayoutHashSet) {
    // SAFETY: forwarded allocation contract.
    unsafe { release_map(set, true) }
}

/// Transfer a set into its backing map's consuming release traversal.
/// # Safety
/// `set` is null or uniquely owned and may not be used after this call.
#[no_mangle]
pub unsafe extern "C" fn hew_hashset_release_begin(
    set: *mut HewLayoutHashSet,
) -> *mut crate::release_walker::HewReleaseCursor {
    // SAFETY: the caller transfers one set owner into the map walker.
    unsafe { crate::release_walker::hew_hashmap_release_begin(set) }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::owned_value_budget::{with_value_owner, ValueOwner};

    #[test]
    fn wave4b_hashset_checked_null_element_fails_closed() {
        with_value_owner(&Some(ValueOwner::new(Some(1024))), || {
            let mut status = 0_i32;
            // SAFETY: verifies checked constructor returns UNDESCRIBED on null `element`.
            let set = unsafe {
                hew_hashset_new_with_layout_checked(
                    ptr::null(),
                    &raw const crate::layout_intrinsics::hew_layout_val_string,
                    &raw mut status,
                )
            };
            assert!(set.is_null());
            assert_eq!(status, hew_cabi::managed::UNDESCRIBED);
        });
    }
}
