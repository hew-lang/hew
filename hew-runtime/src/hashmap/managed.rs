//! Checked map/set construction and snapshots. The ordinary collection code
//! remains the allocation and copy authority; this boundary reserves its typed
//! payload before executing it and adopts the result exactly once.

use super::{
    hew_hashmap_clone_layout, hew_hashmap_new_with_layout, try_entries, try_keys, try_values,
    HewLayoutHashMap, LAYOUT_INIT_CAP,
};
use crate::owned_value_budget::{
    copying::{abandon_value, copying},
    current_owner,
    materialize::{HewManagedInput, MaterializationPermit},
    ManagedStorage,
};
use core::{ffi::c_void, ptr};
use hew_cabi::managed::{HEAP_EXCEEDED, UNDESCRIBED};
use hew_cabi::{map::HewMapKeyLayout, value::HewValueLayout, vec::HewVec};

pub(super) fn slot_bytes(layout: &HewValueLayout) -> Result<u64, i32> {
    // SAFETY: descriptors are retained by the source value or executing code.
    unsafe { layout.managed.as_ref() }
        .map(|managed| managed.slot_bytes)
        .ok_or(UNDESCRIBED)
}

pub(super) fn backing_bytes(map: &HewLayoutHashMap, cap: usize) -> Result<u64, i32> {
    slot_bytes(&map.key_layout.value)?
        .checked_add(slot_bytes(&map.val_layout)?)
        .and_then(|width| width.checked_mul(cap as u64))
        .ok_or(HEAP_EXCEEDED)
}

/// Reserve only the empty table. No child interests transfer to it.
pub(super) unsafe fn empty_replacement(
    map: &HewLayoutHashMap,
) -> Result<*mut HewLayoutHashMap, i32> {
    let backing = if let Some(owner) = current_owner() {
        let bytes = backing_bytes(map, LAYOUT_INIT_CAP)?;
        Some((owner.reserve_new(bytes).map_err(|_| HEAP_EXCEEDED)?, bytes))
    } else {
        None
    };
    // SAFETY: the shared table pins its validated descriptors through construction.
    let empty = unsafe {
        hew_hashmap_new_with_layout(&raw const map.key_layout, &raw const map.val_layout)
    };
    if let Some((backing, bytes)) = backing {
        backing.commit(&[ManagedStorage {
            // SAFETY: the constructor returned an initialized, unpublished table.
            identity: unsafe { (*empty).entries } as usize,
            bytes,
        }]);
    }
    crate::observe::record_collection_detach(0, 0, 0);
    Ok(empty)
}

fn copied(layout: *const HewValueLayout, slot: *const c_void) -> HewManagedInput {
    HewManagedInput {
        layout,
        slot,
        copies: 1,
        consume: 0,
    }
}

/// Reserve and adopt one source-visible result around its ordinary allocator.
/// `build` fails with the status of an element that refused its copy.
/// # Safety
/// The supplied descriptors and slots are live; build returns their matching
/// fresh result, and status is writable. Inputs remain borrowed throughout.
pub(crate) unsafe fn result<T>(
    layout: *const HewValueLayout,
    status: *mut i32,
    plan: impl FnOnce() -> Result<(u64, Vec<HewManagedInput>), i32>,
    build: impl FnOnce() -> Result<*mut T, i32>,
) -> *mut T {
    cabi_guard!(status.is_null(), ptr::null_mut());
    // SAFETY: the generated caller retains all descriptors and outputs.
    unsafe {
        status.write(0);
        let mut permit = if let Some(owner) = current_owner() {
            if layout.is_null() {
                status.write(UNDESCRIBED);
                return ptr::null_mut();
            }
            let prepared = plan()
                .and_then(|(bytes, inputs)| MaterializationPermit::prepare(owner, bytes, &inputs));
            match prepared {
                Ok(permit) => Some(permit),
                Err(error) => {
                    status.write(error);
                    return ptr::null_mut();
                }
            }
        } else {
            None
        };
        let value = match copying(&mut permit, build) {
            Ok(value) => value,
            Err(error) => {
                status.write(error);
                return ptr::null_mut();
            }
        };
        if let Some(permit) = permit {
            if let Err(error) = permit.commit_copy(&*layout, (&raw const value).cast()) {
                abandon_value((&raw const value).cast(), *layout);
                status.write(error);
                return ptr::null_mut();
            }
        }
        value
    }
}

/// Construct a map only after its initial typed capacity fits.
/// # Safety
/// Arguments satisfy the ordinary constructor; result layout and status are
/// retained, matching compiler outputs.
#[no_mangle]
pub unsafe extern "C" fn hew_hashmap_new_with_layout_checked(
    key: *const HewMapKeyLayout,
    value: *const HewValueLayout,
    layout: *const HewValueLayout,
    status: *mut i32,
) -> *mut HewLayoutHashMap {
    // SAFETY: forwarded constructor and checked output contracts.
    unsafe {
        result(
            layout,
            status,
            || {
                if key.is_null() || value.is_null() {
                    return Err(UNDESCRIBED);
                }
                let bytes = slot_bytes(&(*key).value)?
                    .checked_add(slot_bytes(&*value)?)
                    .and_then(|width| width.checked_mul(LAYOUT_INIT_CAP as u64))
                    .ok_or(HEAP_EXCEEDED)?;
                Ok((bytes, Vec::new()))
            },
            || Ok(hew_hashmap_new_with_layout(key, value)),
        )
    }
}

/// Check admission of one backing interest before publishing its retain.
/// # Safety
/// The map and matching result descriptor remain live through this call.
#[no_mangle]
pub unsafe extern "C" fn hew_hashmap_clone_layout_checked(
    map: *const HewLayoutHashMap,
    layout: *const HewValueLayout,
    status: *mut i32,
) -> *mut HewLayoutHashMap {
    cabi_guard!(status.is_null(), ptr::null_mut());
    // SAFETY: the caller retains the source until adoption and provides a
    // writable status. Only a bounded invocation requires a descriptor.
    unsafe {
        *status = if layout.is_null() && current_owner().is_some() {
            UNDESCRIBED
        } else if map.is_null() {
            0
        } else {
            crate::owned_value_budget::materialize::hew_budget_acquire_alias(
                ptr::null(),
                layout,
                (&raw const map).cast(),
            )
        };
        if *status != 0 {
            return ptr::null_mut();
        }
        hew_hashmap_clone_layout(map)
    }
}

unsafe fn projection_plan(
    map: *const HewLayoutHashMap,
    element: &HewValueLayout,
    keys: bool,
    values: bool,
) -> Result<(u64, Vec<HewManagedInput>), i32> {
    // SAFETY: the snapshot exclusively borrows a validated live map.
    unsafe {
        let Some(map) = map.as_ref() else {
            return Ok((0, Vec::new()));
        };
        let capacity = crate::vec::capacity_for(0, map.len).ok_or(HEAP_EXCEEDED)?;
        let bytes = slot_bytes(element)?
            .checked_mul(capacity as u64)
            .ok_or(HEAP_EXCEEDED)?;
        let mut inputs = Vec::new();
        crate::observe::record_collection_traversal(map.cap);
        for index in 0..map.cap {
            if let Some((key, value)) = map.managed_slot(index) {
                if keys {
                    inputs.push(copied(&raw const map.key_layout.value, key));
                }
                if values {
                    inputs.push(copied(&raw const map.val_layout, value));
                }
            }
        }
        Ok((bytes, inputs))
    }
}

/// Snapshot map keys after reserving the vector and every semantic copy.
/// # Safety
/// Arguments satisfy the ordinary projection and checked result contracts.
#[no_mangle]
pub unsafe extern "C" fn hew_hashmap_keys_layout_checked(
    map: *const HewLayoutHashMap,
    layout: *const HewValueLayout,
    status: *mut i32,
) -> *mut HewVec {
    // SAFETY: the source map pins its element descriptor and all copied slots.
    unsafe {
        result(
            layout,
            status,
            || {
                map.as_ref().map_or_else(
                    || Ok((0, Vec::new())),
                    |map| projection_plan(map, &map.key_layout.value, true, false),
                )
            },
            || try_keys(map),
        )
    }
}

/// Snapshot map values after reserving the vector and every semantic copy.
/// # Safety
/// Arguments satisfy the ordinary projection and checked result contracts.
#[no_mangle]
pub unsafe extern "C" fn hew_hashmap_values_layout_checked(
    map: *const HewLayoutHashMap,
    layout: *const HewValueLayout,
    status: *mut i32,
) -> *mut HewVec {
    // SAFETY: the source map pins its element descriptor and all copied slots.
    unsafe {
        result(
            layout,
            status,
            || {
                map.as_ref().map_or_else(
                    || Ok((0, Vec::new())),
                    |map| projection_plan(map, &map.val_layout, false, true),
                )
            },
            || try_values(map),
        )
    }
}

/// Snapshot map entries using the compiler-authored pair element descriptor.
/// # Safety
/// Arguments satisfy the ordinary entries projection and result contracts.
#[no_mangle]
pub unsafe extern "C" fn hew_hashmap_entries_layout_checked(
    map: *const HewLayoutHashMap,
    pair: *const HewValueLayout,
    value_offset: u64,
    layout: *const HewValueLayout,
    status: *mut i32,
) -> *mut HewVec {
    // SAFETY: pair is the exact native and canonical element layout.
    unsafe {
        result(
            layout,
            status,
            || {
                let Some(pair) = pair.as_ref() else {
                    return Err(UNDESCRIBED);
                };
                projection_plan(map, pair, true, true)
            },
            || try_entries(map, pair, value_offset),
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::hashmap::*;
    use crate::layout_intrinsics::{hew_layout_key_i64, hew_layout_val_i64};
    use crate::owned_value_budget::{with_value_owner, ValueOwner};
    use hew_cabi::managed::HewManagedValueDescriptor;

    const MAP: HewManagedValueDescriptor = HewManagedValueDescriptor {
        slot_bytes: 8,
        visit: Some(crate::owned_value_budget::visit::hew_managed_visit_map),
    };
    const VECTOR: HewManagedValueDescriptor = HewManagedValueDescriptor {
        slot_bytes: 8,
        visit: Some(crate::owned_value_budget::visit::hew_managed_visit_vector),
    };

    fn handle(managed: &'static HewManagedValueDescriptor) -> HewValueLayout {
        HewValueLayout {
            managed,
            ..hew_layout_val_i64
        }
    }

    unsafe fn ready_probe(map: *mut HewLayoutHashMap, key: &i64) -> HewLayoutMapProbe {
        // SAFETY: this test drives the ordinary i64 callbacks synchronously;
        // the checked probe retains its map/key loan through completion.
        unsafe {
            let mut probe = HewLayoutMapProbe::empty();
            assert!(hew_hashmap_probe_begin(
                &raw mut probe,
                map,
                (key as *const i64).cast(),
                1
            ));
            loop {
                match hew_hashmap_probe_step(&raw mut probe) {
                    0 => break,
                    1 => {
                        let mut hash = 0;
                        let mut fault = ptr::null_mut();
                        assert_eq!(
                            hew_layout_key_i64.hash_fn.unwrap()(
                                hew_hashmap_probe_left(&raw const probe),
                                &raw mut hash,
                                &raw mut fault
                            ),
                            0
                        );
                        hew_hashmap_probe_submit_hash(&raw mut probe, hash);
                    }
                    2 => {
                        let mut equal = false;
                        let mut fault = ptr::null_mut();
                        assert_eq!(
                            hew_layout_key_i64.eq_fn.unwrap()(
                                hew_hashmap_probe_left(&raw const probe),
                                hew_hashmap_probe_right(&raw const probe),
                                &raw mut equal,
                                &raw mut fault
                            ),
                            0
                        );
                        hew_hashmap_probe_submit_eq(&raw mut probe, equal);
                    }
                    other => panic!("unexpected probe status {other}"),
                }
            }
            probe
        }
    }

    unsafe fn insert(map: &mut *mut HewLayoutHashMap, key: i64) {
        // SAFETY: the caller retains this test map and plain input through commit.
        unsafe {
            let mut probe = ready_probe(*map, &key);
            let mut status = -1;
            let mut release = ptr::null_mut();
            assert!(hew_hashmap_probe_insert_clone_checked(
                &raw mut probe,
                map,
                (&raw const key).cast(),
                &raw mut release,
                &raw mut status
            ));
            assert_eq!(status, 0);
            crate::release_walker::hew_release_sync(release);
        }
    }

    #[test]
    fn snapshots_reserve_capacity_once_and_refund_at_real_release() {
        let owner = ValueOwner::new(Some(288));
        with_value_owner(&Some(owner.clone()), || {
            // SAFETY: exact i64 descriptors match every owned map/vector slot.
            unsafe {
                let mut status = -1;
                let mut map = hew_hashmap_new_with_layout_checked(
                    &raw const hew_layout_key_i64,
                    &raw const hew_layout_val_i64,
                    &handle(&MAP),
                    &raw mut status,
                );
                assert_eq!(status, 0);
                assert_eq!(owner.live_bytes(), 256);
                insert(&mut map, 7);
                let keys = hew_hashmap_keys_layout_checked(map, &handle(&VECTOR), &raw mut status);
                assert_eq!(status, 0);
                assert_eq!(crate::vec::hew_vec_len(keys), 1);
                assert_eq!(owner.live_bytes(), 288);
                let refused =
                    hew_hashmap_values_layout_checked(map, &handle(&VECTOR), &raw mut status);
                assert!(refused.is_null());
                assert_eq!(status, HEAP_EXCEEDED);
                assert_eq!((*map).len, 1);
                assert_eq!(owner.live_bytes(), 288);
                crate::vec::hew_vec_free_owned(keys);
                assert_eq!(owner.live_bytes(), 256);
                let values =
                    hew_hashmap_values_layout_checked(map, &handle(&VECTOR), &raw mut status);
                assert_eq!(status, 0);
                crate::vec::hew_vec_free_owned(values);
                hew_hashmap_clear_layout(&raw mut map);
                assert_eq!(owner.live_bytes(), 256);
                hew_hashmap_free_layout(map);
                assert_eq!(owner.live_bytes(), 0);
            }
        });
    }

    #[test]
    fn shared_clear_accounts_only_for_an_empty_table_and_preserves_a_refused_owner() {
        for limit in [767, 768] {
            let owner = ValueOwner::new(Some(limit));
            with_value_owner(&Some(owner.clone()), || {
                // SAFETY: both map interests are charged to this account and
                // the key and value descriptors match all initialized slots.
                unsafe {
                    let mut status = -1;
                    let mut map = hew_hashmap_new_with_layout_checked(
                        &raw const hew_layout_key_i64,
                        &raw const hew_layout_val_i64,
                        &handle(&MAP),
                        &raw mut status,
                    );
                    assert_eq!(status, 0);
                    for key in 0..12 {
                        insert(&mut map, key);
                    }
                    let snapshot =
                        hew_hashmap_clone_layout_checked(map, &handle(&MAP), &raw mut status);
                    assert_eq!(status, 0);
                    assert_eq!(owner.live_bytes(), 512);
                    crate::hew_clear_error();
                    hew_hashmap_clear_layout(&raw mut map);
                    assert_eq!((*snapshot).len, 12);
                    if limit == 768 {
                        assert!(crate::hew_last_error().is_null());
                        assert_ne!(map, snapshot);
                        assert_eq!((*map).len, 0);
                        assert_eq!(owner.live_bytes(), 768);
                    } else {
                        assert!(!crate::hew_last_error().is_null());
                        crate::hew_clear_error();
                        assert_eq!(map, snapshot);
                        assert_eq!(owner.live_bytes(), 512);
                    }
                    hew_hashmap_free_layout(map);
                    assert_eq!(owner.live_bytes(), 512);
                    hew_hashmap_free_layout(snapshot);
                    assert_eq!(owner.live_bytes(), 0);
                }
            });
        }
    }

    #[test]
    fn retained_alias_costs_one_table_and_resize_detaches_only_after_admission() {
        // Eleven occupied slots make the next insert require a 32-slot table.
        for limit in [256, 767, 768] {
            let owner = ValueOwner::new(Some(limit));
            with_value_owner(&Some(owner.clone()), || {
                // SAFETY: these plain i64 slots and checked table descriptors
                // remain live until both physical interests have been released.
                unsafe {
                    let mut status = -1;
                    let mut map = hew_hashmap_new_with_layout_checked(
                        &raw const hew_layout_key_i64,
                        &raw const hew_layout_val_i64,
                        &handle(&MAP),
                        &raw mut status,
                    );
                    assert_eq!(status, 0);
                    for key in 0..11 {
                        insert(&mut map, key);
                    }
                    let snapshot =
                        hew_hashmap_clone_layout_checked(map, &handle(&MAP), &raw mut status);
                    assert_eq!(status, 0);
                    assert_eq!(map, snapshot);
                    assert_eq!(owner.live_bytes(), 256);
                    let key = 11_i64;
                    let mut probe = ready_probe(map, &key);
                    let mut release = ptr::null_mut();
                    let inserted = hew_hashmap_probe_insert_clone_checked(
                        &raw mut probe,
                        &raw mut map,
                        (&raw const key).cast(),
                        &raw mut release,
                        &raw mut status,
                    );
                    assert_eq!((*snapshot).len, 11);
                    if limit == 768 {
                        assert!(inserted);
                        assert_eq!(status, 0);
                        assert_ne!(map, snapshot);
                        assert_eq!(owner.live_bytes(), 768);
                        assert_eq!((*map).len, 12);
                        crate::release_walker::hew_release_sync(release);
                    } else {
                        assert!(!inserted);
                        assert_eq!(status, HEAP_EXCEEDED);
                        assert!(release.is_null());
                        assert_eq!(map, snapshot);
                        assert_eq!(owner.live_bytes(), 256);
                        hew_hashmap_probe_free(&raw mut probe);
                    }
                    hew_hashmap_free_layout(map);
                    assert_eq!(owner.live_bytes(), 256);
                    hew_hashmap_free_layout(snapshot);
                    assert_eq!(owner.live_bytes(), 0);
                }
            });
        }
    }

    #[test]
    fn growth_refusal_and_probe_cancellation_preserve_the_original_table() {
        for limit in [511, 512] {
            let owner = ValueOwner::new(Some(limit));
            with_value_owner(&Some(owner.clone()), || {
                // SAFETY: this test owns the entire map and all plain i64 inputs.
                unsafe {
                    let mut status = -1;
                    let mut map = hew_hashmap_new_with_layout_checked(
                        &raw const hew_layout_key_i64,
                        &raw const hew_layout_val_i64,
                        &handle(&MAP),
                        &raw mut status,
                    );
                    for key in 0..11 {
                        insert(&mut map, key);
                    }
                    let entries = (*map).entries;
                    let key = 11_i64;
                    let mut probe = ready_probe(map, &key);
                    if limit == 511 {
                        let mut release = ptr::null_mut();
                        assert!(!hew_hashmap_probe_insert_clone_checked(
                            &raw mut probe,
                            &raw mut map,
                            (&raw const key).cast(),
                            &raw mut release,
                            &raw mut status
                        ));
                        assert_eq!(status, HEAP_EXCEEDED);
                        assert!(release.is_null());
                    }
                    hew_hashmap_probe_free(&raw mut probe);
                    assert_eq!((*map).entries, entries);
                    assert_eq!((*map).cap, 16);
                    assert_eq!((*map).len, 11);
                    assert_eq!(owner.live_bytes(), 256);
                    if limit == 512 {
                        insert(&mut map, key);
                        assert_eq!((*map).cap, 32);
                        assert_eq!((*map).len, 12);
                        assert_eq!(owner.live_bytes(), 512);
                    }
                    hew_hashmap_free_layout(map);
                    assert_eq!(owner.live_bytes(), 0);
                }
            });
        }
    }

    #[test]
    fn wave3_null_layout_and_probe_guards() {
        // SAFETY: verifies fail-closed null handling across managed map constructors and probes.
        with_value_owner(&Some(ValueOwner::new(Some(1024))), || unsafe {
            let mut status = 0_i32;
            let layout = handle(&MAP);
            assert!(hew_hashmap_new_with_layout_checked(
                ptr::null(),
                &raw const hew_layout_val_i64,
                &raw const layout,
                &raw mut status,
            )
            .is_null());
            assert_eq!(status, hew_cabi::managed::UNDESCRIBED);

            status = 0;
            assert!(hew_hashmap_entries_layout_checked(
                ptr::null(),
                ptr::null(),
                0,
                &raw const layout,
                &raw mut status,
            )
            .is_null());
            assert_eq!(status, hew_cabi::managed::UNDESCRIBED);

            status = 99;
            assert!(hew_hashmap_clone_layout_checked(
                ptr::null(),
                &raw const layout,
                &raw mut status
            )
            .is_null());
            assert_eq!(status, 0);

            assert!(!hew_hashmap_probe_begin(
                ptr::null_mut(),
                ptr::null_mut(),
                ptr::null(),
                0
            ));
            let mut empty_probe = HewLayoutMapProbe::empty();
            assert!(!hew_hashmap_probe_begin(
                &raw mut empty_probe,
                ptr::null_mut(),
                ptr::null(),
                0
            ));
            assert_eq!(
                hew_hashmap_probe_step(ptr::null_mut()),
                hew_cabi::map::HewMapProbeStatus::Ready as i32
            );
            assert!(hew_hashmap_probe_left(ptr::null()).is_null());
            assert!(hew_hashmap_probe_right(ptr::null()).is_null());
            hew_hashmap_probe_submit_hash(ptr::null_mut(), 0);
            hew_hashmap_probe_submit_eq(ptr::null_mut(), false);
            assert!(!hew_hashmap_probe_contains(ptr::null_mut()));
            assert!(!hew_hashmap_probe_get_clone(
                ptr::null_mut(),
                ptr::null_mut()
            ));
            assert!(!hew_hashmap_probe_get_borrow(
                ptr::null_mut(),
                ptr::null_mut()
            ));
            assert!(!hew_hashmap_probe_remove_take(
                ptr::null_mut(),
                ptr::null_mut(),
                ptr::null_mut(),
                ptr::null_mut()
            ));
            status = 0;
            assert!(!hew_hashmap_probe_get_clone_checked(
                ptr::null_mut(),
                ptr::null_mut(),
                &raw mut status
            ));
            assert_eq!(status, hew_cabi::managed::UNDESCRIBED);
            assert_eq!(hew_hashmap_len_layout(ptr::null()), 0);
            hew_hashmap_clear_layout(ptr::null_mut());
            assert!(hew_hashmap_clear_release(ptr::null_mut()).is_null());
        });
    }

    #[test]
    fn same_capacity_tombstone_rehash_needs_no_extra_budget_and_updates_backing_identity() {
        // Initial 16-slot i64->i64 backing costs 16 * (8 + 8) = 256 bytes.
        // Zero headroom forces same-capacity tombstone rehash to reuse credit cleanly.
        let owner = ValueOwner::new(Some(256));
        with_value_owner(&Some(owner.clone()), || {
            // SAFETY: map, keys, and probes are owned by this test under `owner`.
            unsafe {
                let mut status = -1;
                let mut map = hew_hashmap_new_with_layout_checked(
                    &raw const hew_layout_key_i64,
                    &raw const hew_layout_val_i64,
                    &handle(&MAP),
                    &raw mut status,
                );
                assert_eq!(status, 0);
                assert_eq!(owner.live_bytes(), 256);

                for key in 0_i64..5 {
                    insert(&mut map, key);
                }
                let mut rehashed = false;
                for step in 0_i64..40 {
                    let mut probe = HewLayoutMapProbe::empty();
                    assert!(hew_hashmap_probe_begin(
                        &raw mut probe,
                        map,
                        (&raw const step).cast(),
                        0
                    ));
                    loop {
                        match hew_hashmap_probe_step(&raw mut probe) {
                            0 => break,
                            1 => {
                                let mut hash = 0;
                                let mut fault = ptr::null_mut();
                                assert_eq!(
                                    hew_layout_key_i64.hash_fn.unwrap()(
                                        hew_hashmap_probe_left(&raw const probe),
                                        &raw mut hash,
                                        &raw mut fault,
                                    ),
                                    0
                                );
                                hew_hashmap_probe_submit_hash(&raw mut probe, hash);
                            }
                            2 => {
                                let mut eq = false;
                                let mut fault = ptr::null_mut();
                                assert_eq!(
                                    hew_layout_key_i64.eq_fn.unwrap()(
                                        hew_hashmap_probe_left(&raw const probe),
                                        hew_hashmap_probe_right(&raw const probe),
                                        &raw mut eq,
                                        &raw mut fault,
                                    ),
                                    0
                                );
                                hew_hashmap_probe_submit_eq(&raw mut probe, eq);
                            }
                            other => panic!("unexpected probe status {other}"),
                        }
                    }
                    let mut out = 0_i64;
                    let mut release = ptr::null_mut();
                    let mut rm_status = -1;
                    assert!(hew_hashmap_probe_remove_take_checked(
                        &raw mut probe,
                        &raw mut map,
                        (&raw mut out).cast(),
                        &raw mut release,
                        &raw mut rm_status,
                    ));
                    assert_eq!(rm_status, 0);
                    assert_eq!(out, step);
                    crate::release_walker::hew_release_sync(release);

                    let prev_tombstones = (*map).tombstones;
                    insert(&mut map, step + 5);
                    if prev_tombstones > 1 && (*map).tombstones == 0 {
                        rehashed = true;
                    }
                    assert_eq!((*map).cap, LAYOUT_INIT_CAP);
                    assert_eq!((*map).len, 5);
                    assert_eq!(owner.live_bytes(), 256);
                }
                assert!(
                    rehashed,
                    "churn must trigger same-capacity tombstone rehash"
                );
                hew_hashmap_free_layout(map);
                assert_eq!(owner.live_bytes(), 0);
            }
        });
    }
}
