//! One isolated process keeps unrelated allocations out of the hot counters.
#[path = "common/map_status.rs"]
mod map_status;

use hew_cabi::string::{string_from_str, string_release, HewString, STRING_DEBUG_REFCOUNT_OFFSET};
use hew_runtime::{
    hashmap::*,
    hashset::*,
    layout_intrinsics::{hew_layout_key_i64, hew_layout_val_i64},
    observe,
    rc::*,
    vec::*,
};
use std::{
    ffi::c_void,
    ptr,
    sync::atomic::{AtomicU32, AtomicUsize, Ordering},
};

static KEY_CLONES: AtomicUsize = AtomicUsize::new(0);

unsafe extern "C" fn count_key(_: *const c_void, _: *mut c_void) -> i32 {
    KEY_CLONES.fetch_add(1, Ordering::Relaxed);
    0
}

unsafe extern "C" fn retain_rc(src: *const c_void, _: *mut c_void) -> i32 {
    // SAFETY: the descriptor supplies an initialized Rc handle.
    unsafe { hew_rc_clone(src.cast::<*mut u8>().read()) };
    0
}

unsafe extern "C-unwind" fn release_rc(slot: *mut c_void) {
    // SAFETY: the descriptor supplies one live owner.
    unsafe { hew_rc_drop(slot.cast::<*mut u8>().read()) };
}

#[derive(Default, Debug, PartialEq)]
struct CopyCost {
    plain_allocations: u64,
    vector_rc_retains: u64,
    map_rc_retains: u64,
    copied_keys: usize,
    captured_string_retains: u32,
}

fn check_copy(
    counters: observe::HotCounterSnapshot,
    capture_start: observe::HotCounterSnapshot,
    copied: observe::HotCounterSnapshot,
) {
    assert_eq!(
        copied.collection_retains_total - capture_start.collection_retains_total,
        1
    );
    assert_eq!(
        copied.collection_retains_total - counters.collection_retains_total,
        22
    );
    assert_eq!(
        copied.collection_detaches_total,
        counters.collection_detaches_total
    );
    assert_eq!(
        copied.collection_traversed_slots_total,
        counters.collection_traversed_slots_total
    );
    assert_eq!(
        copied.collection_copied_elements_total,
        counters.collection_copied_elements_total
    );
    assert_eq!(
        copied.collection_copied_bytes_total,
        counters.collection_copied_bytes_total
    );
}

unsafe fn check_first_write(
    vector: &mut *mut HewVec,
    map: &mut *mut HewLayoutHashMap,
    rc: *mut u8,
    n: i64,
    copied: observe::HotCounterSnapshot,
) {
    // SAFETY: caller holds an alias of each backing. These inputs match
    // the live descriptors and the mutators replace only the test's owners.
    unsafe {
        let vector_copy = *vector;
        let map_copy = *map;
        // Each first write detaches exactly one level. A second write to
        // the private backing should preserve that allocation.
        hew_vec_push_owned(vector, (&raw const rc).cast());
        let private = *vector;
        hew_vec_push_owned(vector, (&raw const rc).cast());
        assert_eq!(*vector, private);
        assert_ne!(*vector, vector_copy);
        assert_eq!(hew_vec_len(vector_copy), n);
        assert_eq!(hew_rc_strong_count(rc), u64::try_from(3 * n + 3).unwrap());
        assert!(map_status::success(|out, fault| {
            hew_hashmap_insert_clone_layout(
                map,
                (&raw const n).cast(),
                (&raw const rc).cast(),
                out,
                fault,
            )
        }));
        assert_ne!(*map, map_copy);
        assert_eq!(hew_hashmap_len_layout(map_copy), n);
        assert_eq!(hew_rc_strong_count(rc), u64::try_from(4 * n + 4).unwrap());
        let detached = observe::hot_counters_snapshot();
        assert_eq!(
            detached.collection_detaches_total - copied.collection_detaches_total,
            2
        );
        assert_eq!(
            detached.collection_copied_elements_total - copied.collection_copied_elements_total,
            u64::try_from(2 * n).unwrap()
        );
        assert_eq!(
            detached.collection_copied_bytes_total - copied.collection_copied_bytes_total,
            u64::try_from(n).unwrap() * (8 + 2 * size_of::<*mut u8>() as u64)
        );
    }
}

unsafe fn consume_cursors(
    map_cursor: *mut HewLayoutHashMapIter,
    set_cursor: *mut HewLayoutHashSetIter,
    n: i64,
    rc: *mut u8,
) {
    // SAFETY: caller transfers live cursors for the i64-keyed snapshots.
    unsafe {
        // Both C cursors retain their snapshot after the original owners drop.
        let mut key = ptr::null();
        let mut value = ptr::null();
        for _ in 0..n {
            assert!(hew_hashmap_iter_next_layout(
                map_cursor,
                &raw mut key,
                &raw mut value
            ));
            assert_eq!(value.cast::<*mut u8>().read(), rc);
            assert!(hew_hashset_iter_next_layout(set_cursor, &raw mut key));
        }
        assert!(!hew_hashmap_iter_next_layout(
            map_cursor,
            &raw mut key,
            &raw mut value
        ));
        assert!(!hew_hashset_iter_next_layout(set_cursor, &raw mut key));
        hew_hashmap_iter_free_layout(map_cursor);
        hew_hashset_iter_free_layout(set_cursor);
    }
}

#[expect(
    clippy::cast_ptr_alignment,
    reason = "the published debug offset names an aligned atomic string header field"
)]
unsafe fn string_owners(string: *const HewString) -> u32 {
    // SAFETY: the caller pins this string through the atomic observation.
    unsafe {
        (*string
            .cast::<u8>()
            .add(STRING_DEBUG_REFCOUNT_OFFSET)
            .cast::<AtomicU32>())
        .load(Ordering::Relaxed)
    }
}

unsafe fn check_discard(
    vector: *mut HewVec,
    map: *mut HewLayoutHashMap,
    set: *mut HewLayoutHashSet,
    rc: *mut u8,
) {
    // SAFETY: each temporary owns one alias of a populated collection.
    unsafe {
        let mut cleared = hew_vec_clone_owned(vector);
        let mut prefix = hew_vec_clone_owned(vector);
        let mut table = hew_hashmap_clone_layout(map);
        let mut members = hew_hashset_clone_layout(set);
        let owners = hew_rc_strong_count(rc);
        let keys = KEY_CLONES.load(Ordering::Relaxed);
        let before = observe::hot_counters_snapshot();
        hew_vec_clear(&raw mut cleared);
        hew_hashmap_clear_layout(&raw mut table);
        hew_hashset_clear_layout(&raw mut members);
        let empty = observe::hot_counters_snapshot();
        assert_eq!(
            empty.collection_copied_elements_total,
            before.collection_copied_elements_total
        );
        assert_eq!(
            empty.collection_traversed_slots_total,
            before.collection_traversed_slots_total
        );
        assert_eq!(KEY_CLONES.load(Ordering::Relaxed), keys);
        assert_eq!((*cleared).cap, 0);
        assert_eq!(hew_hashmap_len_layout(table), 0);
        assert_eq!(hew_hashset_len_layout(members), 0);
        assert_eq!(hew_rc_strong_count(rc), owners);
        hew_runtime::release_walker::hew_release_sync(hew_vec_truncate_release(&raw mut prefix, 2));
        let truncated = observe::hot_counters_snapshot();
        assert_eq!(
            truncated.collection_copied_elements_total - empty.collection_copied_elements_total,
            2
        );
        assert_eq!(
            truncated.collection_traversed_slots_total - empty.collection_traversed_slots_total,
            2
        );
        assert_eq!(hew_rc_strong_count(rc), owners + 2);
        assert_eq!(((*prefix).len, (*prefix).cap), (2, 2));
        hew_vec_free_owned(prefix);
        hew_vec_free_owned(cleared);
        hew_hashmap_free_layout(table);
        hew_hashset_free_layout(members);
        assert_eq!(hew_rc_strong_count(rc), owners);
    }
}

fn cost(n: i64) -> CopyCost {
    let rc_layout = HewValueLayout {
        size: size_of::<*mut u8>(),
        align: align_of::<*mut u8>(),
        ownership_kind: HewTypeOwnershipKind::LayoutManaged,
        release_flags: 0,
        clone_fn: Some(retain_rc),
        drop_fn: Some(release_rc),
        ..hew_layout_val_i64
    };
    let mut key_layout = hew_layout_key_i64;
    key_layout.value.clone_fn = Some(count_key);
    // SAFETY: the layouts match all supplied slots. The test keeps the sources
    // and snapshots alive across measurement and releases every owner once.
    unsafe {
        let mut plain = hew_vec_new_i64();
        let mut vector = hew_vec_new_with_elem_layout(&raw const rc_layout);
        let mut strings = hew_vec_new_str();
        let mut map = hew_hashmap_new_with_layout(&raw const key_layout, &raw const rc_layout);
        let mut set = hew_hashset_new_with_layout(&raw const key_layout);
        let rc = hew_rc_new(
            (&raw const n).cast(),
            &raw const hew_layout_val_i64,
            ptr::null(),
            ptr::null(),
        );
        let string = string_from_str("captured");
        for i in 0..n {
            hew_vec_push_i64(&raw mut plain, i);
            hew_vec_push_owned(&raw mut vector, (&raw const rc).cast());
            hew_vec_push_str(&raw mut strings, string);
            assert!(map_status::success(|out, fault| {
                hew_hashmap_insert_clone_layout(
                    &raw mut map,
                    (&raw const i).cast(),
                    (&raw const rc).cast(),
                    out,
                    fault,
                )
            }));
            assert!(map_status::success(|out, fault| hew_hashset_insert_layout(
                &raw mut set,
                (&raw const i).cast(),
                out,
                fault
            )));
        }
        check_discard(vector, map, set, rc);
        let mut plain_copies = [ptr::null_mut(); 16];
        let counters = observe::hot_counters_snapshot();
        let before = counters.heap_allocations_total;
        for copy in &mut plain_copies {
            *copy = hew_vec_clone_owned(plain);
        }
        let plain_allocations = observe::hot_counters_snapshot().heap_allocations_total - before;
        let before = hew_rc_strong_count(rc);
        assert_eq!(before, u64::try_from(2 * n + 1).unwrap());
        let vector_copy = hew_vec_clone_owned(vector);
        let after = hew_rc_strong_count(rc);
        let vector_rc_retains = after - before;
        KEY_CLONES.store(0, Ordering::Relaxed);
        let map_copy = hew_hashmap_clone_layout(map);
        let map_rc_retains = hew_rc_strong_count(rc) - after;
        let set_copy = hew_hashset_clone_layout(set);
        let map_cursor = hew_hashmap_iter_new_layout(map);
        let set_cursor = hew_hashset_iter_new_layout(set);
        let copied_keys = KEY_CLONES.load(Ordering::Relaxed);
        let before = string_owners(string);
        let capture_start = observe::hot_counters_snapshot();
        let capture = hew_vec_clone_owned(strings);
        let captured_string_retains = string_owners(string) - before;
        let copied = observe::hot_counters_snapshot();
        check_copy(counters, capture_start, copied);
        check_first_write(&mut vector, &mut map, rc, n, copied);
        for copy in plain_copies {
            hew_vec_free_owned(copy);
        }
        hew_vec_free_owned(plain);
        hew_vec_free_owned(vector_copy);
        hew_vec_free_owned(vector);
        hew_vec_free_owned(capture);
        hew_vec_free_owned(strings);
        string_release(string);
        hew_hashmap_free_layout(map_copy);
        hew_hashmap_free_layout(map);
        hew_hashset_free_layout(set_copy);
        hew_hashset_free_layout(set);
        consume_cursors(map_cursor, set_cursor, n, rc);
        assert_eq!(hew_rc_strong_count(rc), 1);
        hew_rc_drop(rc);
        CopyCost {
            plain_allocations,
            vector_rc_retains,
            map_rc_retains,
            copied_keys,
            captured_string_retains,
        }
    }
}

#[test]
fn snapshots_at_n_and_four_n() {
    observe::set_hot_tier_enabled(true);
    let actual = [cost(16), cost(64)];
    assert_eq!(actual, [CopyCost::default(), CopyCost::default()]);
    string_cost(64);
    string_cost(256);
}

/// Both operations contribute to the same counter, so an accidental return
/// to fresh concatenation cannot make the end-to-end budget read zero.
fn string_cost(n: u64) {
    use hew_runtime::string::{hew_string_append_checked, hew_string_concat};

    let suffix = string_from_str("é");
    let mut value = ptr::null_mut();
    let before = observe::hot_counters_snapshot().string_copied_bytes_total;
    // SAFETY: every successful append transfers the sole receiver. Concat
    // borrows both inputs and each remaining owner is released once.
    unsafe {
        for _ in 0..n {
            let mut status = -1;
            value = hew_string_append_checked(value, suffix, &raw mut status);
            assert_eq!(status, 0);
        }
        let appended = observe::hot_counters_snapshot().string_copied_bytes_total;
        assert!((2 * n..=6 * n).contains(&(appended - before)));
        let joined = hew_string_concat(value, suffix);
        let after = observe::hot_counters_snapshot().string_copied_bytes_total;
        assert_eq!(after - appended, 2 * (n + 1));
        string_release(joined);
        string_release(value);
        string_release(suffix);
    }
}
