//! Drop-on-free contract: free drops every occupied K+V. Tombstoned slots
//! were already dropped at remove time and must not be dropped again.

#![expect(
    clippy::undocumented_unsafe_blocks,
    reason = "test harness — safety invariants are documented per-test"
)]
#![allow(
    clippy::cast_sign_loss,
    clippy::cast_possible_wrap,
    clippy::cast_possible_truncation,
    clippy::doc_markdown,
    clippy::items_after_statements,
    clippy::redundant_closure_for_method_calls,
    reason = "test harness conventions; see hashmap_layout_drop_overwrite.rs"
)]

#[path = "common/map_status.rs"]
mod map_status;

use std::ffi::c_void;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::Mutex;

use hew_cabi::map::{
    HewMapKeyEqThunk, HewMapKeyHashThunk, HewMapKeyLayout, HewValueDropThunk, HewValueLayout,
};
use hew_cabi::vec::HewTypeOwnershipKind;
use hew_runtime::hashmap::{
    hew_hashmap_free_layout, hew_hashmap_insert_layout, hew_hashmap_new_with_layout,
    hew_hashmap_remove_layout,
};

// Serialize tests within this binary — shared `extern "C"` thunk counters.
static TEST_MUTEX: Mutex<()> = Mutex::new(());

static K_DROP_COUNT: AtomicUsize = AtomicUsize::new(0);
static V_DROP_COUNT: AtomicUsize = AtomicUsize::new(0);

extern "C-unwind" fn k_drop_count(_blob: *mut c_void) {
    K_DROP_COUNT.fetch_add(1, Ordering::SeqCst);
}

extern "C-unwind" fn v_drop_count(_blob: *mut c_void) {
    V_DROP_COUNT.fetch_add(1, Ordering::SeqCst);
}

unsafe extern "C" fn hash_i64(
    key: *const c_void,
    out: *mut u64,
    fault_out: *mut *mut c_void,
) -> i32 {
    let value: u64 = {
        let v = unsafe { *key.cast::<i64>() };
        (v as u64).wrapping_mul(0x9E37_79B9_7F4A_7C15)
    };
    // SAFETY: the callback receives writable scalar and fault outputs.
    unsafe {
        out.write(value);
        fault_out.write(core::ptr::null_mut());
    }
    0
}

unsafe extern "C" fn eq_i64(
    lhs: *const c_void,
    rhs: *const c_void,
    out: *mut bool,
    fault_out: *mut *mut c_void,
) -> i32 {
    let value: i32 = {
        let l = unsafe { *lhs.cast::<i64>() };
        let r = unsafe { *rhs.cast::<i64>() };
        i32::from(l == r)
    };
    // SAFETY: the callback receives writable scalar and fault outputs.
    unsafe {
        out.write(value != 0);
        fault_out.write(core::ptr::null_mut());
    }
    0
}

fn make_descriptors() -> (HewMapKeyLayout, HewValueLayout) {
    let kl = HewMapKeyLayout {
        value: HewValueLayout {
            code_owner: core::ptr::null(),
            managed: core::ptr::null(),
            release_start: None,
            size: size_of::<i64>(),
            align: align_of::<i64>(),
            ownership_kind: HewTypeOwnershipKind::LayoutManaged,
            release_flags: 0,
            clone_fn: None,
            drop_fn: Some(k_drop_count as HewValueDropThunk),
        },
        hash_fn: Some(hash_i64 as HewMapKeyHashThunk),
        eq_fn: Some(eq_i64 as HewMapKeyEqThunk),
    };
    let vl = HewValueLayout {
        code_owner: core::ptr::null(),
        managed: core::ptr::null(),
        release_start: None,
        size: size_of::<i64>(),
        align: align_of::<i64>(),
        ownership_kind: HewTypeOwnershipKind::LayoutManaged,
        release_flags: 0,
        drop_fn: Some(v_drop_count as HewValueDropThunk),
        clone_fn: None,
    };
    (kl, vl)
}

#[test]
fn free_drops_every_occupied_kv_exactly_once() {
    let _g = TEST_MUTEX.lock().unwrap_or_else(|p| p.into_inner());
    K_DROP_COUNT.store(0, Ordering::SeqCst);
    V_DROP_COUNT.store(0, Ordering::SeqCst);

    let (kl, vl) = make_descriptors();
    const N: i64 = 10;
    unsafe {
        let mut m = hew_hashmap_new_with_layout(&raw const kl, &raw const vl);
        for i in 0..N {
            let v = i.wrapping_mul(2);
            map_status::success(|result_out, fault_out| {
                hew_hashmap_insert_layout(
                    &raw mut m,
                    (&raw const i).cast::<c_void>(),
                    (&raw const v).cast::<c_void>(),
                    result_out,
                    fault_out,
                )
            });
        }
        assert_eq!(K_DROP_COUNT.load(Ordering::SeqCst), 0);
        assert_eq!(V_DROP_COUNT.load(Ordering::SeqCst), 0);
        hew_hashmap_free_layout(m);
    }
    assert_eq!(K_DROP_COUNT.load(Ordering::SeqCst), N as usize);
    assert_eq!(V_DROP_COUNT.load(Ordering::SeqCst), N as usize);
}

#[test]
fn free_skips_tombstoned_slots() {
    let _g = TEST_MUTEX.lock().unwrap_or_else(|p| p.into_inner());
    K_DROP_COUNT.store(0, Ordering::SeqCst);
    V_DROP_COUNT.store(0, Ordering::SeqCst);

    let (kl, vl) = make_descriptors();
    const N: i64 = 8;
    const REMOVED: i64 = 3; // remove 3 of the 8 entries
    unsafe {
        let mut m = hew_hashmap_new_with_layout(&raw const kl, &raw const vl);
        for i in 0..N {
            let v = i.wrapping_mul(2);
            map_status::success(|result_out, fault_out| {
                hew_hashmap_insert_layout(
                    &raw mut m,
                    (&raw const i).cast::<c_void>(),
                    (&raw const v).cast::<c_void>(),
                    result_out,
                    fault_out,
                )
            });
        }
        // Remove some entries: each removal increments {K,V} drop counters
        // by 1 (verified by the dedicated remove test). After all removals
        // the K/V counters should equal REMOVED.
        for i in 0..REMOVED {
            let removed = map_status::success(|result_out, fault_out| {
                hew_hashmap_remove_layout(
                    &raw mut m,
                    (&raw const i).cast::<c_void>(),
                    result_out,
                    fault_out,
                )
            });
            assert!(removed);
        }
        assert_eq!(K_DROP_COUNT.load(Ordering::SeqCst), REMOVED as usize);
        assert_eq!(V_DROP_COUNT.load(Ordering::SeqCst), REMOVED as usize);

        // Free: drops the (N - REMOVED) still-occupied entries. Tombstoned
        // slots must not be re-dropped (invariant 4).
        hew_hashmap_free_layout(m);
    }
    let expected = N as usize;
    assert_eq!(
        K_DROP_COUNT.load(Ordering::SeqCst),
        expected,
        "REMOVED at remove-time + (N-REMOVED) at free-time == N total; no tombstone re-drop",
    );
    assert_eq!(V_DROP_COUNT.load(Ordering::SeqCst), expected);
}

#[test]
fn free_plain_descriptor_invokes_no_drops() {
    let _g = TEST_MUTEX.lock().unwrap_or_else(|p| p.into_inner());
    // Plain ownership + drop_fn=None: the per-slot drop loop is the
    // expected fast-path skip (validated indirectly by `hashmap_run_pass.hew`
    // exiting 0; here we add an explicit counter baseline).
    K_DROP_COUNT.store(0, Ordering::SeqCst);
    V_DROP_COUNT.store(0, Ordering::SeqCst);
    let kl = HewMapKeyLayout {
        value: HewValueLayout {
            code_owner: core::ptr::null(),
            managed: core::ptr::null(),
            release_start: None,
            size: size_of::<i64>(),
            align: align_of::<i64>(),
            ownership_kind: HewTypeOwnershipKind::Plain,
            release_flags: 0,
            clone_fn: None,
            drop_fn: None,
        },
        hash_fn: Some(hash_i64 as HewMapKeyHashThunk),
        eq_fn: Some(eq_i64 as HewMapKeyEqThunk),
    };
    let vl = HewValueLayout {
        code_owner: core::ptr::null(),
        managed: core::ptr::null(),
        release_start: None,
        size: size_of::<i64>(),
        align: align_of::<i64>(),
        ownership_kind: HewTypeOwnershipKind::Plain,
        release_flags: 0,
        drop_fn: None,
        clone_fn: None,
    };
    unsafe {
        let mut m = hew_hashmap_new_with_layout(&raw const kl, &raw const vl);
        for i in 0..4i64 {
            let v = i;
            map_status::success(|result_out, fault_out| {
                hew_hashmap_insert_layout(
                    &raw mut m,
                    (&raw const i).cast::<c_void>(),
                    (&raw const v).cast::<c_void>(),
                    result_out,
                    fault_out,
                )
            });
        }
        hew_hashmap_free_layout(m);
    }
    assert_eq!(K_DROP_COUNT.load(Ordering::SeqCst), 0);
    assert_eq!(V_DROP_COUNT.load(Ordering::SeqCst), 0);
}
