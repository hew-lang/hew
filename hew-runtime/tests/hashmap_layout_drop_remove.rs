//! Drop-on-remove contract: remove uses the borrowed K to find the slot and
//! drops the stored K+V. The caller's lookup K is untouched.

#![expect(
    clippy::undocumented_unsafe_blocks,
    reason = "test harness — safety invariants are documented per-test"
)]
#![allow(
    clippy::cast_sign_loss,
    clippy::cast_possible_wrap,
    clippy::doc_markdown,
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

/// Releases in place, as compiled Hew marks ordinary values.
const DIRECT: u8 = HewValueLayout::DIRECT_DROP;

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

#[test]
fn remove_drops_stored_k_and_v_exactly_once_each() {
    let _g = TEST_MUTEX.lock().unwrap_or_else(|p| p.into_inner());
    for (key_flags, value_flags) in [(0, 0), (DIRECT, 0), (0, DIRECT), (DIRECT, DIRECT)] {
        K_DROP_COUNT.store(0, Ordering::SeqCst);
        V_DROP_COUNT.store(0, Ordering::SeqCst);

        let kl = HewMapKeyLayout {
            value: HewValueLayout {
                code_owner: core::ptr::null(),
                managed: core::ptr::null(),
                release_start: None,
                size: size_of::<i64>(),
                align: align_of::<i64>(),
                ownership_kind: HewTypeOwnershipKind::LayoutManaged,
                release_flags: key_flags,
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
            release_flags: value_flags,
            drop_fn: Some(v_drop_count as HewValueDropThunk),
            clone_fn: None,
        };

        unsafe {
            let mut m = hew_hashmap_new_with_layout(&raw const kl, &raw const vl);
            let key: i64 = 42;
            let v: i64 = 100;
            map_status::success(|result_out, fault_out| {
                hew_hashmap_insert_layout(
                    &raw mut m,
                    (&raw const key).cast::<c_void>(),
                    (&raw const v).cast::<c_void>(),
                    result_out,
                    fault_out,
                )
            });
            assert_eq!(K_DROP_COUNT.load(Ordering::SeqCst), 0);
            assert_eq!(V_DROP_COUNT.load(Ordering::SeqCst), 0);

            // Caller's lookup-K (borrowed) — kernel must not drop this.
            let lookup_key: i64 = 42;
            let removed = map_status::success(|result_out, fault_out| {
                hew_hashmap_remove_layout(
                    &raw mut m,
                    (&raw const lookup_key).cast::<c_void>(),
                    result_out,
                    fault_out,
                )
            });
            assert!(removed);
            assert_eq!(
                K_DROP_COUNT.load(Ordering::SeqCst),
                1,
                "stored K dropped exactly once at remove",
            );
            assert_eq!(
                V_DROP_COUNT.load(Ordering::SeqCst),
                1,
                "stored V dropped exactly once at remove",
            );

            // Tombstoned slot must not be re-dropped at free.
            hew_hashmap_free_layout(m);
            assert_eq!(K_DROP_COUNT.load(Ordering::SeqCst), 1);
            assert_eq!(V_DROP_COUNT.load(Ordering::SeqCst), 1);
        }
    }
}

#[test]
fn remove_missing_key_invokes_no_drops() {
    let _g = TEST_MUTEX.lock().unwrap_or_else(|p| p.into_inner());
    K_DROP_COUNT.store(0, Ordering::SeqCst);
    V_DROP_COUNT.store(0, Ordering::SeqCst);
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
    unsafe {
        let mut m = hew_hashmap_new_with_layout(&raw const kl, &raw const vl);
        let absent: i64 = 999;
        let removed = map_status::success(|result_out, fault_out| {
            hew_hashmap_remove_layout(
                &raw mut m,
                (&raw const absent).cast::<c_void>(),
                result_out,
                fault_out,
            )
        });
        assert!(!removed);
        assert_eq!(K_DROP_COUNT.load(Ordering::SeqCst), 0);
        assert_eq!(V_DROP_COUNT.load(Ordering::SeqCst), 0);
        hew_hashmap_free_layout(m);
    }
}
