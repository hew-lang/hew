//! FFI boundary integration tests for the layout-backed `HewLayoutHashMap`
//! C ABI.
//!
//! Each test drives the runtime through the same `#[no_mangle] extern "C"`
//! entry points codegen emits. Synthetic key/value layouts and
//! hash/eq thunks stand in for codegen-synthesized identity.

#![expect(
    clippy::undocumented_unsafe_blocks,
    reason = "FFI test harness — safety invariants are documented per-test"
)]
#![allow(
    clippy::cast_possible_truncation,
    clippy::cast_possible_wrap,
    clippy::cast_ptr_alignment,
    clippy::cast_sign_loss,
    reason = "tests deliberately cast between pointer + integer for byte blobs"
)]

#[path = "common/map_status.rs"]
mod map_status;

use std::ffi::c_void;
use std::ptr;

use hew_cabi::map::{HewMapKeyEqThunk, HewMapKeyHashThunk, HewMapKeyLayout, HewValueLayout};
use hew_cabi::vec::HewTypeOwnershipKind;
use hew_runtime::hashmap::{
    hew_hashmap_contains_key_layout, hew_hashmap_free_layout, hew_hashmap_get_layout,
    hew_hashmap_insert_layout, hew_hashmap_len_layout, hew_hashmap_new_with_layout,
    hew_hashmap_remove_layout, validate_and_compute_slot_layout, validate_key_layout,
    validate_op_inputs, validate_op_map, validate_val_layout, HewLayoutHashMap,
};

// ---------------------------------------------------------------------------
// Synthetic thunks (i64 key)
// ---------------------------------------------------------------------------

unsafe extern "C" fn hash_i64(
    key: *const c_void,
    out: *mut u64,
    fault_out: *mut *mut c_void,
) -> i32 {
    let value: u64 = {
        // Simple mix; never read padding (the blob is exactly 8 bytes).
        // SAFETY: the runtime guarantees key points to an i64-sized blob.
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
        // SAFETY: caller guarantees both pointers are i64-sized blobs.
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

unsafe extern "C" fn hash_i32(
    key: *const c_void,
    out: *mut u64,
    fault_out: *mut *mut c_void,
) -> i32 {
    let value: u64 = {
        // SAFETY: blob is i32-sized.
        let v = unsafe { *key.cast::<i32>() };
        u64::from(v as u32).wrapping_mul(0x9E37_79B9_7F4A_7C15)
    };
    // SAFETY: the callback receives writable scalar and fault outputs.
    unsafe {
        out.write(value);
        fault_out.write(core::ptr::null_mut());
    }
    0
}

unsafe extern "C" fn eq_i32(
    lhs: *const c_void,
    rhs: *const c_void,
    out: *mut bool,
    fault_out: *mut *mut c_void,
) -> i32 {
    let value: i32 = {
        // SAFETY: both blobs are i32-sized.
        let l = unsafe { *lhs.cast::<i32>() };
        let r = unsafe { *rhs.cast::<i32>() };
        i32::from(l == r)
    };
    // SAFETY: the callback receives writable scalar and fault outputs.
    unsafe {
        out.write(value != 0);
        fault_out.write(core::ptr::null_mut());
    }
    0
}

// ---------------------------------------------------------------------------
// Layout descriptor builders
// ---------------------------------------------------------------------------

fn key_layout_i64() -> HewMapKeyLayout {
    HewMapKeyLayout {
        value: HewValueLayout {
            code_owner: core::ptr::null(),
            managed: core::ptr::null(),
            release_start: None,
            size: 8,
            align: 8,
            ownership_kind: HewTypeOwnershipKind::Plain,
            release_flags: 0,
            clone_fn: None,
            drop_fn: None,
        },
        hash_fn: Some(hash_i64 as HewMapKeyHashThunk),
        eq_fn: Some(eq_i64 as HewMapKeyEqThunk),
    }
}

fn key_layout_i32() -> HewMapKeyLayout {
    HewMapKeyLayout {
        value: HewValueLayout {
            code_owner: core::ptr::null(),
            managed: core::ptr::null(),
            release_start: None,
            size: 4,
            align: 4,
            ownership_kind: HewTypeOwnershipKind::Plain,
            release_flags: 0,
            clone_fn: None,
            drop_fn: None,
        },
        hash_fn: Some(hash_i32 as HewMapKeyHashThunk),
        eq_fn: Some(eq_i32 as HewMapKeyEqThunk),
    }
}

fn val_layout(size: usize, align: usize) -> HewValueLayout {
    HewValueLayout {
        code_owner: core::ptr::null(),
        managed: core::ptr::null(),
        release_start: None,
        size,
        align,
        ownership_kind: HewTypeOwnershipKind::Plain,
        release_flags: 0,
        drop_fn: None,
        clone_fn: None,
    }
}

#[test]
fn layout_hashmap_staged_callbacks_preserve_contents_across_abandonment() {
    use hew_cabi::map::HewMapProbeStatus;
    use hew_runtime::hashmap::{
        hew_hashmap_probe_begin, hew_hashmap_probe_free, hew_hashmap_probe_get_clone,
        hew_hashmap_probe_insert_take, hew_hashmap_probe_left, hew_hashmap_probe_remove_take,
        hew_hashmap_probe_right, hew_hashmap_probe_step, hew_hashmap_probe_submit_eq,
        hew_hashmap_probe_submit_hash, HewLayoutMapProbe,
    };

    // Deliberately collide every key, and supply results outside the runtime
    // callback ABI, as a resumed compiler continuation does.
    unsafe fn finish(probe: *mut HewLayoutMapProbe) {
        loop {
            match unsafe { hew_hashmap_probe_step(probe) } {
                value if value == HewMapProbeStatus::Ready as i32 => return,
                value if value == HewMapProbeStatus::NeedHash as i32 => unsafe {
                    hew_hashmap_probe_submit_hash(probe, 0);
                },
                value if value == HewMapProbeStatus::NeedEq as i32 => unsafe {
                    let left = *hew_hashmap_probe_left(probe).cast::<i64>();
                    let right = *hew_hashmap_probe_right(probe).cast::<i64>();
                    hew_hashmap_probe_submit_eq(probe, left == right);
                },
                value => panic!("unexpected probe request {value}"),
            }
        }
    }

    let mut key_layout = key_layout_i64();
    key_layout.hash_fn = None;
    key_layout.eq_fn = None;
    let value_layout = val_layout(8, 8);
    // Each pending request keeps its map and stack query alive. Commit takes
    // plain copied values, and map free is the sole collection storage owner.
    unsafe {
        let mut map = hew_hashmap_new_with_layout(&raw const key_layout, &raw const value_layout);
        for key in 0_i64..40 {
            let value = key * 7;
            let mut abandoned = HewLayoutMapProbe::empty();
            assert!(hew_hashmap_probe_begin(
                &raw mut abandoned,
                map,
                (&raw const key).cast(),
                1
            ));
            assert_eq!(
                hew_hashmap_probe_step(&raw mut abandoned),
                HewMapProbeStatus::NeedHash as i32
            );
            hew_hashmap_probe_submit_hash(&raw mut abandoned, 0);
            // Abandon at hash completion, including while a resize is staged.
            hew_hashmap_probe_free(&raw mut abandoned);
            assert_eq!(hew_hashmap_len_layout(map), key);

            let mut probe = HewLayoutMapProbe::empty();
            assert!(hew_hashmap_probe_begin(
                &raw mut probe,
                map,
                (&raw const key).cast(),
                1
            ));
            finish(&raw mut probe);
            let mut release = std::ptr::null_mut();
            assert!(hew_hashmap_probe_insert_take(
                &raw mut probe,
                &raw mut map,
                (&raw const value).cast(),
                &raw mut release
            ));
            hew_runtime::release_walker::hew_release_sync(release);
        }
        for key in 0_i64..40 {
            let mut probe = HewLayoutMapProbe::empty();
            assert!(hew_hashmap_probe_begin(
                &raw mut probe,
                map,
                (&raw const key).cast(),
                0
            ));
            finish(&raw mut probe);
            let mut value = -1_i64;
            assert!(hew_hashmap_probe_get_clone(
                &raw mut probe,
                (&raw mut value).cast()
            ));
            assert_eq!(value, key * 7);
        }
        let key = 5_i64;
        let mut probe = HewLayoutMapProbe::empty();
        assert!(hew_hashmap_probe_begin(
            &raw mut probe,
            map,
            (&raw const key).cast(),
            0
        ));
        finish(&raw mut probe);
        let mut value = -1_i64;
        let mut release = std::ptr::null_mut();
        assert!(hew_hashmap_probe_remove_take(
            &raw mut probe,
            &raw mut map,
            (&raw mut value).cast(),
            &raw mut release
        ));
        hew_runtime::release_walker::hew_release_sync(release);
        assert_eq!(value, 35);
        assert_eq!(hew_hashmap_len_layout(map), 39);
        hew_hashmap_free_layout(map);
    }
}

#[cfg(not(target_arch = "wasm32"))]
mod histories {
    use super::*;
    use hew_runtime::hashset::{
        hew_hashset_contains_layout, hew_hashset_free_layout, hew_hashset_insert_layout,
        hew_hashset_len_layout, hew_hashset_new_with_layout, hew_hashset_remove_layout,
        HewLayoutHashSet,
    };
    use map_status::success;
    use proptest::prelude::*;
    use std::collections::{HashMap, HashSet};

    #[repr(align(32))]
    struct Blob([u8; 32]);

    unsafe extern "C" fn hash<const N: usize>(
        key: *const c_void,
        out: *mut u64,
        fault: *mut *mut c_void,
    ) -> i32 {
        // Deliberately collide keys, including the single zero-sized identity.
        unsafe {
            let bytes = &*key.cast::<[u8; N]>();
            out.write(u64::from(bytes.first().copied().unwrap_or(0) & 7));
            fault.write(ptr::null_mut());
        }
        0
    }

    unsafe extern "C" fn eq<const N: usize>(
        lhs: *const c_void,
        rhs: *const c_void,
        out: *mut bool,
        fault: *mut *mut c_void,
    ) -> i32 {
        unsafe {
            out.write(*lhs.cast::<[u8; N]>() == *rhs.cast::<[u8; N]>());
            fault.write(ptr::null_mut());
        }
        0
    }

    struct Tables {
        map: *mut HewLayoutHashMap,
        set: *mut HewLayoutHashSet,
        value: HewValueLayout,
    }

    impl Drop for Tables {
        fn drop(&mut self) {
            // SAFETY: each table owns the handle returned by its constructor.
            unsafe {
                hew_hashset_free_layout(self.set);
                hew_hashmap_free_layout(self.map);
            }
        }
    }

    impl Tables {
        fn check(&self, blob: &Blob, expected: Option<&[u8]>, in_set: bool) {
            // SAFETY: these handles own the generated descriptors and remain live.
            unsafe {
                let k = blob.0.as_ptr().cast();
                assert_eq!(
                    success(|r, f| hew_hashset_contains_layout(self.set, k, r, f)),
                    in_set,
                    "set membership for {:?}",
                    blob.0
                );
                assert_eq!(
                    success(|r, f| hew_hashmap_contains_key_layout(self.map, k, r, f)),
                    expected.is_some()
                );
                let got = success(|r, f| hew_hashmap_get_layout(self.map, k, r, f));
                if let Some(bytes) = expected {
                    assert!(!got.is_null());
                    assert!(got.addr().is_multiple_of(self.value.align));
                    assert_eq!(
                        std::slice::from_raw_parts(got.cast::<u8>(), self.value.size),
                        bytes
                    );
                } else {
                    assert!(got.is_null());
                }
            }
        }
    }

    fn exercise<const N: usize>(
        key_align: usize,
        value: HewValueLayout,
        volume: u8,
        edits: &[(bool, u8, [u8; 32])],
    ) {
        let key = HewMapKeyLayout {
            value: val_layout(N, key_align),
            hash_fn: Some(hash::<N>),
            eq_fn: Some(eq::<N>),
        };
        let mut expected_map = HashMap::new();
        let mut expected_set = HashSet::new();
        // Vary the last byte independently so that equal prefixes occur.
        let keys: Vec<_> = (0..=volume)
            .map(|i| {
                let mut bytes = [i / 4; 32];
                if let Some(last) = bytes[..N].last_mut() {
                    *last = i;
                }
                Blob(bytes)
            })
            .collect();

        // The fixed-size buffers meet every generated size and alignment.
        // A borrowed value is read before either handle is mutated again.
        unsafe {
            let mut map = hew_hashmap_new_with_layout(&raw const key, &raw const value);
            let mut set = hew_hashset_new_with_layout(&raw const key);
            let tables = Tables { map, set, value };
            assert!(!map.is_null() && !set.is_null());
            assert_eq!(hew_hashmap_len_layout(map), 0);
            assert_eq!(hew_hashset_len_layout(set), 0);

            let inserts = (0..volume).map(|i| (true, i, [i; 32]));
            for (insert, index, bytes) in inserts.chain(edits.iter().copied()) {
                let blob = &keys[usize::from(index) % keys.len()];
                let identity = &blob.0[..N];
                let k = blob.0.as_ptr().cast();
                if insert {
                    let val = Blob(bytes);
                    let added = success(|r, f| {
                        hew_hashmap_insert_layout(&raw mut map, k, val.0.as_ptr().cast(), r, f)
                    });
                    assert_eq!(added, expected_map.insert(identity, bytes).is_none());
                    let added = success(|r, f| hew_hashset_insert_layout(&raw mut set, k, r, f));
                    assert_eq!(added, expected_set.insert(identity));
                } else {
                    let removed = success(|r, f| hew_hashmap_remove_layout(&raw mut map, k, r, f));
                    assert_eq!(removed, expected_map.remove(identity).is_some());
                    let removed = success(|r, f| hew_hashset_remove_layout(&raw mut set, k, r, f));
                    assert_eq!(removed, expected_set.remove(identity));
                }
                assert_eq!(hew_hashmap_len_layout(map), expected_map.len() as i64);
                assert_eq!(hew_hashset_len_layout(set), expected_set.len() as i64);
                tables.check(
                    blob,
                    expected_map.get(identity).map(|b| &b[..value.size]),
                    expected_set.contains(identity),
                );
            }
            for blob in &keys {
                let identity = &blob.0[..N];
                tables.check(
                    blob,
                    expected_map.get(identity).map(|b| &b[..value.size]),
                    expected_set.contains(identity),
                );
            }
        }
    }

    proptest! {
        #![proptest_config(ProptestConfig::with_cases(64))]

        #[test]
        fn layout_map_and_set_match_std_through_resize(
            size in prop::sample::select(vec![0, 1, 4, 8, 16, 31]),
            key_shift in 0..=5_u32, value_shift in 0..=5_u32, value_size in prop_oneof![Just(0), 1..=32_usize],
            volume in 16..=80_u8,
            edits in prop::collection::vec((any::<bool>(), any::<u8>(), any::<[u8; 32]>()), 1..40),
        ) {
            let key_align = 1 << key_shift;
            let value = val_layout(value_size, if value_size == 0 { 1 } else { 1 << value_shift });
            match size {
                0 => exercise::<0>(key_align, value, volume, &edits),
                1 => exercise::<1>(key_align, value, volume, &edits),
                4 => exercise::<4>(key_align, value, volume, &edits),
                8 => exercise::<8>(key_align, value, volume, &edits),
                16 => exercise::<16>(key_align, value, volume, &edits),
                31 => exercise::<31>(key_align, value, volume, &edits),
                _ => unreachable!(),
            }
        }
    }
}

// ---------------------------------------------------------------------------
// Slot stride / alignment correctness
// ---------------------------------------------------------------------------

#[test]
fn layout_hashmap_align8_key_stride_padding_is_correct() {
    // i64 key (align 8) following the state byte at offset 0 must be padded
    // up to offset 8.
    let kl = key_layout_i64();
    let vl = val_layout(8, 8);
    unsafe {
        let m = hew_hashmap_new_with_layout(&raw const kl, &raw const vl);
        let map: &HewLayoutHashMap = &*m;
        assert_eq!(
            map.key_offset, 8,
            "align-8 key must be padded past state byte"
        );
        assert_eq!(
            map.val_offset, 16,
            "val must follow 8-byte key at offset 16"
        );
        assert_eq!(map.stride, 24, "stride must pad to max-align (8)");
        hew_hashmap_free_layout(m);
    }
}

#[test]
fn layout_hashmap_mixed_align_key_value_stride() {
    // key = i64 (align 8, size 8); val = i32 (align 4, size 4). Expected:
    //   key_offset = align_up(1, 8) = 8
    //   val_offset = align_up(16, 4) = 16
    //   stride     = align_up(20, 8) = 24
    let kl = key_layout_i64();
    let vl = val_layout(4, 4);
    unsafe {
        let mut m = hew_hashmap_new_with_layout(&raw const kl, &raw const vl);
        let map: &HewLayoutHashMap = &*m;
        assert_eq!(map.key_offset, 8);
        assert_eq!(map.val_offset, 16);
        assert_eq!(
            map.stride, 24,
            "stride must round up to max(key_align=8, val_align=4) = 8"
        );

        // Round-trip a mixed-align entry to confirm offsets are usable.
        let key: i64 = 7;
        let val: i32 = -123;
        map_status::success(|result_out, fault_out| {
            hew_hashmap_insert_layout(
                &raw mut m,
                (&raw const key).cast::<c_void>(),
                (&raw const val).cast::<c_void>(),
                result_out,
                fault_out,
            )
        });
        let got = map_status::success(|result_out, fault_out| {
            hew_hashmap_get_layout(m, (&raw const key).cast::<c_void>(), result_out, fault_out)
        });
        assert!(!got.is_null());
        assert_eq!(*got.cast::<i32>(), -123);
        hew_hashmap_free_layout(m);
    }
}

#[test]
fn layout_hashmap_smaller_key_align_packs_correctly() {
    // i32 key (align 4) + i64 val (align 8). Expected:
    //   key_offset = align_up(1, 4) = 4
    //   val_offset = align_up(8, 8) = 8
    //   stride     = align_up(16, 8) = 16
    let kl = key_layout_i32();
    let vl = val_layout(8, 8);
    unsafe {
        let m = hew_hashmap_new_with_layout(&raw const kl, &raw const vl);
        let map: &HewLayoutHashMap = &*m;
        assert_eq!(map.key_offset, 4);
        assert_eq!(map.val_offset, 8);
        assert_eq!(map.stride, 16);
        hew_hashmap_free_layout(m);
    }
}

// ---------------------------------------------------------------------------
// Free semantics
// ---------------------------------------------------------------------------

#[test]
fn layout_hashmap_free_null_is_noop() {
    unsafe {
        hew_hashmap_free_layout(ptr::null_mut());
    }
}

// ---------------------------------------------------------------------------
// Fail-closed gates
//
// `should_panic` tests target the `pub` validator helpers rather than the
// `extern "C"` entry points: panics cannot unwind across an `extern "C"`
// frame under `panic = "abort"`, so the test harness must observe the
// fail-closed panic at a Rust-only call site. The extern entry calls the
// same validator, so coverage flows back to the boundary.
// ---------------------------------------------------------------------------

#[test]
#[should_panic]
fn layout_hashmap_null_key_layout_aborts() {
    let vl = val_layout(8, 8);
    unsafe {
        let _ = validate_and_compute_slot_layout(ptr::null(), &raw const vl);
    }
}

#[test]
#[should_panic]
fn layout_hashmap_null_val_layout_aborts() {
    let kl = key_layout_i64();
    unsafe {
        let _ = validate_and_compute_slot_layout(&raw const kl, ptr::null());
    }
}

#[test]
#[should_panic]
fn layout_hashmap_managed_key_without_drop_aborts() {
    // LayoutManaged is admitted by validate_key_layout; the gate fires in
    // validate_descriptor_ownership when drop_fn is missing.
    let kl = HewMapKeyLayout {
        value: HewValueLayout {
            code_owner: core::ptr::null(),
            managed: core::ptr::null(),
            release_start: None,
            size: 8,
            align: 8,
            ownership_kind: HewTypeOwnershipKind::LayoutManaged,
            release_flags: 0,
            clone_fn: None,
            drop_fn: None,
        },
        hash_fn: Some(hash_i64 as HewMapKeyHashThunk),
        eq_fn: Some(eq_i64 as HewMapKeyEqThunk),
    };
    let vl = val_layout(8, 8);
    unsafe {
        let _ = validate_and_compute_slot_layout(&raw const kl, &raw const vl);
    }
}

#[test]
#[should_panic]
fn layout_hashmap_managed_value_without_drop_aborts() {
    let vl = HewValueLayout {
        code_owner: core::ptr::null(),
        managed: core::ptr::null(),
        release_start: None,
        size: 8,
        align: 8,
        ownership_kind: HewTypeOwnershipKind::LayoutManaged,
        release_flags: 0,
        drop_fn: None,
        clone_fn: None,
    };
    let kl = key_layout_i64();
    unsafe {
        let _ = validate_and_compute_slot_layout(&raw const kl, &raw const vl);
    }
}

#[test]
fn layout_hashmap_zero_size_key_keeps_nonzero_metadata_stride() {
    unsafe extern "C" fn hash_unit(
        _key: *const c_void,
        out: *mut u64,
        fault_out: *mut *mut c_void,
    ) -> i32 {
        // SAFETY: the callback ABI supplies writable result and fault slots.
        unsafe {
            out.write(0);
            fault_out.write(core::ptr::null_mut());
        }
        0
    }
    unsafe extern "C" fn eq_unit(
        _lhs: *const c_void,
        _rhs: *const c_void,
        out: *mut bool,
        fault_out: *mut *mut c_void,
    ) -> i32 {
        // SAFETY: the callback ABI supplies writable result and fault slots.
        unsafe {
            out.write(true);
            fault_out.write(core::ptr::null_mut());
        }
        0
    }
    let kl = HewMapKeyLayout {
        value: HewValueLayout {
            code_owner: core::ptr::null(),
            managed: core::ptr::null(),
            release_start: None,
            size: 0,
            align: 1,
            ownership_kind: HewTypeOwnershipKind::Plain,
            release_flags: 0,
            clone_fn: None,
            drop_fn: None,
        },
        hash_fn: Some(hash_unit),
        eq_fn: Some(eq_unit),
    };
    let vl = val_layout(0, 1);
    assert_eq!(
        unsafe { validate_and_compute_slot_layout(&raw const kl, &raw const vl) },
        (1, 1, 1, 1)
    );
    assert_eq!(kl.value.size, 0);
}

#[test]
#[should_panic]
fn layout_hashmap_invalid_align_aborts() {
    let kl = HewMapKeyLayout {
        value: HewValueLayout {
            code_owner: core::ptr::null(),
            managed: core::ptr::null(),
            release_start: None,
            size: 8,
            align: 3,
            ownership_kind: HewTypeOwnershipKind::Plain,
            release_flags: 0,
            clone_fn: None,
            drop_fn: None,
        },
        hash_fn: Some(hash_i64 as HewMapKeyHashThunk),
        eq_fn: Some(eq_i64 as HewMapKeyEqThunk),
    };
    unsafe { validate_key_layout(&raw const kl) };
}

#[test]
#[should_panic]
fn layout_hashmap_zero_size_value_with_nonunit_align_aborts() {
    let vl = HewValueLayout {
        code_owner: core::ptr::null(),
        managed: core::ptr::null(),
        release_start: None,
        size: 0,
        align: 8, // invalid: size==0 requires align==1 (HashSet ZST contract)
        ownership_kind: HewTypeOwnershipKind::Plain,
        release_flags: 0,
        drop_fn: None,
        clone_fn: None,
    };
    unsafe { validate_val_layout(&raw const vl) };
}

#[test]
#[should_panic]
fn layout_hashmap_stride_overflow_aborts() {
    // Huge key size that, even before multiplication by capacity, exceeds the
    // isize::MAX/4 stride budget. align=8 is fine; the size itself trips the
    // overflow guard.
    let kl = HewMapKeyLayout {
        value: HewValueLayout {
            code_owner: core::ptr::null(),
            managed: core::ptr::null(),
            release_start: None,
            size: usize::MAX / 2,
            align: 8,
            ownership_kind: HewTypeOwnershipKind::Plain,
            release_flags: 0,
            clone_fn: None,
            drop_fn: None,
        },
        hash_fn: Some(hash_i64 as HewMapKeyHashThunk),
        eq_fn: Some(eq_i64 as HewMapKeyEqThunk),
    };
    let vl = val_layout(8, 8);
    unsafe {
        let _ = validate_and_compute_slot_layout(&raw const kl, &raw const vl);
    }
}

#[test]
#[should_panic]
fn val_layout_non_power_of_two_align_aborts() {
    // align = 3 is not a power of two — gate at validate_val_layout.
    let vl = val_layout(8, 3);
    unsafe {
        validate_val_layout(&raw const vl);
    }
}

#[test]
#[should_panic]
fn op_inputs_null_map_aborts() {
    // Drive the operational gate directly with a non-null key (any pointer)
    // and a null map. The val=None path means no insert semantics are
    // exercised; only the m-null gate trips.
    let key: i64 = 0;
    unsafe {
        validate_op_inputs(ptr::null(), (&raw const key).cast::<c_void>(), None);
    }
}

#[test]
#[should_panic]
fn op_inputs_null_key_aborts() {
    // Build a real map so the m-not-null branch is satisfied; then trip the
    // key-null branch.
    let kl = key_layout_i64();
    let vl = val_layout(8, 8);
    let m = unsafe { hew_hashmap_new_with_layout(&raw const kl, &raw const vl) };
    // Preserve the original rejection after releasing the otherwise valid map.
    let rejection = std::panic::catch_unwind(|| unsafe {
        validate_op_inputs(m.cast_const(), ptr::null(), None);
    });
    unsafe { hew_hashmap_free_layout(m) };
    std::panic::resume_unwind(rejection.expect_err("null key must be rejected"));
}

#[test]
#[should_panic]
fn op_inputs_null_val_with_nonzero_size_aborts() {
    // Insert semantics on an i64-value map: val=Some(null) must trip the
    // size>0 gate.
    let kl = key_layout_i64();
    let vl = val_layout(8, 8);
    let m = unsafe { hew_hashmap_new_with_layout(&raw const kl, &raw const vl) };
    let key: i64 = 0;
    let rejection = std::panic::catch_unwind(|| unsafe {
        validate_op_inputs(
            m.cast_const(),
            (&raw const key).cast::<c_void>(),
            Some(ptr::null()),
        );
    });
    unsafe { hew_hashmap_free_layout(m) };
    std::panic::resume_unwind(rejection.expect_err("null nonzero value must be rejected"));
}

#[test]
fn op_inputs_null_val_with_zero_size_ok() {
    // HashSet contract: val_layout.size == 0 means a null val pointer is
    // acceptable on insert — the gate must NOT panic, and a real extern
    // insert must succeed.
    let kl = key_layout_i64();
    let vl = val_layout(0, 1); // ZST value, align==1 (the only legal ZST val layout)
    let mut m = unsafe { hew_hashmap_new_with_layout(&raw const kl, &raw const vl) };

    // First: drive the validator directly — should not panic.
    let key: i64 = 42;
    unsafe {
        validate_op_inputs(
            m.cast_const(),
            (&raw const key).cast::<c_void>(),
            Some(ptr::null()),
        );
    }

    // Second: drive the actual extern entry point end-to-end with a null val.
    let inserted = unsafe {
        map_status::success(|result_out, fault_out| {
            hew_hashmap_insert_layout(
                &raw mut m,
                (&raw const key).cast::<c_void>(),
                ptr::null(),
                result_out,
                fault_out,
            )
        })
    };
    assert!(
        inserted,
        "first insert of ZST-value entry should report new"
    );
    assert_eq!(unsafe { hew_hashmap_len_layout(m) }, 1);
    assert!(unsafe {
        map_status::success(|result_out, fault_out| {
            hew_hashmap_contains_key_layout(
                m,
                (&raw const key).cast::<c_void>(),
                result_out,
                fault_out,
            )
        })
    });

    unsafe { hew_hashmap_free_layout(m) };
}

#[test]
#[should_panic]
fn op_map_only_null_aborts() {
    // The len/free variant of the gate — validate_op_map covers `_len_layout`.
    unsafe {
        validate_op_map(ptr::null());
    }
}
