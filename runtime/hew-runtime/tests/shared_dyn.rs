//! Keep the profiler counters isolated from other allocations and copies.
use hew_cabi::{
    managed::{HewManagedValueDescriptor, HEAP_EXCEEDED},
    value::{HewTypeOwnershipKind, HewValueLayout},
};
use hew_runtime::{
    observe,
    owned_value_budget::{visit::hew_managed_visit_shared_dynamic, with_value_owner, ValueOwner},
    release_walker::hew_release_sync,
    trait_object::*,
};
use std::{
    ffi::c_void,
    ptr,
    sync::atomic::{AtomicUsize, Ordering},
};

static CLONES: AtomicUsize = AtomicUsize::new(0);
static DROPS: AtomicUsize = AtomicUsize::new(0);

unsafe extern "C" fn count_clone(_: *const c_void, _: *mut c_void) -> i32 {
    CLONES.fetch_add(1, Ordering::Relaxed);
    0
}

unsafe extern "C" fn count_drop(_: *mut u8) {
    DROPS.fetch_add(1, Ordering::Relaxed);
}

unsafe extern "C-unwind" fn drop_value(slot: *mut c_void) {
    // SAFETY: the descriptor owns this final concrete value.
    unsafe { count_drop(slot.cast()) };
}

/// Run `body` with a counted 64-byte payload whose box is charged to a
/// `#[max_heap(limit)]` owner and adopted by two carriers that `body`
/// retains.
fn with_shared_pair(
    limit: u64,
    body: impl FnOnce(&ValueOwner, &mut HewTraitObject, &mut HewTraitObject),
) {
    let concrete = HewValueLayout {
        size: 64,
        align: 64,
        ownership_kind: HewTypeOwnershipKind::LayoutManaged,
        release_flags: 0,
        clone_fn: Some(count_clone),
        drop_fn: Some(drop_value),
        release_start: None,
        code_owner: ptr::null(),
        managed: &HewManagedValueDescriptor {
            slot_bytes: 8,
            visit: None,
        },
    };
    let table = HewVtable {
        size_of: concrete.size,
        align_of: concrete.align,
        drop_in_place: count_drop,
        value_layout: &raw const concrete,
    };
    let carrier = HewValueLayout {
        size: size_of::<HewTraitObject>(),
        align: align_of::<HewTraitObject>(),
        managed: &HewManagedValueDescriptor {
            slot_bytes: 16,
            visit: Some(hew_managed_visit_shared_dynamic),
        },
        clone_fn: None,
        drop_fn: None,
        ..concrete
    };
    let owner = ValueOwner::new(Some(limit));
    // SAFETY: each carrier is retained and adopted before use. The local
    // descriptors and account outlive both the values and their release walks.
    with_value_owner(&Some(owner.clone()), || unsafe {
        let data = hew_dyn_shared_alloc(64, 64);
        assert_eq!(data.addr() % 64, 0);
        data.write_bytes(40, 64);
        let vtable = &raw const table;
        let mut first = HewTraitObject { data, vtable };
        let mut second = HewTraitObject { data, vtable };
        owner
            .acquire_value(&carrier, (&raw const first).cast())
            .unwrap()
            .commit();
        owner
            .reserve_clone(&carrier, (&raw const first).cast())
            .unwrap()
            .commit_value(&carrier, (&raw const second).cast())
            .unwrap();
        body(&owner, &mut first, &mut second);
    });
}

fn exercise(n: u64, limit: u64) {
    let clones = CLONES.load(Ordering::Relaxed);
    let drops = DROPS.load(Ordering::Relaxed);
    // SAFETY: both carriers hold the live shared box until it is released.
    with_shared_pair(limit, |owner, first, second| unsafe {
        let (data, vtable) = (first.data, first.vtable);
        let before = observe::hot_counters_snapshot();
        hew_dyn_shared_retain(data, vtable);
        for _ in 0..n {
            assert_eq!(first.data.read(), 40);
            assert_eq!(second.data.read(), 40);
        }
        let copied = observe::hot_counters_snapshot();
        assert_eq!(copied.dyn_retains_total - before.dyn_retains_total, 1);
        assert_eq!(copied.heap_allocations_total, before.heap_allocations_total);
        assert_eq!(CLONES.load(Ordering::Relaxed), clones);
        assert_eq!(owner.live_bytes(), 8);
        if limit == 8 {
            assert_eq!(hew_dyn_shared_detach(&raw mut *second), HEAP_EXCEEDED);
            assert_eq!(second.data, first.data);
            assert_eq!(owner.live_bytes(), 8);
            assert_eq!(CLONES.load(Ordering::Relaxed), clones);
        } else {
            for _ in 0..2 {
                assert_eq!(hew_dyn_shared_detach(&raw mut *second), 0);
                second.data.write(second.data.read() + 1);
            }
            let written = observe::hot_counters_snapshot();
            assert_eq!(written.dyn_detaches_total - before.dyn_detaches_total, 1);
            assert_eq!(
                written.dyn_copied_bytes_total - before.dyn_copied_bytes_total,
                64
            );
            assert_eq!(CLONES.load(Ordering::Relaxed), clones + 1);
            assert_eq!(first.data.read(), 40);
            assert_eq!(second.data.read(), 42);
            assert_eq!(owner.live_bytes(), 16);
        }
        hew_dyn_shared_drop(second.data, vtable);
        assert_eq!(owner.live_bytes(), 8);
        hew_release_sync(hew_dyn_shared_release_begin(&raw mut *first));
        assert!(first.data.is_null());
        assert_eq!(owner.live_bytes(), 0);
        assert_eq!(
            DROPS.load(Ordering::Relaxed),
            drops + if limit == 8 { 1 } else { 2 }
        );
    });
}

/// An explicit clone builds a box of its own through the payload's Clone,
/// charged at once, and leaves the source shared whether or not it fits.
fn explicit_clone(limit: u64) {
    let clones = CLONES.load(Ordering::Relaxed);
    // SAFETY: both carriers hold the live shared box until it is released,
    // and the copy owns the box the clone publishes.
    with_shared_pair(limit, |owner, first, second| unsafe {
        hew_dyn_shared_retain(first.data, first.vtable);
        let mut copy = HewTraitObject {
            data: ptr::null_mut(),
            vtable: ptr::null(),
        };
        let status = hew_dyn_shared_clone(&raw const *first, &raw mut copy);
        // The source keeps both of its owners: a write through one of them
        // still detaches.
        assert_eq!(first.data, second.data);
        if limit == 8 {
            assert_eq!(status, HEAP_EXCEEDED);
            assert!(copy.data.is_null());
            assert_eq!(owner.live_bytes(), 8);
            assert_eq!(CLONES.load(Ordering::Relaxed), clones);
        } else {
            assert_eq!(status, 0);
            assert_ne!(copy.data, first.data);
            assert_eq!(copy.vtable, first.vtable);
            assert_eq!(copy.data.read(), 40);
            assert_eq!(owner.live_bytes(), 16);
            assert_eq!(CLONES.load(Ordering::Relaxed), clones + 1);
            copy.data.write(41);
            assert_eq!(first.data.read(), 40);
            hew_dyn_shared_drop(copy.data, copy.vtable);
            assert_eq!(owner.live_bytes(), 8);
            assert_eq!(hew_dyn_shared_detach(&raw mut *second), 0);
            assert_ne!(second.data, first.data);
            assert_eq!(owner.live_bytes(), 16);
        }
        hew_dyn_shared_drop(second.data, second.vtable);
        hew_release_sync(hew_dyn_shared_release_begin(&raw mut *first));
        assert_eq!(owner.live_bytes(), 0);
    });
}

#[test]
fn erased_reads_retain_and_first_write_alone_clones() {
    observe::set_hot_tier_enabled(true);
    for n in [16, 64] {
        exercise(n, 8);
        exercise(n, 16);
    }
    observe::set_hot_tier_enabled(false);
    explicit_clone(8);
    explicit_clone(24);
}
