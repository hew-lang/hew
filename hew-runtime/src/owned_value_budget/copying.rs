//! Memory accounting while a copy is being built.
//!
//! Copy glue builds a value no account has paid for, and the operation that
//! asked for the copy charges the finished result once, against a reservation
//! planned from the source. An authored `clone` inside it is ordinary code: it
//! runs on the actor's account and returns a charged value. The glue swaps the
//! part of the reservation planned for that value for what the clone charged,
//! so everything the copy holds stays counted until the whole is charged.

use super::materialize::MaterializationPermit;
use super::walk::Walk;
use super::{current_owner, Ledger, StorageReservation, ValueOwner};
use core::ffi::c_void;
use hew_cabi::managed::HewManagedWalkKind;
use hew_cabi::value::HewValueLayout;
use std::cell::RefCell;

#[derive(Debug)]
struct Copying {
    owner: ValueOwner,
    reserved: u64,
    /// Whether an authored `clone` is running. Code in it has its own account
    /// of what it does, which is not part of this copy.
    paused: bool,
}

/// Run `update` on the copy this thread is building for `owner`, if any.
fn with_copy(owner: &ValueOwner, paused: bool, update: impl FnOnce(&mut Copying)) {
    COPYING.with_borrow_mut(|copying| {
        let copying = copying
            .as_mut()
            .filter(|copying| copying.paused == paused && copying.owner.same_account(owner));
        if let Some(copying) = copying {
            update(copying);
        }
    });
}

impl Copying {
    /// Give back up to `bytes` that this copy no longer needs reserved.
    fn settle(&mut self, ledger: &mut Ledger, bytes: u64) {
        let settled = bytes.min(self.reserved);
        ledger.reserved -= settled;
        self.reserved -= settled;
    }
}

thread_local! {
    /// The innermost copy this thread is building. The runtime frame that asked
    /// for it keeps the turn from parking, so it finishes on this thread.
    static COPYING: RefCell<Option<Copying>> = const { RefCell::new(None) };
}

impl StorageReservation {
    /// Build a copy against this reservation, which ends up covering what the
    /// authored clones in it built.
    pub(crate) fn copying<R>(&mut self, copy: impl FnOnce() -> R) -> R {
        struct Finish<'a> {
            reservation: &'a mut StorageReservation,
            outer: Option<Copying>,
        }
        impl Drop for Finish<'_> {
            fn drop(&mut self) {
                let built = COPYING.replace(self.outer.take());
                self.reservation.bytes = built.map_or(0, |built| built.reserved);
            }
        }
        let outer = COPYING.replace(Some(Copying {
            owner: self.owner.clone(),
            reserved: self.bytes,
            paused: false,
        }));
        let _finish = Finish {
            reservation: self,
            outer,
        };
        copy()
    }
}

/// [`StorageReservation::copying`] where an unbounded execution has no permit.
pub(crate) fn copying<R>(
    permit: &mut Option<MaterializationPermit>,
    copy: impl FnOnce() -> R,
) -> R {
    match permit {
        Some(permit) => permit.copying(copy),
        None => copy(),
    }
}

/// Copy glue is about to run an authored `clone` of the value in `slot`, which
/// charges what it builds. What was planned for that value stops counting.
///
/// # Safety
/// `slot` holds the bits of a live value of `layout`.
#[no_mangle]
pub unsafe extern "C" fn hew_budget_clone_begin(
    layout: *const HewValueLayout,
    slot: *const c_void,
) {
    let Some(owner) = current_owner() else {
        return;
    };
    let mut ledger = owner.ledger();
    with_copy(&owner, false, |copying| {
        copying.paused = true;
        let mut walk = Walk::new(&owner, &mut ledger, HewManagedWalkKind::ClonePlan);
        walk.over_limit = true;
        let before = walk.ledger.live;
        // SAFETY: the glue lends the source and its canonical descriptor.
        if unsafe { walk.value(&*layout, slot) } != 0 {
            std::process::abort();
        }
        let planned = walk.ledger.live - before + walk.fresh;
        walk.rollback();
        copying.settle(&mut ledger, planned);
    });
}

/// An authored `clone` returned. Take back the charge of the value it put in
/// `slot`, for the copy that value becomes a part of. A null slot says that it
/// failed and returned nothing.
///
/// # Safety
/// A non-null `slot` holds the value of `layout` that `clone` just returned.
#[no_mangle]
pub unsafe extern "C" fn hew_budget_clone_end(layout: *const HewValueLayout, slot: *const c_void) {
    let Some(owner) = current_owner() else {
        return;
    };
    let mut ledger = owner.ledger();
    let before = ledger.live;
    if !slot.is_null() {
        let mut walk = Walk::new(&owner, &mut ledger, HewManagedWalkKind::Release);
        // SAFETY: the glue lends the returned value and its canonical descriptor.
        if unsafe { walk.value(&*layout, slot) } != 0 {
            std::process::abort();
        }
    }
    let built = before - ledger.live;
    with_copy(&owner, true, |copying| {
        copying.paused = false;
        ledger.reserved += built;
        copying.reserved += built;
    });
}

/// Run code that is no part of the copy this thread is building, such as the
/// closes of what the copy gives up.
pub(crate) fn outside_copy<R>(run: impl FnOnce() -> R) -> R {
    struct Resume(Option<Copying>);
    impl Drop for Resume {
        fn drop(&mut self) {
            COPYING.set(self.0.take());
        }
    }
    let _resume = Resume(COPYING.take());
    run()
}

/// Charge storage that copy glue built and is giving up, so that releasing it
/// refunds exactly what the account paid. It stops counting as reserved.
pub(super) fn charge_abandoned(owner: &ValueOwner, visit: impl FnOnce(&mut Walk) -> i32) {
    let mut ledger = owner.ledger();
    let before = ledger.live;
    let mut walk = Walk::new(owner, &mut ledger, HewManagedWalkKind::Retain);
    walk.over_limit = true;
    if visit(&mut walk) != 0 {
        std::process::abort();
    }
    let charged = ledger.live - before;
    with_copy(owner, false, |copying| {
        copying.settle(&mut ledger, charged);
    });
}

/// Release a value that copy glue made and no account paid for yet. Its
/// release refunds the account like any other, so it is charged first.
///
/// # Safety
/// `slot` transfers one initialized, uncharged value of `layout`.
pub(crate) unsafe fn abandon_value(slot: *const c_void, layout: HewValueLayout) {
    if let Some(owner) = current_owner() {
        // SAFETY: the caller transfers the initialized value.
        charge_abandoned(&owner, |walk| unsafe { walk.value(&layout, slot) });
    }
    // SAFETY: the account now holds the value the caller transferred.
    outside_copy(|| unsafe { crate::vec::release_abandoned_value(slot, layout) });
}

/// [`abandon_value`] for the parts copy glue made before a later part refused.
///
/// # Safety
/// As [`abandon_value`]. The descriptor's defining image is live.
#[no_mangle]
pub unsafe extern "C" fn hew_budget_abandon_copy(
    layout: *const HewValueLayout,
    slot: *const c_void,
) {
    // SAFETY: forwarded ownership of the copied part.
    unsafe { abandon_value(slot, *layout) };
}
