//! Memory accounting while a copy is being built.
//!
//! Copy glue builds a value no account has paid for, and the operation that
//! asked for the copy charges the finished result once. An authored `clone`
//! inside it is ordinary code: it runs on the actor's account and returns a
//! charged value. The glue hands that charge to the reservation of the copy in
//! progress, so the memory stays counted until the whole copy is charged.

use super::materialize::MaterializationPermit;
use super::walk::Walk;
use super::{current_owner, StorageReservation, ValueOwner};
use core::ffi::c_void;
use hew_cabi::managed::HewManagedWalkKind;
use hew_cabi::value::HewValueLayout;
use std::cell::RefCell;

#[derive(Debug)]
struct Copying {
    owner: ValueOwner,
    reserved: u64,
    /// Whether `reserved` is still the size planned from the source.
    planned: bool,
}

thread_local! {
    /// The innermost copy this thread is building. Copy glue never parks, so
    /// a copy starts and finishes on one thread.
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
            planned: true,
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

/// Copy glue is about to run an authored `clone`, which charges what it
/// builds. The size planned from its source must not be counted beside that.
#[no_mangle]
pub extern "C" fn hew_budget_clone_begin() {
    COPYING.with_borrow_mut(|copying| {
        if let Some(copying) = copying.as_mut().filter(|copying| copying.planned) {
            copying.owner.ledger().reserved -= copying.reserved;
            copying.reserved = 0;
            copying.planned = false;
        }
    });
}

/// Take back the charge of the value an authored `clone` returned, for the
/// copy that value becomes a part of.
///
/// # Safety
/// `slot` holds the value of `layout` that `clone` just returned.
#[no_mangle]
pub unsafe extern "C" fn hew_budget_clone_end(layout: *const HewValueLayout, slot: *const c_void) {
    let Some(owner) = current_owner() else {
        return;
    };
    let mut ledger = owner.ledger();
    let before = ledger.live;
    let mut walk = Walk::new(&owner, &mut ledger, HewManagedWalkKind::Release);
    // SAFETY: the glue lends the returned value and its canonical descriptor.
    if unsafe { walk.value(&*layout, slot) } != 0 {
        std::process::abort();
    }
    let built = before - ledger.live;
    COPYING.with_borrow_mut(|copying| {
        let copying = copying
            .as_mut()
            .filter(|copying| copying.owner.same_account(&owner));
        if let Some(copying) = copying {
            ledger.reserved += built;
            copying.reserved += built;
        }
    });
}

/// Release a value that copy glue made and no account paid for yet. Its
/// release refunds the account like any other, so it is charged first.
///
/// # Safety
/// `slot` transfers one initialized, uncharged value of `layout`.
pub(crate) unsafe fn abandon_value(slot: *const c_void, layout: HewValueLayout) {
    if let Some(owner) = current_owner() {
        let mut ledger = owner.ledger();
        let mut walk = Walk::new(&owner, &mut ledger, HewManagedWalkKind::Retain);
        walk.over_limit = true;
        // SAFETY: the caller transfers the initialized value.
        if unsafe { walk.value(&layout, slot) } != 0 {
            std::process::abort();
        }
    }
    // SAFETY: the account now holds the value the caller transferred.
    unsafe { crate::vec::release_abandoned_value(slot, layout) };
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
