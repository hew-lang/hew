//! A physical backing owns its children once per account. A detach adds a
//! second set of edges only after all copy recipes have succeeded.
use super::{
    visit,
    walk::{Undo, Walk},
    Ledger, StorageReservation, ValueOwner,
};
use crate::{hashmap::HewLayoutHashMap, runtime_sync::MutexGuard};
use hew_cabi::{
    managed::{HewManagedWalkKind, HEAP_EXCEEDED},
    vec::HewVec,
};

#[derive(Clone, Copy)]
enum Collection {
    Dynamic(*const crate::trait_object::HewTraitObject),
    Vector(*const HewVec, usize),
    Map(*const HewLayoutHashMap),
}

impl Collection {
    unsafe fn visit(self, walk: &mut Walk<'_>, backing: bool) -> i32 {
        let visitor = walk.visitor();
        // SAFETY: the caller pins the complete, initialized collection for this visit.
        unsafe {
            match self {
                Self::Dynamic(slot) => {
                    visit::hew_managed_visit_shared_dynamic(slot.cast(), &raw const visitor)
                }
                Self::Vector(v, len) => {
                    visit::visit_vector_range(v, 0, len, backing, &raw const visitor)
                }
                Self::Map(m) => visit::visit_map_range(m, 0, backing, &raw const visitor),
            }
        }
    }
}

/// Hold a reversible ledger update across the reference-count decrement.
/// A concurrent final drop can destroy the slots immediately after that
/// decrement, so all reads of the backing must finish before it.
pub(crate) struct SharedRelease<'a> {
    ledger: MutexGuard<'a, Ledger>,
    undo: Undo,
}

impl SharedRelease<'_> {
    pub(crate) fn commit(mut self) {
        self.undo.clear();
    }
}

impl Drop for SharedRelease<'_> {
    fn drop(&mut self) {
        super::walk::rollback(&mut self.ledger, &mut self.undo);
    }
}

unsafe fn prepare_release(owner: &ValueOwner, old: Collection) -> SharedRelease<'_> {
    let mut ledger = owner.ledger();
    let mut walk = Walk::new(owner, &mut ledger, HewManagedWalkKind::Release);
    // SAFETY: the caller still holds a physical reference.
    assert_eq!(unsafe { old.visit(&mut walk, true) }, 0);
    let undo = walk.undo;
    SharedRelease { ledger, undo }
}

pub(crate) unsafe fn prepare_shared_dyn_release<'a>(
    owner: &'a ValueOwner,
    value: &crate::trait_object::HewTraitObject,
) -> SharedRelease<'a> {
    // SAFETY: caller pins this counted box until the decrement.
    unsafe { prepare_release(owner, Collection::Dynamic(value)) }
}

pub(crate) unsafe fn prepare_shared_vector_release(
    owner: &ValueOwner,
    vector: *const HewVec,
) -> SharedRelease<'_> {
    // SAFETY: caller holds the vector until the atomic decrement.
    unsafe { prepare_release(owner, Collection::Vector(vector, (*vector).len)) }
}

pub(crate) unsafe fn prepare_shared_map_release(
    owner: &ValueOwner,
    map: *const HewLayoutHashMap,
) -> SharedRelease<'_> {
    // SAFETY: caller holds the map until the atomic decrement.
    unsafe { prepare_release(owner, Collection::Map(map)) }
}

pub(crate) struct DetachPermit {
    old: Collection,
    reservation: StorageReservation,
}

unsafe fn prepare_detach(
    owner: &ValueOwner,
    old: Collection,
    retained: Collection,
) -> Result<DetachPermit, i32> {
    let mut ledger = owner.ledger();
    let before = ledger.live;
    let mut walk = Walk::new(owner, &mut ledger, HewManagedWalkKind::ClonePlan);
    // SAFETY: the mutator retains the original owner throughout detachment.
    let status = unsafe { retained.visit(&mut walk, false) };
    let bytes = (walk.ledger.live - before).checked_add(walk.fresh);
    walk.rollback();
    if status != 0 {
        return Err(status);
    }
    let bytes = bytes.ok_or(HEAP_EXCEEDED)?;
    owner.check(&ledger, bytes).map_err(|_| HEAP_EXCEEDED)?;
    ledger.reserved += bytes;
    Ok(DetachPermit {
        old,
        reservation: StorageReservation {
            owner: owner.clone(),
            bytes,
            committed: false,
        },
    })
}

pub(crate) unsafe fn prepare_vector_detach(
    owner: &ValueOwner,
    vector: *const HewVec,
    len: usize,
) -> Result<DetachPermit, i32> {
    // SAFETY: the mutator pins all source elements until commit or abort.
    unsafe {
        prepare_detach(
            owner,
            Collection::Vector(vector, (*vector).len),
            Collection::Vector(vector, len),
        )
    }
}

pub(crate) unsafe fn prepare_map_detach(
    owner: &ValueOwner,
    map: *const HewLayoutHashMap,
) -> Result<DetachPermit, i32> {
    // SAFETY: the mutator pins all occupied entries until commit or abort.
    unsafe { prepare_detach(owner, Collection::Map(map), Collection::Map(map)) }
}

impl DetachPermit {
    unsafe fn commit(mut self, new: Collection) {
        let permit = &mut self.reservation;
        let mut ledger = permit.owner.ledger();
        ledger.reserved -= permit.bytes;
        let before = ledger.live;
        let mut walk = Walk::new(&permit.owner, &mut ledger, HewManagedWalkKind::Retain);
        // SAFETY: both backings are live and immutable. The caller reserves
        // and publishes the new outer capacity separately.
        unsafe {
            assert_eq!(new.visit(&mut walk, false), 0);
            assert!(walk.ledger.live - before <= permit.bytes);
            walk.kind = HewManagedWalkKind::Release;
            assert_eq!(self.old.visit(&mut walk, true), 0);
        }
        permit.committed = true;
    }

    pub(crate) unsafe fn commit_vector(self, vector: *const HewVec) {
        // SAFETY: the caller supplies the complete unpublished clone.
        unsafe { self.commit(Collection::Vector(vector, (*vector).len)) }
    }

    pub(crate) unsafe fn commit_map(self, map: *const HewLayoutHashMap) {
        // SAFETY: the caller supplies the complete unpublished clone.
        unsafe { self.commit(Collection::Map(map)) }
    }
}
