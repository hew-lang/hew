//! A physical backing owns its children once per account. A detach adds a
//! second set of edges only after all copy recipes have succeeded.
use super::{
    visit,
    walk::{Undo, Walk},
    Ledger, StorageReservation, ValueOwner,
};
use crate::{hashmap::HewLayoutHashMap, runtime_sync::MutexGuard};
use hew_cabi::{
    managed::{HewManagedValueDescriptor, HewManagedWalkKind, HEAP_EXCEEDED, UNDESCRIBED},
    vec::HewVec,
};

#[derive(Clone, Copy)]
enum Collection {
    Dynamic(*const crate::trait_object::HewTraitObject),
    Vector(*const HewVec, usize),
    /// The elements from this index on, without the backing.
    Elements(*const HewVec, usize),
    Map(*const HewLayoutHashMap),
    /// A shared node of an indirect enum, with the description of its type.
    Node(*const core::ffi::c_void, *const HewManagedValueDescriptor),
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
                Self::Elements(v, start) => {
                    visit::visit_vector_range(v, start, (*v).len, false, &raw const visitor)
                }
                Self::Map(m) => visit::visit_map_range(m, 0, backing, &raw const visitor),
                Self::Node(node, managed) => (*managed).visit.map_or(UNDESCRIBED, |visit| {
                    visit((&raw const node).cast(), &raw const visitor)
                }),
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

/// # Safety
/// The caller holds a reference to `node`, which `managed` describes, until
/// the atomic decrement.
pub(crate) unsafe fn prepare_shared_node_release<'a>(
    owner: &'a ValueOwner,
    node: *const core::ffi::c_void,
    managed: &HewManagedValueDescriptor,
) -> SharedRelease<'a> {
    // SAFETY: forwarded node ownership.
    unsafe { prepare_release(owner, Collection::Node(node, managed)) }
}

/// Count a second set of edges to what `node` holds, for a copy of its
/// payload. The account holds the node already, so the copy adds no bytes.
///
/// # Safety
/// The caller holds a reference to `node`, which `managed` describes.
pub(crate) unsafe fn retain_node_payload(
    owner: &ValueOwner,
    node: *const core::ffi::c_void,
    managed: &HewManagedValueDescriptor,
) {
    let mut ledger = owner.ledger();
    let Some(held) = ledger.storage.remove(&(node as usize)) else {
        debug_assert!(false, "an actor's account lacks a node it holds");
        return;
    };
    // With the node out of the account, a walk enters it as if it were new.
    ledger.live -= held.bytes;
    let mut walk = Walk::new(owner, &mut ledger, HewManagedWalkKind::Retain);
    walk.over_limit = true;
    // SAFETY: the caller's reference pins the node and everything below it.
    let status = unsafe { Collection::Node(node, managed).visit(&mut walk, true) };
    assert_eq!(status, 0);
    // The walk counted one reference to the node itself.
    ledger.storage.insert(node as usize, held);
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

impl StorageReservation {
    /// Charge the elements copied in from `start` on, or none of them.
    ///
    /// # Safety
    /// The caller exclusively holds the vector, and those elements are uncharged.
    /// # Errors
    /// Returns a quota refusal when the elements do not fit.
    pub(crate) unsafe fn commit_elements(
        mut self,
        vector: *const HewVec,
        start: usize,
    ) -> Result<(), i32> {
        let mut ledger = self.owner.ledger();
        ledger.reserved -= self.bytes;
        let mut walk = Walk::new(&self.owner, &mut ledger, HewManagedWalkKind::Retain);
        // SAFETY: forwarded exclusive ownership of the copied elements.
        let status = unsafe { Collection::Elements(vector, start).visit(&mut walk, false) };
        if status != 0 {
            walk.rollback();
            ledger.reserved += self.bytes;
            return Err(status);
        }
        self.committed = true;
        Ok(())
    }
}

unsafe fn charge_built(owner: &ValueOwner, built: Collection) {
    // SAFETY: the caller exclusively holds this uncharged collection.
    super::copying::charge_abandoned(owner, |walk| unsafe { built.visit(walk, true) });
}

/// Charge an abandoned vector and its elements, so that releasing it refunds
/// exactly what the account paid.
pub(crate) unsafe fn charge_built_vector(owner: &ValueOwner, vector: *const HewVec) {
    // SAFETY: forwarded exclusive ownership.
    unsafe { charge_built(owner, Collection::Vector(vector, (*vector).len)) };
}

/// As [`charge_built_vector`], for a map or set.
pub(crate) unsafe fn charge_built_map(owner: &ValueOwner, map: *const HewLayoutHashMap) {
    // SAFETY: forwarded exclusive ownership.
    unsafe { charge_built(owner, Collection::Map(map)) };
}

/// Count a physical interest the runtime takes in a live map for itself, such
/// as an iteration cursor, so that the cursor's ordinary shared release
/// refunds exactly this edge and not the holder's.
///
/// # Errors
/// Returns the walk's status, with nothing counted, for a map the account
/// cannot describe.
pub(crate) unsafe fn retain_map_share(
    owner: &ValueOwner,
    map: *const HewLayoutHashMap,
) -> Result<(), i32> {
    let mut ledger = owner.ledger();
    let mut walk = Walk::new(owner, &mut ledger, HewManagedWalkKind::Retain);
    // The holder already pays for every identity; a share adds edges only.
    walk.over_limit = true;
    // SAFETY: the caller pins the complete map for this visit.
    let status = unsafe { Collection::Map(map).visit(&mut walk, true) };
    if status != 0 {
        walk.rollback();
        return Err(status);
    }
    Ok(())
}

impl DetachPermit {
    /// Copy the retained elements against this permit's reservation.
    pub(crate) fn copying<R>(&mut self, copy: impl FnOnce() -> R) -> R {
        self.reservation.copying(copy)
    }

    /// Charge the detached elements for what they hold. Only an authored
    /// `clone` can build more than its source, and one that no longer fits
    /// is refused with nothing charged.
    unsafe fn commit(mut self, new: Collection) -> Result<(), i32> {
        let permit = &mut self.reservation;
        let mut ledger = permit.owner.ledger();
        ledger.reserved -= permit.bytes;
        let mut walk = Walk::new(&permit.owner, &mut ledger, HewManagedWalkKind::Retain);
        // SAFETY: both backings are live and immutable. The caller reserves
        // and publishes the new outer capacity separately.
        unsafe {
            let status = new.visit(&mut walk, false);
            if status != 0 {
                walk.rollback();
                ledger.reserved += permit.bytes;
                return Err(status);
            }
            walk.kind = HewManagedWalkKind::Release;
            assert_eq!(self.old.visit(&mut walk, true), 0);
        }
        permit.committed = true;
        Ok(())
    }

    pub(crate) unsafe fn commit_vector(self, vector: *const HewVec) -> Result<(), i32> {
        // SAFETY: the caller supplies the complete unpublished clone.
        unsafe { self.commit(Collection::Vector(vector, (*vector).len)) }
    }

    pub(crate) unsafe fn commit_map(self, map: *const HewLayoutHashMap) -> Result<(), i32> {
        // SAFETY: the caller supplies the complete unpublished clone.
        unsafe { self.commit(Collection::Map(map)) }
    }
}
