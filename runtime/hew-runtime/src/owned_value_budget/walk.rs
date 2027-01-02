//! Transactional use of the canonical typed storage visitor. A retained backing
//! contributes its descendants once to an incarnation, independently of aliases.

use super::{Acquisition, Ledger, ManagedStorage, Retention, StorageReservation, ValueOwner};
use core::ffi::c_void;
use hew_cabi::managed::{
    visit_value, HewManagedStorageVisitor, HewManagedWalkKind, DESCEND, HEAP_EXCEEDED,
    SKIP_DESCENDANTS, UNDESCRIBED,
};
use hew_cabi::value::HewValueLayout;

// A same-account alias needs exactly one edge and one undo entry.
pub(super) type Undo = smallvec::SmallVec<[(usize, Option<Retention>); 1]>;

/// Ranges index the destination acquisition. A source that still owns an
/// alias stops at the parent and never replays its children.
pub(super) type LeafEdges = std::collections::HashMap<usize, std::ops::Range<usize>>;
type Replay<'a> = (&'a LeafEdges, &'a [ManagedStorage]);

pub(super) struct Walk<'a> {
    record: Option<&'a mut LeafEdges>,
    replay: Option<Replay<'a>>,
    owner: &'a ValueOwner,
    pub(super) ledger: &'a mut Ledger,
    pub(super) kind: HewManagedWalkKind,
    pub(super) undo: Undo,
    edges: smallvec::SmallVec<[ManagedStorage; 1]>,
    pub(super) fresh: u64,
    /// Count storage that is already paid for whatever the limit says.
    pub(super) over_limit: bool,
}

pub(super) fn rollback(ledger: &mut Ledger, undo: &mut Undo) {
    for (identity, previous) in undo.drain(..).rev() {
        if let Some(current) = ledger.storage.remove(&identity) {
            ledger.live -= current.bytes;
        }
        if let Some(previous) = previous {
            ledger.live += previous.bytes;
            ledger.storage.insert(identity, previous);
        }
    }
}

impl<'a> Walk<'a> {
    pub(super) fn new(
        owner: &'a ValueOwner,
        ledger: &'a mut Ledger,
        kind: HewManagedWalkKind,
    ) -> Self {
        Self {
            owner,
            ledger,
            kind,
            record: None,
            replay: None,
            undo: Undo::new(),
            edges: smallvec::SmallVec::new(),
            fresh: 0,
            over_limit: false,
        }
    }

    pub(super) fn rollback(&mut self) {
        rollback(self.ledger, &mut self.undo);
    }

    pub(super) fn visitor(&mut self) -> HewManagedStorageVisitor {
        HewManagedStorageVisitor {
            context: (self as *mut Self).cast(),
            storage: edge,
            leaf_edges: (self.record.is_some() || self.replay.is_some()).then_some(leaf_edges),
            pending: core::ptr::null_mut(),
            kind: self.kind,
        }
    }

    fn edge(&mut self, identity: usize, bytes: u64) -> i32 {
        if identity == 0 {
            if self.kind != HewManagedWalkKind::ClonePlan {
                return UNDESCRIBED;
            }
            let Some(fresh) = self.fresh.checked_add(bytes) else {
                return HEAP_EXCEEDED;
            };
            if !self.over_limit && self.owner.check(self.ledger, fresh).is_err() {
                return HEAP_EXCEEDED;
            }
            self.fresh = fresh;
            return DESCEND;
        }
        let previous = self.ledger.storage.get(&identity).copied();
        if previous.is_some_and(|retained| !retained.holds(bytes)) {
            return UNDESCRIBED;
        }
        let bytes = previous.map_or(bytes, |retained| retained.bytes);
        if matches!(
            self.kind,
            HewManagedWalkKind::Release | HewManagedWalkKind::ReleaseTransferredPayload
        ) {
            let Some(previous) = previous else {
                return UNDESCRIBED;
            };
            self.undo.push((identity, Some(previous)));
            if previous.references == 1 {
                self.ledger.storage.remove(&identity);
                self.ledger.live -= bytes;
                DESCEND
            } else {
                self.ledger.storage.get_mut(&identity).unwrap().references -= 1;
                SKIP_DESCENDANTS
            }
        } else {
            let references = if let Some(previous) = previous {
                match previous.references.checked_add(1) {
                    Some(references) => references,
                    None => return HEAP_EXCEEDED,
                }
            } else {
                if !self.over_limit
                    && self
                        .ledger
                        .charge_of(identity, bytes)
                        .checked_add(self.fresh)
                        .is_none_or(|charge| self.owner.check(self.ledger, charge).is_err())
                {
                    return HEAP_EXCEEDED;
                }
                self.ledger.live += bytes;
                1
            };
            self.undo.push((identity, previous));
            let retained = previous.unwrap_or(Retention::new(bytes, 0));
            self.ledger.storage.insert(
                identity,
                Retention {
                    references,
                    ..retained
                },
            );
            // Zero-width nodes still deduplicate their typed descendants.
            self.edges.push(ManagedStorage { identity, bytes });
            if previous.is_some() {
                SKIP_DESCENDANTS
            } else {
                DESCEND
            }
        }
    }

    pub(super) unsafe fn value(&mut self, layout: &HewValueLayout, slot: *const c_void) -> i32 {
        let visitor = self.visitor();
        // SAFETY: the caller retains the concrete slot and its defining layout.
        unsafe { visit_value(layout, slot, &raw const visitor) }
    }
}

/// Callers report a refusal to take on a value as the actor's heap limit. An
/// undescribed graph is instead a fault in the compiler's descriptors or the
/// runtime's account, so a debug runtime stops where it finds one.
fn refused(status: i32) -> i32 {
    debug_assert_ne!(
        status, UNDESCRIBED,
        "an actor's account does not match the value it holds"
    );
    status
}

unsafe extern "C" fn leaf_edges(
    context: *mut c_void,
    identity: *const c_void,
    complete: bool,
) -> i32 {
    // SAFETY: only Walk::visitor installs this callback and lends its context.
    let walk = unsafe { &mut *context.cast::<Walk<'_>>() };
    let id = identity as usize;
    if let Some(cache) = &mut walk.record {
        let end = walk.edges.len();
        if complete {
            if let Some(range) = cache.get_mut(&id) {
                range.end = end;
            }
        } else {
            cache.insert(id, end..end);
        }
    } else if let Some((cache, edges)) = walk.replay {
        if let Some(range) = cache.get(&id) {
            for child in &edges[range.clone()] {
                match walk.edge(child.identity, child.bytes) {
                    DESCEND | SKIP_DESCENDANTS => {}
                    failure => return failure,
                }
            }
            return SKIP_DESCENDANTS;
        }
    }
    DESCEND
}

unsafe extern "C" fn edge(context: *mut c_void, identity: *const c_void, bytes: u64) -> i32 {
    // SAFETY: the synchronous typed walk exclusively lends its transaction.
    unsafe { (&mut *context.cast::<Walk<'_>>()).edge(identity as usize, bytes) }
}

impl ValueOwner {
    /// Acquire typed descendants atomically. The guard rolls back every edge
    /// until the surrounding ownership transition commits.
    ///
    /// # Safety
    /// The live slot matches layout and cannot mutate during the traversal.
    /// # Errors
    /// Returns a quota refusal or an unsupported or inconsistent typed graph.
    pub unsafe fn acquire_value(
        &self,
        layout: &HewValueLayout,
        slot: *const c_void,
    ) -> Result<Acquisition, i32> {
        // SAFETY: this acquisition has no frozen transfer to replay.
        unsafe { self.acquire_for_transfer(layout, slot, None) }
    }

    pub(super) unsafe fn acquire_for_transfer(
        &self,
        layout: &HewValueLayout,
        slot: *const c_void,
        record: Option<&mut LeafEdges>,
    ) -> Result<Acquisition, i32> {
        let mut ledger = self.ledger();
        let mut walk = Walk::new(self, &mut ledger, HewManagedWalkKind::Retain);
        walk.record = record;
        // SAFETY: the caller supplies a stable concrete value.
        let status = unsafe { walk.value(layout, slot) };
        if status != 0 {
            walk.rollback();
            return Err(refused(status));
        }
        Ok(Acquisition {
            owner: self.clone(),
            storage: walk.edges,
            committed: false,
        })
    }

    /// Release descendants only when the owner's last edge to a backing ends.
    /// Missing metadata refuses the whole transition without partial refunds.
    ///
    /// # Safety
    /// The value has not yet been destroyed and belongs to this owner.
    /// # Errors
    /// Returns a descriptor refusal if the graph differs from its retained ownership.
    pub unsafe fn release_value(
        &self,
        layout: &HewValueLayout,
        slot: *const c_void,
    ) -> Result<(), i32> {
        // SAFETY: the public contract retains the exact typed value through this walk.
        unsafe { self.release_for_transfer(layout, slot, None) }
    }

    /// Release one rehomed cell's old payload. Nested Rc cells retain their own
    /// separately visited payload graphs until their graph-wide commit step.
    /// # Safety
    /// The complete transfer graph remains frozen, and this cell is visited once.
    pub(crate) unsafe fn release_transferred_payload(
        &self,
        layout: &HewValueLayout,
        slot: *const c_void,
    ) -> Result<(), i32> {
        // SAFETY: the owning transfer pins this payload until every rebind completes.
        unsafe {
            self.release_with_kind(
                layout,
                slot,
                HewManagedWalkKind::ReleaseTransferredPayload,
                None,
            )
        }
    }

    pub(super) unsafe fn release_for_transfer(
        &self,
        layout: &HewValueLayout,
        slot: *const c_void,
        replay: Option<Replay<'_>>,
    ) -> Result<(), i32> {
        // SAFETY: the source and any acquisition are pinned to the same value.
        unsafe { self.release_with_kind(layout, slot, HewManagedWalkKind::Release, replay) }
    }

    unsafe fn release_with_kind(
        &self,
        layout: &HewValueLayout,
        slot: *const c_void,
        kind: HewManagedWalkKind,
        replay: Option<Replay<'_>>,
    ) -> Result<(), i32> {
        let mut ledger = self.ledger();
        let mut walk = Walk::new(self, &mut ledger, kind);
        walk.replay = replay;
        // SAFETY: the caller retains the value until after its release walk.
        let status = unsafe { walk.value(layout, slot) };
        if status != 0 {
            walk.rollback();
            return Err(status);
        }
        Ok(())
    }

    /// Reserve an exact semantic copy before running its consuming clone glue.
    /// Shared edges charge only new owner retention; private copies report their
    /// actual planned capacity through the same descriptor visitor.
    ///
    /// # Safety
    /// The source matches layout and remains live through copy publication.
    /// # Errors
    /// Returns a quota refusal or an undescribed clone payload.
    pub unsafe fn reserve_clone(
        &self,
        layout: &HewValueLayout,
        slot: *const c_void,
    ) -> Result<StorageReservation, i32> {
        // SAFETY: this is the single-source form of the same typed copy plan.
        unsafe { self.reserve_materialization(0, &[(layout, slot, 1)]) }
    }

    /// Reserve private payload and typed semantic copies as one acquisition.
    ///
    /// # Safety
    /// Every source matches its descriptor and remains live through publication.
    /// # Errors
    /// Returns a quota refusal or an undescribed input payload.
    pub unsafe fn reserve_materialization(
        &self,
        fresh: u64,
        copies: &[(&HewValueLayout, *const c_void, u64)],
    ) -> Result<StorageReservation, i32> {
        let mut ledger = self.ledger();
        self.check(&ledger, fresh).map_err(|_| HEAP_EXCEEDED)?;
        let before = ledger.live;
        let mut walk = Walk {
            owner: self,
            ledger: &mut ledger,
            kind: HewManagedWalkKind::ClonePlan,
            record: None,
            replay: None,
            undo: Undo::new(),
            edges: smallvec::SmallVec::new(),
            fresh,
            over_limit: false,
        };
        let mut status = 0;
        'sources: for (layout, slot, count) in copies {
            for _ in 0..*count {
                // SAFETY: clone planning only reads live typed storage.
                status = unsafe { walk.value(layout, *slot) };
                if status != 0 {
                    break 'sources;
                }
            }
        }
        let bytes = (walk.ledger.live - before).checked_add(walk.fresh);
        walk.rollback();
        if status != 0 {
            return Err(refused(status));
        }
        let bytes = bytes.ok_or(HEAP_EXCEEDED)?;
        self.check(&ledger, bytes).map_err(|_| HEAP_EXCEEDED)?;
        ledger.reserved += bytes;
        Ok(StorageReservation {
            owner: self.clone(),
            bytes,
            committed: false,
        })
    }
}

impl StorageReservation {
    /// Publish a typed result against the capacity acquired before construction.
    /// The concrete walk remains the authority for retained backing identities.
    ///
    /// # Safety
    /// The result matches layout and remains unpublished until this succeeds.
    /// # Errors
    /// Returns a refusal if the actual result exceeds its reservation or has an invalid descriptor.
    pub unsafe fn commit_value(
        self,
        layout: &HewValueLayout,
        slot: *const c_void,
    ) -> Result<(), i32> {
        let reserved = self.bytes;
        // SAFETY: forwarded result contract.
        unsafe { self.adopt(layout, slot, reserved) }
    }

    /// Charge a finished copy for what it holds. The reservation came from the
    /// source, and an authored `clone` may build something larger, so only the
    /// account's limit refuses the copy.
    ///
    /// # Safety
    /// The copy matches layout and remains unpublished until this succeeds.
    /// # Errors
    /// Returns a refusal, charging nothing, when the copy does not fit.
    pub unsafe fn commit_copy(
        self,
        layout: &HewValueLayout,
        slot: *const c_void,
    ) -> Result<(), i32> {
        // SAFETY: forwarded copy contract.
        unsafe { self.adopt(layout, slot, u64::MAX) }
    }

    unsafe fn adopt(
        mut self,
        layout: &HewValueLayout,
        slot: *const c_void,
        most: u64,
    ) -> Result<(), i32> {
        let mut ledger = self.owner.ledger();
        ledger.reserved -= self.bytes;
        let before = ledger.live;
        let mut walk = Walk::new(&self.owner, &mut ledger, HewManagedWalkKind::Retain);
        // SAFETY: the caller retains the freshly constructed, unpublished value.
        let status = unsafe { walk.value(layout, slot) };
        if status != 0 || walk.ledger.live - before > most {
            walk.rollback();
            ledger.reserved += self.bytes;
            return Err(refused(if status == 0 { UNDESCRIBED } else { status }));
        }
        self.committed = true;
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use hew_cabi::managed::HewManagedValueDescriptor;
    use hew_cabi::value::HewTypeOwnershipKind;
    use std::sync::atomic::{AtomicUsize, Ordering};

    static DESCENDANTS: AtomicUsize = AtomicUsize::new(0);
    static WALK_TEST_LOCK: std::sync::Mutex<()> = std::sync::Mutex::new(());

    unsafe extern "C" fn tree(
        slot: *const c_void,
        visitor: *const HewManagedStorageVisitor,
    ) -> i32 {
        // SAFETY: each test lends two stable backing identities to this visitor.
        unsafe {
            let nodes = &*slot.cast::<[usize; 2]>();
            let visitor = &*visitor;
            match (visitor.storage)(visitor.context, nodes[0] as *const c_void, 8) {
                SKIP_DESCENDANTS => return 0,
                DESCEND => {}
                failure => return failure,
            }
            DESCENDANTS.fetch_add(1, Ordering::Relaxed);
            match (visitor.storage)(visitor.context, nodes[1] as *const c_void, 16) {
                DESCEND | SKIP_DESCENDANTS => 0,
                failure => failure,
            }
        }
    }

    fn layout() -> HewValueLayout {
        static MANAGED: HewManagedValueDescriptor = HewManagedValueDescriptor {
            slot_bytes: 8,
            visit: Some(tree),
        };
        HewValueLayout {
            size: 16,
            align: 8,
            ownership_kind: HewTypeOwnershipKind::LayoutManaged,
            release_flags: 0,
            clone_fn: None,
            drop_fn: None,
            release_start: None,
            code_owner: core::ptr::null(),
            managed: &raw const MANAGED,
        }
    }

    #[test]
    fn graph_aliases_skip_descendants_until_last_owner_release() {
        let _guard = WALK_TEST_LOCK
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let owner = ValueOwner::new(Some(24));
        let other = ValueOwner::new(Some(24));
        let nodes = [1_usize, 2];
        let layout = layout();
        DESCENDANTS.store(0, Ordering::Relaxed);
        // SAFETY: this descriptor reads only the test's stable identities.
        unsafe {
            owner
                .acquire_value(&layout, (&raw const nodes).cast())
                .unwrap()
                .commit();
            owner
                .acquire_value(&layout, (&raw const nodes).cast())
                .unwrap()
                .commit();
            assert_eq!(DESCENDANTS.load(Ordering::Relaxed), 1);
            other
                .acquire_value(&layout, (&raw const nodes).cast())
                .unwrap()
                .commit();
            assert_eq!(owner.live_bytes(), 24);
            assert_eq!(other.live_bytes(), 24);
            owner
                .release_value(&layout, (&raw const nodes).cast())
                .unwrap();
            assert_eq!(owner.live_bytes(), 24);
            owner
                .release_value(&layout, (&raw const nodes).cast())
                .unwrap();
            assert_eq!(owner.live_bytes(), 0);
            assert_eq!(other.live_bytes(), 24);
            other
                .release_value(&layout, (&raw const nodes).cast())
                .unwrap();
            assert_eq!(other.live_bytes(), 0);
        }
    }

    /// Storage without an identity can't be counted, whatever the limit.
    #[test]
    #[cfg(debug_assertions)]
    #[should_panic(expected = "account does not match the value")]
    fn a_debug_runtime_stops_at_a_value_it_cannot_account_for() {
        let nodes = [0_usize, 0];
        // SAFETY: the test's descriptor never dereferences its backing IDs.
        let _ =
            unsafe { ValueOwner::new(None).acquire_value(&layout(), (&raw const nodes).cast()) };
    }

    #[test]
    fn refused_descendant_rolls_back_parent_and_reservation() {
        let _guard = WALK_TEST_LOCK
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let owner = ValueOwner::new(Some(16));
        let nodes = [3_usize, 4];
        let layout = layout();
        // SAFETY: the test's descriptor never dereferences its backing IDs.
        unsafe {
            assert!(matches!(
                owner.acquire_value(&layout, (&raw const nodes).cast()),
                Err(HEAP_EXCEEDED)
            ));
            assert_eq!(owner.live_bytes(), 0);
            assert!(matches!(
                owner.reserve_clone(&layout, (&raw const nodes).cast()),
                Err(HEAP_EXCEEDED)
            ));
            assert_eq!(owner.live_bytes(), 0);
            owner
                .acquire(&[ManagedStorage {
                    identity: 3,
                    bytes: 16,
                }])
                .unwrap()
                .commit();
            assert_eq!(owner.live_bytes(), 16);
        }
    }
}
