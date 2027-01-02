//! Path-sensitive availability of SSA obligations, local storage and loans.
//!
//! Guaranteed inputs can be read or explicitly copied, never consumed or
//! escaped. Local loans keep their immediate owner or parent loan live until
//! they end. Local activity is separate from content availability; capture
//! initialization follows the same paths as its environment.

use std::collections::{BTreeMap, BTreeSet, VecDeque};

use crate::{
    BlockId, BoundaryDecision, CallUnwind, Edge, OwnKind, OwnerRoot, PlaceBase, SemFunction,
    SemOpKind, SemTerminator, SnapshotDecision, ValueId,
};

#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct Violation {
    pub block: BlockId,
    pub value: Option<ValueId>,
    pub place: Option<crate::PlaceId>,
    pub obligation: Obligation,
    pub reason: &'static str,
}

/// Which user-facing rule a violation breaks, if any.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Obligation {
    /// An internal ownership invariant.
    None,
    /// A linear owner is still live at a normal exit.
    Linear,
    /// One owner may hold a consuming method's receiver or another linear
    /// value, so its release cannot both spare the one and abandon the other.
    ReceiverAmbiguous,
    /// A receiver whose members a normal exit releases still holds a linear
    /// field: the named field of the shape.
    LinearField {
        shape: crate::AggregateShapeId,
        field: u32,
    },
    /// An abandonment action moves its receiver whole: into a call, another
    /// value, another consuming method or `abandon`.
    ActionMovesReceiver,
}

// A set of possible availability states. Joins union possibilities; a use
// requires LIVE alone, while a definition requires DEAD alone. Definitions
// reset availability, so a loop-local SSA definition creates a fresh dynamic
// obligation rather than inheriting the previous iteration's consumption.
const DEAD: u8 = 1;
const LIVE: u8 = 2;

const CELL_CHUNK: usize = 64;

/// Availability cells shared copy-on-write in fixed chunks. A block touches
/// few cells, so cloning a state along an edge costs its chunk count rather
/// than its width, and a join skips the chunks both sides still share.
#[derive(Clone)]
struct Cells {
    chunks: Vec<std::rc::Rc<[u8; CELL_CHUNK]>>,
    len: usize,
    // Only the diagnostic replay needs a per-operation write set. The
    // fixed-point solver continues to share chunks without a change log.
    changed: Option<Vec<usize>>,
}

impl Cells {
    fn new(len: usize, fill: u8) -> Self {
        let chunk = std::rc::Rc::new([fill; CELL_CHUNK]);
        Self {
            chunks: vec![chunk; len.div_ceil(CELL_CHUNK)],
            len,
            changed: None,
        }
    }

    fn from_cells(cells: impl IntoIterator<Item = u8>) -> Self {
        let mut chunks = Vec::new();
        let mut len = 0;
        let mut chunk = [0; CELL_CHUNK];
        for cell in cells {
            chunk[len % CELL_CHUNK] = cell;
            len += 1;
            if len % CELL_CHUNK == 0 {
                chunks.push(std::rc::Rc::new(chunk));
            }
        }
        if len % CELL_CHUNK != 0 {
            chunks.push(std::rc::Rc::new(chunk));
        }
        Self {
            chunks,
            len,
            changed: None,
        }
    }

    fn set(&mut self, index: usize, cell: u8) {
        assert!(index < self.len, "availability cell out of range");
        let chunk = &mut self.chunks[index / CELL_CHUNK];
        if chunk[index % CELL_CHUNK] != cell {
            std::rc::Rc::make_mut(chunk)[index % CELL_CHUNK] = cell;
            if let Some(changed) = &mut self.changed {
                changed.push(index);
            }
        }
    }

    fn changes(&mut self) -> impl Iterator<Item = usize> + '_ {
        self.changed
            .iter_mut()
            .flat_map(|changed| changed.drain(..))
    }

    /// Union `other`'s possibilities into these cells; true if any changed.
    fn join(&mut self, other: &Self) -> bool {
        let mut changed = false;
        for (mine, theirs) in self.chunks.iter_mut().zip(&other.chunks) {
            if std::rc::Rc::ptr_eq(mine, theirs)
                || mine.iter().zip(theirs.iter()).all(|(m, t)| m | t == *m)
            {
                continue;
            }
            for (m, t) in std::rc::Rc::make_mut(mine).iter_mut().zip(theirs.iter()) {
                *m |= t;
            }
            changed = true;
        }
        changed
    }

    /// Positions whose cell has any bit of `mask`, in order.
    fn positions(&self, mask: u8) -> impl Iterator<Item = usize> + '_ {
        self.chunks
            .iter()
            .enumerate()
            .filter(move |(_, chunk)| chunk.iter().fold(0, |all, cell| all | cell) & mask != 0)
            .flat_map(move |(base, chunk)| {
                chunk
                    .iter()
                    .enumerate()
                    .filter(move |(_, cell)| *cell & mask != 0)
                    .map(move |(offset, _)| base * CELL_CHUNK + offset)
            })
            .filter(|index| *index < self.len)
    }
}

impl std::ops::Index<usize> for Cells {
    type Output = u8;

    fn index(&self, index: usize) -> &u8 {
        assert!(index < self.len, "availability cell out of range");
        &self.chunks[index / CELL_CHUNK][index % CELL_CHUNK]
    }
}

#[derive(Clone)]
struct State {
    values: Cells,
    /// Debug values and generator scalars, indexed by `Flow::scalar_indices`.
    scalar_values: Cells,
    fault: u8,
    places: Cells,
    locals: Cells,
    exit: u8,
    defers: crate::defer::Schedule,
    receiver_return: bool,
    /// This path left an opaque close's entry safepoint on its overflow or
    /// cancellation edge. The close has not started, and the receiver only
    /// it can release is left behind rather than closed again.
    unstarted_close: bool,
    linear_origins: super::linear::Origins,
    release_inputs: crate::defer::LocalReleaseInputs,
}

const ORDINARY: u8 = 1;
const TRAP: u8 = 2;
const CANCEL: u8 = 4;

/// Verified semantics of an implicit cleanup, independent of fault transport.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CleanupMode {
    /// Normal scope exit or replacement; a linear consume is still required.
    Ordinary,
    /// Explicit normal-exit completion of the exact checked receiver owner.
    TerminalReceiver,
    /// Fault or cancellation cleanup releases a linear value without an
    /// explicit consume: it runs the value's abandonment action, as a
    /// resource runs its close.
    Trap,
    /// The explicit `abandon(value)` builtin: the implicit release, linear
    /// values included, on a normal path.
    Abandon,
}

/// How cleanup releases contents in this body.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ReleaseDisposition {
    /// Use the value's ordinary release contract.
    Whole,
    /// This is the exact authored record close. Release its remaining members.
    Members,
    /// This is the exact authored opaque close. Its contents must already be consumed.
    MustConsume,
}

/// Whether one leaf of a cleanup's content partition holds a value there,
/// decided by the same availability flow that admits the cleanup. A backend
/// releases exactly what this says instead of testing every leaf at run time.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum LeafContents {
    /// No path reaching the cleanup leaves contents here.
    Absent,
    /// Every path reaching the cleanup leaves contents here.
    Present,
    /// The paths disagree; the leaf's initialization state decides at run time.
    Conditional,
}

impl LeafContents {
    fn from_state(state: u8) -> Self {
        match state & (DEAD | LIVE) {
            LIVE => Self::Present,
            DEAD => Self::Absent,
            _ => Self::Conditional,
        }
    }
}

/// Immutable output of the existing lifetime flow for one checked function.
/// Rebuild after changing its operations or control flow.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PlaceLifetimes {
    debug: BTreeMap<BlockId, BlockDebugAvailability>,
    /// Potentially occupied owners and leaves before candidate park points.
    suspension_owners: BTreeMap<(BlockId, usize), Vec<PlaceBase>>,
    operations: BTreeMap<crate::OpId, CleanupMode>,
    /// Merged availability bits per content leaf at each cleanup site.
    contents: BTreeMap<crate::OpId, BTreeMap<crate::PlaceId, u8>>,
    local_release_inputs: BTreeMap<crate::OpId, BTreeSet<ValueId>>,
    own_close: Option<CloseReceiver>,
    unconsumed_close: Option<crate::OpId>,
    /// Owners an implicit release finds holding exactly the consuming
    /// method's receiver. They release its members, as the receiver's own
    /// seat does, so the method never abandons the value it finishes.
    receiver_owners: BTreeSet<PlaceBase>,
    /// Owners an implicit release finds holding another linear value.
    other_owners: BTreeSet<PlaceBase>,
    /// Owners an implicit release finds holding the receiver on some paths
    /// and another linear value on others. One release cannot do both, so
    /// the method is refused.
    ambiguous_owners: BTreeSet<PlaceBase>,
    reachable: BTreeSet<BlockId>,
}

/// Named bindings definitely available at entry and changes after each operation.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct BlockDebugAvailability {
    /// In ascending order, each binding once.
    pub entry: Vec<PlaceBase>,
    pub changes: Vec<DebugAvailabilityChange>,
}

/// Bindings made available or unavailable by one operation.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct DebugAvailabilityChange {
    pub added: Vec<PlaceBase>,
    pub removed: Vec<PlaceBase>,
}

impl DebugAvailabilityChange {
    fn apply(&self, available: &mut BTreeSet<PlaceBase>) {
        for base in &self.removed {
            available.remove(base);
        }
        available.extend(&self.added);
    }
}

/// The same cells the lifetime flow updates determine whether a debugger
/// can read a binding. A projection needs both its root and every leaf.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum DebugCell {
    Value(usize),
    Scalar(usize),
    Local(usize),
    Leaf(usize),
}

impl DebugCell {
    fn live(self, state: &State) -> bool {
        let cell = match self {
            Self::Value(i) => state.values[i],
            Self::Scalar(i) => state.scalar_values[i],
            Self::Local(i) => state.locals[i],
            Self::Leaf(i) => state.places[i],
        };
        cell == LIVE
    }
}

/// Resolve the projection plan once per function. The inverse index lets
/// one operation invalidate just the bindings that read its changed cells.
#[derive(Default)]
struct DebugInputs {
    /// In ascending order of binding. The rest of the replay names a binding
    /// by its position here.
    bindings: Vec<(PlaceBase, Vec<DebugCell>)>,
    readers: BTreeMap<DebugCell, Vec<usize>>,
}

impl DebugInputs {
    fn new(flow: &Flow<'_>) -> Self {
        let mut inputs = Self::default();
        for &base in &flow.debug_bindings {
            let Some(cells) = flow.debug_cells(base) else {
                continue;
            };
            for &cell in &cells {
                let readers = inputs.readers.entry(cell).or_default();
                readers.push(inputs.bindings.len());
            }
            inputs.bindings.push((base, cells));
        }
        inputs
    }

    fn position(&self, base: PlaceBase) -> usize {
        self.bindings
            .binary_search_by_key(&base, |(binding, _)| *binding)
            .expect("recorded changes name known bindings")
    }

    fn changed(&self, state: &mut State, affected: &mut Vec<usize>) {
        let mut visit = |cell| {
            if let Some(readers) = self.readers.get(&cell) {
                affected.extend(readers);
            }
        };
        for i in state.values.changes() {
            visit(DebugCell::Value(i));
        }
        for i in state.scalar_values.changes() {
            visit(DebugCell::Scalar(i));
        }
        for i in state.locals.changes() {
            visit(DebugCell::Local(i));
        }
        for i in state.places.changes() {
            visit(DebugCell::Leaf(i));
        }
    }
}

/// Record one fixed-point alternative, intersecting it with the previous
/// alternatives as their deltas are replayed in operation order.
struct DebugRecorder<'a> {
    inputs: &'a DebugInputs,
    /// The earlier alternatives' availability, replayed alongside this one,
    /// and their changes.
    previous: Option<(Vec<bool>, Vec<DebugAvailabilityChange>)>,
    current: Vec<bool>,
    result: BlockDebugAvailability,
}

impl<'a> DebugRecorder<'a> {
    fn new(inputs: &'a DebugInputs, previous: Option<BlockDebugAvailability>) -> Self {
        Self {
            inputs,
            previous: previous.map(|previous| {
                let mut available = vec![false; inputs.bindings.len()];
                for base in previous.entry {
                    available[inputs.position(base)] = true;
                }
                (available, previous.changes)
            }),
            current: Vec::with_capacity(inputs.bindings.len()),
            result: BlockDebugAvailability::default(),
        }
    }

    /// Whether every alternative so far can read the binding.
    fn live(&self, binding: usize, state: &State) -> bool {
        self.previous
            .as_ref()
            .is_none_or(|(available, _)| available[binding])
            && self.inputs.bindings[binding]
                .1
                .iter()
                .all(|cell| cell.live(state))
    }

    fn record(&mut self, position: usize, state: &mut State) {
        if position == 0 {
            if !self.inputs.bindings.is_empty() {
                state.values.changed = Some(Vec::new());
                state.scalar_values.changed = Some(Vec::new());
                state.locals.changed = Some(Vec::new());
                state.places.changed = Some(Vec::new());
            }
            for (binding, &(base, _)) in self.inputs.bindings.iter().enumerate() {
                let live = self.live(binding, state);
                self.current.push(live);
                if live {
                    self.result.entry.push(base);
                }
            }
            return;
        }
        let mut affected = Vec::new();
        self.inputs.changed(state, &mut affected);
        if let Some((available, changes)) = &mut self.previous {
            // The intersection can change even when this path did nothing.
            let delta = &changes[position - 1];
            for (bases, live) in [(&delta.removed, false), (&delta.added, true)] {
                for &base in bases {
                    let binding = self.inputs.position(base);
                    available[binding] = live;
                    affected.push(binding);
                }
            }
        }
        affected.sort_unstable();
        affected.dedup();
        let mut change = DebugAvailabilityChange::default();
        for binding in affected {
            let live = self.live(binding, state);
            if live != std::mem::replace(&mut self.current[binding], live) {
                let changed = if live {
                    &mut change.added
                } else {
                    &mut change.removed
                };
                changed.push(self.inputs.bindings[binding].0);
            }
        }
        self.result.changes.push(change);
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct CloseReceiver {
    value: ValueId,
    seat: Option<crate::PlaceId>,
    release: ReleaseDisposition,
}

impl PlaceLifetimes {
    fn new() -> Self {
        Self {
            debug: BTreeMap::new(),
            suspension_owners: BTreeMap::new(),
            operations: BTreeMap::new(),
            contents: BTreeMap::new(),
            local_release_inputs: BTreeMap::new(),
            own_close: None,
            unconsumed_close: None,
            receiver_owners: BTreeSet::new(),
            other_owners: BTreeSet::new(),
            ambiguous_owners: BTreeSet::new(),
            reachable: BTreeSet::new(),
        }
    }

    /// Bindings initialized on every feasible alternative at a block position.
    #[must_use]
    pub fn debug_at(&self, block: BlockId, position: usize) -> Option<BTreeSet<PlaceBase>> {
        let block = self.debug_block(block)?;
        let changes = block.changes.get(..position)?;
        let mut available = block.entry.iter().copied().collect();
        for change in changes {
            change.apply(&mut available);
        }
        Some(available)
    }

    /// Read availability in operation order without reconstructing snapshots.
    #[must_use]
    pub fn debug_block(&self, block: BlockId) -> Option<&BlockDebugAvailability> {
        self.debug.get(&block)
    }

    /// Owners potentially present before the operation or terminator at this
    /// position. The backend selects which of these sites actually suspend.
    #[must_use]
    pub fn suspension_owners(&self, block: BlockId, position: usize) -> Option<&[PlaceBase]> {
        self.suspension_owners
            .get(&(block, position))
            .map(Vec::as_slice)
    }

    /// Whether some verified fault/park alternative reaches this block.
    #[must_use]
    pub fn is_reachable(&self, block: BlockId) -> bool {
        self.reachable.contains(&block)
    }

    /// Whether `leaf` may still hold its value on some path into the
    /// release at `operation`.
    #[must_use]
    pub fn may_hold(&self, operation: crate::OpId, leaf: crate::PlaceId) -> bool {
        self.contents
            .get(&operation)
            .and_then(|leaves| leaves.get(&leaf))
            .is_some_and(|contents| contents & LIVE != 0)
    }

    /// The checked disposition of a reachable end-lifetime or destroy operation.
    #[must_use]
    pub fn cleanup(&self, operation: crate::OpId) -> Option<CleanupMode> {
        self.operations.get(&operation).copied()
    }

    /// What each leaf of a reachable cleanup's content partition holds there.
    #[must_use]
    pub fn cleanup_contents(
        &self,
        operation: crate::OpId,
    ) -> Option<BTreeMap<crate::PlaceId, LeafContents>> {
        self.contents.get(&operation).map(|leaves| {
            leaves
                .iter()
                .map(|(&place, &state)| (place, LeafContents::from_state(state)))
                .collect()
        })
    }

    /// Select the release for a cleanup source or one of its canonical leaves.
    #[must_use]
    pub fn release_disposition(&self, source: PlaceBase) -> ReleaseDisposition {
        self.own_close
            .as_ref()
            .filter(|receiver| {
                let own = match source {
                    PlaceBase::Value(value) => receiver.value == value,
                    PlaceBase::Place(place) => receiver.seat == Some(place),
                };
                own || receiver.release == ReleaseDisposition::Members
                    && self.receiver_owners.contains(&source)
                    && !self.other_owners.contains(&source)
                    && !self.ambiguous_owners.contains(&source)
            })
            .map_or(ReleaseDisposition::Whole, |receiver| receiver.release)
    }

    /// Only the receiver of its own record close may release fields separately.
    pub(crate) fn record_close_seat(
        function: &SemFunction,
        resources: &BTreeMap<hew_types::ResolvedTy, crate::ResourceRelease>,
    ) -> Option<crate::PlaceId> {
        let receiver = function.params.first()?;
        if !matches!(resources.get(&receiver.ty), Some(crate::ResourceRelease::RecordClose { close, .. }) if *close == function.callable)
        {
            return None;
        }
        Self::own_close_for(function, resources)?.seat
    }

    fn own_close_for(
        function: &SemFunction,
        resources: &BTreeMap<hew_types::ResolvedTy, crate::ResourceRelease>,
    ) -> Option<CloseReceiver> {
        let receiver = function.params.first()?;
        let disposition = match resources.get(&receiver.ty) {
            Some(crate::ResourceRelease::RecordClose { close, .. })
                if *close == function.callable =>
            {
                ReleaseDisposition::Members
            }
            // Every consuming method of a `#[linear]` value finishes its
            // receiver, so a fault or cancellation inside it releases the
            // members instead of abandoning the value a second time.
            Some(crate::ResourceRelease::RecordClose { .. })
                if function.terminal_receiver == Some(receiver.value) =>
            {
                ReleaseDisposition::Members
            }
            Some(crate::ResourceRelease::OpaqueClose { close, .. })
                if *close == function.callable =>
            {
                ReleaseDisposition::MustConsume
            }
            _ => return None,
        };
        // Owned source parameters enter their lexical storage in the entry
        // block. Follow the store of the incoming receiver, whose SSA identity
        // is fixed by the selected consuming close signature.
        let seat = function
            .blocks
            .iter()
            .find(|block| block.id == function.entry)?
            .operations()
            .find_map(|op| match &op.kind {
                SemOpKind::StoreInit { place, value } if value.value == receiver.value => {
                    Some(*place)
                }
                _ => None,
            });
        Some(CloseReceiver {
            value: receiver.value,
            seat,
            release: disposition,
        })
    }

    pub(crate) fn unconsumed_close(&self) -> Option<crate::OpId> {
        self.unconsumed_close
    }

    pub(crate) fn local_release_inputs(
        &self,
        operation: crate::OpId,
    ) -> Option<&BTreeSet<ValueId>> {
        self.local_release_inputs.get(&operation)
    }

    /// Visit each type potentially held at a checked cleanup site and its
    /// release disposition. A partition releases its live leaves separately.
    /// Returns whether any visit returned true.
    pub fn visit_released_types(
        &self,
        function: &SemFunction,
        types: &BTreeMap<ValueId, &hew_types::ResolvedTy>,
        op: &crate::SemOp,
        mut visit: impl FnMut(&hew_types::ResolvedTy, ReleaseDisposition) -> bool,
    ) -> bool {
        if self.cleanup(op.id).is_none() {
            return false;
        }
        let place_ty = |id: crate::PlaceId| {
            crate::projection::declaration(&function.places, id).map(|place| &place.ty)
        };
        let mut release = |source, ty| visit(ty, self.release_disposition(source));
        if let Some(leaves) = self.contents.get(&op.id) {
            let mut any = false;
            for (&place, &state) in leaves {
                any |= state & LIVE != 0
                    && place_ty(place).is_some_and(|ty| release(PlaceBase::Place(place), ty));
            }
            return any;
        }
        match &op.kind {
            SemOpKind::DestroyValue { value } | SemOpKind::Abandon { value } => types
                .get(&value.value)
                .is_some_and(|ty| release(PlaceBase::Value(value.value), ty)),
            SemOpKind::EndLifetime { place } | SemOpKind::StoreAssign { place, .. } => {
                place_ty(*place).is_some_and(|ty| release(PlaceBase::Place(*place), ty))
            }
            _ => false,
        }
    }
}

/// Which release operations can run an authored `close`.
///
/// The released type is the place's declared type or the destroyed value's,
/// which is the same type physical MIR resolves its release glue from.
fn fault_releases(
    function: &SemFunction,
    lifetimes: &PlaceLifetimes,
    release_may_fault: &dyn Fn(&hew_types::ResolvedTy, ReleaseDisposition) -> bool,
) -> (BTreeSet<crate::OpId>, BTreeSet<crate::PlaceId>) {
    let types = function.value_types();
    let places: BTreeSet<_> = function
        .places
        .iter()
        .filter_map(|place| {
            release_may_fault(
                &place.ty,
                lifetimes.release_disposition(PlaceBase::Place(place.id)),
            )
            .then_some(place.id)
        })
        .collect();
    let mut releases = BTreeSet::new();
    for block in &function.blocks {
        for op in block.operations() {
            let may_fault = match &op.kind {
                SemOpKind::EndLifetime { place } | SemOpKind::StoreAssign { place, .. } => {
                    places.contains(place)
                }
                SemOpKind::DestroyValue { value } | SemOpKind::Abandon { value } => {
                    types.get(&value.value).is_some_and(|ty| {
                        release_may_fault(
                            ty,
                            lifetimes.release_disposition(PlaceBase::Value(value.value)),
                        )
                    })
                }
                _ => false,
            };
            if may_fault {
                releases.insert(op.id);
            }
        }
        // A runtime mutation may release the contents it displaced.
        if let SemTerminator::RtCall {
            id, family, args, ..
        } = &block.terminator
        {
            let receiver = family
                .releases_receiver_contents()
                .then_some(args)
                .and_then(|args| args.first())
                .and_then(|arg| types.get(&arg.operand.value).copied());
            if receiver.is_some_and(|ty| release_may_fault(ty, ReleaseDisposition::Whole)) {
                releases.insert(*id);
            }
        }
    }
    (releases, places)
}

pub(crate) struct Analysis {
    pub violations: Vec<Violation>,
    pub lifetimes: PlaceLifetimes,
}

#[allow(
    clippy::too_many_lines,
    clippy::too_many_arguments,
    reason = "keep availability convergence and final diagnostics together"
)]
pub(crate) fn verify(
    function: &SemFunction,
    actor: Option<&crate::SemActor>,
    projections: &crate::PlacePlan,
    facts: &crate::ownership::TypeFactTable,
    shapes: &[crate::SemAggregateShape],
    cleanup: Cleanup,
    resources: &BTreeMap<hew_types::ResolvedTy, crate::ResourceRelease>,
    release_may_fault: &dyn Fn(&hew_types::ResolvedTy, ReleaseDisposition) -> bool,
) -> Analysis {
    let mut lifetimes = PlaceLifetimes::new();
    lifetimes.own_close = PlaceLifetimes::own_close_for(function, resources);
    let mut flow = Flow::new(
        function,
        actor,
        projections,
        facts,
        shapes,
        cleanup,
        fault_releases(function, &lifetimes, release_may_fault),
    );
    flow.abandon_action = function.terminal_receiver.is_some()
        && function.params.first().is_some_and(|receiver| {
            matches!(
                resources.get(&receiver.ty),
                Some(crate::ResourceRelease::RecordClose { close, .. })
                    if *close == function.callable
            )
        });
    let opaque_receiver = lifetimes
        .own_close
        .filter(|receiver| receiver.release == ReleaseDisposition::MustConsume)
        .map(|receiver| receiver.value);
    if !flow.blocks.contains_key(&function.entry) {
        return Analysis {
            violations: Vec::new(),
            lifetimes,
        };
    }
    let mut initial = State {
        values: Cells::new(flow.values.len(), DEAD),
        scalar_values: Cells::new(flow.scalars.len(), DEAD),
        fault: DEAD,
        exit: ORDINARY,
        defers: crate::defer::Schedule::default(),
        receiver_return: false,
        unstarted_close: false,
        linear_origins: super::linear::Origins::default(),
        release_inputs: crate::defer::LocalReleaseInputs::default(),
        locals: Cells::new(flow.local_indices.len(), DEAD),
        places: Cells::from_cells(flow.places.iter().map(|(id, owner)| {
            if let OwnerRoot::Session(root) = owner {
                if function
                    .places
                    .iter()
                    .find(|place| place.id == *root)
                    .is_some_and(|place| {
                        let crate::PlaceOrigin::Session { contents, .. } = &place.origin else {
                            return false;
                        };
                        let path: Vec<_> = flow
                            .projections
                            .projection(*id)
                            .into_iter()
                            .flat_map(|projection| projection.path.iter().map(|step| step.field))
                            .collect();
                        contents.contains(&path)
                    })
                {
                    LIVE
                } else {
                    DEAD
                }
            } else if flow.projections.projection(*id).is_some()
                || flow.deferred_places.contains(id)
            {
                DEAD
            } else {
                LIVE
            }
        })),
    };
    for param in &function.params {
        if let Some(&index) = flow.scalar_indices.get(&param.value) {
            initial.scalar_values.set(index, LIVE);
        }
        if let Some(&index) = flow.indices.get(&param.value) {
            initial.values.set(index, LIVE);
        }
        for (index, (place, owner)) in flow.places.iter().enumerate() {
            if *owner == OwnerRoot::Value(param.value) && !flow.deferred_places.contains(place) {
                initial.places.set(index, flow.actor_entry_state(*place));
            }
        }
    }
    initial.linear_origins =
        super::linear::Origins::parameters(function, &flow.linear_values, opaque_receiver);
    // Availability is joined only within one active/parked fault alternative.
    // Otherwise an absent saved return on the body-fault path would poison the
    // no-fault continuation, or a refinement could incorrectly invent a value.
    let unstarted = opaque_receiver
        .and_then(|_| flow.blocks.get(&function.entry))
        .and_then(|entry| match &entry.terminator {
            SemTerminator::Safepoint {
                cancel: Some(cancel),
                ..
            } => Some(cancel.target),
            _ => None,
        });
    let mut incoming = BTreeMap::from([(function.entry, vec![initial])]);
    let mut queue = VecDeque::from([function.entry]);
    let mut queued = BTreeSet::from([function.entry]);
    while let Some(block) = queue.pop_front() {
        queued.remove(&block);
        for alternative in incoming[&block].clone() {
            let cleanup_exit = alternative.exit;
            for (target, mut state) in flow.block(
                block,
                alternative,
                cleanup_exit,
                &mut |_| {},
                &mut lifetimes,
                None,
            ) {
                if block == function.entry && Some(target) == unstarted {
                    state.unstarted_close = true;
                }
                let alternatives = incoming.entry(target).or_default();
                let incompatible = alternatives
                    .iter()
                    .any(|old| !old.defers.same_phase(&state.defers));
                let mut changed = false;
                if incompatible {
                    state.defers.invalid_join = true;
                    for old in alternatives.iter_mut() {
                        changed |= !old.defers.invalid_join;
                        old.defers.invalid_join = true;
                    }
                }
                if let Some(previous) = alternatives.iter_mut().find(|old| {
                    old.receiver_return == state.receiver_return
                        && old.unstarted_close == state.unstarted_close
                        && old.fault == state.fault
                        && old.exit == state.exit
                        && old.defers.same_faults(&state.defers)
                }) {
                    changed |= previous.scalar_values.join(&state.scalar_values);
                    changed |= previous.defers.join(&state.defers);
                    changed |= previous.linear_origins.join(&state.linear_origins);
                    changed |= previous.release_inputs.join(&state.release_inputs);
                    changed |= previous.locals.join(&state.locals);
                    changed |= previous.values.join(&state.values);
                    changed |= previous.places.join(&state.places);
                } else {
                    alternatives.push(state);
                    changed = true;
                }
                if changed && queued.insert(target) {
                    queue.push_back(target);
                }
            }
        }
    }
    // Diagnose the fixed point, not a transient partial predecessor set.
    let mut violations = Vec::new();
    lifetimes.operations.clear();
    lifetimes.contents.clear();
    lifetimes.local_release_inputs.clear();
    lifetimes.unconsumed_close = None;
    lifetimes.receiver_owners.clear();
    lifetimes.other_owners.clear();
    lifetimes.ambiguous_owners.clear();
    lifetimes.reachable.extend(incoming.keys().copied());
    let debug_inputs = DebugInputs::new(&flow);
    for (block, alternatives) in incoming {
        // Cleanup has one disposition per operation. Keep the exit-cause
        // certainty common to all alternatives without merging their owners.
        let cleanup_exit = alternatives
            .iter()
            .fold(0, |causes, state| causes | state.exit);
        let mut availability = None;
        for state in alternatives {
            let mut recorder = DebugRecorder::new(&debug_inputs, availability);
            flow.block(
                block,
                state,
                cleanup_exit,
                &mut |v| violations.push(v),
                &mut lifetimes,
                Some(&mut recorder),
            );
            availability = Some(recorder.result);
        }
        lifetimes
            .debug
            .extend(availability.map(|recorded| (block, recorded)));
    }
    // One owner has one release recipe: it cannot release the receiver's
    // members at one site or path and abandon another linear value at the
    // next.
    let conflicted: BTreeSet<PlaceBase> = lifetimes
        .receiver_owners
        .intersection(&lifetimes.other_owners)
        .chain(&lifetimes.ambiguous_owners)
        .copied()
        .collect();
    for owner in conflicted {
        let (value, place) = match owner {
            PlaceBase::Value(value) => (Some(value), None),
            PlaceBase::Place(place) => (None, Some(place)),
        };
        violations.push(Violation {
            block: function.entry,
            value,
            place,
            obligation: Obligation::ReceiverAmbiguous,
            reason: "an owner may hold the consuming method's receiver or another linear value",
        });
    }
    Analysis {
        violations,
        lifetimes,
    }
}

fn combine_fault(primary: u8, secondary: u8) -> u8 {
    (if primary & LIVE != 0 || secondary & LIVE != 0 {
        LIVE
    } else {
        0
    }) | (if primary & DEAD != 0 && secondary & DEAD != 0 {
        DEAD
    } else {
        0
    })
}

fn combine_exit(primary: u8, secondary: u8) -> u8 {
    (primary | secondary) & !ORDINARY
        | if primary & ORDINARY != 0 && secondary & ORDINARY != 0 {
            ORDINARY
        } else {
            0
        }
}

fn mark_trap(state: &mut State) {
    state.exit = if state.exit == ORDINARY {
        TRAP
    } else {
        state.exit | TRAP
    };
}

/// Releases, and the moves and plain copies that hand a failing `var self`
/// method's receiver back to its caller.
fn is_cleanup(op: &crate::SemOp, handback: bool) -> bool {
    matches!(
        op.kind,
        SemOpKind::EndBorrow { .. }
            | SemOpKind::TaskScopeClose { .. }
            | SemOpKind::DestroyValue { .. }
            | SemOpKind::Abandon { .. }
            | SemOpKind::EndLifetime { .. }
            | SemOpKind::LoadTake { .. }
            | SemOpKind::Destructure { .. }
    ) || is_plain_copy(op)
        || (handback
            && matches!(
                op.kind,
                SemOpKind::StoreInit { .. } | SemOpKind::AggregateMake { .. }
            ))
}

fn cleanup_start(ops: &[crate::SemOp], handback: bool) -> usize {
    ops.iter()
        .rposition(|op| !is_cleanup(op, handback))
        .map_or(0, |index| index + 1)
}

/// A copy of a place that owns nothing: it cannot fail, so a fault edge may
/// hand a plain `var self` receiver back with it and leave the place for the
/// defers that still read it.
pub(crate) fn is_plain_copy(op: &crate::SemOp) -> bool {
    matches!((&op.kind, op.results.as_slice()),
        (SemOpKind::LoadCopy { .. }, [copy]) if copy.own == OwnKind::None)
}

/// The same defer boundaries justify cleanup edges and drive lifetime flow.
pub(crate) struct Cleanup {
    pub(crate) suffixes: BTreeMap<BlockId, usize>,
    defers: crate::defer::Plan,
}

impl Cleanup {
    pub(crate) fn new(
        function: &SemFunction,
        defers: Result<crate::defer::Plan, &'static str>,
    ) -> Self {
        Self {
            suffixes: cleanup_suffixes(function, defers.is_ok()),
            defers: defers.unwrap_or_default(),
        }
    }
}

/// A least fixed point admits only cleanup suffixes with a finite trap exit.
/// A cycle cannot justify itself, and an ordinary operation cannot enter the
/// region merely because a later terminator happens to trap.
fn cleanup_suffixes(function: &SemFunction, valid_boundaries: bool) -> BTreeMap<BlockId, usize> {
    let mut suffixes = BTreeMap::new();
    loop {
        let before = suffixes.len();
        for block in &function.blocks {
            if suffixes.contains_key(&block.id) {
                continue;
            }
            let terminal = match &block.terminator {
                SemTerminator::Trap { .. }
                | SemTerminator::ResumeUnwind { .. }
                | SemTerminator::RecoverFault { .. } => true,
                SemTerminator::Suspend {
                    kind:
                        crate::SuspendKind::Join {
                            mode: crate::TaskScopeJoinMode::PropagateFault,
                            ..
                        },
                    resumes,
                    cancel,
                    unwind,
                    ..
                } => resumes
                    .iter()
                    .chain([cancel, unwind])
                    .all(|edge| suffixes.get(&edge.target) == Some(&0)),
                SemTerminator::CleanupDispatch { fault, .. } => {
                    suffixes.get(&fault.target) == Some(&0)
                }
                SemTerminator::EnterDefer { .. }
                | SemTerminator::FinishDefer { .. }
                | SemTerminator::CheckedRaiseFault { .. } => valid_boundaries,
                SemTerminator::Goto(edge) => suffixes.get(&edge.target) == Some(&0),
                SemTerminator::RtCall { family, normal, .. } if family.is_slot_refill() => {
                    suffixes.get(&normal.target) == Some(&0)
                }
                SemTerminator::Branch {
                    then_target,
                    else_target,
                    ..
                } => {
                    suffixes.get(&then_target.target) == Some(&0)
                        && suffixes.get(&else_target.target) == Some(&0)
                }
                _ => false,
            };
            if terminal {
                suffixes.insert(block.id, cleanup_start(&block.ops, true));
            }
        }
        if suffixes.len() == before {
            return suffixes;
        }
    }
}

struct Flow<'a> {
    defers: crate::defer::Plan,
    /// Releases that can run an authored `close`, so a fault may be owned
    /// after them and the enclosing cleanup must dispatch its outcome (D516).
    fault_releases: BTreeSet<crate::OpId>,
    fault_release_places: BTreeSet<crate::PlaceId>,
    terminal_receiver: Option<ValueId>,
    /// The first linear field of the receiver's record, which a normal exit
    /// releasing the receiver's members would release implicitly.
    receiver_linear_field: Option<(crate::AggregateShapeId, u32)>,
    linear_records: BTreeSet<crate::AggregateShapeId>,
    blocks: BTreeMap<BlockId, &'a crate::SemBlock>,
    indices: BTreeMap<ValueId, usize>,
    values: Vec<ValueId>,
    /// Copy values have no consuming ownership obligation. Retain initialized
    /// values conservatively for generator transfer checks in this same flow.
    scalars: Vec<ValueId>,
    scalar_indices: BTreeMap<ValueId, usize>,
    guaranteed: BTreeSet<ValueId>,
    local_borrows: BTreeSet<ValueId>,
    /// Prepared invocation loans retain their typed exclusive access until drain.
    exclusive_borrows: BTreeSet<ValueId>,
    parents: BTreeMap<ValueId, PlaceBase>,
    // Derived lookup index over the same canonical dependency graph.
    dependents: BTreeMap<PlaceBase, Vec<PlaceBase>>,
    local_indices: BTreeMap<crate::PlaceId, usize>,
    debug_bindings: BTreeSet<PlaceBase>,
    /// The local each `local_indices` position names.
    local_places: Vec<crate::PlaceId>,
    local_release_places: BTreeSet<crate::PlaceId>,
    linear_places: BTreeSet<crate::PlaceId>,
    linear_values: BTreeSet<ValueId>,
    cleanup_suffixes: BTreeMap<BlockId, usize>,
    places: Vec<(crate::PlaceId, OwnerRoot)>,
    /// Positions in `places` grouped by owner, in `places` order. Scanning the
    /// whole table for one owner costs the square of the place count on a body
    /// with many bindings.
    places_by_owner: BTreeMap<OwnerRoot, Vec<usize>>,
    /// Actor state seats that enter this body uninitialized (D447): dead at
    /// entry, live at every normal return and dead again at every unwind,
    /// because init releases what it initialized before the fault leaves.
    deferred_places: BTreeSet<crate::PlaceId>,
    /// Every actor state seat. A seat a handler took on every path is
    /// re-published with `StoreInit`; one it may have taken is assigned with
    /// `StoreAssign`, which releases what the seat holds.
    state_places: BTreeMap<crate::PlaceId, u32>,
    actor: Option<&'a crate::SemActor>,
    actor_inputs: Option<&'a [u32]>,
    /// This body, when other bodies of its actor call it.
    private_body: Option<crate::CallableId>,
    /// The actor, when this body is its crash hook.
    crash_hook_of: Option<&'a crate::SemActor>,
    actor_receiver: Option<ValueId>,
    /// Captures of a body that borrows its environment. A mutation may take
    /// one and re-initializes it with `StoreInit`; the environment keeps the
    /// field, so it is whole again at every exit.
    borrowed_captures: BTreeSet<crate::PlaceId>,
    projections: &'a crate::PlacePlan,
    place_indices: BTreeMap<crate::PlaceId, usize>,
    /// This body is a `#[linear]` type's abandonment action. It may
    /// destructure or borrow its receiver but never move it whole, so the
    /// value it abandons cannot be released again elsewhere.
    abandon_action: bool,
}

impl<'a> Flow<'a> {
    #[allow(
        clippy::too_many_lines,
        reason = "constructs the derived value, place and dependency indices from one canonical function"
    )]
    fn new(
        function: &'a SemFunction,
        actor: Option<&'a crate::SemActor>,
        projections: &'a crate::PlacePlan,
        facts: &crate::ownership::TypeFactTable,
        shapes: &[crate::SemAggregateShape],
        cleanup: Cleanup,
        (fault_releases, fault_release_places): (BTreeSet<crate::OpId>, BTreeSet<crate::PlaceId>),
    ) -> Self {
        let mut values = BTreeSet::new();
        let mut scalars = BTreeSet::new();
        let has_yield = function.blocks.iter().any(|block| {
            matches!(
                block.terminator,
                SemTerminator::Suspend {
                    kind: crate::SuspendKind::Yield,
                    ..
                }
            )
        });
        let debug_bindings: BTreeSet<_> = function
            .bindings
            .iter()
            .map(|binding| match binding.target {
                crate::BindingTarget::Place(place) => PlaceBase::Place(place),
                crate::BindingTarget::Value(value) => PlaceBase::Value(value),
            })
            .collect();
        let mut guaranteed = BTreeSet::new();
        let mut linear_values = BTreeSet::new();
        let mut record = |value, own, ty: &hew_types::ResolvedTy| {
            if facts
                .get(ty)
                .is_some_and(|row| row.class == hew_types::ValueClass::Linear)
            {
                linear_values.insert(value);
            }
            if own == OwnKind::Owned {
                values.insert(value);
            }
            if own == OwnKind::Guaranteed {
                guaranteed.insert(value);
            }
            if (has_yield && own == OwnKind::None)
                || (own != OwnKind::Owned && debug_bindings.contains(&PlaceBase::Value(value)))
            {
                scalars.insert(value);
            }
        };
        for param in &function.params {
            record(param.value, param.own, &param.ty);
        }
        for block in &function.blocks {
            for arg in &block.args {
                record(arg.value, arg.own, &arg.ty);
            }
            for op in &block.ops {
                for result in &op.results {
                    record(result.id, result.own, &result.ty);
                }
            }
            block
                .terminator
                .visit_results(|value| record(value.id, value.own, &value.ty));
        }
        let mut parents = BTreeMap::new();
        let mut local_borrows = BTreeSet::new();
        let mut exclusive_borrows = BTreeSet::new();
        for op in function.blocks.iter().flat_map(crate::SemBlock::operations) {
            if let SemOpKind::TaskInvoke { callee, args, .. } = &op.kind {
                exclusive_borrows.extend(
                    callee
                        .receiver()
                        .into_iter()
                        .chain(args)
                        .filter(|arg| arg.decision == BoundaryDecision::BorrowMut)
                        .map(|arg| arg.operand.value),
                );
            }
            if let Some(parent) = op.kind.borrow_parent() {
                for result in &op.results {
                    parents.insert(result.id, parent);
                    local_borrows.insert(result.id);
                }
            }
        }
        // A runtime family whose contract result is a loan defines one in its
        // normal successor's parameter: the body reads that name, and ending it
        // is what releases the region.
        for block in &function.blocks {
            let crate::SemTerminator::RtCall {
                family,
                args,
                normal,
                ..
            } = &block.terminator
            else {
                continue;
            };
            if !matches!(
                family.semantic_contract().map(|contract| contract.result),
                Some(hew_types::RuntimeResultEffect::Borrowed(_))
            ) {
                continue;
            }
            let Some(owner) = args.first().map(|arg| PlaceBase::Value(arg.operand.value)) else {
                continue;
            };
            // Only a result that is actually a loan defines a region here. A
            // borrowed read of an obligation-free element is an ordinary
            // independent value and outlives the receiver freely.
            for parameter in function
                .blocks
                .iter()
                .filter(|target| target.id == normal.target)
                .flat_map(|target| target.args.iter())
                .filter(|arg| arg.own == OwnKind::Guaranteed)
                .map(|arg| arg.value)
            {
                parents.insert(parameter, owner);
                local_borrows.insert(parameter);
            }
        }
        // A loaned scrutinee's variant payloads name the same region: the arm
        // reads them and ending the scrutinee's loan is what releases it.
        for block in &function.blocks {
            let crate::SemTerminator::SwitchVariant {
                scrutinee, arms, ..
            } = &block.terminator
            else {
                continue;
            };
            if !guaranteed.contains(&scrutinee.value) {
                continue;
            }
            // Only the arm's block parameters are the names the body reads;
            // the edge values are the switch's own transfer form.
            let owner = PlaceBase::Value(scrutinee.value);
            for parameter in arms
                .iter()
                .flat_map(|arm| {
                    function
                        .blocks
                        .iter()
                        .filter(move |target| target.id == arm.target.target)
                })
                .flat_map(|target| target.args.iter())
                .filter(|arg| arg.own == OwnKind::Guaranteed)
                .map(|arg| arg.value)
            {
                parents.insert(parameter, owner);
                local_borrows.insert(parameter);
            }
        }
        let mut dependents = BTreeMap::<_, Vec<_>>::new();
        for (&value, &base) in &parents {
            dependents
                .entry(base)
                .or_default()
                .push(PlaceBase::Value(value));
        }
        for place in &function.places {
            if let Some(base) = projections.base(place.id) {
                dependents
                    .entry(base)
                    .or_default()
                    .push(PlaceBase::Place(place.id));
            }
        }
        let local_places: Vec<_> = function
            .places
            .iter()
            .filter(|place| place.origin == crate::PlaceOrigin::Local)
            .map(|place| place.id)
            .collect();
        let local_indices = local_places
            .iter()
            .enumerate()
            .map(|(index, &place)| (place, index))
            .collect();
        let local_release_places = function
            .places
            .iter()
            .filter(|place| {
                place.origin == crate::PlaceOrigin::Local
                    && crate::defer::LocalReleaseInputs::tracks(&place.ty)
            })
            .map(|place| place.id)
            .collect();
        let linear_places = function
            .places
            .iter()
            .filter(|place| {
                facts
                    .get(&place.ty)
                    .is_some_and(|row| row.class == hew_types::ValueClass::Linear)
            })
            .map(|place| place.id)
            .collect();
        values.extend(&local_borrows);
        guaranteed.extend(&local_borrows);
        let values: Vec<_> = values.into_iter().collect();
        let places: Vec<_> = function
            .places
            .iter()
            .filter_map(|place| match place.origin {
                crate::PlaceOrigin::Capture { environment, .. }
                | crate::PlaceOrigin::ActorState {
                    state: environment, ..
                } => Some((place.id, OwnerRoot::Value(environment))),
                _ => None,
            })
            .chain(
                projections
                    .roots()
                    .flat_map(|(root, leaves)| leaves.iter().map(move |&place| (place, root))),
            )
            .collect();
        let place_indices = places
            .iter()
            .enumerate()
            .map(|(index, (place, _))| (*place, index))
            .collect();
        let deferred_places = function
            .places
            .iter()
            .filter(|place| {
                matches!(
                    place.origin,
                    crate::PlaceOrigin::ActorState {
                        initialized: false,
                        ..
                    }
                )
            })
            .map(|place| place.id)
            .collect();
        let state_places = function
            .places
            .iter()
            .filter_map(|place| match place.origin {
                crate::PlaceOrigin::ActorState { field, .. } => Some((place.id, field)),
                _ => None,
            })
            .collect();
        let borrowed_captures = function
            .places
            .iter()
            .filter(|place| {
                matches!(place.origin, crate::PlaceOrigin::Capture { environment, .. }
                if function.params.iter().any(|param| {
                    param.value == environment && param.own != OwnKind::Owned
                }))
            })
            .map(|place| place.id)
            .collect();
        Self {
            defers: cleanup.defers,
            fault_releases,
            fault_release_places,
            terminal_receiver: function.terminal_receiver,
            receiver_linear_field: function.params.first().and_then(|receiver| {
                let shape = shapes
                    .iter()
                    .find(|shape| shape.aggregate_ty == receiver.ty)?;
                let field = shape.fields.iter().position(|field| {
                    facts
                        .get(&field.ty)
                        .is_some_and(|row| row.class == hew_types::ValueClass::Linear)
                })?;
                Some((
                    shape.id,
                    u32::try_from(field).expect("field index fits u32"),
                ))
            }),
            linear_records: shapes
                .iter()
                .filter(|shape| shape.marker == hew_types::DeclarationMarker::Linear)
                .map(|shape| shape.id)
                .collect(),
            blocks: function
                .blocks
                .iter()
                .map(|block| (block.id, block))
                .collect(),
            indices: values
                .iter()
                .enumerate()
                .map(|(index, &value)| (value, index))
                .collect(),
            values,
            scalar_indices: scalars
                .iter()
                .enumerate()
                .map(|(index, &value)| (value, index))
                .collect(),
            scalars: scalars.into_iter().collect(),
            guaranteed,
            local_borrows,
            exclusive_borrows,
            parents,
            dependents,
            local_indices,
            debug_bindings,
            local_places,
            local_release_places,
            linear_places,
            linear_values,
            cleanup_suffixes: cleanup.suffixes,
            places_by_owner: places.iter().enumerate().fold(
                BTreeMap::<OwnerRoot, Vec<usize>>::new(),
                |mut grouped, (index, (_, owner))| {
                    grouped.entry(*owner).or_default().push(index);
                    grouped
                },
            ),
            places,
            deferred_places,
            state_places,
            actor,
            actor_inputs: actor
                .and_then(|actor| actor.method_fields.get(&function.callable))
                .map(Vec::as_slice),
            crash_hook_of: actor.filter(|actor| actor.crash == Some(function.callable)),
            private_body: actor
                .filter(|actor| actor.methods.contains(&function.callable))
                .map(|_| function.callable),
            actor_receiver: actor
                .and_then(|_| function.params.first())
                .map(|param| param.value),
            borrowed_captures,
            place_indices,
            abandon_action: false,
            projections,
        }
    }

    /// Positions in `places` owned by `value`, in `places` order.
    fn owned_places(&self, value: ValueId) -> &[usize] {
        self.places_by_owner
            .get(&OwnerRoot::Value(value))
            .map_or(&[], Vec::as_slice)
    }

    /// Whether the crash hook `place` is read in may start with it empty.
    fn emptied_before_crash(&self, place: crate::PlaceId) -> bool {
        self.crash_hook_of.is_some_and(|actor| {
            self.state_places
                .get(&place)
                .is_some_and(|field| actor.emptied_before_crash.contains(field))
        })
    }

    /// The caller keeps unrelated actor fields. Neither a read nor an initial
    /// store may assume their contents inside a private helper.
    fn actor_entry_state(&self, place: crate::PlaceId) -> u8 {
        if self.emptied_before_crash(place) {
            return LIVE | DEAD;
        }
        if self.actor_inputs.is_some_and(|inputs| {
            self.state_places
                .get(&place)
                .is_some_and(|field| inputs.binary_search(field).is_err())
        }) {
            LIVE | DEAD
        } else {
            LIVE
        }
    }

    /// Whether `body`, one of this actor's, may leave `field` empty when it
    /// fails.
    fn may_empty(&self, body: crate::CallableId, field: u32) -> bool {
        self.actor
            .and_then(|actor| actor.emptied_on_failure.get(&body))
            .is_some_and(|fields| fields.binary_search(&field).is_ok())
    }

    fn access(
        &self,
        block: BlockId,
        value: ValueId,
        consume: bool,
        state: &mut State,
        emit: &mut impl FnMut(Violation),
    ) {
        self.require_no_exclusive_borrow(block, PlaceBase::Value(value), Some(value), state, emit);
        if consume && self.guaranteed.contains(&value) {
            emit(Violation {
                obligation: Obligation::None,
                place: None,
                block,
                value: Some(value),
                reason: "guaranteed input cannot be consumed; copy it into an owned value first",
            });
            return;
        }
        let Some(&index) = self.indices.get(&value) else {
            return;
        };
        if state.values[index] != LIVE {
            emit(Violation {
                obligation: Obligation::None,
                place: None,
                block,
                value: Some(value),
                reason: if self.local_borrows.contains(&value) {
                    "borrow is not live on every incoming path"
                } else {
                    "owned value is not live on every incoming path"
                },
            });
        }
        if consume {
            self.require_unreserved(block, PlaceBase::Value(value), state, emit);
            self.require_no_live_borrows(block, PlaceBase::Value(value), state, emit);
            state.values.set(index, DEAD);
            state.linear_origins.remove_value(value);
            for &index in self.owned_places(value) {
                state.places.set(index, DEAD);
            }
        }
    }

    fn dependency_parent(&self, base: PlaceBase) -> Option<PlaceBase> {
        match base {
            PlaceBase::Value(value) => self.parents.get(&value).copied(),
            PlaceBase::Place(place) => self.projections.base(place),
        }
    }

    fn depends_on(&self, value: ValueId, ancestor: PlaceBase) -> bool {
        let mut current = PlaceBase::Value(value);
        let mut seen = BTreeSet::new();
        while seen.insert(current) {
            let Some(parent) = self.dependency_parent(current) else {
                return false;
            };
            if parent == ancestor {
                return true;
            }
            current = parent;
        }
        false
    }

    fn any_live_dependent(
        &self,
        base: PlaceBase,
        state: &State,
        accept: impl Fn(ValueId) -> bool,
    ) -> bool {
        let mut pending = vec![base];
        let mut seen = BTreeSet::new();
        while let Some(base) = pending.pop() {
            if !seen.insert(base) {
                continue;
            }
            for &child in self.dependents.get(&base).into_iter().flatten() {
                if let PlaceBase::Value(value) = child {
                    if self.local_borrows.contains(&value)
                        && state.values[self.indices[&value]] & LIVE != 0
                        && accept(value)
                    {
                        return true;
                    }
                }
                pending.push(child);
            }
        }
        false
    }

    fn require_no_live_borrows(
        &self,
        block: BlockId,
        base: PlaceBase,
        state: &State,
        emit: &mut impl FnMut(Violation),
    ) {
        let mut borrowed = self.any_live_dependent(base, state, |_| true);
        // A projected write conflicts with loans of that field or an
        // enclosing value, but not loans rooted in a disjoint sibling place.
        if matches!(base, PlaceBase::Place(_)) {
            let mut parent = self.dependency_parent(base);
            let mut seen = BTreeSet::new();
            while let Some(ancestor) = parent {
                if !seen.insert(ancestor) {
                    break;
                }
                borrowed |= self
                    .dependents
                    .get(&ancestor)
                    .into_iter()
                    .flatten()
                    .any(|child| {
                        let PlaceBase::Value(value) = child else {
                            return false;
                        };
                        (self.local_borrows.contains(value)
                            && state.values[self.indices[value]] & LIVE != 0)
                            || self.any_live_dependent(*child, state, |_| true)
                    });
                parent = self.dependency_parent(ancestor);
            }
        }
        if borrowed {
            emit(Violation {
                obligation: Obligation::None,
                place: match base {
                    PlaceBase::Place(place) => Some(place),
                    PlaceBase::Value(_) => None,
                },
                block,
                value: match base {
                    PlaceBase::Value(value) => Some(value),
                    PlaceBase::Place(_) => None,
                },
                reason: "value cannot be consumed or ended while a dependent borrow is live",
            });
        }
    }

    fn require_no_exclusive_borrow(
        &self,
        block: BlockId,
        base: PlaceBase,
        value: Option<ValueId>,
        state: &State,
        emit: &mut impl FnMut(Violation),
    ) {
        if self.exclusive_borrows.is_empty() {
            return;
        }
        let mut root = base;
        let mut seen = BTreeSet::new();
        while seen.insert(root) {
            let Some(parent) = self.dependency_parent(root) else {
                break;
            };
            root = parent;
        }
        if self.any_live_dependent(root, state, |borrow| {
            self.exclusive_borrows.contains(&borrow)
                && !value.is_some_and(|value| {
                    value == borrow || self.depends_on(value, PlaceBase::Value(borrow))
                })
        }) {
            emit(Violation {
                obligation: Obligation::None,
                place: None,
                block,
                value,
                reason: "access aliases a live exclusive prepared-call loan",
            });
        }
    }

    fn end_borrow(
        &self,
        block: BlockId,
        value: ValueId,
        state: &mut State,
        emit: &mut impl FnMut(Violation),
    ) {
        if !self.local_borrows.contains(&value) {
            emit(Violation {
                obligation: Obligation::None,
                place: None,
                block,
                value: Some(value),
                reason: "end_borrow requires a local borrow producer",
            });
            return;
        }
        self.access(block, value, false, state, emit);
        self.require_no_live_borrows(block, PlaceBase::Value(value), state, emit);
        state.values.set(self.indices[&value], DEAD);
    }

    fn define(
        &self,
        block: BlockId,
        value: ValueId,
        state: &mut State,
        emit: &mut impl FnMut(Violation),
    ) {
        if let Some(&index) = self.scalar_indices.get(&value) {
            state.scalar_values.set(index, LIVE);
        }
        for &index in self.owned_places(value) {
            if self.projections.projection(self.places[index].0).is_some() {
                state.places.set(index, LIVE);
            }
        }
        let Some(&index) = self.indices.get(&value) else {
            return;
        };
        if state.values[index] != DEAD {
            emit(Violation {
                obligation: Obligation::None,
                place: None,
                block,
                value: Some(value),
                reason: if self.local_borrows.contains(&value) {
                    "previous dynamic borrow remains live at definition"
                } else {
                    "previous dynamic owner remains live at definition"
                },
            });
        }
        state.values.set(index, LIVE);
        state
            .linear_origins
            .define(value, self.linear_values.contains(&value));
    }

    fn edge(
        &self,
        from: BlockId,
        edge: &Edge,
        mut state: State,
        emit: &mut impl FnMut(Violation),
    ) -> Option<(BlockId, State)> {
        let target = self.blocks.get(&edge.target)?;
        let before = state.places.clone();
        let origins = state.linear_origins.clone();
        // Consume all sources and define all destinations before installing
        // leaf states. Loop edges may rename, reuse or permute root arguments.
        for argument in &edge.args {
            if self
                .projections
                .leaves(OwnerRoot::Value(argument.value))
                .is_none()
            {
                self.require_complete_environment(from, argument.value, &state, emit);
            }
            // A guaranteed value carries no obligation, so forwarding it names
            // the same loan in the successor rather than transferring one.
            let consume = !self.guaranteed.contains(&argument.value);
            self.access(from, argument.value, consume, &mut state, emit);
        }
        for argument in &target.args {
            self.define(edge.target, argument.value, &mut state, emit);
        }
        for (source, destination) in edge.args.iter().zip(&target.args) {
            state
                .linear_origins
                .transfer_value(&origins, source.value, destination.value);
            let transfers = self
                .projections
                .transfer(source.value, destination.value)
                .expect("projection query verified every CFG root transfer");
            for (source, destination) in transfers {
                state.places.set(
                    self.place_indices[&destination],
                    before[self.place_indices[&source]],
                );
            }
        }
        Some((edge.target, state))
    }

    /// An absent plan cannot name live contents. A guaranteed root needs
    /// no cell of its own, but its selected leaves still have to be live.
    fn debug_cells(&self, base: PlaceBase) -> Option<Vec<DebugCell>> {
        let (root, leaves) = match base {
            PlaceBase::Value(value) => {
                let root = OwnerRoot::Value(value);
                (root, self.projections.leaves(root).unwrap_or_default())
            }
            PlaceBase::Place(place) => {
                let Some(projection) = self.projections.projection(place) else {
                    // An actor field or a capture is a cell of its own.
                    let index = *self.place_indices.get(&place)?;
                    return Some(vec![DebugCell::Leaf(index)]);
                };
                (projection.root, projection.leaves.as_slice())
            }
        };
        let mut cells = Vec::with_capacity(1 + leaves.len());
        match root {
            OwnerRoot::Local(place) => cells.push(DebugCell::Local(self.local_indices[&place])),
            OwnerRoot::Session(_) => {}
            OwnerRoot::Value(value) => {
                if let Some(&index) = self.indices.get(&value) {
                    cells.push(DebugCell::Value(index));
                } else if let Some(&index) = self.scalar_indices.get(&value) {
                    cells.push(DebugCell::Scalar(index));
                } else if !self.guaranteed.contains(&value) {
                    return None;
                }
            }
        }
        cells.extend(
            leaves
                .iter()
                .map(|leaf| DebugCell::Leaf(self.place_indices[leaf])),
        );
        Some(cells)
    }

    fn record_suspension_owners(
        &self,
        block: BlockId,
        position: usize,
        state: &State,
        lifetimes: &mut PlaceLifetimes,
    ) {
        let block = self.blocks[&block];
        let may_park = match block.ops.get(position).map(|op| &op.kind) {
            Some(kind) => matches!(
                kind,
                SemOpKind::DestroyValue { .. }
                    | SemOpKind::Abandon { .. }
                    | SemOpKind::EndLifetime { .. }
                    | SemOpKind::StoreAssign { .. }
                    | SemOpKind::TaskScopeEnter { .. }
            ),
            None => matches!(
                block.terminator,
                SemTerminator::Call { .. }
                    | SemTerminator::IndirectCall { .. }
                    | SemTerminator::DynCall { .. }
                    | SemTerminator::ValueCall { .. }
                    | SemTerminator::ActorCall { .. }
                    | SemTerminator::RtCall { .. }
                    | SemTerminator::ExternCall { .. }
                    | SemTerminator::WireCodec { .. }
                    | SemTerminator::Safepoint { .. }
                    | SemTerminator::Suspend { .. }
                    | SemTerminator::RecoverFault { .. }
                    | SemTerminator::Materialize { .. }
            ),
        };
        if may_park {
            let owners = lifetimes
                .suspension_owners
                .entry((block.id, position))
                .or_default();
            let joined = !owners.is_empty();
            owners.extend(
                state
                    .values
                    .positions(LIVE)
                    .map(|index| PlaceBase::Value(self.values[index])),
            );
            owners.extend(
                state
                    .places
                    .positions(LIVE)
                    .map(|index| PlaceBase::Place(self.places[index].0)),
            );
            if joined {
                owners.sort_unstable();
                owners.dedup();
            }
        }
    }

    #[allow(
        clippy::too_many_lines,
        reason = "keep ownership and fault transitions in one exhaustive terminator match"
    )]
    fn block(
        &self,
        id: BlockId,
        mut state: State,
        cleanup_exit: u8,
        emit: &mut impl FnMut(Violation),
        lifetimes: &mut PlaceLifetimes,
        mut debug: Option<&mut DebugRecorder<'_>>,
    ) -> Vec<(BlockId, State)> {
        let block = self.blocks[&id];
        if state.defers.invalid_join {
            Self::defer_error(
                id,
                "incompatible defer phases or pending actions at CFG join",
                emit,
            );
        }
        for entry in self.defers.entries.get(&id).into_iter().flatten() {
            if !state.defers.active.iter().any(|f| f.entry == *entry) {
                Self::defer_error(id, "defer body entered without its region boundary", emit);
            }
        }
        self.operations(
            id,
            &block.ops,
            &mut state,
            cleanup_exit,
            emit,
            lifetimes,
            debug.as_deref_mut(),
        );
        if let Some(debug) = debug {
            debug.record(block.ops.len(), &mut state);
            self.record_suspension_owners(id, block.ops.len(), &state, lifetimes);
        }
        let failure_inputs = match &block.terminator {
            SemTerminator::RtCall { family, .. }
                if family.semantic_contract().is_some_and(
                    hew_types::RuntimeSemanticContract::preserves_inputs_on_failure,
                ) =>
            {
                Some(state.clone())
            }
            _ => None,
        };
        self.boundary_inputs(id, &block.terminator, &mut state, emit);
        let mut successors = Vec::new();
        match &block.terminator {
            SemTerminator::Materialize {
                operation,
                normal,
                failure,
            } => {
                Self::require_fault(id, DEAD, &state, emit);
                let mut acquired = state.clone();
                self.operations(
                    id,
                    std::slice::from_ref(operation.as_ref()),
                    &mut acquired,
                    cleanup_exit,
                    emit,
                    lifetimes,
                    None,
                );
                successors.extend(self.edge(id, normal, acquired, emit));
                // The failure block raises HeapExceeded before cleanup. No
                // input ownership or initialized place has changed here.
                successors.extend(self.edge(id, failure, state, emit));
            }
            SemTerminator::EnterDefer { defer, park, body } => {
                // A compiler-made body pops no pending action and has no
                // registration; a source action's entry must have one.
                let registration = match defer {
                    Some(defer) => self.defers.registrations.get(defer).map(Some),
                    None => Some(None),
                };
                if let Some(registration) = registration {
                    for place in registration.iter().flat_map(|r| &r.dependencies) {
                        self.require_dependency(id, *place, &state, emit);
                    }
                    let pending = state.defers.pending.len();
                    let frame = crate::defer::Frame {
                        defer: *defer,
                        scope: registration.map(|r| r.scope),
                        park: *park,
                        entry: id,
                        pending_base: if defer.is_some() {
                            pending.saturating_sub(1)
                        } else {
                            pending
                        },
                        fault: state.fault,
                        exit: state.exit,
                    };
                    if let Err(reason) = state.defers.enter(frame) {
                        Self::defer_error(id, reason, emit);
                    }
                    state.fault = DEAD;
                    // Keep the exit cause while parked: a pre-existing trap
                    // still permits trap-only destruction of linear contents.
                    successors.extend(self.edge(id, body, state, emit));
                }
            }
            SemTerminator::FinishDefer { defer, park, next } => {
                if let Some(frame) = state.defers.active.last() {
                    if let Some(region) = self.defers.regions.get(&frame.entry) {
                        for place in &region.locals {
                            if self
                                .local_indices
                                .get(place)
                                .is_some_and(|i| state.locals[*i] & LIVE != 0)
                            {
                                Self::defer_error(
                                    id,
                                    "defer finish leaves body-local storage active",
                                    emit,
                                );
                            }
                        }
                        for value in &region.values {
                            if self
                                .indices
                                .get(value)
                                .is_some_and(|i| state.values[*i] & LIVE != 0)
                            {
                                Self::defer_error(
                                    id,
                                    "defer finish leaves a body-local owner or loan live",
                                    emit,
                                );
                            }
                        }
                    }
                }
                match state.defers.finish(*defer, *park) {
                    Ok(frame) => {
                        // The result is absent only if BOTH optional carriers
                        // are absent. A join must never forget a first fault.
                        state.fault = combine_fault(frame.fault, state.fault);
                        state.exit = combine_exit(frame.exit, state.exit);
                    }
                    Err(reason) => Self::defer_error(id, reason, emit),
                }
                successors.extend(self.edge(id, next, state, emit));
            }
            SemTerminator::RecoverFault {
                result,
                normal,
                unwind,
                ..
            } => {
                Self::require_fault(id, LIVE, &state, emit);
                let mut recovered = state.clone();
                recovered.fault = DEAD;
                recovered.exit = ORDINARY;
                self.define(id, result.id, &mut recovered, emit);
                successors.extend(self.edge(id, normal, recovered, emit));
                successors.extend(self.edge(id, unwind, state, emit));
            }
            SemTerminator::CleanupDispatch { normal, fault } => {
                if state.fault & DEAD != 0 {
                    let mut success = state.clone();
                    success.fault = DEAD;
                    // An enclosing parked fault retains the exit disposition
                    // of its body even though this nested boundary succeeded.
                    success.exit = success.defers.active.last().map_or(ORDINARY, |f| f.exit);
                    successors.extend(self.edge(id, normal, success, emit));
                }
                if state.fault & LIVE != 0 {
                    state.fault = LIVE;
                    mark_trap(&mut state);
                    successors.extend(self.edge(id, fault, state, emit));
                }
            }
            SemTerminator::CheckedRaiseFault { cleanup, .. }
            | SemTerminator::Panic { cleanup, .. } => {
                Self::require_fault(id, DEAD, &state, emit);
                state.fault = LIVE;
                mark_trap(&mut state);
                successors.extend(self.edge(id, cleanup, state, emit));
            }
            SemTerminator::Call { normal, unwind, .. }
            | SemTerminator::IndirectCall { normal, unwind, .. }
            | SemTerminator::DynCall { normal, unwind, .. } => {
                Self::require_fault(id, DEAD, &state, emit);
                // The result exists only on the normal edge and a `var self`
                // receiver handed back by a failing callee only on the unwind.
                let handback = block.terminator.call_handback().map(|def| def.id);
                let mut returned = state.clone();
                block.terminator.visit_results(|result| {
                    if Some(result.id) != handback {
                        self.define(id, result.id, &mut returned, emit);
                    }
                });
                if let Some(normal) = normal {
                    successors.extend(self.edge(id, normal, returned, emit));
                }
                if let CallUnwind::Cleanup(edge) = unwind {
                    state.fault = LIVE;
                    mark_trap(&mut state);
                    if let SemTerminator::Call { callee, .. } = &block.terminator {
                        for (place, field) in &self.state_places {
                            if self.may_empty(*callee, *field) {
                                let index = self.place_indices[place];
                                state.places.set(index, state.places[index] | DEAD);
                            }
                        }
                    }
                    if let Some(handback) = handback {
                        self.define(id, handback, &mut state, emit);
                    }
                    successors.extend(self.edge(id, edge, state, emit));
                }
            }
            SemTerminator::ActorCall { normal, unwind, .. }
            | SemTerminator::WireCodec { normal, unwind, .. }
            | SemTerminator::RtCall { normal, unwind, .. }
            | SemTerminator::ExternCall { normal, unwind, .. }
            | SemTerminator::ValueCall { normal, unwind, .. } => {
                // Reconstructing a writable path is part of fault cleanup.
                // Refill preserves the pending fault on its sole successor.
                if !matches!(block.terminator, SemTerminator::RtCall { family, .. } if family.is_slot_refill())
                {
                    Self::require_fault(id, DEAD, &state, emit);
                }
                let mut returned = state.clone();
                block
                    .terminator
                    .visit_results(|result| self.define(id, result.id, &mut returned, emit));
                // A never-returning runtime call ends the path; its normal
                // edge is a structural unreachable continuation.
                if !matches!(
                    block.terminator,
                    SemTerminator::RtCall {
                        result: crate::CallResult::Never,
                        ..
                    }
                ) {
                    // A call that released a value it displaced may own a
                    // fault from here; its cleanup dispatch decides whether
                    // source execution resumes.
                    if let SemTerminator::RtCall { id: call, .. } = &block.terminator {
                        if self.fault_releases.contains(call) {
                            returned.fault |= LIVE;
                        }
                    }
                    if let SemTerminator::ActorCall { operation, .. } = &block.terminator {
                        if operation.retains_cleanup_fault() {
                            returned.fault |= LIVE;
                        }
                    }
                    successors.extend(self.edge(id, normal, returned, emit));
                }
                if let CallUnwind::Cleanup(edge) = unwind {
                    if let Some(preserved) = failure_inputs {
                        state = preserved;
                    }
                    let transfers_fault = match &block.terminator {
                        // A refused budget charge of a C call's result owns
                        // a `HeapExceeded` fault, as a runtime call's does.
                        SemTerminator::WireCodec { .. }
                        | SemTerminator::ActorCall { .. }
                        | SemTerminator::Call { .. }
                        | SemTerminator::ValueCall { .. }
                        | SemTerminator::IndirectCall { .. }
                        | SemTerminator::DynCall { .. }
                        | SemTerminator::ExternCall { .. } => true,
                        SemTerminator::RtCall { family, .. } => family
                            .semantic_contract()
                            .is_some_and(hew_types::RuntimeSemanticContract::propagates_fault),
                        _ => unreachable!("matched call terminator"),
                    };
                    if transfers_fault {
                        state.fault = LIVE;
                    }
                    mark_trap(&mut state);
                    successors.extend(self.edge(id, edge, state, emit));
                }
            }
            SemTerminator::CheckedBinary {
                lhs,
                rhs,
                result,
                normal,
                failures,
                ..
            } => successors
                .extend(self.checked_binary(id, lhs, rhs, result, normal, failures, state, emit)),
            SemTerminator::Goto(edge) => successors.extend(self.edge(id, edge, state, emit)),
            SemTerminator::Branch {
                condition,
                then_target,
                else_target,
            } => {
                self.access(id, condition.value, false, &mut state, emit);
                successors.extend(self.edge(id, then_target, state.clone(), emit));
                successors.extend(self.edge(id, else_target, state, emit));
            }
            SemTerminator::SwitchVariant {
                scrutinee, arms, ..
            } => successors.extend(self.variant_switch(id, scrutinee, arms, &state, emit)),
            SemTerminator::Safepoint { resume, cancel } => {
                Self::require_fault(id, DEAD, &state, emit);
                successors.extend(self.edge(id, resume, state.clone(), emit));
                if let Some(cancel) = cancel {
                    state.exit = (state.exit & !ORDINARY) | CANCEL;
                    state.fault = LIVE;
                    successors.extend(self.edge(id, cancel, state, emit));
                }
            }
            SemTerminator::Suspend {
                kind:
                    crate::SuspendKind::Join {
                        mode: crate::TaskScopeJoinMode::PropagateFault,
                        ..
                    },
                resumes,
                cancel,
                unwind,
                ..
            } => {
                // A fault drain preserves its primary fault and exit kind;
                // child faults are appended by the physical join operation.
                Self::require_fault(id, LIVE, &state, emit);
                for edge in resumes.iter().chain([cancel, unwind]) {
                    successors.extend(self.edge(id, edge, state.clone(), emit));
                }
            }
            SemTerminator::Suspend {
                kind,
                resumes,
                cancel,
                unwind,
                ..
            } => {
                Self::require_fault(id, DEAD, &state, emit);
                for (index, edge) in resumes.iter().enumerate() {
                    let mut resumed = state.clone();
                    if matches!(kind, crate::SuspendKind::Ask { .. }) {
                        resumed.fault |= LIVE;
                    }
                    if index == 0 {
                        block
                            .terminator
                            .visit_results(|result| self.define(id, result.id, &mut resumed, emit));
                    }
                    successors.extend(self.edge(id, edge, resumed, emit));
                }
                let mut failed = state.clone();
                failed.fault = LIVE;
                mark_trap(&mut failed);
                successors.extend(self.edge(id, unwind, failed, emit));
                state.exit = (state.exit & !ORDINARY) | CANCEL;
                state.fault = LIVE;
                successors.extend(self.edge(id, cancel, state, emit));
            }
            SemTerminator::Return { .. }
            | SemTerminator::ResumeUnwind { .. }
            | SemTerminator::Trap { .. }
            | SemTerminator::Unreachable => {
                self.exit(id, &block.terminator, &state, emit);
            }
        }
        successors
    }

    fn require_place_contents(
        &self,
        block: BlockId,
        place: crate::PlaceId,
        state: &State,
        required: u8,
        reason: &'static str,
        emit: &mut impl FnMut(Violation),
    ) {
        if state.places[self.place_indices[&place]] != required {
            emit(Violation {
                obligation: Obligation::None,
                block,
                value: None,
                place: Some(place),
                reason,
            });
        }
    }

    /// A seat a body took is re-published before the body returns: the next
    /// dispatch reads the field. An unwinding body may leave one empty, because
    /// nothing but releases runs on a failure edge and a call that consumed the
    /// receiver has nothing to hand back. The take leaves the carrier empty and
    /// the actor's release reads it that way, so the field is still released
    /// exactly once. A private body's caller may recover, so it must be told.
    fn require_state_at_exit(
        &self,
        id: BlockId,
        terminator: &SemTerminator,
        state: &State,
        emit: &mut impl FnMut(Violation),
    ) {
        let returns = matches!(terminator, SemTerminator::Return { .. });
        for (place, field) in &self.state_places {
            // No message follows a crash hook, so it need not refill a field.
            if self.deferred_places.contains(place) || self.emptied_before_crash(*place) {
                continue;
            }
            let required = self.actor_entry_state(*place);
            if returns {
                self.require_place_contents(
                    id,
                    *place,
                    state,
                    required,
                    "actor state field is not re-published at this exit",
                    emit,
                );
            } else if self
                .private_body
                .is_some_and(|body| required == LIVE && !self.may_empty(body, *field))
            {
                self.require_place_contents(
                    id,
                    *place,
                    state,
                    LIVE,
                    "caller is not told this state field may be empty after a failure",
                    emit,
                );
            }
        }
    }

    fn exit(
        &self,
        id: BlockId,
        terminator: &SemTerminator,
        state: &State,
        emit: &mut impl FnMut(Violation),
    ) {
        if state.exit & TRAP != 0
            && !matches!(
                terminator,
                SemTerminator::Trap { .. } | SemTerminator::ResumeUnwind { .. }
            )
        {
            emit(Violation {
                obligation: Obligation::None,
                block: id,
                value: None,
                place: None,
                reason: "trap cleanup cannot resume ordinary or cancellation execution",
            });
        }
        let expected = if matches!(terminator, SemTerminator::ResumeUnwind { .. }) {
            LIVE
        } else {
            DEAD
        };
        Self::require_fault(id, expected, state, emit);
        // Control never reaches `unreachable`, so that path owes no cleanup.
        if matches!(terminator, SemTerminator::Unreachable) {
            return;
        }
        if !state.defers.pending.is_empty() || !state.defers.active.is_empty() {
            Self::defer_error(id, "exit leaves pending actions or live fault parks", emit);
        }
        let mut active: Vec<_> = state
            .locals
            .positions(LIVE)
            .map(|index| self.local_places[index])
            .collect();
        active.sort_unstable();
        for place in active {
            emit(Violation {
                obligation: Obligation::None,
                block: id,
                value: None,
                place: Some(place),
                reason: "local storage remains active at exit",
            });
        }
        if matches!(
            terminator,
            SemTerminator::Return { .. } | SemTerminator::ResumeUnwind { .. }
        ) {
            // Init publishes complete state on return and owns nothing of the
            // deferred seats once a fault leaves it (D447).
            let (required, reason) = if matches!(terminator, SemTerminator::Return { .. }) {
                (
                    LIVE,
                    "deferred actor state field is not initialized at init's return",
                )
            } else {
                (
                    DEAD,
                    "deferred actor state field remains initialized when init unwinds",
                )
            };
            for place in &self.deferred_places {
                self.require_place_contents(id, *place, state, required, reason, emit);
            }
            self.require_state_at_exit(id, terminator, state, emit);
            for place in &self.borrowed_captures {
                self.require_place_contents(
                    id,
                    *place,
                    state,
                    LIVE,
                    "capture field is not re-initialized at this exit",
                    emit,
                );
            }
        }
        for index in state.values.positions(LIVE) {
            let value = self.values[index];
            emit(Violation {
                obligation: Obligation::None,
                place: None,
                block: id,
                value: Some(value),
                reason: if self.local_borrows.contains(&value) {
                    "local borrow remains live at exit"
                } else {
                    "owned value remains live at exit"
                },
            });
        }
    }

    #[expect(
        clippy::too_many_lines,
        clippy::too_many_arguments,
        reason = "apply cleanup, loan and value transitions for one ordered operation stream"
    )]
    fn operations(
        &self,
        id: BlockId,
        operations: &[crate::SemOp],
        state: &mut State,
        cleanup_exit: u8,
        emit: &mut impl FnMut(Violation),
        lifetimes: &mut PlaceLifetimes,
        mut debug: Option<&mut DebugRecorder<'_>>,
    ) {
        // An existing fault may rebuild a receiver and return it to its
        // place. A direct trap on an ordinary path has no such handback.
        // A store there ends the contiguous suffix of implicit releases.
        let trap_start = if cleanup_exit != 0 && cleanup_exit & ORDINARY == 0 {
            self.cleanup_suffixes.get(&id).copied()
        } else if cleanup_exit == ORDINARY
            && matches!(self.blocks[&id].terminator, SemTerminator::Trap { .. })
        {
            Some(cleanup_start(operations, false))
        } else {
            None
        };
        for (index, op) in operations.iter().enumerate() {
            if let Some(debug) = debug.as_deref_mut() {
                debug.record(index, state);
                self.record_suspension_owners(id, index, state, lifetimes);
            }
            if matches!(op.kind, SemOpKind::FinishLinearReceiver) {
                state.receiver_return = self.terminal_receiver.is_some();
            }
            let origins = state.linear_origins.clone();
            if let SemOpKind::RegisterDefer {
                defer,
                scope,
                dependencies,
            } = &op.kind
            {
                Self::require_fault(id, DEAD, state, emit);
                for place in dependencies {
                    self.require_dependency(id, *place, state, emit);
                }
                if let Err(reason) = state.defers.register(*defer, *scope) {
                    Self::defer_error(id, reason, emit);
                }
            }
            // A deferred write can fill a place left empty by a take.
            // Ending its storage would invalidate that action.
            if let SemOpKind::EndLifetime { place } = &op.kind {
                self.require_unreserved(id, PlaceBase::Place(*place), state, emit);
            }
            let cleanup = self.cleanup_mode(
                &op.kind,
                state,
                trap_start.is_some_and(|start| index >= start),
            );
            if matches!(
                op.kind,
                SemOpKind::EndLifetime { .. }
                    | SemOpKind::DestroyValue { .. }
                    | SemOpKind::Abandon { .. }
                    | SemOpKind::StoreAssign { .. }
            ) {
                lifetimes
                    .operations
                    .entry(op.id)
                    .and_modify(|mode| {
                        if cleanup == CleanupMode::Ordinary {
                            *mode = CleanupMode::Ordinary;
                        }
                    })
                    .or_insert(cleanup);
                // The state here is still the one the cleanup sees: this runs
                // before the operation's own effect on the partition.
                let leaves = self.cleanup_leaves(&op.kind);
                if lifetimes.unconsumed_close.is_none()
                    && !state.unstarted_close
                    && origins.drops_opaque_receiver(&op.kind, self.projections)
                {
                    lifetimes.unconsumed_close = Some(op.id);
                }
                self.record_receiver_owners(&op.kind, leaves, state, &origins, lifetimes);
                self.require_consumed_members(
                    id, &op.kind, leaves, cleanup, state, &origins, lifetimes, emit,
                );
                if let Some(leaves) = leaves {
                    let held: Vec<_> = leaves
                        .iter()
                        .map(|leaf| {
                            let left_behind = state.unstarted_close
                                && lifetimes.release_disposition(PlaceBase::Place(*leaf))
                                    == ReleaseDisposition::MustConsume;
                            let contents = if left_behind {
                                DEAD
                            } else {
                                state.places[self.place_indices[leaf]]
                            };
                            (*leaf, contents)
                        })
                        .collect();
                    let entry = lifetimes.contents.entry(op.id).or_default();
                    for (leaf, contents) in held {
                        *entry.entry(leaf).or_insert(0) |= contents;
                    }
                }
                let may_fault = leaves.map_or_else(
                    || self.fault_releases.contains(&op.id),
                    |leaves| {
                        leaves.iter().any(|leaf| {
                            state.places[self.place_indices[leaf]] & LIVE != 0
                                && self.fault_release_places.contains(leaf)
                        })
                    },
                );
                if may_fault {
                    // The release runs an authored `close`, so from here the
                    // frame may own a fault. The enclosing cleanup dispatch
                    // decides whether source execution resumes (D516).
                    state.fault |= LIVE;
                }
            }
            self.local_lifetime(id, &op.kind, cleanup, state, emit);
            if let SemOpKind::DestroyValue { value } | SemOpKind::Abandon { value } = &op.kind {
                self.require_droppable_value(id, value.value, cleanup, state, emit);
            }
            if let SemOpKind::EndBorrow { borrow } = &op.kind {
                self.end_borrow(id, borrow.value, state, emit);
                continue;
            }
            self.projected_operation(id, &op.kind, state, emit);
            if let SemOpKind::TaskInvoke { callee, args, .. } = &op.kind {
                for argument in callee.receiver().into_iter().chain(args) {
                    if matches!(
                        argument.decision,
                        BoundaryDecision::Borrow | BoundaryDecision::BorrowMut
                    ) && !self.local_borrows.contains(&argument.operand.value)
                    {
                        emit(Violation {
                            obligation: Obligation::None,
                            place: None,
                            block: id,
                            value: Some(argument.operand.value),
                            reason: "prepared input requires a retained local loan",
                        });
                    }
                    if argument.decision == BoundaryDecision::BorrowMut {
                        self.require_exclusive(id, argument.operand.value, state, emit);
                    }
                }
            }
            let consumes = operation_consumes_operands(&op.kind);
            op.visit_operands(|slot, operand| {
                let consumes = if let SemOpKind::TaskInvoke { callee, args, .. } = &op.kind {
                    let boundary = if slot.0 == 0 {
                        callee.receiver().expect("visited receiver")
                    } else {
                        &args[slot.0 as usize - 1]
                    };
                    boundary.decision == BoundaryDecision::Move
                } else {
                    consumes
                };
                if !matches!(
                    op.kind,
                    SemOpKind::DestroyValue { .. }
                        | SemOpKind::Abandon { .. }
                        | SemOpKind::LoadBorrow { .. }
                ) {
                    self.require_complete_environment(id, operand.value, state, emit);
                }
                if consumes && self.abandon_action {
                    self.require_receiver_kept(id, &op.kind, operand.value, &origins, emit);
                }
                self.access(id, operand.value, consumes, state, emit);
            });
            for result in &op.results {
                self.define(id, result.id, state, emit);
            }
            state.linear_origins.operation(
                &origins,
                op,
                self.projections,
                &self.linear_records,
                &self.linear_values,
                &self.linear_places,
            );
            state.release_inputs.operation(
                op,
                &self.local_release_places,
                &mut lifetimes.local_release_inputs,
            );
        }
    }

    fn cleanup_mode(&self, kind: &SemOpKind, state: &State, trap_cleanup: bool) -> CleanupMode {
        if matches!(kind, SemOpKind::Abandon { .. }) {
            return CleanupMode::Abandon;
        }
        if trap_cleanup {
            CleanupMode::Trap
        } else if state.receiver_return
            && state
                .linear_origins
                .finishes_receiver(kind, self.projections)
        {
            CleanupMode::TerminalReceiver
        } else {
            CleanupMode::Ordinary
        }
    }

    fn defer_error(block: BlockId, reason: &'static str, emit: &mut impl FnMut(Violation)) {
        emit(Violation {
            obligation: Obligation::None,
            block,
            value: None,
            place: None,
            reason,
        });
    }

    fn require_dependency(
        &self,
        block: BlockId,
        place: crate::PlaceId,
        state: &State,
        emit: &mut impl FnMut(Violation),
    ) {
        // A deferred action reserves the place's storage. Each read and write
        // checks the contents when it executes, including a first store into
        // a seat that was taken before entering the action.
        let root = self
            .projections
            .projection(place)
            .map(|projection| projection.root)
            .or_else(|| {
                self.place_indices
                    .get(&place)
                    .map(|index| self.places[*index].1)
            });
        match root {
            Some(OwnerRoot::Local(root)) => self.require_active(block, root, state, emit),
            Some(OwnerRoot::Session(_)) => {}
            Some(OwnerRoot::Value(root)) => {
                if self
                    .indices
                    .get(&root)
                    .is_some_and(|index| state.values[*index] != LIVE)
                {
                    Self::defer_error(block, "defer dependency owner is unavailable", emit);
                }
            }
            None => Self::defer_error(block, "defer dependency has no typed place", emit),
        }
    }

    fn require_unreserved(
        &self,
        block: BlockId,
        base: PlaceBase,
        state: &State,
        emit: &mut impl FnMut(Violation),
    ) {
        for defer in &state.defers.pending {
            let Some(registration) = self.defers.registrations.get(defer) else {
                continue;
            };
            for dependency in &registration.dependencies {
                let overlap = match base {
                    PlaceBase::Value(value) => {
                        self.places
                            .iter()
                            .any(|(p, root)| *p == *dependency && *root == OwnerRoot::Value(value))
                            || self
                                .projections
                                .projection(*dependency)
                                .is_some_and(|p| p.root == OwnerRoot::Value(value))
                    }
                    PlaceBase::Place(place) => {
                        place == *dependency
                            || match (
                                self.projections.projection(place),
                                self.projections.projection(*dependency),
                            ) {
                                (Some(a), Some(b)) => {
                                    a.root == b.root
                                        && a.leaves.iter().any(|leaf| b.leaves.contains(leaf))
                                }
                                _ => false,
                            }
                    }
                };
                if overlap {
                    Self::defer_error(
                        block,
                        "consume or end would invalidate a pending defer dependency",
                        emit,
                    );
                    return;
                }
            }
        }
    }

    fn require_complete_environment(
        &self,
        block: BlockId,
        value: ValueId,
        state: &State,
        emit: &mut impl FnMut(Violation),
    ) {
        if self
            .owned_places(value)
            .iter()
            .any(|&index| state.places[index] != LIVE)
        {
            emit(Violation {
                obligation: Obligation::None,
                place: None,
                block,
                value: Some(value),
                reason: if self.projections.leaves(OwnerRoot::Value(value)).is_some() {
                    "partially consumed aggregate cannot be copied, borrowed, invoked or transferred"
                } else {
                    "partially consumed environment cannot be copied, invoked or transferred"
                },
            });
        }
    }

    fn require_active(
        &self,
        block: BlockId,
        place: crate::PlaceId,
        state: &State,
        emit: &mut impl FnMut(Violation),
    ) {
        if state.locals[self.local_indices[&place]] != LIVE {
            emit(Violation {
                obligation: Obligation::None,
                block,
                value: None,
                place: Some(place),
                reason: "local storage is not active on every incoming path",
            });
        }
    }

    /// Note which live released owners hold the consuming method's
    /// receiver itself, may hold it or another linear value, or hold
    /// another linear value.
    fn record_receiver_owners(
        &self,
        kind: &SemOpKind,
        leaves: Option<&[crate::PlaceId]>,
        state: &State,
        origins: &super::linear::Origins,
        lifetimes: &mut PlaceLifetimes,
    ) {
        // An explicit `abandon` runs the action even on the receiver a
        // consuming method finishes; only implicit releases spare it.
        if self.terminal_receiver.is_none() || matches!(kind, SemOpKind::Abandon { .. }) {
            return;
        }
        let place_live = |place: &crate::PlaceId| {
            self.place_indices
                .get(place)
                .map(|&index| state.places[index])
                .or_else(|| {
                    self.local_indices
                        .get(place)
                        .map(|&index| state.locals[index])
                })
                .is_some_and(|cell| cell & LIVE != 0)
        };
        let mut owners: Vec<PlaceBase> = leaves
            .unwrap_or_default()
            .iter()
            .filter(|leaf| place_live(leaf))
            .map(|leaf| PlaceBase::Place(*leaf))
            .collect();
        // A whole-value release uses the value's own recipe even when its
        // content is partitioned, so the value itself is an owner too.
        match kind {
            SemOpKind::DestroyValue { value } | SemOpKind::Abandon { value }
                if self
                    .indices
                    .get(&value.value)
                    .is_some_and(|&index| state.values[index] & LIVE != 0) =>
            {
                owners.push(PlaceBase::Value(value.value));
            }
            SemOpKind::EndLifetime { place } | SemOpKind::StoreAssign { place, .. }
                if leaves.is_none() && place_live(place) =>
            {
                owners.push(PlaceBase::Place(*place));
            }
            _ => {}
        }
        for owner in owners {
            let owners = match origins.receiver_held(self.projections, owner) {
                super::linear::ReceiverHeld::Whole => &mut lifetimes.receiver_owners,
                super::linear::ReceiverHeld::Ambiguous => &mut lifetimes.ambiguous_owners,
                super::linear::ReceiverHeld::Other => &mut lifetimes.other_owners,
                super::linear::ReceiverHeld::No => continue,
            };
            owners.insert(owner);
        }
    }

    /// An abandonment action may rebind, destructure or finish its receiver,
    /// but any other move of it whole would let a second release abandon the
    /// value the action is already abandoning.
    fn require_receiver_kept(
        &self,
        block: BlockId,
        kind: &SemOpKind,
        value: ValueId,
        origins: &super::linear::Origins,
        emit: &mut impl FnMut(Violation),
    ) {
        let kept = match kind {
            SemOpKind::Move { .. }
            | SemOpKind::Destructure { .. }
            | SemOpKind::VariantDestructure { .. }
            | SemOpKind::DestroyValue { .. } => true,
            // A local of its own still holds the receiver; a field of
            // another value stores it.
            SemOpKind::StoreInit { place, .. } | SemOpKind::StoreAssign { place, .. } => self
                .projections
                .projection(*place)
                .is_none_or(|projection| projection.path.is_empty()),
            _ => false,
        };
        if !kept && origins.holds_receiver(value) {
            emit(Violation {
                obligation: Obligation::ActionMovesReceiver,
                block,
                value: Some(value),
                place: None,
                reason: "an abandonment action cannot move its receiver whole",
            });
        }
    }

    /// A normal exit releases a receiver's remaining members only when none
    /// of them is linear: the method, close or abandonment action consumes
    /// each linear field explicitly, and implicit release is left to fault
    /// and cancellation edges.
    #[allow(
        clippy::too_many_arguments,
        reason = "reads the same cleanup site, flow state and receiver origins as the owner record"
    )]
    fn require_consumed_members(
        &self,
        block: BlockId,
        kind: &SemOpKind,
        leaves: Option<&[crate::PlaceId]>,
        mode: CleanupMode,
        state: &State,
        origins: &super::linear::Origins,
        lifetimes: &PlaceLifetimes,
        emit: &mut impl FnMut(Violation),
    ) {
        if !matches!(mode, CleanupMode::Ordinary | CleanupMode::TerminalReceiver) {
            return;
        }
        let Some(own) = lifetimes
            .own_close
            .filter(|receiver| receiver.release == ReleaseDisposition::Members)
        else {
            return;
        };
        let live_place = |place: &crate::PlaceId| {
            self.place_indices
                .get(place)
                .map(|&index| state.places[index])
                .or_else(|| {
                    self.local_indices
                        .get(place)
                        .map(|&index| state.locals[index])
                })
                .is_some_and(|cell| cell & LIVE != 0)
        };
        let mut owners: Vec<PlaceBase> = leaves
            .unwrap_or_default()
            .iter()
            .filter(|leaf| live_place(leaf))
            .map(|leaf| PlaceBase::Place(*leaf))
            .collect();
        match kind {
            SemOpKind::DestroyValue { value }
                if self
                    .indices
                    .get(&value.value)
                    .is_some_and(|&index| state.values[index] & LIVE != 0) =>
            {
                owners.push(PlaceBase::Value(value.value));
            }
            SemOpKind::EndLifetime { place } if leaves.is_none() && live_place(place) => {
                owners.push(PlaceBase::Place(*place));
            }
            SemOpKind::DestroyValue { .. } | SemOpKind::EndLifetime { .. } => {}
            _ => return,
        }
        for owner in owners {
            let whole = match owner {
                PlaceBase::Value(value) => own.value == value,
                PlaceBase::Place(place) => own.seat == Some(place),
            } || self.terminal_receiver.is_some()
                && origins.receiver_held(self.projections, owner)
                    == super::linear::ReceiverHeld::Whole;
            if whole {
                if let Some((shape, field)) = self.receiver_linear_field {
                    let (value, place) = match owner {
                        PlaceBase::Value(value) => (Some(value), None),
                        PlaceBase::Place(place) => (None, Some(place)),
                    };
                    emit(Violation {
                        obligation: Obligation::LinearField { shape, field },
                        block,
                        value,
                        place,
                        reason: "a linear field requires an explicit consume before a normal exit",
                    });
                    return;
                }
            } else if let PlaceBase::Place(place) = owner {
                if mode == CleanupMode::TerminalReceiver && self.linear_places.contains(&place) {
                    emit(Violation {
                        obligation: Obligation::Linear,
                        block,
                        value: None,
                        place: Some(place),
                        reason: "live linear contents require an explicit consume outside trap-only cleanup",
                    });
                }
            }
        }
    }

    /// The content partition a cleanup on this operation releases, addressed
    /// the way physical lowering addresses it: a root releases its whole
    /// partition, a projected place releases the leaves under its path, and
    /// an actor state seat is its own single leaf.
    fn cleanup_leaves(&self, kind: &SemOpKind) -> Option<&[crate::PlaceId]> {
        let place = match kind {
            SemOpKind::EndLifetime { place } | SemOpKind::StoreAssign { place, .. } => *place,
            SemOpKind::DestroyValue { value } | SemOpKind::Abandon { value } => {
                return self.projections.leaves(OwnerRoot::Value(value.value))
            }
            _ => return None,
        };
        if let Some((seat, _)) = self.state_places.get_key_value(&place) {
            return Some(std::slice::from_ref(seat));
        }
        let projection = self.projections.projection(place)?;
        if projection.path.is_empty() {
            self.projections.leaves(projection.root)
        } else {
            Some(projection.leaves.as_slice())
        }
    }

    fn require_droppable_places(
        &self,
        block: BlockId,
        place: crate::PlaceId,
        leaves: &[crate::PlaceId],
        mode: CleanupMode,
        state: &State,
        emit: &mut impl FnMut(Violation),
    ) {
        if mode == CleanupMode::Ordinary
            && leaves.iter().any(|leaf| {
                self.linear_places.contains(leaf)
                    && state.places[self.place_indices[leaf]] & LIVE != 0
            })
        {
            emit(Violation {
                obligation: Obligation::Linear,
                block,
                value: None,
                place: Some(place),
                reason:
                    "live linear contents require an explicit consume outside trap-only cleanup",
            });
        }
    }

    fn require_droppable_value(
        &self,
        block: BlockId,
        value: ValueId,
        mode: CleanupMode,
        state: &State,
        emit: &mut impl FnMut(Violation),
    ) {
        let live_leaf = |leaf: &crate::PlaceId| {
            self.linear_places.contains(leaf) && state.places[self.place_indices[leaf]] & LIVE != 0
        };
        // A closure environment's captures are places rooted at the
        // environment value; a capture the body took holds nothing here.
        let captures = self.places_by_owner.get(&OwnerRoot::Value(value));
        let live_linear = if let Some(leaves) = self.projections.leaves(OwnerRoot::Value(value)) {
            leaves.iter().any(live_leaf)
        } else if let Some(captures) = captures {
            captures
                .iter()
                .any(|&index| live_leaf(&self.places[index].0))
        } else {
            self.linear_values.contains(&value)
        };
        if mode == CleanupMode::Ordinary && live_linear {
            emit(Violation {
                obligation: Obligation::Linear,
                block,
                value: Some(value),
                place: None,
                reason: "linear value requires an explicit consume outside trap-only cleanup",
            });
        }
    }

    fn local_lifetime(
        &self,
        block: BlockId,
        kind: &SemOpKind,
        mode: CleanupMode,
        state: &mut State,
        emit: &mut impl FnMut(Violation),
    ) {
        let (SemOpKind::AllocPlace { place } | SemOpKind::EndLifetime { place }) = *kind else {
            return;
        };
        if self.deferred_places.contains(&place) {
            // Init releases a deferred seat it initialized (D447): the seat
            // must hold a value here and holds none afterwards.
            let index = self.place_indices[&place];
            if state.places[index] != LIVE {
                emit(Violation {
                    obligation: Obligation::None,
                    block,
                    value: None,
                    place: Some(place),
                    reason: "deferred actor state field is released without a value",
                });
            }
            self.require_no_live_borrows(block, PlaceBase::Place(place), state, emit);
            state.places.set(index, DEAD);
            return;
        }
        let Some(&index) = self.local_indices.get(&place) else {
            return;
        };
        let leaves = self
            .projections
            .leaves(OwnerRoot::Local(place))
            .expect("checked local content partition");
        if matches!(kind, SemOpKind::AllocPlace { .. }) {
            if state.locals[index] != DEAD {
                emit(Violation {
                    obligation: Obligation::None,
                    block,
                    value: None,
                    place: Some(place),
                    reason: "local storage is already active on an incoming path",
                });
            }
            state.locals.set(index, LIVE);
        } else {
            self.require_active(block, place, state, emit);
            self.require_no_live_borrows(block, PlaceBase::Place(place), state, emit);
            self.require_droppable_places(block, place, leaves, mode, state, emit);
            state.locals.set(index, DEAD);
        }
        for leaf in leaves {
            state.places.set(self.place_indices[leaf], DEAD);
        }
    }

    #[expect(
        clippy::too_many_lines,
        reason = "one ownership transfer handles local, session, actor and capture places"
    )]
    fn projected_operation(
        &self,
        block: BlockId,
        kind: &SemOpKind,
        state: &mut State,
        emit: &mut impl FnMut(Violation),
    ) {
        let (place, changes) = match kind {
            SemOpKind::LoadCopy { place } | SemOpKind::LoadBorrow { place, .. } => (*place, false),
            SemOpKind::LoadTake { place }
            | SemOpKind::StoreAssign { place, .. }
            | SemOpKind::StoreInit { place, .. } => (*place, true),
            _ => return,
        };
        self.require_no_exclusive_borrow(block, PlaceBase::Place(place), None, state, emit);
        if let Some(projection) = self.projections.projection(place) {
            if changes {
                self.require_no_live_borrows(block, PlaceBase::Place(place), state, emit);
            }
            let root_value = match projection.root {
                OwnerRoot::Value(root) => {
                    self.access(block, root, false, state, emit);
                    Some(root)
                }
                OwnerRoot::Local(root) => {
                    self.require_active(block, root, state, emit);
                    None
                }
                OwnerRoot::Session(_) => None,
            };
            if matches!(kind, SemOpKind::StoreAssign { .. }) {
                self.require_droppable_places(
                    block,
                    place,
                    &projection.leaves,
                    CleanupMode::Ordinary,
                    state,
                    emit,
                );
            }
            let stores = matches!(
                kind,
                SemOpKind::StoreAssign { .. } | SemOpKind::StoreInit { .. }
            );
            for leaf in &projection.leaves {
                let index = self.place_indices[leaf];
                let expected = if matches!(kind, SemOpKind::StoreInit { .. }) {
                    Some(DEAD)
                } else if stores {
                    None
                } else {
                    Some(LIVE)
                };
                if expected.is_some_and(|expected| state.places[index] != expected) {
                    emit(Violation {
                        obligation: Obligation::None,
                        place: root_value.is_none().then_some(place),
                        block,
                        value: root_value,
                        reason: if stores {
                            "aggregate field initialization would overwrite a live value"
                        } else {
                            "aggregate field is not initialized on every incoming path"
                        },
                    });
                }
                if stores {
                    state.places.set(index, LIVE);
                } else if matches!(kind, SemOpKind::LoadTake { .. }) {
                    state.places.set(index, DEAD);
                }
            }
            return;
        }
        // Assignment requires a live private mutable capture; `StoreInit`
        // re-initializes one a mutation took.
        let Some(&index) = self.place_indices.get(&place) else {
            return;
        };
        let (_, OwnerRoot::Value(owner)) = self.places[index] else {
            unreachable!("only capture places have no local or aggregate selection")
        };
        // A deferred actor seat's first store, and the re-initialization of a
        // taken seat or capture, need a dead seat (D447). Assigning an actor
        // state seat releases whatever it holds, so a seat taken on some
        // paths only may be assigned; a linear seat must be taken on every
        // path, which `element_release` refuses at the source. Every other
        // access needs a live one.
        let initializing = matches!(kind, SemOpKind::StoreInit { .. });
        let assigns_seat =
            matches!(kind, SemOpKind::StoreAssign { .. }) && self.state_places.contains_key(&place);
        // StoreInit addresses the exclusive state receiver without reading its
        // complete contents. Calling `access` here would require the very seat
        // this operation is restoring to already be live.
        if !initializing {
            self.access(block, owner, false, state, emit);
        }
        let expected = if initializing { DEAD } else { LIVE };
        if !assigns_seat && state.places[index] != expected {
            emit(Violation {
                obligation: Obligation::None,
                place: None,
                block,
                value: Some(owner),
                reason: if initializing {
                    "actor state field or capture is already initialized on an incoming path"
                } else if self.state_places.contains_key(&place) {
                    "actor state field is not initialized on every incoming path"
                } else {
                    "capture field is not initialized on every incoming path"
                },
            });
        }
        // A loan of a sibling seat does not overlap this one; a loan of this
        // seat or of the whole receiver does.
        if changes {
            self.require_no_live_borrows(block, PlaceBase::Place(place), state, emit);
        }
        if initializing || assigns_seat {
            state.places.set(index, LIVE);
        } else if matches!(kind, SemOpKind::LoadTake { .. }) {
            state.places.set(index, DEAD);
        }
    }

    fn borrow_root(&self, value: ValueId) -> PlaceBase {
        let mut current = PlaceBase::Value(value);
        let mut seen = BTreeSet::new();
        while seen.insert(current) {
            let Some(parent) = self.dependency_parent(current) else {
                break;
            };
            current = parent;
        }
        current
    }

    fn require_exclusive(
        &self,
        block: BlockId,
        value: ValueId,
        state: &State,
        emit: &mut impl FnMut(Violation),
    ) {
        self.require_no_live_borrows(block, PlaceBase::Value(value), state, emit);
        let root = self.borrow_root(value);
        if self.any_live_dependent(root, state, |borrow| {
            borrow != value && !self.depends_on(value, PlaceBase::Value(borrow))
        }) {
            emit(Violation {
                obligation: Obligation::None,
                place: None,
                block,
                value: Some(value),
                reason: "exclusive receiver has another live loan of its owner",
            });
        }
    }

    fn require_fault(
        block: BlockId,
        expected: u8,
        state: &State,
        emit: &mut impl FnMut(Violation),
    ) {
        if state.fault != expected {
            emit(Violation {
                obligation: Obligation::None,
                place: None,
                block,
                value: None,
                reason: if expected == LIVE {
                    "fault propagation requires an active fault on every incoming path"
                } else {
                    "active fault cannot be abandoned or overwritten"
                },
            });
        }
    }

    fn variant_switch(
        &self,
        id: BlockId,
        scrutinee: &crate::Operand,
        arms: &[crate::SemVariantArm],
        state: &State,
        emit: &mut impl FnMut(Violation),
    ) -> Vec<(BlockId, State)> {
        let mut successors = Vec::with_capacity(arms.len());
        for arm in arms {
            let mut arm_state = state.clone();
            // A loaned scrutinee is read, not consumed: its payloads name the
            // same loan rather than taking ownership from it.
            let consume = !self.guaranteed.contains(&scrutinee.value);
            self.access(id, scrutinee.value, consume, &mut arm_state, emit);
            for field in &arm.fields {
                self.define(id, field.id, &mut arm_state, emit);
            }
            successors.extend(self.edge(id, &arm.target, arm_state, emit));
        }
        successors
    }

    #[allow(
        clippy::too_many_arguments,
        reason = "the transfer receives one closed checked-binary terminator shape"
    )]
    fn checked_binary(
        &self,
        id: BlockId,
        lhs: &crate::Operand,
        rhs: &crate::Operand,
        result: &crate::ValueDef,
        normal: &Edge,
        failures: &[crate::CheckedFailure],
        mut state: State,
        emit: &mut impl FnMut(Violation),
    ) -> Vec<(BlockId, State)> {
        self.access(id, lhs.value, false, &mut state, emit);
        self.access(id, rhs.value, false, &mut state, emit);
        let mut succeeded = state.clone();
        self.define(id, result.id, &mut succeeded, emit);
        let mut successors = Vec::new();
        successors.extend(self.edge(id, normal, succeeded, emit));
        mark_trap(&mut state);
        for failure in failures {
            successors.extend(self.edge(id, &failure.edge, state.clone(), emit));
        }
        successors
    }

    /// A private actor method borrows only the fields it names: each must be
    /// full and unlent, while a live loan of another field stays valid.
    fn require_method_fields(
        &self,
        id: BlockId,
        receiver: ValueId,
        fields: &[u32],
        state: &State,
        emit: &mut impl FnMut(Violation),
    ) {
        // A loan of the whole state meets every field the method names.
        if self
            .dependents
            .get(&PlaceBase::Value(receiver))
            .into_iter()
            .flatten()
            .any(|child| {
                matches!(child, PlaceBase::Value(loan)
                    if self.local_borrows.contains(loan)
                        && state.values[self.indices[loan]] & LIVE != 0)
            })
        {
            emit(Violation {
                obligation: Obligation::None,
                place: None,
                block: id,
                value: Some(receiver),
                reason: "exclusive receiver has another live loan of its owner",
            });
        }
        if let Some((&place, _)) = self.state_places.iter().find(|(place, field)| {
            fields.binary_search(field).is_ok() && state.places[self.place_indices[place]] != LIVE
        }) {
            emit(Violation {
                obligation: Obligation::None,
                block: id,
                place: Some(place),
                value: None,
                reason: "private actor method requires an unavailable state field",
            });
        }
        for (&place, _) in self
            .state_places
            .iter()
            .filter(|(_, field)| fields.binary_search(field).is_ok())
        {
            self.require_no_live_borrows(id, PlaceBase::Place(place), state, emit);
        }
    }

    fn boundary_inputs(
        &self,
        id: BlockId,
        terminator: &SemTerminator,
        state: &mut State,
        emit: &mut impl FnMut(Violation),
    ) {
        let mut roots = BTreeMap::<_, bool>::new();
        terminator.visit_boundary_operands(|slot, operand| {
            let value = operand.operand.value;
            let fields = match terminator {
                SemTerminator::Call { callee, .. }
                    if slot.0 == 0
                        && Some(value) == self.actor_receiver
                        && operand.decision == BoundaryDecision::BorrowMut =>
                {
                    self.actor.and_then(|actor| actor.method_fields.get(callee))
                }
                _ => None,
            };
            let exclusive = operand.decision == BoundaryDecision::BorrowMut;
            if let Some(fields) = fields {
                // Operands borrowing a named field are live loans of it, so
                // the field check also refuses them as aliases; operands
                // borrowing another field share the root.
                self.require_method_fields(id, value, fields, state, emit);
            } else {
                self.require_complete_environment(id, value, state, emit);
                if exclusive {
                    self.require_exclusive(id, value, state, emit);
                }
            }
            let root = self.borrow_root(value);
            let exclusive = exclusive && fields.is_none();
            if roots
                .get(&root)
                .is_some_and(|previous| *previous || exclusive)
            {
                emit(Violation {
                    obligation: Obligation::None,
                    place: None,
                    block: id,
                    value: Some(value),
                    reason: "exclusive receiver aliases another call operand",
                });
            }
            roots
                .entry(root)
                .and_modify(|previous| *previous |= exclusive)
                .or_insert(exclusive);
            if self.guaranteed.contains(&value) {
                // Calls prove a non-retaining borrow. Selection retains its
                // own observation references before parking and releases them
                // on every exit; it never transfers the borrowed task result.
                // Native I/O copies submission inputs or proves producer
                // quiescence before its input-resource loans can end.
                let scoped_borrow = matches!(
                    terminator,
                    SemTerminator::Suspend {
                        kind: crate::SuspendKind::GeneratorNext { .. }
                            | crate::SuspendKind::StreamNext { .. }
                            | crate::SuspendKind::StreamSend { .. },
                        ..
                    } | SemTerminator::ActorCall { .. }
                        | SemTerminator::Call { .. }
                        | SemTerminator::WireCodec { .. }
                        | SemTerminator::RtCall { .. }
                        | SemTerminator::ExternCall { .. }
                        | SemTerminator::ValueCall { .. }
                        | SemTerminator::IndirectCall { .. }
                        | SemTerminator::DynCall { .. }
                        | SemTerminator::Panic { .. }
                        | SemTerminator::Suspend {
                            kind: crate::SuspendKind::Select { .. }
                                | crate::SuspendKind::NativeIo { .. }
                                | crate::SuspendKind::Offload { .. }
                                | crate::SuspendKind::SemaphoreAcquire { .. }
                                | crate::SuspendKind::ServiceAcquire { .. }
                                // An ask reads its target to address the actor
                                // and retains nothing past the reply.
                                | crate::SuspendKind::Ask { .. },
                            ..
                        }
                ) && matches!(
                    operand.decision,
                    BoundaryDecision::Borrow | BoundaryDecision::BorrowMut
                );
                if !scoped_borrow {
                    emit(Violation {
                        obligation: Obligation::None,
                        place: None,
                        block: id,
                        value: Some(value),
                        reason: "guaranteed input requires an explicit owned copy at this boundary",
                    });
                }
                self.access(id, value, false, state, emit);
                return;
            }
            let consumes = matches!(
                operand.decision,
                BoundaryDecision::Move | BoundaryDecision::Snapshot(SnapshotDecision::Transfer)
            );
            if consumes && self.abandon_action && state.linear_origins.holds_receiver(value) {
                emit(Violation {
                    obligation: Obligation::ActionMovesReceiver,
                    block: id,
                    value: Some(value),
                    place: None,
                    reason: "an abandonment action cannot move its receiver whole",
                });
            }
            self.access(id, value, consumes, state, emit);
        });
    }
}

pub(crate) fn operation_consumes_operands(kind: &SemOpKind) -> bool {
    matches!(
        kind,
        SemOpKind::GeneratorMake { .. }
            | SemOpKind::TaskSpawn { .. }
            | SemOpKind::ClosureMake { .. }
            | SemOpKind::GeneratorCoerce { .. }
            | SemOpKind::CallableCoerce { .. }
            | SemOpKind::DynMake { .. }
            | SemOpKind::TupleMake { .. }
            | SemOpKind::AggregateMake { .. }
            | SemOpKind::ArrayMake { .. }
            | SemOpKind::ArrayRepeat { .. }
            | SemOpKind::VariantMake { .. }
            | SemOpKind::VariantDestructure { .. }
            | SemOpKind::DestroyValue { .. }
            | SemOpKind::Abandon { .. }
            | SemOpKind::Move { .. }
            | SemOpKind::Fork { .. }
            | SemOpKind::Destructure { .. }
            | SemOpKind::StoreInit { .. }
            | SemOpKind::StoreAssign { .. }
    )
}

#[cfg(test)]
mod tests {
    fn verify(function: &crate::SemFunction) -> Vec<super::Violation> {
        super::verify(
            function,
            None,
            &crate::place_plan(
                &hew_types::DefTable::new(),
                function,
                &[],
                &std::collections::BTreeMap::default(),
            )
            .unwrap(),
            &crate::ownership::TypeFactTable::new(),
            &[],
            super::Cleanup::new(function, crate::defer::plan(function)),
            &std::collections::BTreeMap::new(),
            &|_, _| false,
        )
        .violations
    }
    use crate::{
        BlockArg, BlockId, BoundaryDecision, BoundaryOperand, CallResult, CallUnwind, CallableId,
        Edge, FunctionSourceOrigin, OpId, Operand, OwnKind, Provenance, ReleaseDisposition,
        SemBlock, SemFunction, SemOp, SemOpKind, SemTerminator, StringLiteralId, ValueDef, ValueId,
    };
    use hew_hir::ItemId;
    use hew_types::{DefId, ResolvedTy};

    fn operand(id: u32) -> Operand {
        Operand { value: ValueId(id) }
    }

    fn owned(id: u32) -> ValueDef {
        ValueDef {
            id: ValueId(id),
            ty: ResolvedTy::String,
            own: OwnKind::Owned,
        }
    }

    fn boundary(id: u32) -> BoundaryOperand {
        BoundaryOperand {
            operand: operand(id),
            decision: BoundaryDecision::Move,
        }
    }

    fn edge(target: u32, args: &[u32]) -> Edge {
        Edge {
            target: BlockId(target),
            args: args.iter().copied().map(operand).collect(),
        }
    }

    fn op(id: u32, kind: SemOpKind, results: Vec<ValueDef>) -> SemOp {
        SemOp {
            id: OpId(id),
            kind,
            results,
            provenance: Provenance::Synthesized,
        }
    }

    fn destroy(id: u32, value: u32) -> SemOp {
        op(
            id,
            SemOpKind::DestroyValue {
                value: operand(value),
            },
            Vec::new(),
        )
    }

    fn block(id: u32, ops: Vec<SemOp>, terminator: SemTerminator) -> SemBlock {
        SemBlock {
            terminator_provenance: crate::Provenance::Synthesized,
            id: BlockId(id),
            args: Vec::new(),
            ops,
            terminator,
        }
    }

    fn function(blocks: Vec<SemBlock>) -> SemFunction {
        SemFunction {
            id: ItemId(0),
            callable: CallableId(0),
            declaration: DefId::for_test("lifetime"),
            name: "lifetime".into(),
            span: 0..0,
            source_origin: FunctionSourceOrigin::Unknown,
            terminal_receiver: None,
            params: vec![
                BlockArg {
                    value: ValueId(0),
                    ty: ResolvedTy::String,
                    own: OwnKind::Owned,
                },
                BlockArg {
                    value: ValueId(99),
                    ty: ResolvedTy::Bool,
                    own: OwnKind::None,
                },
            ],
            return_ty: ResolvedTy::Tuple(Vec::new()),
            entry: BlockId(0),
            blocks,
            places: Vec::new(),
            bindings: Vec::new(),
        }
    }

    fn done() -> SemTerminator {
        SemTerminator::Return { value: None }
    }

    fn integer(id: u32) -> SemOp {
        op(
            id,
            SemOpKind::ConstInteger(i128::from(id)),
            vec![ValueDef {
                id: ValueId(id),
                ty: ResolvedTy::I64,
                own: OwnKind::None,
            }],
        )
    }

    fn debug_lifetimes(
        mut body: SemFunction,
        targets: &[super::PlaceBase],
    ) -> super::PlaceLifetimes {
        body.bindings = targets
            .iter()
            .enumerate()
            .map(|(index, target)| crate::Binding {
                hir_id: None,
                id: crate::BindingId(u32::try_from(index).unwrap()),
                name: format!("binding{index}"),
                span: 0..0,
                mutable: false,
                target: match *target {
                    super::PlaceBase::Value(value) => crate::BindingTarget::Value(value),
                    super::PlaceBase::Place(place) => crate::BindingTarget::Place(place),
                },
                origin: crate::BindingOrigin::Authored,
            })
            .collect();
        let mut facts = hew_types::TypeFactService::new(
            hew_types::TypeFactContext::default(),
            std::collections::BTreeMap::new(),
        );
        facts.require(&ResolvedTy::String).unwrap();
        let plan =
            crate::place_plan(&hew_types::DefTable::new(), &body, &[], facts.rows()).unwrap();
        let analysis = super::verify(
            &body,
            None,
            &plan,
            facts.rows(),
            &[],
            super::Cleanup::new(&body, crate::defer::plan(&body)),
            &std::collections::BTreeMap::new(),
            &|_, _| false,
        );
        assert!(analysis.violations.is_empty(), "{:?}", analysis.violations);
        analysis.lifetimes
    }

    #[test]
    fn debug_availability_replays_branches_loops_moves_and_rebinding() {
        use super::PlaceBase::{Place, Value};
        let place = crate::PlaceId(0);
        let store = |id, value| {
            op(
                id,
                SemOpKind::StoreInit {
                    place,
                    value: operand(value),
                },
                vec![],
            )
        };
        let take = |id, value| op(id, SemOpKind::LoadTake { place }, vec![owned(value)]);
        let branch = |then_block, else_block| SemTerminator::Branch {
            condition: operand(99),
            then_target: edge(then_block, &[]),
            else_target: edge(else_block, &[]),
        };
        let mut body = function(vec![
            block(
                0,
                vec![
                    op(10, SemOpKind::AllocPlace { place }, vec![]),
                    store(11, 0),
                    integer(100),
                ],
                branch(1, 2),
            ),
            block(
                1,
                vec![take(12, 1), store(13, 1), integer(101)],
                SemTerminator::Goto(edge(3, &[])),
            ),
            block(2, vec![], SemTerminator::Goto(edge(3, &[]))),
            block(3, vec![], branch(4, 5)),
            block(
                4,
                vec![take(14, 2), store(15, 2)],
                SemTerminator::Goto(edge(3, &[])),
            ),
            block(5, vec![local_end()], done()),
        ]);
        body.places.push(crate::PlaceDecl {
            id: place,
            ty: ResolvedTy::String,
            origin: crate::PlaceOrigin::Local,
        });
        let (owner, local, moved, loop_moved, scalar, branch_scalar) = (
            Value(ValueId(0)),
            Place(place),
            Value(ValueId(1)),
            Value(ValueId(2)),
            Value(ValueId(100)),
            Value(ValueId(101)),
        );
        let lifetimes = debug_lifetimes(
            body,
            &[owner, local, moved, loop_moved, scalar, branch_scalar],
        );
        let expected: &[&[&[super::PlaceBase]]] = &[
            &[&[owner], &[owner], &[local], &[local, scalar]],
            &[
                &[local, scalar],
                &[moved, scalar],
                &[local, scalar],
                &[local, scalar, branch_scalar],
            ],
            &[&[local, scalar]],
            &[&[local, scalar]],
            &[&[local, scalar], &[loop_moved, scalar], &[local, scalar]],
            &[&[local, scalar], &[scalar]],
        ];
        for (index, points) in expected.iter().enumerate() {
            let block = BlockId(u32::try_from(index).unwrap());
            for (position, bindings) in points.iter().enumerate() {
                assert_eq!(
                    lifetimes.debug_at(block, position),
                    Some(bindings.iter().copied().collect()),
                    "{block:?} before operation {position}"
                );
            }
            assert_eq!(lifetimes.debug_at(block, points.len()), None);
        }
        assert_eq!(lifetimes.debug_at(BlockId(99), 0), None);
    }

    #[test]
    fn debug_changes_intersect_path_deltas_and_shared_leaves() {
        use super::{Cells, DebugCell, DebugInputs, DebugRecorder, PlaceBase, State, DEAD, LIVE};

        let whole = PlaceBase::Value(ValueId(0));
        let field = PlaceBase::Place(crate::PlaceId(0));
        let root = DebugCell::Value(0);
        let leaf = DebugCell::Leaf(0);
        let other = DebugCell::Leaf(1);
        let inputs = DebugInputs {
            bindings: vec![(whole, vec![root, leaf, other]), (field, vec![root, leaf])],
            readers: [(root, vec![0, 1]), (leaf, vec![0, 1]), (other, vec![0])].into(),
        };
        let mut state = State {
            values: Cells::new(1, LIVE),
            scalar_values: Cells::new(0, DEAD),
            locals: Cells::new(0, DEAD),
            places: Cells::new(2, LIVE),
            fault: DEAD,
            exit: super::ORDINARY,
            defers: crate::defer::Schedule::default(),
            receiver_return: false,
            unstarted_close: false,
            linear_origins: crate::linear::Origins::default(),
            release_inputs: crate::defer::LocalReleaseInputs::default(),
        };
        let mut first = DebugRecorder::new(&inputs, None);
        first.record(0, &mut state);
        state.places.set(1, DEAD);
        first.record(1, &mut state);
        state.places.set(1, LIVE);
        first.record(2, &mut state);
        first.record(3, &mut state);
        first.record(4, &mut state);

        // The second path does nothing at positions one and two. The
        // first path's partial move still hides the whole, then restores it.
        let mut second = DebugRecorder::new(&inputs, Some(first.result));
        second.record(0, &mut state);
        second.record(1, &mut state);
        second.record(2, &mut state);
        state.places.set(0, DEAD);
        state.values.set(0, DEAD);
        second.record(3, &mut state);
        state.places.set(0, LIVE);
        second.record(4, &mut state);
        let mut visible: std::collections::BTreeSet<_> = second.result.entry.into_iter().collect();
        assert_eq!(visible, [whole, field].into());
        for (change, expected) in second.result.changes.iter().zip([
            [field].into(),
            [whole, field].into(),
            std::collections::BTreeSet::new(),
            std::collections::BTreeSet::new(),
        ]) {
            change.apply(&mut visible);
            assert_eq!(visible, expected);
        }
        assert_eq!(second.result.changes[2].removed.len(), 2);
        assert!(second.result.changes[3].added.is_empty());
    }

    #[test]
    fn straight_line_debug_availability_stores_one_entry_per_binding() {
        for count in [1024, 2048] {
            let mut body = function(vec![block(0, (0..count).map(integer).collect(), done())]);
            body.params.clear();
            let bindings: Vec<_> = (0..count)
                .map(|id| super::PlaceBase::Value(ValueId(id)))
                .collect();
            let lifetimes = debug_lifetimes(body, &bindings);
            let debug = lifetimes.debug_block(BlockId(0)).unwrap();
            assert!(debug.entry.is_empty());
            assert_eq!(debug.changes.len(), bindings.len());
            let entries = debug.entry.len()
                + debug
                    .changes
                    .iter()
                    .map(|change| change.added.len() + change.removed.len())
                    .sum::<usize>();
            assert_eq!(entries, bindings.len());
            assert_eq!(
                lifetimes.debug_at(BlockId(0), bindings.len()),
                Some(bindings.into_iter().collect())
            );
        }
    }

    fn begin_borrow(id: u32, owner: u32, loan: u32) -> SemOp {
        op(
            id,
            SemOpKind::BeginBorrow {
                owner: operand(owner),
            },
            vec![ValueDef {
                own: OwnKind::Guaranteed,
                ..owned(loan)
            }],
        )
    }

    fn end_borrow(id: u32, loan: u32) -> SemOp {
        op(
            id,
            SemOpKind::EndBorrow {
                borrow: operand(loan),
            },
            vec![],
        )
    }

    fn cleanup_analysis(blocks: Vec<SemBlock>) -> super::Analysis {
        cleanup_analysis_with_release(blocks, &|_, _| false)
    }

    fn cleanup_analysis_with_release(
        blocks: Vec<SemBlock>,
        release_may_fault: &dyn Fn(&ResolvedTy, ReleaseDisposition) -> bool,
    ) -> super::Analysis {
        let mut f = function(blocks);
        let mut facts = hew_types::TypeFactService::new(
            hew_types::TypeFactContext::default(),
            std::collections::BTreeMap::new(),
        );
        facts.require(&ResolvedTy::String).unwrap();
        f.params.push(BlockArg {
            value: ValueId(98),
            ty: ResolvedTy::I64,
            own: OwnKind::None,
        });
        f.places = vec![crate::PlaceDecl {
            id: crate::PlaceId(0),
            ty: ResolvedTy::String,
            origin: crate::PlaceOrigin::Local,
        }];
        let mut entry = vec![
            op(
                20,
                SemOpKind::AllocPlace {
                    place: crate::PlaceId(0),
                },
                vec![],
            ),
            op(
                21,
                SemOpKind::StoreInit {
                    place: crate::PlaceId(0),
                    value: operand(0),
                },
                vec![],
            ),
        ];
        entry.append(&mut f.blocks[0].ops);
        f.blocks[0].ops = entry;
        let rows = facts.into_rows();
        let plan = crate::place_plan(&hew_types::DefTable::new(), &f, &[], &rows).unwrap();
        super::verify(
            &f,
            None,
            &plan,
            &rows,
            &[],
            super::Cleanup::new(&f, crate::defer::plan(&f)),
            &std::collections::BTreeMap::new(),
            release_may_fault,
        )
    }

    /// A release that can run an authored `close` leaves the frame possibly
    /// owning a fault, so the exit that resumes ordinary execution is refused
    /// until a cleanup dispatch has decided the outcome (D516).
    #[test]
    fn a_release_that_can_fault_cannot_resume_a_normal_return() {
        let blocks = || vec![block(0, vec![local_end()], done())];
        let clean = cleanup_analysis_with_release(blocks(), &|_, _| false);
        assert!(clean.violations.is_empty(), "{:?}", clean.violations);
        let fallible = cleanup_analysis_with_release(blocks(), &|_, _| true);
        assert!(
            fallible
                .violations
                .iter()
                .any(|violation| violation.reason.contains("fault")),
            "{:?}",
            fallible.violations
        );
    }

    /// An operation that replaces a value its receiver owns releases what it
    /// displaced inside the call, so its normal edge carries the same possible
    /// fault an ordinary release does and owes the same dispatch.
    #[test]
    fn a_runtime_call_that_releases_what_it_displaced_cannot_resume_a_normal_return() {
        let blocks = || {
            vec![
                block(
                    0,
                    vec![local_end()],
                    SemTerminator::RtCall {
                        id: OpId(30),
                        family: hew_types::RuntimeCallFamily::RcSet,
                        args: vec![boundary(99), boundary(99)],
                        result: crate::CallResult::Unit,
                        normal: edge(1, &[]),
                        unwind: crate::CallUnwind::NotApplicable,
                    },
                ),
                block(1, vec![], done()),
            ]
        };
        let clean = cleanup_analysis_with_release(blocks(), &|_, _| false);
        assert!(clean.violations.is_empty(), "{:?}", clean.violations);
        // Only the displaced argument's type can fault here, so the violation
        // is the call's own and not the local release beside it.
        let fallible = cleanup_analysis_with_release(blocks(), &|ty, _| *ty == ResolvedTy::Bool);
        assert!(
            fallible
                .violations
                .iter()
                .any(|violation| violation.reason.contains("fault")),
            "{:?}",
            fallible.violations
        );
    }

    fn local_end() -> SemOp {
        op(
            22,
            SemOpKind::EndLifetime {
                place: crate::PlaceId(0),
            },
            vec![],
        )
    }

    fn trap_endpoint() -> SemTerminator {
        SemTerminator::Trap {
            kind: crate::TrapKind::IntegerOverflow,
        }
    }

    fn checked_cleanup(normal: u32, failure: u32) -> SemTerminator {
        SemTerminator::CheckedBinary {
            id: OpId(23),
            op: hew_parser::ast::BinaryOp::Add,
            lhs: operand(98),
            rhs: operand(98),
            result: ValueDef {
                id: ValueId(2),
                ty: ResolvedTy::I64,
                own: OwnKind::None,
            },
            normal: edge(normal, &[]),
            failures: vec![crate::CheckedFailure {
                kind: crate::TrapKind::IntegerOverflow,
                edge: edge(failure, &[]),
            }],
        }
    }

    #[test]
    fn cancellation_cleanup_requires_no_ordinary_predecessor() {
        // Cancellation permits exceptional disposal after structured cleanup.
        // A mixed success/cancellation merge still requires ordinary disposal.
        for mixed in [false, true] {
            let analysis = cleanup_analysis(vec![
                block(
                    0,
                    vec![],
                    SemTerminator::Suspend {
                        kind: crate::SuspendKind::Await,
                        inputs: vec![],
                        result: CallResult::Unit,
                        resumes: vec![edge(if mixed { 1 } else { 2 }, &[])],
                        cancel: edge(1, &[]),
                        unwind: edge(3, &[]),
                    },
                ),
                block(
                    1,
                    vec![local_end()],
                    SemTerminator::CleanupDispatch {
                        normal: edge(4, &[]),
                        fault: edge(5, &[]),
                    },
                ),
                block(
                    2,
                    vec![op(
                        24,
                        SemOpKind::EndLifetime {
                            place: crate::PlaceId(0),
                        },
                        vec![],
                    )],
                    done(),
                ),
                block(
                    3,
                    vec![op(
                        25,
                        SemOpKind::EndLifetime {
                            place: crate::PlaceId(0),
                        },
                        vec![],
                    )],
                    SemTerminator::ResumeUnwind { handback: None },
                ),
                block(4, vec![], done()),
                block(5, vec![], SemTerminator::ResumeUnwind { handback: None }),
            ]);
            assert!(analysis.violations.is_empty(), "{:?}", analysis.violations);
            assert_eq!(
                analysis.lifetimes.cleanup(OpId(22)),
                Some(if mixed {
                    super::CleanupMode::Ordinary
                } else {
                    super::CleanupMode::Trap
                })
            );
        }
        let analysis = cleanup_analysis(vec![
            block(0, vec![], checked_cleanup(1, 1)),
            block(1, vec![local_end()], trap_endpoint()),
        ]);
        assert_eq!(
            analysis.lifetimes.cleanup(OpId(22)),
            Some(super::CleanupMode::Ordinary)
        );
    }

    #[test]
    fn a_trap_cleanup_region_must_finish_without_normal_exit_or_escaping_cycle() {
        let prefix = || {
            vec![
                block(0, vec![], checked_cleanup(1, 2)),
                block(
                    1,
                    vec![op(
                        24,
                        SemOpKind::EndLifetime {
                            place: crate::PlaceId(0),
                        },
                        vec![],
                    )],
                    done(),
                ),
                block(2, vec![local_end()], SemTerminator::Goto(edge(3, &[]))),
                block(3, vec![], trap_endpoint()),
            ]
        };
        let analysis = cleanup_analysis(prefix());
        assert!(analysis.violations.is_empty(), "{:?}", analysis.violations);
        assert_eq!(
            analysis.lifetimes.cleanup(OpId(22)),
            Some(super::CleanupMode::Trap)
        );
        for terminal in [
            done(),
            SemTerminator::Unreachable,
            SemTerminator::Branch {
                condition: operand(99),
                then_target: edge(3, &[]),
                else_target: edge(4, &[]),
            },
        ] {
            let mut blocks = prefix();
            blocks[3].terminator = terminal;
            blocks.push(block(4, vec![], trap_endpoint()));
            let analysis = cleanup_analysis(blocks);
            assert_eq!(
                analysis.lifetimes.cleanup(OpId(22)),
                Some(super::CleanupMode::Ordinary)
            );
        }
    }

    #[test]
    fn a_local_loan_can_make_an_independent_owned_copy() {
        let f = function(vec![block(
            0,
            vec![
                begin_borrow(0, 0, 1),
                op(
                    1,
                    SemOpKind::CopyValue { source: operand(1) },
                    vec![owned(2)],
                ),
                end_borrow(2, 1),
                destroy(3, 0),
                destroy(4, 2),
            ],
            done(),
        )]);
        assert!(verify(&f).is_empty(), "{:?}", verify(&f));
    }

    #[test]
    fn a_loop_creates_and_ends_each_dynamic_loan_before_its_backedge() {
        let f = function(vec![
            block(0, vec![], SemTerminator::Goto(edge(1, &[]))),
            block(
                1,
                vec![begin_borrow(0, 0, 1), end_borrow(1, 1)],
                SemTerminator::Branch {
                    condition: operand(99),
                    then_target: edge(1, &[]),
                    else_target: edge(2, &[]),
                },
            ),
            block(2, vec![destroy(2, 0)], done()),
        ]);
        assert!(verify(&f).is_empty(), "{:?}", verify(&f));
        let mut missing_end = f;
        missing_end.blocks[1].ops.pop();
        assert!(verify(&missing_end).iter().any(|violation| {
            violation.reason == "previous dynamic borrow remains live at definition"
        }));
    }

    #[test]
    fn a_local_loan_cannot_escape_through_a_return_boundary() {
        for decision in [
            BoundaryDecision::Borrow,
            BoundaryDecision::BorrowMut,
            BoundaryDecision::Copy,
            BoundaryDecision::Move,
        ] {
            let f = function(vec![block(
                0,
                vec![begin_borrow(0, 0, 1)],
                SemTerminator::Return {
                    value: Some(BoundaryOperand {
                        operand: operand(1),
                        decision,
                    }),
                },
            )]);
            assert!(verify(&f).iter().any(|violation| {
                violation.value == Some(ValueId(1))
                    && violation.reason
                        == "guaranteed input requires an explicit owned copy at this boundary"
            }));
        }
    }

    #[test]
    fn a_parameter_is_not_a_local_loan_that_the_callee_can_end() {
        let mut f = function(vec![block(0, vec![end_borrow(0, 0)], done())]);
        f.params[0].own = OwnKind::Guaranteed;
        assert!(verify(&f).iter().any(|violation| {
            violation.reason == "end_borrow requires a local borrow producer"
        }));
    }

    #[test]
    fn indirect_receivers_preserve_or_transfer_ownership_on_both_outcomes() {
        for decision in [
            BoundaryDecision::Borrow,
            BoundaryDecision::BorrowMut,
            BoundaryDecision::Move,
        ] {
            let cleanup = if decision == BoundaryDecision::Move {
                vec![]
            } else {
                vec![destroy(0, 0)]
            };
            let mut f = function(vec![
                block(
                    0,
                    vec![],
                    SemTerminator::IndirectCall {
                        specialization: None,
                        id: OpId(0),
                        targets: crate::CallableTargets::default(),
                        callee: BoundaryOperand {
                            operand: operand(0),
                            decision,
                        },
                        signature: crate::SemSignature {
                            failure_domain: hew_types::CallableFailureDomain::HewFault,
                            params: vec![],
                            return_ty: ResolvedTy::Unit,
                        },
                        args: vec![],
                        result: CallResult::Unit,
                        normal: Some(edge(1, &[])),
                        unwind: CallUnwind::Cleanup(edge(2, &[])),
                    },
                ),
                block(1, cleanup.clone(), done()),
                block(2, cleanup, SemTerminator::ResumeUnwind { handback: None }),
            ]);
            f.params[0].ty = ResolvedTy::Function {
                capabilities: hew_types::CallableCapabilities {
                    send: false,
                    wait: hew_types::CallableWait::Omitted,
                    call: match decision {
                        BoundaryDecision::BorrowMut => hew_types::CallableCallMode::Var,
                        BoundaryDecision::Move => hew_types::CallableCallMode::Once,
                        _ => hew_types::CallableCallMode::Read,
                    },
                    clone: false,
                },
                params: vec![],
                ret: Box::new(ResolvedTy::Unit),
            };
            assert!(verify(&f).is_empty(), "{decision:?}: {:?}", verify(&f));
            if decision == BoundaryDecision::Move {
                for continuation in [1, 2] {
                    let mut reused = f.clone();
                    reused.blocks[continuation].ops.push(destroy(1, 0));
                    assert!(verify(&reused)
                        .iter()
                        .any(|violation| violation.value == Some(ValueId(0))));
                }
            } else {
                f.blocks[2].ops.clear();
                assert!(verify(&f)
                    .iter()
                    .any(|violation| violation.value == Some(ValueId(0))));
            }
        }
    }

    #[test]
    fn consumed_parameter_has_no_remaining_obligation() {
        assert!(verify(&function(vec![block(0, vec![destroy(0, 0)], done())])).is_empty());
    }

    #[test]
    fn borrowed_parameter_cannot_be_consumed() {
        let mut f = function(vec![block(0, vec![destroy(0, 0)], done())]);
        f.params[0].own = OwnKind::Guaranteed;
        assert!(verify(&f).iter().any(|v| v.value == Some(ValueId(0))));
    }

    #[test]
    fn borrowed_parameter_requires_explicit_copy_before_return() {
        for decision in [
            BoundaryDecision::Move,
            BoundaryDecision::Borrow,
            BoundaryDecision::BorrowMut,
            BoundaryDecision::Copy,
        ] {
            let mut f = function(vec![block(
                0,
                Vec::new(),
                SemTerminator::Return {
                    value: Some(BoundaryOperand {
                        operand: operand(0),
                        decision,
                    }),
                },
            )]);
            f.params[0].own = OwnKind::Guaranteed;
            assert!(
                verify(&f).iter().any(|v| v.value == Some(ValueId(0))),
                "{decision:?}"
            );
        }
    }

    #[test]
    fn borrowed_parameter_can_create_an_owned_copy() {
        let mut f = function(vec![block(
            0,
            vec![
                op(
                    0,
                    SemOpKind::CopyValue { source: operand(0) },
                    vec![owned(1)],
                ),
                destroy(1, 1),
            ],
            done(),
        )]);
        f.params[0].own = OwnKind::Guaranteed;
        assert!(verify(&f).is_empty());
    }

    #[test]
    fn borrowed_parameter_can_be_borrowed_by_a_call() {
        let mut f = function(vec![
            block(
                0,
                Vec::new(),
                SemTerminator::Call {
                    id: OpId(0),
                    callee: CallableId(1),
                    args: vec![BoundaryOperand {
                        operand: operand(0),
                        decision: BoundaryDecision::Borrow,
                    }],
                    result: CallResult::Unit,
                    normal: Some(edge(1, &[])),
                    unwind: CallUnwind::Cleanup(edge(2, &[])),
                    handback: None,
                },
            ),
            block(1, Vec::new(), done()),
            block(
                2,
                Vec::new(),
                SemTerminator::ResumeUnwind { handback: None },
            ),
        ]);
        f.params[0].own = OwnKind::Guaranteed;
        assert!(verify(&f).is_empty());
    }

    #[test]
    fn return_transfers_the_owned_result() {
        let mut f = function(vec![block(
            0,
            Vec::new(),
            SemTerminator::Return {
                value: Some(boundary(0)),
            },
        )]);
        f.return_ty = ResolvedTy::String;
        assert!(verify(&f).is_empty());
    }

    #[test]
    fn nonterminating_loop_may_keep_its_owner_live() {
        let f = function(vec![
            block(0, Vec::new(), SemTerminator::Goto(edge(1, &[]))),
            block(
                1,
                vec![
                    op(
                        0,
                        SemOpKind::CopyValue { source: operand(0) },
                        vec![owned(1)],
                    ),
                    destroy(1, 1),
                ],
                SemTerminator::Goto(edge(1, &[])),
            ),
        ]);
        assert!(verify(&f).is_empty(), "{:?}", verify(&f));
    }

    #[test]
    fn duplicate_owner_on_one_edge_is_rejected() {
        let mut exit = block(1, vec![destroy(0, 1), destroy(1, 2)], done());
        for value in [1, 2] {
            exit.args.push(BlockArg {
                value: ValueId(value),
                ty: ResolvedTy::String,
                own: OwnKind::Owned,
            });
        }
        let errors = verify(&function(vec![
            block(0, Vec::new(), SemTerminator::Goto(edge(1, &[0, 0]))),
            exit,
        ]));
        assert!(
            errors.iter().any(|e| e.value == Some(ValueId(0))
                && e.reason == "owned value is not live on every incoming path"),
            "{errors:?}"
        );
    }

    #[test]
    fn parameter_live_at_return_is_rejected() {
        let errors = verify(&function(vec![block(0, Vec::new(), done())]));
        assert!(
            errors
                .iter()
                .any(|e| e.value == Some(ValueId(0))
                    && e.reason == "owned value remains live at exit"),
            "{errors:?}"
        );
        let diagnostics = crate::verify_function(&function(vec![block(0, Vec::new(), done())]));
        assert!(
            diagnostics.iter().any(|diagnostic| matches!(
                diagnostic.kind,
                crate::SirDiagnosticKind::OwnershipLifetime {
                    value: ValueId(0),
                    ..
                }
            )),
            "{diagnostics:?}"
        );
    }

    #[test]
    fn repeated_consumption_is_rejected() {
        let errors = verify(&function(vec![block(
            0,
            vec![destroy(0, 0), destroy(1, 0)],
            done(),
        )]));
        assert!(
            errors
                .iter()
                .any(|e| e.reason == "owned value is not live on every incoming path"),
            "{errors:?}"
        );
    }

    #[test]
    fn each_branch_may_consume_the_same_incoming_owner() {
        let f = function(vec![
            block(
                0,
                Vec::new(),
                SemTerminator::Branch {
                    condition: operand(99),
                    then_target: edge(1, &[]),
                    else_target: edge(2, &[]),
                },
            ),
            block(1, vec![destroy(0, 0)], done()),
            block(2, vec![destroy(1, 0)], done()),
        ]);
        assert!(verify(&f).is_empty());
    }

    #[test]
    fn consumed_on_one_predecessor_cannot_be_read_after_join() {
        let f = function(vec![
            block(
                0,
                Vec::new(),
                SemTerminator::Branch {
                    condition: operand(99),
                    then_target: edge(1, &[]),
                    else_target: edge(2, &[]),
                },
            ),
            block(1, vec![destroy(0, 0)], SemTerminator::Goto(edge(3, &[]))),
            block(2, Vec::new(), SemTerminator::Goto(edge(3, &[]))),
            block(3, vec![destroy(1, 0)], done()),
        ]);
        let errors = verify(&f);
        assert!(
            errors
                .iter()
                .any(|e| e.block == BlockId(3) && e.value == Some(ValueId(0))),
            "{errors:?}"
        );
    }

    #[test]
    fn loop_local_definition_is_a_new_dynamic_owner() {
        let mut f = function(vec![
            block(0, vec![destroy(0, 0)], SemTerminator::Goto(edge(1, &[]))),
            block(
                1,
                vec![
                    op(1, SemOpKind::ConstStr(StringLiteralId(0)), vec![owned(1)]),
                    destroy(2, 1),
                ],
                SemTerminator::Branch {
                    condition: operand(99),
                    then_target: edge(1, &[]),
                    else_target: edge(2, &[]),
                },
            ),
            block(2, Vec::new(), done()),
        ]);
        assert!(verify(&f).is_empty());
        f.blocks[1].ops.pop();
        let errors = verify(&f);
        assert!(
            errors.iter().any(|e| e.value == Some(ValueId(1))
                && e.reason == "previous dynamic owner remains live at definition"),
            "{errors:?}"
        );
    }

    #[test]
    fn loop_argument_transfers_before_rebinding_itself() {
        let mut body = block(
            1,
            Vec::new(),
            SemTerminator::Branch {
                condition: operand(99),
                then_target: edge(1, &[1]),
                else_target: edge(2, &[1]),
            },
        );
        body.args.push(BlockArg {
            value: ValueId(1),
            ty: ResolvedTy::String,
            own: OwnKind::Owned,
        });
        let mut exit = block(2, vec![destroy(0, 2)], done());
        exit.args.push(BlockArg {
            value: ValueId(2),
            ty: ResolvedTy::String,
            own: OwnKind::Owned,
        });
        assert!(verify(&function(vec![
            block(0, Vec::new(), SemTerminator::Goto(edge(1, &[0]))),
            body,
            exit
        ]))
        .is_empty());
    }

    #[test]
    fn call_moves_apply_to_both_exits_but_results_only_to_normal_exit() {
        let f = function(vec![
            block(
                0,
                Vec::new(),
                SemTerminator::Call {
                    id: OpId(0),
                    callee: CallableId(1),
                    args: vec![boundary(0)],
                    result: CallResult::Value(owned(1)),
                    normal: Some(edge(1, &[])),
                    unwind: CallUnwind::Cleanup(edge(2, &[])),
                    handback: None,
                },
            ),
            block(1, vec![destroy(1, 1)], done()),
            block(
                2,
                Vec::new(),
                SemTerminator::ResumeUnwind { handback: None },
            ),
        ]);
        assert!(verify(&f).is_empty(), "{:?}", verify(&f));
        let mut invalid = f;
        invalid.blocks[2].ops.push(destroy(2, 0));
        let errors = verify(&invalid);
        assert!(
            errors
                .iter()
                .any(|e| e.block == BlockId(2) && e.value == Some(ValueId(0))),
            "{errors:?}"
        );
    }

    fn scalar_call_fault_flow() -> SemFunction {
        let mut f = function(vec![
            block(
                0,
                Vec::new(),
                SemTerminator::Call {
                    id: OpId(0),
                    callee: CallableId(1),
                    args: Vec::new(),
                    result: CallResult::Unit,
                    normal: Some(edge(1, &[])),
                    unwind: CallUnwind::Cleanup(edge(2, &[])),
                    handback: None,
                },
            ),
            block(1, Vec::new(), done()),
            block(
                2,
                Vec::new(),
                SemTerminator::ResumeUnwind { handback: None },
            ),
        ]);
        f.params.clear();
        f
    }

    #[test]
    fn scalar_call_fault_must_be_propagated_exactly_once() {
        let f = scalar_call_fault_flow();
        assert!(verify(&f).is_empty());

        for terminal in [
            done(),
            SemTerminator::Unreachable,
            SemTerminator::Trap {
                kind: crate::TrapKind::IndexOutOfBounds,
            },
        ] {
            let mut invalid = f.clone();
            invalid.blocks[2].terminator = terminal;
            assert!(verify(&invalid).iter().any(|v| v.value.is_none()
                && v.reason == "active fault cannot be abandoned or overwritten"));
        }

        let mut invalid = f.clone();
        invalid.blocks[1].terminator = SemTerminator::ResumeUnwind { handback: None };
        assert!(verify(&invalid).iter().any(|v| v.block == BlockId(1)
            && v.reason == "fault propagation requires an active fault on every incoming path"));

        let mut invalid = f.clone();
        invalid.blocks[2].terminator = f.blocks[0].terminator.clone();
        assert!(verify(&invalid).iter().any(|v| v.block == BlockId(2)
            && v.reason == "active fault cannot be abandoned or overwritten"));
    }

    #[test]
    fn joined_fault_state_requires_all_predecessors_to_own_a_fault() {
        let mut f = scalar_call_fault_flow();
        f.blocks[1].terminator = SemTerminator::Goto(edge(2, &[]));
        assert!(verify(&f).iter().any(|v| v.block == BlockId(2)
            && v.reason == "fault propagation requires an active fault on every incoming path"));
    }
    fn captured_field(function: &mut SemFunction) {
        function.places.push(crate::PlaceDecl {
            id: crate::PlaceId(0),
            ty: ResolvedTy::String,
            origin: crate::PlaceOrigin::Capture {
                environment: ValueId(0),
                field: 0,
            },
        });
    }

    fn take_capture(id: u32, value: u32) -> SemOp {
        op(
            id,
            SemOpKind::LoadTake {
                place: crate::PlaceId(0),
            },
            vec![owned(value)],
        )
    }

    #[test]
    fn consuming_a_capture_on_one_branch_still_allows_environment_cleanup() {
        let mut f = function(vec![
            block(
                0,
                vec![],
                SemTerminator::Branch {
                    condition: operand(99),
                    then_target: edge(1, &[]),
                    else_target: edge(2, &[]),
                },
            ),
            block(
                1,
                vec![take_capture(0, 1), destroy(1, 1)],
                SemTerminator::Goto(edge(3, &[])),
            ),
            block(2, vec![], SemTerminator::Goto(edge(3, &[]))),
            block(3, vec![destroy(2, 0)], done()),
        ]);
        captured_field(&mut f);
        assert!(verify(&f).is_empty(), "{:?}", verify(&f));
        let mut read_after_join = f.clone();
        read_after_join.blocks[3].ops.insert(0, take_capture(3, 2));
        read_after_join.blocks[3].ops.push(destroy(4, 2));
        assert!(verify(&read_after_join)
            .iter()
            .any(|v| v.reason == "capture field is not initialized on every incoming path"));
        let mut copy_after_join = f;
        copy_after_join.blocks[3].ops.insert(
            0,
            op(
                3,
                SemOpKind::CopyValue { source: operand(0) },
                vec![owned(2)],
            ),
        );
        copy_after_join.blocks[3].ops.push(destroy(4, 2));
        assert!(verify(&copy_after_join).iter().any(|v| v.reason
            == "partially consumed environment cannot be copied, invoked or transferred"));
    }

    #[test]
    fn captured_loan_protects_its_field_until_it_ends() {
        let loan = op(
            0,
            SemOpKind::LoadBorrow {
                place: crate::PlaceId(0),
            },
            vec![ValueDef {
                own: OwnKind::Guaranteed,
                ..owned(1)
            }],
        );
        let mut f = function(vec![block(
            0,
            vec![
                loan,
                end_borrow(1, 1),
                take_capture(2, 2),
                destroy(3, 2),
                destroy(4, 0),
            ],
            done(),
        )]);
        captured_field(&mut f);
        assert!(verify(&f).is_empty(), "{:?}", verify(&f));
        let mut sibling = f.clone();
        f.blocks[0].ops.swap(1, 2);
        assert!(verify(&f)
            .iter()
            .any(|v| v.reason
                == "value cannot be consumed or ended while a dependent borrow is live"));
        // A loan of another field of the same receiver does not protect this one.
        sibling.places.push(crate::PlaceDecl {
            id: crate::PlaceId(1),
            ty: ResolvedTy::String,
            origin: crate::PlaceOrigin::Capture {
                environment: ValueId(0),
                field: 1,
            },
        });
        let SemOpKind::LoadBorrow { place } = &mut sibling.blocks[0].ops[0].kind else {
            unreachable!("the fixture begins with its loan");
        };
        *place = crate::PlaceId(1);
        sibling.blocks[0].ops.swap(1, 2);
        assert!(verify(&sibling).is_empty(), "{:?}", verify(&sibling));
    }

    #[test]
    fn exclusive_indirect_receiver_cannot_overlap_a_second_loan_or_argument() {
        let call = SemTerminator::IndirectCall {
            specialization: None,
            id: OpId(2),
            targets: crate::CallableTargets::default(),
            callee: BoundaryOperand {
                operand: operand(1),
                decision: BoundaryDecision::BorrowMut,
            },
            signature: crate::SemSignature {
                failure_domain: hew_types::CallableFailureDomain::HewFault,
                params: vec![],
                return_ty: ResolvedTy::Unit,
            },
            args: vec![],
            result: CallResult::Unit,
            normal: Some(edge(1, &[])),
            unwind: CallUnwind::Cleanup(edge(2, &[])),
        };
        let cleanup = vec![end_borrow(3, 1), destroy(4, 0)];
        let f = function(vec![
            block(0, vec![begin_borrow(0, 0, 1)], call),
            block(1, cleanup.clone(), done()),
            block(2, cleanup, SemTerminator::ResumeUnwind { handback: None }),
        ]);
        assert!(verify(&f).is_empty(), "{:?}", verify(&f));
        let mut second_loan = f.clone();
        second_loan.blocks[0].ops.push(begin_borrow(1, 0, 2));
        for index in [1, 2] {
            second_loan.blocks[index].ops.insert(0, end_borrow(5, 2));
        }
        assert!(verify(&second_loan)
            .iter()
            .any(|v| v.reason == "exclusive receiver has another live loan of its owner"));
        let mut argument_alias = f;
        if let SemTerminator::IndirectCall { args, .. } = &mut argument_alias.blocks[0].terminator {
            args.push(BoundaryOperand {
                operand: operand(0),
                decision: BoundaryDecision::Borrow,
            });
        }
        assert!(verify(&argument_alias)
            .iter()
            .any(|v| v.reason == "exclusive receiver aliases another call operand"));
    }
}
