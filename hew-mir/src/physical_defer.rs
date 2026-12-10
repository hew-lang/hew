//! Independently verify deferred-region storage and optional fault carriers.

use super::storage_uses::{operation_storage, terminator_storage};
use std::collections::{BTreeMap, BTreeSet};

use super::{
    apply_edge, storage, BlockId, CallableId, DeferId, DeferScopeId, FaultParkId, FaultState,
    FlowState, InitState, OwnKind, PhysicalBlock, PhysicalEdge, PhysicalError, PhysicalFunction,
    PhysicalModule, PhysicalOp, PhysicalTerminator, StorageId, StorageOrigin, TrapKind,
};

pub(super) const ORDINARY: u8 = 1;
pub(super) const TRAP: u8 = 2;
pub(super) const CANCEL: u8 = 4;

#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct Pending {
    defer: DeferId,
    scope: DeferScopeId,
    dependencies: Vec<StorageId>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct Active {
    /// The source action this body runs, with its scope; none for a
    /// compiler-made body such as a receiver handback.
    defer: Option<DeferId>,
    scope: Option<DeferScopeId>,
    park: FaultParkId,
    entry: BlockId,
    pending_base: usize,
    fault: FaultState,
    exit: u8,
}

#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub(crate) struct State {
    pub pending: Vec<Pending>,
    pub active: Vec<Active>,
    invalid_join: bool,
}

impl State {
    pub fn same_phase(&self, other: &Self) -> bool {
        self.pending == other.pending
            && self.active.len() == other.active.len()
            && self.active.iter().zip(&other.active).all(|(a, b)| {
                (a.defer, a.scope, a.park, a.entry, a.pending_base)
                    == (b.defer, b.scope, b.park, b.entry, b.pending_base)
            })
    }
    pub fn same_faults(&self, other: &Self) -> bool {
        self.same_phase(other)
            && self
                .active
                .iter()
                .zip(&other.active)
                .all(|(a, b)| (a.fault, a.exit) == (b.fault, b.exit))
    }

    pub fn join(&mut self, other: &Self) -> bool {
        let before = self.clone();
        if self.same_phase(other) {
            for (a, b) in self.active.iter_mut().zip(&other.active) {
                if a.fault != b.fault {
                    a.fault = FaultState::MaybeActive;
                }
                a.exit |= b.exit;
            }
        } else {
            self.invalid_join = true;
        }
        self.invalid_join |= other.invalid_join;
        *self != before
    }

    pub fn register(
        &mut self,
        defer: DeferId,
        scope: DeferScopeId,
        dependencies: &[StorageId],
    ) -> Result<(), PhysicalError> {
        if self.pending.iter().any(|p| p.defer == defer)
            || self
                .active
                .iter()
                .any(|a| a.defer == Some(defer) || a.scope == Some(scope))
        {
            return Err(PhysicalError::new(
                "physical defer registration is reused or not in a nested scope",
            ));
        }
        self.pending.push(Pending {
            defer,
            scope,
            dependencies: dependencies.to_vec(),
        });
        Ok(())
    }
}

pub(crate) struct Region {
    blocks: BTreeSet<BlockId>,
    locals: BTreeSet<StorageId>,
    values: BTreeSet<StorageId>,
}

pub(super) type Plan = BTreeMap<BlockId, Region>;

#[expect(
    clippy::too_many_lines,
    reason = "one flat arm per terminator shape; splitting it would hide which \
              shapes carry which edges"
)]
pub(super) fn edges(term: &PhysicalTerminator) -> Vec<&PhysicalEdge> {
    match term {
        PhysicalTerminator::Materialize {
            normal, failure, ..
        } => vec![normal, failure],
        PhysicalTerminator::StreamSend {
            normal,
            closed,
            refused,
            cancel,
            unwind,
            ..
        } => vec![normal, closed, refused, cancel, unwind],
        PhysicalTerminator::GeneratorYield {
            normal,
            cancel,
            unwind,
            ..
        }
        | PhysicalTerminator::StreamNext {
            normal,
            cancel,
            unwind,
            ..
        }
        | PhysicalTerminator::ActorAsk {
            normal,
            cancel,
            unwind,
            ..
        }
        | PhysicalTerminator::GeneratorNext {
            normal,
            cancel,
            unwind,
            ..
        }
        | PhysicalTerminator::NativeIo {
            normal,
            cancel,
            unwind,
            ..
        }
        | PhysicalTerminator::SemaphoreAcquire {
            normal,
            cancel,
            unwind,
            ..
        }
        | PhysicalTerminator::ServiceAcquire {
            normal,
            cancel,
            unwind,
            ..
        }
        | PhysicalTerminator::Offload {
            normal,
            cancel,
            unwind,
            ..
        }
        | PhysicalTerminator::Sleep {
            normal,
            cancel,
            unwind,
            ..
        }
        | PhysicalTerminator::SleepUntil {
            normal,
            cancel,
            unwind,
            ..
        }
        | PhysicalTerminator::TaskSelect {
            normal,
            cancel,
            unwind,
            ..
        } => vec![normal, cancel, unwind],
        PhysicalTerminator::Safepoint { normal, cancel, .. } => {
            std::iter::once(normal).chain(cancel.iter()).collect()
        }
        PhysicalTerminator::StackCheck { normal, overflow } => vec![normal, overflow],
        PhysicalTerminator::TaskAwait {
            normal,
            cancel,
            unwind,
            ..
        } => normal.iter().chain([cancel, unwind]).collect(),
        PhysicalTerminator::EnterDefer { body, .. }
        | PhysicalTerminator::FinishDefer { next: body, .. }
        | PhysicalTerminator::CheckedRaiseFault { cleanup: body, .. }
        | PhysicalTerminator::Panic { cleanup: body, .. }
        | PhysicalTerminator::Goto(body) => vec![body],
        PhysicalTerminator::RecoverFault {
            normal,
            unwind: fault,
            ..
        }
        | PhysicalTerminator::CleanupDispatch { normal, fault } => vec![normal, fault],
        PhysicalTerminator::Branch {
            then_target,
            else_target,
            ..
        } => vec![then_target, else_target],
        PhysicalTerminator::SwitchVariant { arms, .. } => {
            arms.iter().map(|arm| &arm.target).collect()
        }
        PhysicalTerminator::CheckedBinary {
            normal, failures, ..
        } => std::iter::once(normal)
            .chain(failures.iter().map(|f| &f.edge))
            .collect(),
        PhysicalTerminator::Call { normal, unwind, .. }
        | PhysicalTerminator::IndirectCall { normal, unwind, .. }
        | PhysicalTerminator::DynCall { normal, unwind, .. } => {
            normal.iter().chain(unwind).collect()
        }
        PhysicalTerminator::ActorCall { normal, unwind, .. } => {
            std::iter::once(normal).chain(unwind).collect()
        }
        PhysicalTerminator::TaskScopeJoin { normal, unwind, .. }
        | PhysicalTerminator::WireCodec { normal, unwind, .. }
        | PhysicalTerminator::ValueCall { normal, unwind, .. } => vec![normal, unwind],
        PhysicalTerminator::RuntimeCall {
            normal, failure, ..
        } => std::iter::once(normal).chain(failure).collect(),
        PhysicalTerminator::ExternCall { normal, .. } => vec![normal],
        PhysicalTerminator::Return { .. }
        | PhysicalTerminator::PropagateFault { .. }
        | PhysicalTerminator::Trap(_)
        | PhysicalTerminator::Unreachable => vec![],
    }
}

pub(super) fn verify_calls(
    module: &PhysicalModule,
    function: &PhysicalFunction,
    plan: &Plan,
) -> Result<(), PhysicalError> {
    let blocks: BTreeSet<_> = plan
        .values()
        .flat_map(|r| r.blocks.iter().copied())
        .collect();
    let mut pending_calls = Vec::new();
    for block in &function.blocks {
        if blocks.contains(&block.id) {
            deferred_callees(module, function, &block.terminator, &mut pending_calls)?;
        }
    }
    let mut seen = BTreeSet::new();
    while let Some(callee) = pending_calls.pop() {
        if !seen.insert(callee) {
            continue;
        }
        let body = module
            .functions
            .iter()
            .find(|f| f.callable == callee)
            .ok_or_else(|| {
                PhysicalError::new("physical defer call has no proven non-suspending body")
            })?;
        let mut pending = vec![body.entry];
        let mut visited = BTreeSet::new();
        while let Some(id) = pending.pop() {
            if !visited.insert(id) {
                continue;
            }
            let block = body
                .blocks
                .iter()
                .find(|block| block.id == id)
                .ok_or_else(|| PhysicalError::new("physical defer call has no reachable block"))?;
            if let PhysicalTerminator::Safepoint { normal, .. } = &block.terminator {
                pending.push(normal.target);
            } else {
                deferred_callees(module, body, &block.terminator, &mut pending_calls)?;
                pending.extend(edges(&block.terminator).iter().map(|edge| edge.target));
            }
        }
    }
    Ok(())
}

impl hew_sir::ReleaseGraph for PhysicalModule {
    fn resource_release(&self, ty: &hew_types::ResolvedTy) -> Option<&hew_sir::ResourceRelease> {
        self.resources
            .iter()
            .find(|resource| resource.ty == *ty)
            .map(|resource| &resource.release)
    }

    fn extend_release_fields(
        &self,
        ty: &hew_types::ResolvedTy,
        pending: &mut Vec<hew_types::ResolvedTy>,
    ) {
        if let Some(glue) = self.aggregate_glue.iter().find(|glue| glue.ty == *ty) {
            pending.extend(glue.fields.iter().map(|field| field.ty.clone()));
        }
        if let Some(glue) = self.variant_glue.iter().find(|glue| glue.ty == *ty) {
            pending.extend(
                glue.variants
                    .iter()
                    .flat_map(|case| case.fields.iter().map(|field| field.ty.clone())),
            );
        }
    }
}

fn deferred_callees(
    module: &PhysicalModule,
    function: &PhysicalFunction,
    term: &PhysicalTerminator,
    dependencies: &mut Vec<CallableId>,
) -> Result<(), PhysicalError> {
    match term {
        PhysicalTerminator::IndirectCall {
            targets, callee, ..
        } => {
            let ty = &storage(
                function,
                match *callee {
                    super::ArgumentTransfer::Borrow(id)
                    | super::ArgumentTransfer::BorrowMut(id)
                    | super::ArgumentTransfer::Move(id)
                    | super::ArgumentTransfer::Clone { source: id, .. } => id,
                },
            )?
            .ty;
            dependencies.extend(targets.deferred_callees(ty).map_err(PhysicalError::new)?);
        }
        PhysicalTerminator::StreamSend {
            park: false,
            element,
            ..
        } => {
            let (unbounded, cleanup) = hew_sir::semantic_release_dependencies(
                module,
                &element.ty,
                hew_sir::ReleaseDisposition::Whole,
            );
            if unbounded {
                return Err(PhysicalError::new(
                    "physical defer send has unproven element release effects",
                ));
            }
            dependencies.extend(cleanup);
        }
        PhysicalTerminator::Sleep { .. }
        | PhysicalTerminator::SleepUntil { .. }
        | PhysicalTerminator::TaskSelect { .. }
        | PhysicalTerminator::GeneratorYield { .. }
        | PhysicalTerminator::GeneratorNext { .. }
        | PhysicalTerminator::StreamNext { park: true, .. }
        | PhysicalTerminator::StreamSend { park: true, .. }
        | PhysicalTerminator::TaskAwait { .. }
        | PhysicalTerminator::ActorAsk { .. }
        | PhysicalTerminator::TaskScopeJoin { .. } => {
            return Err(PhysicalError::new(
                "physical defer call has unproven effects",
            ));
        }
        PhysicalTerminator::RuntimeCall { action, .. }
            if action.family.semantic_contract().is_none_or(|contract| {
                contract
                    .failures
                    .contains(&hew_types::RuntimeLogicalFailure::CallbackFault)
                    && action.family.value_callback_capabilities().is_empty()
            }) =>
        {
            return Err(PhysicalError::new(
                "physical defer call has unproven effects",
            ));
        }
        PhysicalTerminator::Call { .. }
        | PhysicalTerminator::DynCall { .. }
        | PhysicalTerminator::ValueCall { .. }
        | PhysicalTerminator::RuntimeCall { .. } => {
            let (_, callees) =
                super::suspend::terminator_dependencies(module, function, term, &module.releases)?;
            dependencies.extend(callees);
        }
        _ => {}
    }
    Ok(())
}

#[allow(
    clippy::too_many_lines,
    reason = "keep physical region traversal and dependency validation together"
)]
pub(super) fn verify_regions(
    module: &PhysicalModule,
    function: &PhysicalFunction,
) -> Result<Plan, PhysicalError> {
    let blocks: BTreeMap<_, _> = function.blocks.iter().map(|b| (b.id, b)).collect();
    let mut registrations = BTreeMap::new();
    for block in &function.blocks {
        for op in &block.ops {
            if let PhysicalOp::RegisterDefer {
                defer,
                scope,
                dependencies,
            } = op
            {
                let unique: BTreeSet<_> = dependencies.iter().copied().collect();
                if unique.len() != dependencies.len()
                    || registrations.insert(*defer, (*scope, unique)).is_some()
                {
                    return Err(PhysicalError::new(
                        "physical defer registration or dependency identity is duplicated",
                    ));
                }
            }
        }
    }
    let mut plan = Plan::new();
    let mut parks = BTreeMap::new();
    let mut entered = BTreeSet::new();
    for entry in &function.blocks {
        let PhysicalTerminator::EnterDefer { defer, park, body } = &entry.terminator else {
            continue;
        };
        // A source action has a registration; a compiler-made body has none.
        let dependencies = match defer {
            Some(defer) => {
                let (scope, dependencies) = registrations.get(defer).ok_or_else(|| {
                    PhysicalError::new("physical defer entry has no registration")
                })?;
                if parks.insert(*scope, *park).is_some_and(|old| old != *park) {
                    return Err(PhysicalError::new(
                        "physical cleanup scope does not reuse its fault park",
                    ));
                }
                entered.insert(*defer);
                Some(dependencies)
            }
            None => None,
        };
        let mut region = Region {
            blocks: BTreeSet::new(),
            locals: BTreeSet::new(),
            values: BTreeSet::new(),
        };
        let mut used = BTreeSet::new();
        let mut pending = vec![body.target];
        let mut finish = false;
        let mut diverged = false;
        while let Some(id) = pending.pop() {
            if !region.blocks.insert(id) {
                continue;
            }
            let block = blocks
                .get(&id)
                .ok_or_else(|| PhysicalError::new("physical defer body has an unknown block"))?;
            region.values.extend(&block.arguments);
            for op in &block.ops {
                operation_storage(op, &mut used, &mut region.values, &mut region.locals);
            }
            terminator_storage(&block.terminator, &mut used);
            if let PhysicalTerminator::Call { unwind, .. } = &block.terminator {
                if !unwind
                    .as_ref()
                    .is_some_and(|edge| drain_suffix(edge.target, &blocks, &mut BTreeSet::new()))
                {
                    return Err(PhysicalError::new(
                        "physical defer call failure bypasses bounded cleanup",
                    ));
                }
            }
            match &block.terminator {
                PhysicalTerminator::Materialize { operations, .. } => {
                    for operation in operations {
                        operation_storage(
                            operation,
                            &mut used,
                            &mut region.values,
                            &mut region.locals,
                        );
                    }
                }
                PhysicalTerminator::CheckedBinary { result, .. }
                | PhysicalTerminator::NativeIo { result, .. }
                | PhysicalTerminator::SemaphoreAcquire { result, .. }
                | PhysicalTerminator::ServiceAcquire { result, .. }
                | PhysicalTerminator::StreamNext { result, .. }
                | PhysicalTerminator::WireCodec { result, .. }
                | PhysicalTerminator::ValueCall { result, .. } => {
                    region.values.insert(*result);
                }
                PhysicalTerminator::Call { result, .. }
                | PhysicalTerminator::Offload { result, .. }
                | PhysicalTerminator::IndirectCall { result, .. }
                | PhysicalTerminator::DynCall { result, .. }
                | PhysicalTerminator::RuntimeCall { result, .. } => {
                    region.values.extend(result);
                }
                PhysicalTerminator::SwitchVariant { arms, .. } => {
                    for arm in arms {
                        region.values.extend(&arm.fields);
                    }
                }
                _ => {}
            }
            match &block.terminator {
                PhysicalTerminator::FinishDefer {
                    defer: done,
                    park: done_park,
                    next,
                } if done == defer => {
                    if done_park != park {
                        return Err(PhysicalError::new("physical defer finishes the wrong park"));
                    }
                    if !drain_suffix(next.target, &blocks, &mut BTreeSet::new()) {
                        return Err(PhysicalError::new(
                            "physical defer finish bypasses bounded cleanup advancement",
                        ));
                    }
                    finish = true;
                }
                // Divergence is not escape: a `Never`-typed call in the body
                // never returns control, so it owes no finish.
                PhysicalTerminator::Unreachable => diverged = true,
                PhysicalTerminator::Safepoint { .. }
                | PhysicalTerminator::Return { .. }
                | PhysicalTerminator::PropagateFault { .. }
                | PhysicalTerminator::Trap(_) => {
                    return Err(PhysicalError::new(
                        "physical defer body escapes its matching finish",
                    ));
                }
                _ => pending.extend(edges(&block.terminator).iter().map(|e| e.target)),
            }
        }
        if !finish && !diverged {
            return Err(PhysicalError::new("physical defer body has no finish"));
        }
        let is_place = |id| storage(function, id).is_ok_and(|s| s.origin.is_place());
        let local = |id: StorageId| {
            let root = function.place_storage.get(&id).map_or(id, |p| p.root);
            region.locals.contains(&root) || (region.values.contains(&root) && !is_place(root))
        };
        used.retain(|id| is_place(*id) && !local(*id));
        // SIR's exact dependencies remain reserved after impossible fault
        // alternatives are erased. Physical verification must still cover
        // every remaining free place; it must not weaken that reservation.
        if dependencies.is_some_and(|dependencies| !used.is_subset(dependencies)) {
            return Err(PhysicalError::new(
                "physical defer dependencies omit free storage places",
            ));
        }
        region.values.retain(|id| !is_place(*id));
        plan.insert(entry.id, region);
    }
    if entered.len() != registrations.len() {
        return Err(PhysicalError::new(
            "physical registration has no action body",
        ));
    }
    for block in &function.blocks {
        if let PhysicalTerminator::CheckedRaiseFault { kind, .. } = block.terminator {
            let refused_entry = kind == TrapKind::ActorRefused
                && interceptor_refusal_origin(module, function, block.id);
            if !refused_entry && !raise_origin(block.id, kind, function, &mut BTreeSet::new()) {
                return Err(PhysicalError::new(
                    "physical checked raise differs from its producing failure edge",
                ));
            }
        }
    }
    Ok(plan)
}

/// Releases, and the infallible moves that return a `var self` receiver: a
/// failed call's handback rebuilt into the owners around its seat and moved
/// there, and a method's own receiver moved out for its caller.
fn pure(op: &PhysicalOp) -> bool {
    matches!(
        op,
        PhysicalOp::Destroy { .. }
            | PhysicalOp::StorageDead { .. }
            | PhysicalOp::EndBorrow { .. }
            | PhysicalOp::AggregateMake { .. }
            | PhysicalOp::Transfer { .. }
    )
}

fn drain_suffix(
    id: BlockId,
    blocks: &BTreeMap<BlockId, &PhysicalBlock>,
    visiting: &mut BTreeSet<BlockId>,
) -> bool {
    if !visiting.insert(id) {
        return false;
    }
    let Some(block) = blocks.get(&id) else {
        return false;
    };
    if !block.ops.iter().all(pure) {
        return false;
    }
    let valid = match &block.terminator {
        PhysicalTerminator::EnterDefer { .. }
        | PhysicalTerminator::FinishDefer { .. }
        | PhysicalTerminator::CleanupDispatch { .. }
        | PhysicalTerminator::RecoverFault { .. } => true,
        PhysicalTerminator::Goto(_) | PhysicalTerminator::Branch { .. } => edges(&block.terminator)
            .iter()
            .all(|e| drain_suffix(e.target, blocks, visiting)),
        _ => false,
    };
    visiting.remove(&id);
    valid
}

fn interceptor_refusal_origin(
    module: &PhysicalModule,
    function: &PhysicalFunction,
    target: BlockId,
) -> bool {
    let Some(callable) = module.callables.get(function.callable.0 as usize) else {
        return false;
    };
    let hew_sir::CallableInstance::ActorInterceptEntry { handler } = callable.instance else {
        return false;
    };
    let Some(actor) = module.actors.iter().find(|actor| {
        actor
            .handlers
            .get(handler as usize)
            .is_some_and(|handler| handler.callable == callable.id)
    }) else {
        return false;
    };
    let outcome = hew_types::ResolvedTy::Named {
        head: hew_types::KnownDecl::Outcome.head(),
        args: vec![actor.handle_ty.clone()],
        is_opaque: false,
    };
    let Some(fields) = hew_types::actor_protocol::interceptor_fields(&module.defs, &outcome) else {
        return false;
    };
    let mut found = false;
    let valid = function.blocks.iter().all(|block| {
        if !edges(&block.terminator)
            .iter()
            .any(|edge| edge.target == target)
        {
            return true;
        }
        found = true;
        let PhysicalTerminator::SwitchVariant { glue, arms, .. } = &block.terminator else {
            return false;
        };
        let Some(glue) = module.variant_glue.get(glue.0 as usize) else {
            return false;
        };
        glue.ty == fields[0].1
            && arms
                .iter()
                .filter(|arm| arm.target.target == target)
                .all(|arm| {
                    glue.runtime_tag(hew_sir::RuntimeVariantRole::OptionNone) == Some(arm.variant)
                })
    });
    found && valid
}

fn raise_origin(
    target: BlockId,
    kind: TrapKind,
    function: &PhysicalFunction,
    visiting: &mut BTreeSet<BlockId>,
) -> bool {
    if target == function.entry || !visiting.insert(target) {
        return false;
    }
    let mut found = false;
    for block in &function.blocks {
        for (slot, edge) in edges(&block.terminator).iter().enumerate() {
            if edge.target != target {
                continue;
            }
            found = true;
            let valid = match &block.terminator {
                PhysicalTerminator::Materialize { .. } => {
                    slot == 1 && kind == TrapKind::HeapExceeded
                }
                PhysicalTerminator::CheckedBinary { failures, .. } => {
                    slot > 0 && failures.get(slot - 1).is_some_and(|f| f.kind == kind)
                }
                PhysicalTerminator::RuntimeCall {
                    action,
                    failure: Some(_),
                    ..
                } => {
                    slot == 1
                        && action.family.semantic_contract().is_some_and(|c| {
                            !c.failures.is_empty()
                                && c.failures
                                    .iter()
                                    .all(|f| hew_sir::runtime_failure_trap_kind(*f) == Some(kind))
                        })
                }
                PhysicalTerminator::Goto(_) | PhysicalTerminator::Branch { .. } => {
                    block.ops.iter().all(pure) && raise_origin(block.id, kind, function, visiting)
                }
                _ => false,
            };
            if !valid {
                return false;
            }
        }
    }
    visiting.remove(&target);
    found
}

pub(super) fn verify_entry_phase(
    plan: &Plan,
    block: BlockId,
    state: &FlowState,
) -> Result<(), PhysicalError> {
    if state.defers.invalid_join {
        return Err(PhysicalError::new(
            "physical CFG joins incompatible defer phases",
        ));
    }
    for (entry, region) in plan {
        if region.blocks.contains(&block) && !state.defers.active.iter().any(|f| f.entry == *entry)
        {
            return Err(PhysicalError::new(
                "physical defer body bypasses its entry boundary",
            ));
        }
    }
    Ok(())
}

pub(super) fn require_unreserved(
    function: &PhysicalFunction,
    state: &FlowState,
    source: StorageId,
) -> Result<(), PhysicalError> {
    for pending in &state.defers.pending {
        for dependency in &pending.dependencies {
            let owned = storage(function, *dependency).is_ok_and(|s| {
                matches!(s.origin,
                StorageOrigin::Capture { environment: owner, .. }
                | StorageOrigin::ActorState { state: owner, .. } if owner == source)
            });
            let overlaps = source == *dependency
                || owned
                || match (
                    function.place_storage.get(&source),
                    function.place_storage.get(dependency),
                ) {
                    (Some(a), Some(b)) => {
                        a.root == b.root
                            && a.leaves.iter().any(|leaf| {
                                b.leaves.iter().any(|other| leaf.storage == other.storage)
                            })
                    }
                    (None, Some(b)) => source == b.root,
                    _ => false,
                };
            if overlaps {
                return Err(PhysicalError::new(
                    "physical consume or end invalidates a pending defer dependency",
                ));
            }
        }
    }
    Ok(())
}

#[allow(
    clippy::too_many_lines,
    reason = "keep optional fault and defer phase transitions together"
)]
pub(super) fn successors(
    function: &PhysicalFunction,
    borrows: &super::BorrowDependents,
    plan: &Plan,
    terminator: &PhysicalTerminator,
    mut state: FlowState,
    block: BlockId,
) -> Result<Vec<(BlockId, FlowState)>, PhysicalError> {
    match terminator {
        PhysicalTerminator::EnterDefer { defer, park, body } => {
            if state.defers.active.iter().any(|a| a.park == *park) {
                return Err(PhysicalError::new(
                    "physical defer entry would overwrite a live park",
                ));
            }
            // A compiler-made body pops no pending action.
            let scope = match defer {
                Some(defer) => {
                    let pending = state.defers.pending.last().ok_or_else(|| {
                        PhysicalError::new("physical defer entry has no pending action")
                    })?;
                    if pending.defer != *defer
                        || state
                            .defers
                            .active
                            .last()
                            .is_some_and(|a| state.defers.pending.len() <= a.pending_base)
                    {
                        return Err(PhysicalError::new(
                            "physical defer entry skips the top action",
                        ));
                    }
                    for dependency in &pending.dependencies {
                        super::verify_ops::require_defer_owner(
                            function,
                            &state,
                            *dependency,
                            block,
                        )?;
                    }
                    let scope = pending.scope;
                    state.defers.pending.pop();
                    Some(scope)
                }
                None => None,
            };
            state.defers.active.push(Active {
                defer: *defer,
                scope,
                park: *park,
                entry: block,
                pending_base: state.defers.pending.len(),
                fault: state.fault,
                exit: state.exit,
            });
            state.fault = FaultState::None;
            Ok(vec![apply_edge(function, borrows, body, state, block)?])
        }
        PhysicalTerminator::FinishDefer { defer, park, next } => {
            let active = state
                .defers
                .active
                .last()
                .ok_or_else(|| PhysicalError::new("physical finish has no active defer"))?;
            if (active.defer, active.park) != (*defer, *park)
                || state.defers.pending.len() != active.pending_base
            {
                return Err(PhysicalError::new(
                    "physical defer finish mismatches its park or leaves nested actions",
                ));
            }
            let region = &plan[&active.entry];
            if region
                .locals
                .iter()
                .any(|id| state.active[id.0 as usize] != InitState::Uninitialized)
                || region.values.iter().any(|id| {
                    function.storage[id.0 as usize].own != OwnKind::None
                        && state.slots[id.0 as usize] != InitState::Uninitialized
                })
            {
                return Err(PhysicalError::new(
                    "physical defer finish leaves body-local storage, owners or loans live",
                ));
            }
            state.fault = match (active.fault, state.fault) {
                (FaultState::Active, _) | (_, FaultState::Active) => FaultState::Active,
                (FaultState::None, FaultState::None) => FaultState::None,
                _ => FaultState::MaybeActive,
            };
            state.exit = (active.exit | state.exit) & !ORDINARY
                | if active.exit & ORDINARY != 0 && state.exit & ORDINARY != 0 {
                    ORDINARY
                } else {
                    0
                };
            state.defers.active.pop();
            Ok(vec![apply_edge(function, borrows, next, state, block)?])
        }
        PhysicalTerminator::CleanupDispatch { normal, fault } => {
            let mut out = vec![];
            if state.fault != FaultState::Active {
                let mut success = state.clone();
                success.fault = FaultState::None;
                success.exit = success.defers.active.last().map_or(ORDINARY, |a| a.exit);
                out.push(apply_edge(function, borrows, normal, success, block)?);
            }
            if state.fault != FaultState::None {
                state.fault = FaultState::Active;
                state.exit = TRAP;
                out.push(apply_edge(function, borrows, fault, state, block)?);
            }
            Ok(out)
        }
        PhysicalTerminator::CheckedRaiseFault { cleanup, .. } => {
            if state.fault != FaultState::None {
                return Err(PhysicalError::new(
                    "physical checked raise overwrites an active fault",
                ));
            }
            state.fault = FaultState::Active;
            state.exit = TRAP;
            Ok(vec![apply_edge(function, borrows, cleanup, state, block)?])
        }
        _ => unreachable!("caller selected a defer boundary"),
    }
}
