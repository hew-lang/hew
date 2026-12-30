//! Structured execution of inline deferred bodies. These are scheduling and
//! fault-carrier facts; ordinary lifetime flow remains the ownership authority.

use std::collections::{BTreeMap, BTreeSet};

use crate::{
    BlockId, CallableId, CheckedFunction, DeferId, DeferScopeId, FaultParkId, OpId, PlaceId,
    PlaceLifetimes, SemFunction, SemOp, SemOpKind, SemTerminator, ValueId,
};

#[derive(Debug)]
pub(crate) struct Registration {
    pub scope: DeferScopeId,
    pub dependencies: BTreeSet<PlaceId>,
}

#[derive(Debug, Default)]
pub(crate) struct Region {
    pub blocks: BTreeSet<BlockId>,
    pub locals: BTreeSet<PlaceId>,
    pub values: BTreeSet<ValueId>,
}

#[derive(Debug, Default)]
pub(crate) struct Plan {
    pub registrations: BTreeMap<DeferId, Registration>,
    /// Indexed by the `EnterDefer` block, allowing a source action to have
    /// separately elaborated drains for different lexical exit paths.
    pub regions: BTreeMap<BlockId, Region>,
    /// The `EnterDefer` blocks whose region holds each block; nested bodies
    /// put one block in several regions.
    pub entries: BTreeMap<BlockId, Vec<BlockId>>,
}

/// Inspect inline body boundaries and their exact free-place dependencies.
/// Cyclic bodies are permitted; completion and failure cleanup are separate
/// finite suffixes ending at a verified boundary.
#[allow(
    clippy::too_many_lines,
    reason = "keep region boundaries and exact free-place validation together"
)]
pub(crate) fn plan(function: &SemFunction) -> Result<Plan, &'static str> {
    let mut blocks = None;
    let mut plan = Plan::default();
    for block in &function.blocks {
        for op in block.operations() {
            if let SemOpKind::RegisterDefer {
                defer,
                scope,
                dependencies,
            } = &op.kind
            {
                let roots: BTreeSet<_> = dependencies.iter().copied().collect();
                if roots.len() != dependencies.len() {
                    return Err("defer registration repeats a free-place dependency");
                }
                if plan
                    .registrations
                    .insert(
                        *defer,
                        Registration {
                            scope: *scope,
                            dependencies: roots,
                        },
                    )
                    .is_some()
                {
                    return Err("defer identity has more than one registration operation");
                }
            }
        }
    }
    let mut parks = BTreeMap::new();
    let mut entered = BTreeSet::new();
    for block in &function.blocks {
        let SemTerminator::EnterDefer { defer, park, body } = &block.terminator else {
            continue;
        };
        let blocks = blocks.get_or_insert_with(|| {
            function
                .blocks
                .iter()
                .map(|b| (b.id, b))
                .collect::<BTreeMap<_, _>>()
        });
        // A source action has a registration naming its scope and free
        // places; a compiler-made body has neither.
        let registration = match defer {
            Some(defer) => {
                let registration = plan
                    .registrations
                    .get(defer)
                    .ok_or("defer entry has no registration")?;
                if parks
                    .insert(registration.scope, *park)
                    .is_some_and(|old| old != *park)
                {
                    return Err("one cleanup scope must reuse one fault park");
                }
                entered.insert(*defer);
                Some(registration)
            }
            None => None,
        };
        let mut region = Region::default();
        let mut used = BTreeSet::new();
        let mut pending = vec![body.target];
        let mut finished = false;
        let mut diverged = false;
        let mut operations = 0_usize;
        while let Some(id) = pending.pop() {
            if !region.blocks.insert(id) {
                continue;
            }
            let block = blocks
                .get(&id)
                .ok_or("defer body targets an unknown block")?;
            for arg in &block.args {
                region.values.insert(arg.value);
            }
            for op in block.operations() {
                operations += 1;
                if let SemOpKind::AllocPlace { place } = op.kind {
                    region.locals.insert(place);
                }
                op.kind.visit_places(|place| {
                    used.insert(place);
                });
                region.values.extend(op.results.iter().map(|v| v.id));
            }
            if let SemTerminator::Call { unwind, .. } = &block.terminator {
                if !matches!(unwind, crate::CallUnwind::Cleanup(edge) if crate::verify::defer_drain_suffix(edge.target, blocks, &mut BTreeSet::new()))
                {
                    return Err("defer call failure must leave through bounded cleanup");
                }
            }
            block.terminator.visit_results(|value| {
                region.values.insert(value.id);
            });
            match &block.terminator {
                // Compiler-made bodies never nest in one another, so the
                // first finish without an action is this body's.
                SemTerminator::FinishDefer {
                    defer: done,
                    park: finished_park,
                    ..
                } if done == defer => {
                    if finished_park != park {
                        return Err("defer finish uses the wrong fault park");
                    }
                    finished = true;
                }
                // Divergence is not escape: a body that calls a `Never`-typed
                // function never returns control, so it owes no finish.
                SemTerminator::Unreachable => diverged = true,
                SemTerminator::Return { .. }
                | SemTerminator::ResumeUnwind { .. }
                | SemTerminator::Trap { .. } => {
                    return Err("defer body escapes without its matching finish");
                }
                _ => block
                    .terminator
                    .visit_successors(|edge| pending.push(edge.target)),
            }
        }
        if !finished && !diverged {
            return Err("defer body has no matching finish");
        }
        // A body-local aggregate's field places are local too. The origin
        // chain, rather than spelling or a second owner graph, identifies it.
        let local_place = |mut place: PlaceId| {
            let mut seen = BTreeSet::new();
            while seen.insert(place) {
                if region.locals.contains(&place) {
                    return true;
                }
                match crate::projection::declaration(&function.places, place).map(|p| &p.origin) {
                    Some(crate::PlaceOrigin::Aggregate {
                        base: crate::PlaceBase::Place(parent),
                        ..
                    }) => place = *parent,
                    Some(crate::PlaceOrigin::Aggregate {
                        base: crate::PlaceBase::Value(value),
                        ..
                    }) => return region.values.contains(value),
                    _ => return false,
                }
            }
            false
        };
        used.retain(|place| !local_place(*place));
        // An entry that runs nothing is a failure-only body skipped on a
        // drain where no fault can be pending; the other entries name the
        // dependencies.
        if registration
            .is_some_and(|registration| used != registration.dependencies && operations != 0)
        {
            return Err("defer dependencies do not equal the body's free places");
        }
        for &member in &region.blocks {
            plan.entries.entry(member).or_default().push(block.id);
        }
        plan.regions.insert(block.id, region);
    }
    if entered.len() != plan.registrations.len() {
        return Err("registered defer has no body entry");
    }
    Ok(plan)
}

/// The phase carried by the existing availability flow. It contains only
/// action identities and optional parked fault/exit states, never value owners.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub(crate) struct Schedule {
    pub pending: Vec<DeferId>,
    pub active: Vec<Frame>,
    pub invalid_join: bool,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct Frame {
    /// The source action this body runs, with its cleanup scope; none for a
    /// compiler-made body, which pops no pending action.
    pub defer: Option<DeferId>,
    pub scope: Option<DeferScopeId>,
    pub park: FaultParkId,
    pub entry: BlockId,
    pub pending_base: usize,
    pub fault: u8,
    pub exit: u8,
}

impl Schedule {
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
                a.fault |= b.fault;
                a.exit |= b.exit;
            }
        } else {
            self.invalid_join = true;
        }
        self.invalid_join |= other.invalid_join;
        *self != before
    }

    pub fn register(&mut self, defer: DeferId, scope: DeferScopeId) -> Result<(), &'static str> {
        if self.pending.contains(&defer) || self.active.iter().any(|f| f.defer == Some(defer)) {
            return Err("defer registration is already pending or active");
        }
        if self.active.iter().any(|f| f.scope == Some(scope)) {
            return Err("defer registration must use a nested scope while a body is active");
        }
        self.pending.push(defer);
        Ok(())
    }

    pub fn enter(&mut self, frame: Frame) -> Result<(), &'static str> {
        if self.active.iter().any(|f| f.park == frame.park) {
            return Err("defer entry would overwrite a live fault park");
        }
        if frame.defer.is_some() {
            if self.pending.last() != frame.defer.as_ref() {
                return Err("defer entry must consume the pending top action");
            }
            if self
                .active
                .last()
                .is_some_and(|f| self.pending.len() <= f.pending_base)
            {
                return Err("defer body cannot enter an older action before finishing");
            }
            self.pending.pop();
        }
        self.active.push(frame);
        Ok(())
    }

    pub fn finish(
        &mut self,
        defer: Option<DeferId>,
        park: FaultParkId,
    ) -> Result<Frame, &'static str> {
        let frame = self
            .active
            .last()
            .ok_or("defer finish has no active body")?;
        if (frame.defer, frame.park) != (defer, park) {
            return Err("defer finish does not match the active body and park");
        }
        if self.pending.len() != frame.pending_base {
            return Err("defer finish leaves nested actions pending");
        }
        Ok(self.active.pop().expect("active frame checked"))
    }
}

pub(crate) struct Suspension {
    pub block: BlockId,
    pub provenance: crate::Provenance,
    pub reason: &'static str,
}

pub(crate) fn has_actions(function: &SemFunction) -> bool {
    function.blocks.iter().any(|block| {
        matches!(
            block.terminator,
            SemTerminator::EnterDefer { defer: Some(_), .. }
        )
    })
}

/// Check each reachable step of an authored deferred action. Its automatic
/// scope drain can release the action's locals. A call executed by the action
/// must be synchronous through its own ordinary cleanup.
pub(crate) fn suspensions(
    module: &crate::SemModule,
    function: &SemFunction,
    checked: &BTreeMap<CallableId, CheckedFunction>,
) -> Vec<Suspension> {
    if !has_actions(function) {
        return Vec::new();
    }
    let (Ok(plan), Some(facts)) = (plan(function), checked.get(&function.callable)) else {
        return Vec::new();
    };
    let body_blocks: BTreeSet<_> = plan
        .regions
        .iter()
        .filter(|(entry, _)| {
            function.blocks.get(entry.0 as usize).is_some_and(|block| {
                matches!(
                    block.terminator,
                    SemTerminator::EnterDefer { defer: Some(_), .. }
                )
            })
        })
        .flat_map(|(_, region)| region.blocks.iter().copied())
        .collect();
    let types = function.value_types();
    let functions = module.function_index();
    let mut effects = BTreeMap::new();
    let lifetimes = facts.place_lifetimes();
    let releases = ReleaseInputs::new(function, lifetimes);
    let mut refusals = Vec::new();
    for block in function
        .blocks
        .iter()
        .filter(|block| body_blocks.contains(&block.id) && lifetimes.is_reachable(block.id))
    {
        let mut callees = Vec::new();
        if let Some(reason) = deferred_callees(
            module,
            function.callable,
            &block.terminator,
            &types,
            &mut callees,
        )
        .err()
        .or_else(|| suspension_through_calls(module, checked, &functions, &mut effects, callees))
        {
            refusals.push(Suspension {
                block: block.id,
                provenance: block.terminator_provenance.clone(),
                reason,
            });
        }
        for op in block.operations() {
            if !matches!(
                op.kind,
                SemOpKind::StoreAssign { .. }
                    | SemOpKind::DestroyValue { .. }
                    | SemOpKind::Abandon { .. }
                    | SemOpKind::EndLifetime { .. }
            ) || lifetimes.cleanup(op.id) == Some(crate::CleanupMode::Trap)
            {
                continue;
            }
            let mut callees = Vec::new();
            if releases.callees(module, &types, op, true, &mut callees)
                || suspension_through_calls(module, checked, &functions, &mut effects, callees)
                    .is_some()
            {
                refusals.push(Suspension {
                    block: block.id,
                    provenance: op.provenance.clone(),
                    reason: "release may suspend",
                });
            }
        }
    }
    refusals
}

pub(crate) fn source_refusals(
    module: &crate::SemModule,
    debug: &crate::SemDebugFacts,
    checked: &BTreeMap<CallableId, CheckedFunction>,
) -> Vec<(CallableId, crate::SirSourceRefusal)> {
    let mut refusals = Vec::new();
    for function in &module.functions {
        let mut spans = BTreeSet::new();
        for suspension in suspensions(module, function, checked) {
            let block = &function.blocks[suspension.block.0 as usize];
            let source_span = |provenance: &crate::Provenance, allow_scope_exit: bool| {
                let site = match provenance {
                    crate::Provenance::Site(site) | crate::Provenance::Pattern(site) => *site,
                    crate::Provenance::Derived(sites) => *sites.first()?,
                    crate::Provenance::Synthesized => return None,
                };
                if !allow_scope_exit && debug.scope_exit_sites.contains_key(&site) {
                    return None;
                }
                debug
                    .coverage_sites
                    .get(&site)
                    .map(|source| source.span.clone())
            };
            let span = source_span(&suspension.provenance, false)
                .or_else(|| source_span(&block.terminator_provenance, false))
                .or_else(|| source_span(&suspension.provenance, true))
                .or_else(|| source_span(&block.terminator_provenance, true))
                .unwrap_or_else(|| function.span.clone());
            if spans.insert((span.start, span.end)) {
                refusals.push((
                    function.callable,
                    crate::SirSourceRefusal {
                        help: Vec::new(),
                        kind: crate::SirOwnershipError::DeferredSuspend,
                        message: format!("a deferred body cannot suspend: {}", suspension.reason),
                        span: Some(span),
                        step: None,
                        source: function.source_origin.clone(),
                    },
                ));
            }
        }
    }
    refusals
}

type LocalEffect = Result<Vec<CallableId>, &'static str>;

/// Follow the concrete call graph, visiting recursive bodies only once for
/// each deferred step. Cache only direct effects, so cycles cannot turn a
/// partially examined body into a proof of synchrony.
fn suspension_through_calls(
    module: &crate::SemModule,
    checked: &BTreeMap<CallableId, CheckedFunction>,
    functions: &crate::SemFunctionIndex<'_>,
    effects: &mut BTreeMap<CallableId, LocalEffect>,
    mut callees: Vec<CallableId>,
) -> Option<&'static str> {
    let mut seen = BTreeSet::new();
    while let Some(callee) = callees.pop() {
        if !seen.insert(callee) {
            continue;
        }
        match effects.entry(callee).or_insert_with(|| {
            let body = functions
                .function(callee)
                .ok_or("defer call has no proven non-suspending body")?;
            let facts = checked
                .get(&callee)
                .ok_or("defer call has no checked lifetime facts")?;
            body_effect(module, body, facts.place_lifetimes())
        }) {
            Ok(calls) => callees.extend(calls.iter().copied()),
            Err(reason) => return Some(reason),
        }
    }
    None
}

fn body_effect(
    module: &crate::SemModule,
    function: &SemFunction,
    lifetimes: &PlaceLifetimes,
) -> LocalEffect {
    let types = function.value_types();
    let releases = ReleaseInputs::new(function, lifetimes);
    let mut callees = Vec::new();
    let mut pending = vec![function.entry];
    let mut visited = BTreeSet::new();
    while let Some(id) = pending.pop() {
        if !lifetimes.is_reachable(id) || !visited.insert(id) {
            continue;
        }
        let block = function
            .blocks
            .get(id.0 as usize)
            .ok_or("defer call has no reachable block")?;
        for op in block.operations() {
            // Fault drains run when an operation fails, including allocation
            // before a transfer commits. Reclaiming those values belongs to
            // fault propagation, just as a defer's own scope drain does.
            if lifetimes.cleanup(op.id) != Some(crate::CleanupMode::Trap)
                && releases.callees(module, &types, op, false, &mut callees)
            {
                return Err("a called body releases a value whose cleanup may suspend");
            }
        }
        // Structural polls are suppressed throughout a deferred invocation.
        if let SemTerminator::Safepoint { resume, .. } = &block.terminator {
            pending.push(resume.target);
        } else {
            deferred_callees(
                module,
                function.callable,
                &block.terminator,
                &types,
                &mut callees,
            )?;
            block
                .terminator
                .visit_successors(|edge| pending.push(edge.target));
        }
    }
    Ok(callees)
}

/// Values reaching a local erased owner on the verified lifetime paths.
/// Stores replace the set. Only control-flow joins union alternative stores.
#[derive(Clone, Default)]
pub(super) struct LocalReleaseInputs(BTreeMap<PlaceId, BTreeSet<ValueId>>);

impl LocalReleaseInputs {
    pub(super) fn tracks(ty: &hew_types::ResolvedTy) -> bool {
        use hew_types::ResolvedTy;
        ty.generator_parts().is_some()
            || matches!(
                ty,
                ResolvedTy::Function { .. }
                    | ResolvedTy::Closure { .. }
                    | ResolvedTy::GenericCallable { .. }
                    | ResolvedTy::TraitObject { .. }
            )
    }

    pub(super) fn join(&mut self, other: &Self) -> bool {
        let mut changed = false;
        for (place, inputs) in &other.0 {
            let stored = self.0.entry(*place).or_default();
            let before = stored.len();
            stored.extend(inputs);
            changed |= stored.len() != before;
        }
        changed
    }

    pub(super) fn operation(
        &mut self,
        op: &SemOp,
        tracked: &BTreeSet<PlaceId>,
        at_use: &mut BTreeMap<OpId, BTreeSet<ValueId>>,
    ) {
        let (SemOpKind::StoreInit { place, .. }
        | SemOpKind::StoreAssign { place, .. }
        | SemOpKind::EndLifetime { place }
        | SemOpKind::LoadBorrow { place }
        | SemOpKind::LoadCopy { place }
        | SemOpKind::LoadTake { place }) = op.kind
        else {
            return;
        };
        if !tracked.contains(&place) {
            return;
        }
        if !matches!(op.kind, SemOpKind::StoreInit { .. }) {
            // A replacement releases exactly the contents before its store.
            if let Some(inputs) = self.0.get(&place) {
                at_use.entry(op.id).or_default().extend(inputs);
            }
        }
        match &op.kind {
            SemOpKind::StoreInit { value, .. } | SemOpKind::StoreAssign { value, .. } => {
                self.0.insert(place, BTreeSet::from([value.value]));
            }
            SemOpKind::EndLifetime { .. } | SemOpKind::LoadTake { .. } => {
                self.0.remove(&place);
            }
            _ => {}
        }
    }
}

/// Inputs preserved by an SSA transfer or stored in a freshly constructed
/// environment. An erased callable still drops its actual captures when those
/// inputs are known. An open origin uses the type's release contract.
struct ReleaseInputs<'a> {
    function: &'a SemFunction,
    lifetimes: &'a PlaceLifetimes,
    values: BTreeMap<ValueId, Vec<ValueId>>,
}

impl<'a> ReleaseInputs<'a> {
    fn new(function: &'a SemFunction, lifetimes: &'a PlaceLifetimes) -> Self {
        let mut values = BTreeMap::<_, Vec<_>>::new();
        for block in function
            .blocks
            .iter()
            .filter(|block| lifetimes.is_reachable(block.id))
        {
            for op in block.operations() {
                let [result] = op.results.as_slice() else {
                    continue;
                };
                let inputs = match &op.kind {
                    SemOpKind::FunctionMake { .. } => Vec::new(),
                    SemOpKind::ClosureMake { fields, .. } => {
                        fields.iter().map(|field| field.value).collect()
                    }
                    SemOpKind::GeneratorCoerce { source }
                    | SemOpKind::CallableCoerce { source, .. }
                    | SemOpKind::CopyValue { source }
                    | SemOpKind::DynClone { source }
                    | SemOpKind::Move { source }
                    | SemOpKind::BeginBorrow { owner: source }
                    | SemOpKind::DynMake { value: source, .. } => vec![source.value],
                    SemOpKind::LoadBorrow { .. }
                    | SemOpKind::LoadCopy { .. }
                    | SemOpKind::LoadTake { .. } => {
                        let Some(inputs) = lifetimes.local_release_inputs(op.id) else {
                            continue;
                        };
                        inputs.iter().copied().collect()
                    }
                    _ => continue,
                };
                values.entry(result.id).or_default().extend(inputs);
            }
            block.terminator.visit_successors(|edge| {
                if let Some(target) = function.blocks.get(edge.target.0 as usize) {
                    for (arg, source) in target.args.iter().zip(&edge.args) {
                        values.entry(arg.value).or_default().push(source.value);
                    }
                }
            });
        }
        Self {
            function,
            lifetimes,
            values,
        }
    }

    fn callees(
        &self,
        module: &crate::SemModule,
        types: &BTreeMap<ValueId, &hew_types::ResolvedTy>,
        operation: &crate::SemOp,
        action: bool,
        callees: &mut Vec<CallableId>,
    ) -> bool {
        use hew_types::ResolvedTy;
        let mut visit = |ty: &ResolvedTy, disposition| {
            let (intrinsic, dependencies) =
                crate::semantic_release_dependencies(module, ty, disposition);
            callees.extend(dependencies);
            intrinsic
        };
        self.lifetimes
            .visit_released_types(self.function, types, operation, |ty, release| {
                // Ordinary local drains belong to the action's cleanup. A
                // generator drain also enters the producer's continuation.
                if action
                    && matches!(operation.kind, SemOpKind::EndLifetime { .. })
                    && ty.generator_parts().is_none()
                {
                    return false;
                }
                // These runtime owners close admission and run their terminal
                // drain as part of the action's cleanup, just like its scope
                // drain. A callee that drops one still has a release effect.
                if action
                    && matches!(
                        operation.kind,
                        SemOpKind::DestroyValue { .. } | SemOpKind::Abandon { .. }
                    )
                    && matches!(
                        module.resources.get(ty),
                        Some(crate::ResourceRelease::Stream | crate::ResourceRelease::Sink)
                    )
                {
                    return false;
                }
                if !LocalReleaseInputs::tracks(ty) {
                    return visit(ty, release);
                }
                let mut pending = if let SemOpKind::DestroyValue { value }
                | SemOpKind::Abandon { value } = &operation.kind
                {
                    vec![value.value]
                } else if let Some(inputs) = self.lifetimes.local_release_inputs(operation.id) {
                    inputs.iter().copied().collect()
                } else {
                    return visit(ty, release);
                };
                let mut seen = BTreeSet::new();
                let mut intrinsic = false;
                while let Some(value) = pending.pop() {
                    if seen.insert(value) {
                        if types
                            .get(&value)
                            .is_some_and(|ty| ty.generator_parts().is_some())
                            && module
                                .nonwaiting_generators
                                .contains(&(self.function.callable, value))
                        {
                            continue;
                        }
                        if let Some(inputs) = self.values.get(&value) {
                            pending.extend(inputs);
                        } else {
                            intrinsic |= types
                                .get(&value)
                                .is_none_or(|ty| visit(ty, crate::ReleaseDisposition::Whole));
                        }
                    }
                }
                intrinsic
            })
    }
}

fn deferred_callees(
    module: &crate::SemModule,
    caller: CallableId,
    term: &SemTerminator,
    types: &BTreeMap<ValueId, &hew_types::ResolvedTy>,
    callees: &mut Vec<crate::CallableId>,
) -> Result<(), &'static str> {
    let capability_callees = |callees: &mut Vec<_>, ty, capability| -> Result<(), &'static str> {
        callees.extend(
            crate::value_capability_callees(module, ty, capability)
                .map_err(|_| "defer value call has no proven selected capability")?,
        );
        Ok(())
    };
    match term {
        SemTerminator::Call { id, callee, .. } => {
            if !module
                .nonwaiting_applications
                .contains(&(caller, *id, *callee))
            {
                callees.push(*callee);
            }
        }
        SemTerminator::ValueCall { ty, capability, .. } => {
            capability_callees(callees, ty, *capability)?;
        }
        SemTerminator::DynCall {
            method,
            effect,
            signature,
            ..
        } => {
            if *effect == hew_types::check::SlotEffect::Suspends {
                return Err("the dynamic method is declared fn[suspends]");
            }
            // The checker proves a plain slot at erasure and constrains
            // callback arguments at dispatch. The body alone loses that fact.
            if !signature.has_transparent_callback() {
                for slot in module.vtables.iter().flat_map(|table| &table.slots) {
                    if slot.method == *method {
                        callees.push(slot.callee);
                    }
                }
            }
        }
        SemTerminator::IndirectCall {
            targets, callee, ..
        } => {
            let ty = types
                .get(&callee.operand.value)
                .ok_or("defer indirect call has no typed receiver")?;
            callees.extend(targets.deferred_callees(ty)?);
        }
        SemTerminator::Suspend {
            kind:
                crate::SuspendKind::StreamNext { park: false }
                | crate::SuspendKind::GeneratorNext { may_wait: false },
            ..
        } => {}
        SemTerminator::Suspend {
            kind: crate::SuspendKind::StreamSend { park: false },
            inputs,
            ..
        } => {
            let element = inputs
                .get(1)
                .and_then(|input| types.get(&input.operand.value))
                .ok_or("defer send has no element type")?;
            let (unbounded, cleanup) = crate::semantic_release_dependencies(
                module,
                element,
                crate::ReleaseDisposition::Whole,
            );
            if unbounded {
                return Err("defer send has unproven element release effects");
            }
            callees.extend(cleanup);
        }
        SemTerminator::Suspend { .. } => {
            return Err("defer call has unproven or suspending effects")
        }
        SemTerminator::Safepoint { .. } => return Err("a deferred body cannot park"),
        SemTerminator::ActorCall { operation, .. } => match operation {
            crate::ActorOperation::Submit { .. } if operation.may_suspend() => {
                return Err("waiting for mailbox capacity may suspend")
            }
            crate::ActorOperation::LocalObservation { .. } if operation.may_suspend() => {
                return Err("linking or monitoring a remote actor waits for its acknowledgement")
            }
            _ if operation.may_suspend() => return Err("the actor operation may suspend"),
            crate::ActorOperation::Spawn(id) => {
                let actor = module
                    .actors
                    .get(id.0 as usize)
                    .ok_or("defer spawn lacks its actor")?;
                callees.extend(actor.init.iter().chain(&actor.start).copied());
            }
            _ => {}
        },
        SemTerminator::RtCall { family, args, .. } => {
            runtime_callees(module, *family, args, types, callees)?;
        }
        _ => {}
    }
    Ok(())
}

fn runtime_callees(
    module: &crate::SemModule,
    family: hew_types::RuntimeCallFamily,
    args: &[crate::BoundaryOperand],
    types: &BTreeMap<ValueId, &hew_types::ResolvedTy>,
    callees: &mut Vec<CallableId>,
) -> Result<(), &'static str> {
    let contract = family
        .semantic_contract()
        .ok_or("defer call has unproven or suspending effects")?;
    if family.is_async_suspending().is_some() {
        return Err("defer call has unproven or suspending effects");
    }
    if family.releases_receiver_contents() {
        let ty = args
            .first()
            .and_then(|arg| types.get(&arg.operand.value))
            .ok_or("defer release has no typed receiver")?;
        let (intrinsic, cleanup) =
            crate::semantic_release_dependencies(module, ty, crate::ReleaseDisposition::Whole);
        if intrinsic {
            return Err("release may suspend");
        }
        callees.extend(cleanup);
    }
    if contract
        .failures
        .contains(&hew_types::RuntimeLogicalFailure::CallbackFault)
    {
        let capabilities = family.value_callback_capabilities();
        let Some((_, [element, ..])) = args
            .first()
            .and_then(|arg| types.get(&arg.operand.value))
            .and_then(|ty| hew_types::runtime_call::collection_type_arguments(ty))
        else {
            return Err("defer call has unproven or suspending effects");
        };
        if capabilities.is_empty() {
            return Err("defer call has unproven or suspending effects");
        }
        for capability in capabilities {
            callees.extend(
                crate::value_capability_callees(module, element, *capability)
                    .map_err(|_| "defer value call has no proven selected capability")?,
            );
        }
    }
    if family == hew_types::RuntimeCallFamily::StructuralFormat {
        let ty = args
            .first()
            .and_then(|arg| types.get(&arg.operand.value))
            .ok_or("defer formatting has no typed operand")?;
        callees.extend(module.structural_format_callees(ty)?);
    }
    Ok(())
}
