//! Resumable callable ABI selection from explicit typed control flow.

use super::{CallableId, PhysicalError, PhysicalModule, PhysicalTerminator};
use hew_sir::ReleaseDisposition;
use std::collections::{BTreeMap, BTreeSet};

pub(super) fn verify_task_scopes(function: &super::PhysicalFunction) -> Result<(), PhysicalError> {
    use super::{PhysicalOp, TaskScopeId};
    let mut declared = BTreeSet::new();
    for op in function
        .blocks
        .iter()
        .flat_map(super::types::PhysicalBlock::operations)
    {
        if let PhysicalOp::TaskScopeEnter { scope, .. } = op {
            if !declared.insert(*scope) {
                return Err(PhysicalError::new(
                    "physical task scope has duplicate storage declarations",
                ));
            }
        }
    }
    let blocks: BTreeMap<_, _> = function
        .blocks
        .iter()
        .map(|block| (block.id, block))
        .collect();
    let mut states = BTreeMap::new();
    states.insert(function.entry, Vec::<(TaskScopeId, bool)>::new());
    let mut pending = vec![function.entry];
    while let Some(id) = pending.pop() {
        let Some(block) = blocks.get(&id) else {
            continue;
        };
        let mut stack = states[&id].clone();
        for op in block.operations() {
            match op {
                PhysicalOp::TaskScopeEnter { scope, parent, .. } => {
                    if stack.last().map(|(scope, _)| scope) != parent.as_ref()
                        || stack.iter().any(|(active, _)| active == scope)
                    {
                        return Err(PhysicalError::new(
                            "physical task scope has inconsistent cancellation ancestry",
                        ));
                    }
                    stack.push((*scope, false));
                }
                PhysicalOp::TaskSpawn { scope, .. } if !stack.contains(&(*scope, false)) => {
                    return Err(PhysicalError::new(
                        "physical task spawn has no active lexical scope",
                    ));
                }
                PhysicalOp::TaskInvoke { scope, .. } if stack.last() != Some(&(*scope, false)) => {
                    return Err(PhysicalError::new(
                        "physical task spawn has no active lexical scope",
                    ));
                }
                PhysicalOp::TaskScopeClose { scope } => {
                    let drained = stack.pop();
                    if drained != Some((*scope, true)) {
                        return Err(PhysicalError::new(
                            "physical task scope closes before drain",
                        ));
                    }
                }
                _ => {}
            }
        }
        if let PhysicalTerminator::TaskScopeJoin { scope, .. } = block.terminator {
            if stack.last() != Some(&(scope, false)) {
                return Err(PhysicalError::new(
                    "physical task join lacks its active lexical scope",
                ));
            }
            stack.last_mut().unwrap().1 = true;
        }
        let edges = super::defer::edges(&block.terminator);
        // Ownership lowering keeps impossible fault-dispatch successors as
        // Unreachable blocks. They are not executable scope exits; the fault
        // verifier separately rejects abandoning an active fault there.
        if edges.is_empty()
            && !stack.is_empty()
            && !matches!(block.terminator, PhysicalTerminator::Unreachable)
        {
            return Err(PhysicalError::new(format!(
                "physical exit {id:?} ({:?}) leaves task storage live: {stack:?}",
                block.terminator
            )));
        }
        for edge in edges {
            if let Some(previous) = states.get(&edge.target) {
                if previous != &stack {
                    return Err(PhysicalError::new(
                        "physical merge disagrees on task scope lifetime",
                    ));
                }
            } else {
                states.insert(edge.target, stack.clone());
                pending.push(edge.target);
            }
        }
    }
    Ok(())
}

fn close_callers(
    mut resumable: BTreeSet<CallableId>,
    calls: &BTreeMap<CallableId, Vec<CallableId>>,
) -> BTreeSet<CallableId> {
    loop {
        let mut changed = false;
        for (caller, callees) in calls {
            if callees.iter().any(|callee| resumable.contains(callee)) {
                changed |= resumable.insert(*caller);
            }
        }
        if !changed {
            return resumable;
        }
    }
}

fn semantic_value_callees(
    module: &hew_sir::SemModule,
    ty: &hew_types::ResolvedTy,
    capability: hew_types::ValueCapability,
) -> BTreeSet<CallableId> {
    hew_sir::value_capability_callees(module, ty, capability)
        .expect("verified selected value capability")
}

fn actor_release_types<'a>(
    actors: &'a [hew_sir::SemActor],
    operation: &'a hew_sir::ActorOperation,
) -> Vec<&'a hew_types::ResolvedTy> {
    match operation {
        hew_sir::ActorOperation::Spawn(id) => vec![&actors[id.0 as usize].state_ty],
        hew_sir::ActorOperation::Submit { message_ty, .. } => vec![message_ty],
        hew_sir::ActorOperation::TimerSchedule { actor, message, .. } => actors[actor.0 as usize]
            .handlers
            .iter()
            .find(|handler| handler.message_id == *message)
            .map_or_else(Vec::new, |handler| handler.params.iter().collect()),
        _ => Vec::new(),
    }
}

/// What releasing the inputs a boundary consumes needs: whether one always
/// takes a continuation, and the closes the releases call.
fn moved_releases<'a>(
    module: &hew_sir::SemModule,
    types: &BTreeMap<hew_sir::ValueId, &hew_types::ResolvedTy>,
    inputs: impl IntoIterator<Item = &'a hew_sir::BoundaryOperand>,
) -> (bool, BTreeSet<CallableId>) {
    let mut intrinsic = false;
    let mut callees = BTreeSet::new();
    for input in inputs {
        if input.decision == hew_sir::BoundaryDecision::Move {
            let (continuation, dependencies) = hew_sir::release_continuation(
                module,
                types[&input.operand.value],
                ReleaseDisposition::Whole,
            );
            intrinsic |= continuation;
            callees.extend(dependencies);
        }
    }
    (intrinsic, callees)
}

/// What the tasks that a function starts may run. A fork's body is a closure
/// that the function makes, and a `select` starts its calls directly.
fn task_callees(module: &hew_sir::SemModule, function: &hew_sir::SemFunction) -> Vec<CallableId> {
    use hew_sir::{InvocationCallee, SemOpKind};
    let mut callees = Vec::new();
    for operation in function
        .blocks
        .iter()
        .flat_map(hew_sir::SemBlock::operations)
    {
        match &operation.kind {
            SemOpKind::ClosureMake { closure, .. } => {
                let entries = &module.closures[closure.0 as usize].entries;
                callees.extend(entries.iter().map(|entry| entry.body));
            }
            SemOpKind::TaskInvoke { callee, .. } => match callee {
                InvocationCallee::Direct(callee)
                | InvocationCallee::Mutable { target: callee, .. } => callees.push(*callee),
                InvocationCallee::Dyn { method, .. } => callees.extend(
                    module
                        .vtables
                        .iter()
                        .flat_map(|table| &table.slots)
                        .filter(|slot| slot.method == *method)
                        .map(|slot| slot.callee),
                ),
                InvocationCallee::Indirect { .. } => {}
            },
            _ => {}
        }
    }
    callees
}

/// The bodies of the tasks that a function forks, and the functions that its
/// `select`s start.
fn task_starts(module: &hew_sir::SemModule, function: &hew_sir::SemFunction) -> Vec<CallableId> {
    use hew_sir::{InvocationCallee, SemOpKind, SemTerminator};
    let forked: BTreeSet<_> = function
        .blocks
        .iter()
        .flat_map(hew_sir::SemBlock::operations)
        .filter_map(|operation| match &operation.kind {
            SemOpKind::TaskSpawn { callable, .. } => Some(callable.value),
            _ => None,
        })
        .collect();
    let mut starts = Vec::new();
    for block in &function.blocks {
        // Making a closure can fail, so its value reaches the fork as an
        // argument of the next block.
        if let SemTerminator::Materialize {
            operation, normal, ..
        } = &block.terminator
        {
            if let SemOpKind::ClosureMake { closure, .. } = &operation.kind {
                let next = function.blocks.iter().find(|next| next.id == normal.target);
                if next.is_some_and(|next| next.args.iter().any(|it| forked.contains(&it.value))) {
                    let entries = &module.closures[closure.0 as usize].entries;
                    starts.extend(entries.iter().map(|entry| entry.body));
                }
            }
        }
        for operation in block.operations() {
            if let SemOpKind::TaskInvoke {
                callee:
                    InvocationCallee::Direct(callee) | InvocationCallee::Mutable { target: callee, .. },
                ..
            } = &operation.kind
            {
                starts.push(*callee);
            }
        }
    }
    starts
}

/// The functions that code outside the module's calls may run: the entries,
/// the exports to C and every function used as a value.
fn open_to_callers(module: &hew_sir::SemModule) -> BTreeSet<CallableId> {
    let values = module.functions.iter().flat_map(|function| {
        function
            .blocks
            .iter()
            .flat_map(hew_sir::SemBlock::operations)
            .filter_map(|operation| match operation.kind {
                hew_sir::SemOpKind::FunctionMake { callable } => Some(callable),
                _ => None,
            })
    });
    let exports = module
        .callables
        .iter()
        .filter(|callable| module.c_abi.exports.contains_key(&callable.declaration))
        .map(|callable| callable.id);
    values
        .chain(exports)
        .chain(module.entry_callable)
        .chain(module.test_entries.iter().map(|test| test.callable))
        .collect()
}

/// Whether a loop in `function` can go round without waiting. Its values are
/// cheaper to keep on a stack than in a coroutine's frame.
fn computes_in_a_loop(function: &hew_sir::SemFunction, cfg: &hew_sir::CfgIndex) -> bool {
    let waits: BTreeSet<_> = function
        .blocks
        .iter()
        .filter(|block| matches!(block.terminator, hew_sir::SemTerminator::Suspend { .. }))
        .map(|block| block.id)
        .collect();
    let next = |block| {
        cfg.successors_of(block)
            .iter()
            .filter_map(|edge| cfg.edge_target(*edge))
            .filter(|target| !waits.contains(target))
    };
    let blocks = || cfg.rpo().iter().filter(|block| !waits.contains(block));
    // Take away the blocks that nothing left leads to; only loops remain.
    let mut incoming = BTreeMap::<_, usize>::new();
    for target in blocks().flat_map(|block| next(*block)) {
        *incoming.entry(target).or_default() += 1;
    }
    let mut ready: Vec<_> = blocks()
        .filter(|block| !incoming.contains_key(block))
        .copied()
        .collect();
    while let Some(block) = ready.pop() {
        for target in next(block) {
            let count = incoming.get_mut(&target).expect("counted edge");
            *count -= 1;
            if *count == 0 {
                incoming.remove(&target);
                ready.push(target);
            }
        }
    }
    !incoming.is_empty()
}

/// The functions that only tasks reach and never through a loop or recursion,
/// so that each task runs them a fixed number of times. None of `excluded` is
/// one, nor is a function that they call.
fn fixed_per_task(
    starts: BTreeSet<CallableId>,
    excluded: &BTreeSet<CallableId>,
    calls: &BTreeMap<CallableId, Vec<CallableId>>,
    cyclic_bodies: &BTreeSet<CallableId>,
) -> BTreeSet<CallableId> {
    let mut callers = BTreeMap::<_, Vec<_>>::new();
    for (caller, callees) in calls {
        for callee in callees {
            callers.entry(*callee).or_default().push(*caller);
        }
    }
    let mut fixed = BTreeSet::new();
    let mut pending: Vec<_> = starts.into_iter().collect();
    while let Some(callable) = pending.pop() {
        let called_from_fixed = callers.get(&callable).is_none_or(|callers| {
            callers
                .iter()
                .all(|caller| fixed.contains(caller) && !cyclic_bodies.contains(caller))
        });
        if called_from_fixed && !excluded.contains(&callable) && fixed.insert(callable) {
            pending.extend(calls.get(&callable).into_iter().flatten());
        }
    }
    fixed
}

#[expect(
    clippy::too_many_lines,
    reason = "one terminator dispatch closes direct and selected callback dependencies"
)]
pub(super) fn semantic_callables(
    checked: &hew_sir::CheckedModule<'_>,
    stackful_polls: bool,
) -> SemanticCallables {
    let module = checked.module();
    let mut resumable = BTreeSet::new();
    let mut calls = BTreeMap::<_, Vec<_>>::new();
    let mut entry_polls = BTreeSet::new();
    let mut cyclic_bodies = BTreeSet::new();
    let mut stack_waits = BTreeSet::new();
    let mut driven = BTreeSet::new();
    let mut tasks = BTreeMap::new();
    let mut starts = BTreeSet::new();
    let mut on_stack = open_to_callers(module);
    for function in &module.functions {
        starts.extend(task_starts(module, function));
        tasks.insert(function.callable, task_callees(module, function));
        if matches!(
            module.callables[function.callable.0 as usize].instance,
            hew_sir::CallableInstance::ActorConstruction { .. }
        ) {
            resumable.insert(function.callable);
        }
        let types = function.value_types();
        let certificate = checked
            .function(function.callable)
            .expect("verified callable body");
        let lifetimes = certificate.place_lifetimes();
        let cfg = certificate.cfg();
        let order: BTreeMap<_, _> = cfg
            .rpo()
            .iter()
            .enumerate()
            .map(|(i, id)| (*id, i))
            .collect();
        if cfg.rpo().iter().any(|block| {
            cfg.successors_of(*block).iter().any(|edge| {
                cfg.edge_target(*edge)
                    .is_some_and(|target| order[&target] <= order[block])
            })
        }) {
            cyclic_bodies.insert(function.callable);
            if computes_in_a_loop(function, cfg) {
                on_stack.insert(function.callable);
            }
        }
        let reenters_entry = !cfg.predecessors_of(function.entry).is_empty();
        for block in function
            .blocks
            .iter()
            .filter(|block| lifetimes.is_reachable(block.id))
        {
            for operation in block.operations() {
                // A scope's runtime handle lives in the resumable frame even
                // when `exit` leaves its drain unreachable. Where waits park
                // the turn's stack, an ordinary function keeps it instead.
                if !stackful_polls
                    && matches!(operation.kind, hew_sir::SemOpKind::TaskScopeEnter { .. })
                {
                    resumable.insert(function.callable);
                }
                lifetimes.visit_released_types(function, &types, operation, |ty, release| {
                    let (intrinsic, dependencies) =
                        hew_sir::release_continuation(module, ty, release);
                    if intrinsic {
                        resumable.insert(function.callable);
                    }
                    calls
                        .entry(function.callable)
                        .or_default()
                        .extend(dependencies.iter().copied());
                    driven.extend(dependencies);
                    intrinsic
                });
            }
            if let hew_sir::SemTerminator::ActorCall { operation, .. } = &block.terminator {
                if matches!(
                    operation,
                    hew_sir::ActorOperation::SelfHandle(_)
                        | hew_sir::ActorOperation::MailboxLimits
                        | hew_sir::ActorOperation::LocalObservation {
                            kind: hew_sir::LocalObservationKind::Unlink,
                            ..
                        }
                        | hew_sir::ActorOperation::Submit { .. }
                        | hew_sir::ActorOperation::TimerSchedule { .. }
                ) {
                    resumable.insert(function.callable);
                }
                if let hew_sir::ActorOperation::Spawn(actor) = operation {
                    let actor = &module.actors[actor.0 as usize];
                    calls
                        .entry(function.callable)
                        .or_default()
                        .extend(actor.init.iter().chain(&actor.start).copied());
                    if let Some(init) = actor.init {
                        for param in module.callables[init.0 as usize]
                            .signature
                            .params
                            .iter()
                            .skip(1)
                        {
                            let (intrinsic, dependencies) = hew_sir::release_continuation(
                                module,
                                &param.ty,
                                ReleaseDisposition::Whole,
                            );
                            if intrinsic || !dependencies.is_empty() {
                                resumable.insert(function.callable);
                            }
                            calls
                                .entry(function.callable)
                                .or_default()
                                .extend(dependencies.iter().copied());
                            driven.extend(dependencies);
                        }
                    }
                }
                for ty in actor_release_types(&module.actors, operation) {
                    let (intrinsic, dependencies) =
                        hew_sir::release_continuation(module, ty, ReleaseDisposition::Whole);
                    // Actor payload/state cleanup uses the checked continuation
                    // ABI even for a pure close, so a retained fault cannot
                    // unwind through the scheduler's synchronous drop callback.
                    if intrinsic || !dependencies.is_empty() {
                        resumable.insert(function.callable);
                    }
                    calls
                        .entry(function.callable)
                        .or_default()
                        .extend(dependencies.iter().copied());
                    driven.extend(dependencies);
                }
            }
            if let hew_sir::SemTerminator::Suspend {
                kind: hew_sir::SuspendKind::Yield,
                ..
            } = &block.terminator
            {
                driven.insert(function.callable);
            }
            // A refused request releases the arguments it would have sent.
            if let hew_sir::SemTerminator::Suspend {
                kind: hew_sir::SuspendKind::Ask { .. },
                inputs,
                ..
            } = &block.terminator
            {
                let (intrinsic, dependencies) = moved_releases(module, &types, inputs);
                if intrinsic {
                    resumable.insert(function.callable);
                }
                calls
                    .entry(function.callable)
                    .or_default()
                    .extend(dependencies.iter().copied());
                driven.extend(dependencies);
            }
            match &block.terminator {
                hew_sir::SemTerminator::Suspend {
                    kind: hew_sir::SuspendKind::StreamSend { park: false },
                    inputs,
                    ..
                } => {
                    // A non-parking send can still yield while invoking an
                    // encoder. Its operation never waits for sink capacity.
                    resumable.insert(function.callable);
                    let (_, dependencies) = hew_sir::release_continuation(
                        module,
                        types[&inputs[1].operand.value],
                        ReleaseDisposition::Whole,
                    );
                    calls
                        .entry(function.callable)
                        .or_default()
                        .extend(dependencies.iter().copied());
                    driven.extend(dependencies);
                }
                hew_sir::SemTerminator::IndirectCall {
                    targets, callee, ..
                } => {
                    if targets.may_be_unknown || callee.decision == hew_sir::BoundaryDecision::Move
                    {
                        resumable.insert(function.callable);
                    }
                    calls
                        .entry(function.callable)
                        .or_default()
                        .extend(&targets.known);
                }
                hew_sir::SemTerminator::Safepoint { .. }
                    if block.id == function.entry && !reenters_entry =>
                {
                    entry_polls.insert(function.callable);
                }
                // Where a poll parks the turn's stack, it leaves the function
                // ordinary. Recovering a scope's fault only reads the
                // invocation's cancellation, which an ordinary function can.
                hew_sir::SemTerminator::Safepoint { .. }
                | hew_sir::SemTerminator::RecoverFault { .. }
                    if stackful_polls => {}
                // So does a wait, unless a driver that must be able to
                // abandon it runs the function; see `driven` below.
                // A `try_recv` gives way while a generator computes, and holds
                // no element meanwhile.
                hew_sir::SemTerminator::Suspend {
                    kind:
                        hew_sir::SuspendKind::StreamNext { park: false }
                        | hew_sir::SuspendKind::Sleep
                        | hew_sir::SuspendKind::SleepUntil
                        | hew_sir::SuspendKind::Ask { .. }
                        | hew_sir::SuspendKind::NativeIo { .. }
                        | hew_sir::SuspendKind::Offload { .. }
                        | hew_sir::SuspendKind::Await
                        | hew_sir::SuspendKind::Join { .. },
                    ..
                } if stackful_polls => {
                    stack_waits.insert(function.callable);
                }
                // A parking stream receive or send waits on the turn's stack
                // too, unless releasing a refused or abandoned element can
                // itself wait: that release needs the coroutine's frame.
                hew_sir::SemTerminator::Suspend {
                    kind:
                        hew_sir::SuspendKind::StreamNext { park: true }
                        | hew_sir::SuspendKind::StreamSend { park: true },
                    inputs,
                    result,
                    ..
                } if stackful_polls && {
                    let element = match (inputs.get(1), result) {
                        (Some(value), _) => types.get(&value.operand.value).copied(),
                        (None, hew_sir::CallResult::Value(value)) => Some(&value.ty),
                        (None, _) => None,
                    };
                    element.is_some_and(|ty| {
                        let (intrinsic, dependencies) =
                            hew_sir::release_continuation(module, ty, ReleaseDisposition::Whole);
                        !intrinsic && dependencies.is_empty()
                    })
                } =>
                {
                    stack_waits.insert(function.callable);
                }
                hew_sir::SemTerminator::RecoverFault { .. }
                | hew_sir::SemTerminator::Safepoint { .. }
                | hew_sir::SemTerminator::Suspend { .. }
                | hew_sir::SemTerminator::ActorCall {
                    operation:
                        hew_sir::ActorOperation::SupervisorSpawn { .. }
                        | hew_sir::ActorOperation::SupervisorStart { .. }
                        | hew_sir::ActorOperation::RetryStart { .. }
                        | hew_sir::ActorOperation::Submit { .. }
                        | hew_sir::ActorOperation::AwaitStopped(..)
                        | hew_sir::ActorOperation::LocalObservation {
                            kind:
                                hew_sir::LocalObservationKind::Link
                                | hew_sir::LocalObservationKind::LinkUnlinkOnPartition
                                | hew_sir::LocalObservationKind::Monitor,
                            ..
                        }
                        | hew_sir::ActorOperation::AwaitRestarted(_)
                        | hew_sir::ActorOperation::CallStart(_),
                    ..
                } => {
                    resumable.insert(function.callable);
                }
                hew_sir::SemTerminator::RtCall {
                    family: hew_types::RuntimeCallFamily::StructuralFormat,
                    args,
                    ..
                } => {
                    let callees = module
                        .structural_format_callees(types[&args[0].operand.value])
                        .expect("verified structural display plan");
                    driven.extend(callees.iter().copied());
                    calls.entry(function.callable).or_default().extend(callees);
                }
                hew_sir::SemTerminator::ValueCall { ty, capability, .. } => {
                    calls
                        .entry(function.callable)
                        .or_default()
                        .extend(semantic_value_callees(module, ty, *capability));
                }
                hew_sir::SemTerminator::WireCodec { codec, plan, .. } if !codec.is_serialize() => {
                    plan.visit_types(&mut |ty| {
                        let (intrinsic, dependencies) =
                            hew_sir::release_continuation(module, ty, ReleaseDisposition::Whole);
                        if intrinsic {
                            resumable.insert(function.callable);
                        }
                        calls
                            .entry(function.callable)
                            .or_default()
                            .extend(dependencies.iter().copied());
                        driven.extend(dependencies);
                    });
                    plan.visit_decode_capabilities(&mut |ty, capability| {
                        let callees = semantic_value_callees(module, ty, capability);
                        driven.extend(callees.iter().copied());
                        calls.entry(function.callable).or_default().extend(callees);
                    });
                }
                hew_sir::SemTerminator::RtCall { family, args, .. } => {
                    if family.releases_receiver_contents() {
                        let (intrinsic, dependencies) = hew_sir::release_continuation(
                            module,
                            types[&args[0].operand.value],
                            ReleaseDisposition::Whole,
                        );
                        if intrinsic {
                            resumable.insert(function.callable);
                        }
                        calls
                            .entry(function.callable)
                            .or_default()
                            .extend(dependencies.iter().copied());
                        driven.extend(dependencies);
                    }
                    for capability in family.value_callback_capabilities() {
                        let receiver = types[&args[0].operand.value];
                        let (_, arguments) =
                            hew_types::runtime_call::collection_type_arguments(receiver)
                                .expect("verified collection callback receiver");
                        let callees = semantic_value_callees(module, &arguments[0], *capability);
                        driven.extend(callees.iter().copied());
                        calls.entry(function.callable).or_default().extend(callees);
                    }
                }
                hew_sir::SemTerminator::DynCall {
                    method,
                    receiver,
                    args,
                    ..
                } => {
                    // A refused detach releases the inputs that would have
                    // crossed the owning call boundary, including the box.
                    if types[&receiver.operand.value].is_shared_trait_object()
                        && receiver.decision != hew_sir::BoundaryDecision::Borrow
                    {
                        let (intrinsic, dependencies) =
                            moved_releases(module, &types, std::iter::once(receiver).chain(args));
                        if intrinsic {
                            resumable.insert(function.callable);
                        }
                        calls
                            .entry(function.callable)
                            .or_default()
                            .extend(dependencies.iter().copied());
                        driven.extend(dependencies);
                    }
                    calls.entry(function.callable).or_default().extend(
                        module
                            .vtables
                            .iter()
                            .flat_map(|table| &table.slots)
                            .filter(|slot| slot.method == *method)
                            .map(|slot| slot.callee),
                    );
                }
                hew_sir::SemTerminator::Call { callee, .. } => {
                    calls.entry(function.callable).or_default().push(*callee);
                }
                _ => {}
            }
        }
    }
    // A one-shot entry poll need not create a continuation for finite code.
    // Close over the same call and release dependencies used for ABI selection;
    // recursive components never become bounded, and retain their entry polls.
    let bodies: BTreeSet<_> = module.functions.iter().map(|body| body.callable).collect();
    let mut bounded = BTreeSet::new();
    loop {
        let mut changed = false;
        for callable in &bodies {
            if !bounded.contains(callable)
                && !cyclic_bodies.contains(callable)
                && !resumable.contains(callable)
                && calls.get(callable).is_none_or(|callees| {
                    callees.iter().all(|callee| {
                        !resumable.contains(callee)
                            && (!bodies.contains(callee) || bounded.contains(callee))
                    })
                })
            {
                changed |= bounded.insert(*callable);
            }
        }
        if !changed {
            break;
        }
    }
    let polled_entries: BTreeSet<_> = entry_polls.difference(&bounded).copied().collect();
    if stackful_polls {
        // A generator body, a callback the runtime runs and a release the
        // runtime may perform are driven by something that may abandon a
        // step in progress, as a selection does when another arm wins, or
        // that may run them where the turn's stack cannot park. Code those
        // drivers reach keeps resumable waits. So does a task that a generator
        // forks: a generator can move to another actor while its tasks wait,
        // and only a coroutine's frame can move.
        let mut pending: Vec<_> = driven.iter().copied().collect();
        while let Some(callable) = pending.pop() {
            for callee in calls
                .get(&callable)
                .into_iter()
                .chain(tasks.get(&callable))
                .flatten()
            {
                if driven.insert(*callee) {
                    pending.push(*callee);
                }
            }
        }
        // A task that waits in a coroutine keeps a small frame instead of a
        // stack. A call to a coroutine and a loop in one cost more, so this
        // holds only for functions that a task doesn't call in a loop and that
        // don't compute in one.
        driven.extend(fixed_per_task(starts, &on_stack, &calls, &cyclic_bodies));
        resumable.extend(stack_waits.intersection(&driven).copied());
        return SemanticCallables {
            resumable: close_callers(resumable, &calls),
            polled_entries,
        };
    }
    resumable.extend(polled_entries);
    SemanticCallables {
        resumable: close_callers(resumable, &calls),
        polled_entries: BTreeSet::new(),
    }
}

/// The calling convention of each semantic callable.
pub(super) struct SemanticCallables {
    /// Callables compiled as resumable coroutines.
    pub(super) resumable: BTreeSet<CallableId>,
    /// Ordinary callables whose entry polls: those that may recurse without
    /// bound, where polls park the turn's stack.
    pub(super) polled_entries: BTreeSet<CallableId>,
}

impl PhysicalModule {
    /// Whether `operation` releases a value that can hold a chain of values
    /// without a bound.
    #[must_use]
    pub fn releases_chain(
        &self,
        function: &super::PhysicalFunction,
        operation: &super::PhysicalOp,
    ) -> bool {
        super::partial::release_actions(function, operation)
            .any(|action| self.releases.may_chain(action))
    }
}

pub(super) fn operation_suspends(
    module: &PhysicalModule,
    function: &super::PhysicalFunction,
    operation: &super::PhysicalOp,
) -> bool {
    super::partial::release_actions(function, operation)
        .any(|action| module.releases.suspends(action))
        // A scope keeps its handle in the resumable frame, except in an
        // ordinary function whose waits park the turn's stack.
        || (matches!(operation, super::PhysicalOp::TaskScopeEnter { .. })
            && (!module.target.stackful_polls()
                || module.callables[function.callable.0 as usize].is_resumable))
}

#[expect(
    clippy::too_many_lines,
    reason = "one suspension authority for direct and selected callback edges"
)]
pub(super) fn terminator_dependencies(
    module: &PhysicalModule,
    function: &super::PhysicalFunction,
    terminator: &PhysicalTerminator,
    releases: &super::ReleaseEffects,
) -> Result<(bool, Vec<CallableId>), PhysicalError> {
    let mut direct = false;
    let mut callees = Vec::new();
    if let PhysicalTerminator::ActorCall { operation, .. } = terminator {
        if matches!(
            operation,
            hew_sir::ActorOperation::SelfHandle(_)
                | hew_sir::ActorOperation::MailboxLimits
                | hew_sir::ActorOperation::LocalObservation {
                    kind: hew_sir::LocalObservationKind::Unlink,
                    ..
                }
                | hew_sir::ActorOperation::Submit { .. }
                | hew_sir::ActorOperation::TimerSchedule { .. }
        ) {
            direct = true;
        }
        if let hew_sir::ActorOperation::Spawn(actor) = operation {
            let actor = &module.actors[actor.0 as usize];
            callees.extend(actor.init.iter().chain(&actor.start).copied());
            if let Some(init) = actor.init {
                for param in module.callables[init.0 as usize].params.iter().skip(1) {
                    if module
                        .actor_recipes
                        .get(&param.ty)
                        .and_then(|recipe| recipe.destroy)
                        .is_some_and(|action| {
                            releases.suspends(action) || releases.raises_fault(action)
                        })
                    {
                        direct = true;
                    }
                }
            }
        }
        for ty in actor_release_types(&module.actors, operation) {
            if module
                .actor_recipes
                .get(ty)
                .and_then(|recipe| recipe.destroy)
                .is_some_and(|action| releases.suspends(action) || releases.raises_fault(action))
            {
                direct = true;
            }
        }
    }
    if let PhysicalTerminator::ActorAsk { args, .. } = terminator {
        // A refused request releases the arguments it would have sent.
        for argument in args {
            if let super::ArgumentTransfer::Move(source) = argument {
                direct |= module
                    .actor_recipes
                    .get(&super::storage(function, *source)?.ty)
                    .and_then(|recipe| recipe.destroy)
                    .is_some_and(|action| releases.suspends(action));
            }
        }
    }
    match terminator {
        // A poll in an ordinary function parks the turn's stack instead, and
        // scope recovery reads only the invocation's cancellation.
        PhysicalTerminator::Safepoint { .. } | PhysicalTerminator::RecoverFault { .. }
            if module.target.stackful_polls() => {}
        // So does a wait, where the function is ordinary; a resumable body
        // still suspends its frame there.
        PhysicalTerminator::Sleep { .. }
        | PhysicalTerminator::SleepUntil { .. }
        | PhysicalTerminator::ActorAsk { .. }
        | PhysicalTerminator::NativeIo { .. }
        | PhysicalTerminator::Offload { .. }
        | PhysicalTerminator::StreamNext { .. }
        | PhysicalTerminator::StreamSend { park: true, .. }
        | PhysicalTerminator::TaskAwait { .. }
        | PhysicalTerminator::TaskScopeJoin { .. }
            if module.target.stackful_polls()
                && !module.callables[function.callable.0 as usize].is_resumable => {}
        PhysicalTerminator::RecoverFault { .. }
        | PhysicalTerminator::NativeIo { .. }
        | PhysicalTerminator::SemaphoreAcquire { .. }
        | PhysicalTerminator::ServiceAcquire { .. }
        | PhysicalTerminator::Offload { .. }
        | PhysicalTerminator::Safepoint { .. }
        | PhysicalTerminator::Sleep { .. }
        | PhysicalTerminator::SleepUntil { .. }
        | PhysicalTerminator::TaskSelect { .. }
        | PhysicalTerminator::GeneratorYield { .. }
        | PhysicalTerminator::GeneratorNext { .. }
        | PhysicalTerminator::StreamNext { .. }
        | PhysicalTerminator::StreamSend { .. }
        | PhysicalTerminator::TaskAwait { .. }
        | PhysicalTerminator::ActorAsk { .. }
        | PhysicalTerminator::TaskScopeJoin { .. }
        | PhysicalTerminator::ActorCall {
            operation:
                hew_sir::ActorOperation::SupervisorSpawn { .. }
                | hew_sir::ActorOperation::SupervisorStart { .. }
                | hew_sir::ActorOperation::RetryStart { .. }
                | hew_sir::ActorOperation::Submit { .. }
                | hew_sir::ActorOperation::AwaitStopped(..)
                | hew_sir::ActorOperation::LocalObservation {
                    kind:
                        hew_sir::LocalObservationKind::Link
                        | hew_sir::LocalObservationKind::LinkUnlinkOnPartition
                        | hew_sir::LocalObservationKind::Monitor,
                    ..
                }
                | hew_sir::ActorOperation::AwaitRestarted(_)
                | hew_sir::ActorOperation::CallStart(_),
            ..
        } => {
            direct = true;
        }
        PhysicalTerminator::IndirectCall {
            targets, callee, ..
        } => {
            if targets.may_be_unknown || matches!(callee, super::ArgumentTransfer::Move(_)) {
                direct = true;
            }
            callees.extend(&targets.known);
        }
        PhysicalTerminator::RuntimeCall { action, args, .. } => {
            if super::runtime_receiver_release(module, action)?
                .is_some_and(|action| releases.suspends(action))
            {
                direct = true;
            }
            for capability in action.family.value_callback_capabilities() {
                let argument = args.first().ok_or_else(|| {
                    PhysicalError::new("collection callback has no receiver operand")
                })?;
                let source = match *argument {
                    super::ArgumentTransfer::Borrow(source)
                    | super::ArgumentTransfer::BorrowMut(source)
                    | super::ArgumentTransfer::Move(source)
                    | super::ArgumentTransfer::Clone { source, .. } => source,
                };
                let receiver = function.storage.get(source.0 as usize).ok_or_else(|| {
                    PhysicalError::new("collection callback has no receiver storage")
                })?;
                let (_, arguments) = hew_types::runtime_call::collection_type_arguments(
                    &receiver.ty,
                )
                .ok_or_else(|| PhysicalError::new("collection callback has no receiver type"))?;
                callees.extend(super::capability::callees(
                    module,
                    &arguments[0],
                    *capability,
                )?);
            }
            if let super::PhysicalRuntimeCarrier::StructuralFormat(glue) = action.carrier {
                callees.extend(super::structural::display_callees(
                    &module.structural_glue,
                    glue,
                )?);
            }
        }
        PhysicalTerminator::ValueCall { ty, capability, .. } => {
            callees.extend(super::capability::callees(module, ty, *capability)?);
        }
        PhysicalTerminator::WireCodec {
            codec,
            plan,
            recipes,
            ..
        } if !codec.is_serialize() => {
            if recipes.values().any(|recipe| {
                recipe
                    .destroy
                    .is_some_and(|action| releases.suspends(action))
            }) {
                direct = true;
            }
            let mut dependencies = Vec::new();
            plan.visit_decode_capabilities(&mut |ty, capability| {
                dependencies.push(super::capability::callees(module, ty, capability));
            });
            for dependency in dependencies {
                callees.extend(dependency?);
            }
        }
        PhysicalTerminator::DynCall {
            method,
            access,
            receiver,
            args,
            ..
        } => {
            if *access == super::DynAccess::Detach {
                for transfer in std::iter::once(receiver).chain(args) {
                    if let super::ArgumentTransfer::Move(source) = transfer {
                        let ty = &super::storage(function, *source)?.ty;
                        direct |= module.managed_types[ty]
                            .recipe
                            .destroy
                            .is_some_and(|action| releases.suspends(action));
                    }
                }
            }
            callees.extend(
                module
                    .vtables
                    .iter()
                    .flat_map(|table| &table.slots)
                    .filter(|slot| slot.method == *method)
                    .map(|slot| slot.callee),
            );
        }
        PhysicalTerminator::Call { callee, .. } => {
            callees.push(*callee);
        }
        _ => {}
    }
    Ok((direct, callees))
}

/// The bodies `roots` can reach through calls, `roots` among them.
pub(super) fn reached(
    module: &PhysicalModule,
    roots: &BTreeSet<hew_sir::CallableId>,
) -> Result<BTreeSet<hew_sir::CallableId>, PhysicalError> {
    let functions: BTreeMap<_, _> = module
        .functions
        .iter()
        .map(|function| (function.callable, function))
        .collect();
    let mut reached = BTreeSet::new();
    let mut pending: Vec<_> = roots.iter().copied().collect();
    while let Some(callable) = pending.pop() {
        if !reached.insert(callable) {
            continue;
        }
        let Some(function) = functions.get(&callable) else {
            continue;
        };
        for block in &function.blocks {
            let (_, callees) =
                terminator_dependencies(module, function, &block.terminator, &module.releases)?;
            pending.extend(callees);
        }
    }
    Ok(reached)
}

pub(super) fn terminator_suspends(
    module: &PhysicalModule,
    function: &super::PhysicalFunction,
    terminator: &PhysicalTerminator,
) -> Result<bool, PhysicalError> {
    let (direct, callees) =
        terminator_dependencies(module, function, terminator, &module.releases)?;
    Ok(direct
        || callees
            .iter()
            .any(|id| module.callables[id.0 as usize].is_resumable))
}

pub(super) fn verify_callables(module: &PhysicalModule) -> Result<(), PhysicalError> {
    let mut resumable = BTreeSet::new();
    let mut calls = BTreeMap::<_, Vec<_>>::new();
    let releases = &module.releases;
    for function in &module.functions {
        if matches!(
            module.callables[function.callable.0 as usize].instance,
            hew_sir::CallableInstance::ActorConstruction { .. }
        ) {
            resumable.insert(function.callable);
        }
        for block in &function.blocks {
            if block
                .operations()
                .any(|op| operation_suspends(module, function, op))
            {
                resumable.insert(function.callable);
            }
            let (direct, callees) =
                terminator_dependencies(module, function, &block.terminator, releases)?;
            if direct {
                resumable.insert(function.callable);
            }
            calls.entry(function.callable).or_default().extend(callees);
        }
    }
    let expected = close_callers(resumable, &calls);
    let resumable_methods: BTreeSet<_> = module
        .vtables
        .iter()
        .flat_map(|table| &table.slots)
        .filter(|slot| expected.contains(&slot.callee))
        .map(|slot| slot.method)
        .collect();
    for slot in module.vtables.iter().flat_map(|table| &table.slots) {
        if slot.is_resumable != resumable_methods.contains(&slot.method) {
            return Err(PhysicalError::new(
                "vtable slot has an inconsistent resumable ABI",
            ));
        }
    }
    for block in module
        .functions
        .iter()
        .flat_map(|function| &function.blocks)
    {
        if let PhysicalTerminator::DynCall {
            method,
            is_resumable,
            ..
        } = &block.terminator
        {
            if *is_resumable != resumable_methods.contains(method) {
                return Err(PhysicalError::new(
                    "dynamic dispatch has an inconsistent resumable ABI",
                ));
            }
        }
    }
    super::structural::verify_recursion(&module.structural_glue)?;
    for glue in &module.structural_glue {
        let may_suspend = super::structural::display_callees(&module.structural_glue, glue.id)?
            .iter()
            .any(|callee| expected.contains(callee));
        if glue.is_resumable != may_suspend {
            return Err(PhysicalError::new(
                "structural rendering has an inconsistent resumable ABI",
            ));
        }
    }
    for ((ty, capability), selected) in &module.value_capabilities {
        let may_suspend = super::capability::callees(module, ty, *capability)?
            .iter()
            .any(|callee| expected.contains(callee));
        if may_suspend != selected.is_resumable {
            return Err(PhysicalError::new(
                "selected value callback has an inconsistent resumable ABI",
            ));
        }
    }
    for callable in &module.callables {
        if callable.is_authored_close
            != module
                .resources
                .iter()
                .any(|resource| resource.release.close_callable() == Some(callable.id))
        {
            return Err(PhysicalError::new(
                "callable cleanup ancestry differs from its authored close lifecycle",
            ));
        }
        if callable.is_resumable != expected.contains(&callable.id) {
            return Err(PhysicalError::new(format!(
                "callable {} (`{}`) has an inconsistent resumable ABI",
                callable.id.0, callable.symbol
            )));
        }
    }
    Ok(())
}
