//! Conditional generator Send from checked captures and retained SIR ownership.

use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet, VecDeque};

use hew_types::{ResolvedTy, SendFact, TypeInstanceKey};

use crate::{
    BlockId, CallResult, CallableId, CheckedFunction, ClosureId, FunctionSourceOrigin, Operand,
    OwnerRoot, PlaceBase, PlaceDecl, PlaceId, PlaceOrigin, SemCallable, SemClosure, SemFunction,
    SemModule, SemOp, SemOpKind, SemTerminator, SirDiagnostic, SirDiagnosticKind,
    SirOwnershipError, SirSourceRefusal, SourceSite, ValueId,
};

#[derive(Debug, Clone)]
pub(crate) struct GeneratorSendDemand {
    pub(crate) owner: CallableId,
    pub(crate) site: SourceSite,
    pub(crate) values: Vec<ValueId>,
    pub(crate) producers: Vec<hew_types::ty::GeneratorProducer<ResolvedTy>>,
    pub(crate) missing_frame: bool,
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
struct Capability {
    safe: bool,
    generators: BTreeSet<ClosureId>,
    members: Vec<Self>,
}

impl Capability {
    fn known() -> Self {
        Self {
            safe: true,
            ..Self::default()
        }
    }

    fn aggregate(members: Vec<Self>) -> Self {
        Self {
            safe: members.iter().all(|member| member.safe),
            generators: members
                .iter()
                .flat_map(|member| member.generators.iter().copied())
                .collect(),
            members,
        }
    }

    fn join(&mut self, other: &Self) -> bool {
        let mut changed = false;
        let next_safe = self.safe & other.safe;
        if next_safe != self.safe {
            self.safe = next_safe;
            changed = true;
        }
        let prev_gen_len = self.generators.len();
        self.generators.extend(&other.generators);
        if self.generators.len() != prev_gen_len {
            changed = true;
        }
        if self.members.len() == other.members.len() {
            for (left, right) in self.members.iter_mut().zip(&other.members) {
                changed |= left.join(right);
            }
        } else if !self.members.is_empty() {
            self.members.clear();
            changed = true;
        }
        changed
    }

    fn join_all<'a>(items: impl IntoIterator<Item = &'a Self>) -> Self {
        let mut iter = items.into_iter();
        let Some(first) = iter.next() else {
            return Self::known();
        };
        let mut combined = first.clone();
        for item in iter {
            combined.join(item);
        }
        combined
    }

    fn field(&self, index: u32) -> Self {
        self.members
            .get(index as usize)
            .cloned()
            .unwrap_or_else(|| self.clone())
    }
}

type State = BTreeMap<PlaceId, Capability>;

#[derive(Clone, Copy, PartialEq, Eq)]
enum ParamMode {
    AssumeSafe,
    FromType,
}

#[derive(Clone, Default)]
struct FunctionCapabilities {
    outgoing: HashMap<BlockId, State>,
    value_caps: HashMap<ValueId, Capability>,
    return_cap: Capability,
    closure_makes: Vec<(ClosureId, Vec<Capability>)>,
}

fn static_capability(module: &SemModule, ty: &ResolvedTy) -> Capability {
    if module
        .type_facts
        .get(&TypeInstanceKey(ty.clone()))
        .is_some_and(|facts| facts.send == SendFact::Known(true))
    {
        Capability::known()
    } else {
        Capability::default()
    }
}

fn param_capability(module: &SemModule, ty: &ResolvedTy, mode: ParamMode) -> Capability {
    if mode == ParamMode::AssumeSafe {
        return Capability::known();
    }
    if static_capability(module, ty).safe {
        return Capability::known();
    }
    if let ResolvedTy::Generator { producers, .. } = ty {
        let mut generators = BTreeSet::new();
        for closure in &module.closures {
            if matches!(
                &closure.generator_type,
                Some(ResolvedTy::Generator { producers: known, .. })
                if known.iter().any(|producer| producers.contains(producer))
            ) {
                generators.insert(closure.id);
            }
        }
        if !producers.is_empty() && !generators.is_empty() {
            return Capability {
                safe: true,
                generators,
                members: Vec::new(),
            };
        }
    }
    Capability::default()
}

fn refine(module: &SemModule, ty: &ResolvedTy, value: Capability) -> Capability {
    let fact = module
        .type_facts
        .get(&TypeInstanceKey(ty.clone()))
        .map(|facts| facts.send);
    match fact {
        Some(SendFact::Known(true)) => Capability::known(),
        Some(SendFact::DeferredToClosureFacts | SendFact::DeferredToGeneratorFacts) => value,
        _ if matches!(ty.callable_body(), ResolvedTy::Function { .. }) => value,
        _ => Capability {
            members: value.members,
            ..Capability::default()
        },
    }
}

fn closures_for_producers(
    module: &SemModule,
    producers: &[hew_types::ty::GeneratorProducer<ResolvedTy>],
) -> Vec<ClosureId> {
    let mut ids = Vec::new();
    for closure in &module.closures {
        if matches!(
            &closure.generator_type,
            Some(ResolvedTy::Generator { producers: known, .. })
            if known.iter().any(|producer| producers.contains(producer))
        ) {
            ids.push(closure.id);
        }
    }
    ids
}

#[expect(
    clippy::too_many_lines,
    reason = "verify concrete producer contracts and emit deduplicated typed refusals"
)]
pub(crate) fn check_module(
    module: &SemModule,
    checked: &BTreeMap<CallableId, CheckedFunction>,
    demands: &[GeneratorSendDemand],
) -> Vec<SirSourceRefusal> {
    if demands.is_empty() {
        return Vec::new();
    }
    let closures_by_id: HashMap<ClosureId, &SemClosure> = module
        .closures
        .iter()
        .map(|closure| (closure.id, closure))
        .collect();
    let closure_by_body: HashMap<CallableId, ClosureId> = module
        .closures
        .iter()
        .flat_map(|closure| {
            closure
                .entries
                .iter()
                .map(move |entry| (entry.body, closure.id))
        })
        .collect();
    let callables_by_id: HashMap<CallableId, &SemCallable> = module
        .callables
        .iter()
        .map(|callable| (callable.id, callable))
        .collect();
    let functions_by_callable: HashMap<CallableId, &SemFunction> = module
        .functions
        .iter()
        .map(|function| (function.callable, function))
        .collect();

    let forwarding: HashMap<_, _> = module
        .callables
        .iter()
        .filter(|callable| checked.contains_key(&callable.id))
        .filter_map(|callable| {
            forwarded_inputs(module, callable).map(|inputs| (callable.id, inputs))
        })
        .collect();

    let generator_bodies: HashSet<CallableId> = module
        .closures
        .iter()
        .flat_map(|closure| closure.entries.iter().map(|entry| entry.body))
        .collect();
    let demand_owners: HashSet<CallableId> = demands.iter().map(|demand| demand.owner).collect();

    // Compute return summaries for generator-producing functions (both `gen fn`
    // and regular functions constructing/returning generators) so callers
    // propagate captures across helper calls.
    let factory_fns: Vec<&SemFunction> = module
        .functions
        .iter()
        .filter(|function| {
            function.return_ty.contains_generator() && checked.contains_key(&function.callable)
        })
        .collect();
    let mut factory_returns: HashMap<CallableId, Capability> = HashMap::new();
    for _ in 0..=factory_fns.len() {
        let mut changed = false;
        for &function in &factory_fns {
            let analysis = &checked[&function.callable];
            let caps = capability_states(
                module,
                function,
                analysis,
                &closures_by_id,
                &closure_by_body,
                &callables_by_id,
                &forwarding,
                &factory_returns,
                &HashMap::new(),
                ParamMode::AssumeSafe,
                false,
            );
            if factory_returns.get(&function.callable) != Some(&caps.return_cap) {
                factory_returns.insert(function.callable, caps.return_cap);
                changed = true;
            }
        }
        if !changed {
            break;
        }
    }

    // Collect capture field capabilities only from functions with `ClosureMake`.
    let mut closure_capture_caps: HashMap<ClosureId, Vec<Capability>> = HashMap::new();
    for function in &module.functions {
        let Some(analysis) = checked.get(&function.callable) else {
            continue;
        };
        let has_closure_make = function.blocks.iter().any(|block| {
            block
                .operations()
                .any(|op| matches!(op.kind, SemOpKind::ClosureMake { .. }))
        });
        if !has_closure_make {
            continue;
        }
        let is_factory = callables_by_id
            .get(&function.callable)
            .is_some_and(|c| c.signature.return_ty.contains_generator());
        let mode = if generator_bodies.contains(&function.callable) || is_factory {
            ParamMode::AssumeSafe
        } else {
            ParamMode::FromType
        };
        let caps = capability_states(
            module,
            function,
            analysis,
            &closures_by_id,
            &closure_by_body,
            &callables_by_id,
            &forwarding,
            &factory_returns,
            &HashMap::new(),
            mode,
            false,
        );
        for (closure_id, fields) in caps.closure_makes {
            closure_capture_caps
                .entry(closure_id)
                .and_modify(|existing| {
                    for (left, right) in existing.iter_mut().zip(&fields) {
                        left.join(right);
                    }
                })
                .or_insert(fields);
        }
    }

    // Compute per-function `value_caps` and `outgoing` only for demand owners and generator bodies.
    let mut fn_caps: HashMap<CallableId, FunctionCapabilities> = HashMap::new();
    for function in &module.functions {
        let is_generator_body = generator_bodies.contains(&function.callable);
        if !is_generator_body && !demand_owners.contains(&function.callable) {
            continue;
        }
        let Some(analysis) = checked.get(&function.callable) else {
            continue;
        };
        let mode = if is_generator_body {
            ParamMode::AssumeSafe
        } else {
            ParamMode::FromType
        };
        let collect_outgoing =
            is_generator_body && !analysis.place_lifetimes().generator_residency().is_empty();
        let caps = capability_states(
            module,
            function,
            analysis,
            &closures_by_id,
            &closure_by_body,
            &callables_by_id,
            &forwarding,
            &factory_returns,
            &closure_capture_caps,
            mode,
            collect_outgoing,
        );
        fn_caps.insert(function.callable, caps);
    }

    let mut refused: BTreeSet<(Option<ClosureId>, FunctionSourceOrigin, usize, usize)> =
        BTreeSet::new();
    let mut refusals = Vec::new();
    let mut emit_refusal = |closure: Option<ClosureId>, site: &SourceSite, message: String| {
        if refused.insert((closure, site.source.clone(), site.span.start, site.span.end)) {
            refusals.push(SirSourceRefusal {
                kind: SirOwnershipError::InvalidGeneratorSend,
                message,
                span: Some(site.span.clone()),
                step: None,
                source: site.source.clone(),
            });
        }
    };

    let mut pending: VecDeque<(ClosureId, SourceSite)> = VecDeque::new();
    let mut fallback_refusals: Vec<(Vec<ClosureId>, SourceSite)> = Vec::new();
    for demand in demands {
        let site = &demand.site;
        let owner_caps = fn_caps.get(&demand.owner);
        let mut saw_value = false;
        if let Some(caps) = owner_caps {
            for &value_id in &demand.values {
                if let Some(cap) = caps.value_caps.get(&value_id) {
                    saw_value = true;
                    if !cap.safe {
                        if cap.generators.is_empty() {
                            emit_refusal(
                                None,
                                site,
                                "cannot prove generator Send: the producer has no checked concrete frame".into(),
                            );
                        } else {
                            fallback_refusals
                                .push((cap.generators.iter().copied().collect(), site.clone()));
                        }
                    }
                    for &closure_id in &cap.generators {
                        pending.push_back((closure_id, site.clone()));
                    }
                }
            }
        }
        if demand.missing_frame && !saw_value {
            emit_refusal(
                None,
                site,
                "cannot prove generator Send: the producer has no checked concrete frame".into(),
            );
        }
        for closure_id in closures_for_producers(module, &demand.producers) {
            pending.push_back((closure_id, site.clone()));
        }
    }

    let mut verified: BTreeSet<(ClosureId, FunctionSourceOrigin, usize, usize)> = BTreeSet::new();
    while let Some((id, site)) = pending.pop_front() {
        if !verified.insert((id, site.source.clone(), site.span.start, site.span.end)) {
            continue;
        }
        let Some(&producer) = closures_by_id.get(&id) else {
            emit_refusal(
                Some(id),
                &site,
                "generator Send is missing its concrete producer".into(),
            );
            continue;
        };
        if producer.entries.is_empty() {
            emit_refusal(
                Some(id),
                &site,
                "generator Send is missing its checked body".into(),
            );
            continue;
        }
        let Some((yielded, returned)) = producer
            .generator_type
            .as_ref()
            .and_then(ResolvedTy::generator_parts)
        else {
            emit_refusal(
                Some(id),
                &site,
                "generator Send is missing its producer contract".into(),
            );
            continue;
        };
        if let Some(output) = [yielded, returned]
            .into_iter()
            .find(|output| !static_capability(module, output).safe)
        {
            emit_refusal(
                Some(id),
                &site,
                format!(
                    "generator cannot be sent: its output `{}` is not proven Send",
                    output.user_facing()
                ),
            );
            continue;
        }
        if let Some(capture_caps) = closure_capture_caps.get(&id) {
            if let Some((index, _)) = capture_caps.iter().enumerate().find(|(_, cap)| !cap.safe) {
                let ty_name = producer
                    .fields
                    .get(index)
                    .map_or_else(|| "capture".into(), |f| f.ty.user_facing().to_string());
                emit_refusal(
                    Some(id),
                    &site,
                    format!("generator cannot be sent: captured `{ty_name}` is not proven Send"),
                );
                continue;
            }
        }
        'entry_loop: for entry in &producer.entries {
            let Some(&function) = functions_by_callable.get(&entry.body) else {
                emit_refusal(
                    Some(id),
                    &site,
                    "generator Send is missing its checked body".into(),
                );
                break 'entry_loop;
            };
            let Some(analysis) = checked.get(&entry.body) else {
                emit_refusal(
                    Some(id),
                    &site,
                    "generator Send is missing checked lifetime evidence".into(),
                );
                break 'entry_loop;
            };
            let Some(caps) = fn_caps.get(&entry.body) else {
                emit_refusal(
                    Some(id),
                    &site,
                    "generator Send is missing checked lifetime evidence".into(),
                );
                break 'entry_loop;
            };
            let capture_caps = closure_capture_caps.get(&id).map_or(&[][..], Vec::as_slice);
            let places_by_id: HashMap<PlaceId, &PlaceDecl> = function
                .places
                .iter()
                .map(|place| (place.id, place))
                .collect();
            for (block, retained) in analysis.place_lifetimes().generator_residency() {
                let Some(state) = caps.outgoing.get(block) else {
                    emit_refusal(
                        Some(id),
                        &site,
                        "generator Send is missing retained value evidence".into(),
                    );
                    break 'entry_loop;
                };
                for retained in retained {
                    let value = read(
                        &places_by_id,
                        state,
                        &caps.value_caps,
                        capture_caps,
                        *retained,
                    );
                    if !value.safe {
                        let name = match retained {
                            PlaceBase::Place(place) => places_by_id
                                .get(place)
                                .map(|item| item.ty.user_facing().to_string()),
                            PlaceBase::Value(value) => function
                                .value_types()
                                .get(value)
                                .map(|ty| ty.user_facing().to_string()),
                        }
                        .unwrap_or_else(|| "value".into());
                        emit_refusal(
                            Some(id),
                            &site,
                            format!(
                                "generator cannot be sent: retained `{name}` is not proven Send"
                            ),
                        );
                        break 'entry_loop;
                    }
                    pending.extend(
                        value
                            .generators
                            .iter()
                            .map(|nested| (*nested, site.clone())),
                    );
                }
            }
        }
    }
    for (generators, site) in fallback_refusals {
        if !generators.iter().any(|id| {
            refused.contains(&(
                Some(*id),
                site.source.clone(),
                site.span.start,
                site.span.end,
            ))
        }) {
            if let Some(target) = generators.first().copied() {
                let key = (
                    Some(target),
                    site.source.clone(),
                    site.span.start,
                    site.span.end,
                );
                if refused.insert(key) {
                    refusals.push(SirSourceRefusal {
                        kind: SirOwnershipError::InvalidGeneratorSend,
                        message: "generator cannot be sent: its captures are not proven Send"
                            .into(),
                        span: Some(site.span.clone()),
                        step: None,
                        source: site.source.clone(),
                    });
                }
            }
        }
    }
    refusals
}

pub(crate) fn verify(
    module: &SemModule,
    checked: &BTreeMap<CallableId, CheckedFunction>,
) -> Vec<SirDiagnostic> {
    let mut demands = Vec::new();
    for closure in &module.closures {
        let Some(ResolvedTy::Generator { producers, .. }) = &closure.generator_type else {
            continue;
        };
        let owner = closure
            .entries
            .first()
            .map_or(CallableId(0), |entry| entry.body);
        for site in &closure.generator_send_sites {
            demands.push(GeneratorSendDemand {
                owner,
                site: site.clone(),
                values: Vec::new(),
                producers: producers.clone(),
                missing_frame: false,
            });
        }
    }
    check_module(module, checked, &demands)
        .into_iter()
        .map(|refusal| SirDiagnostic {
            function: String::new(),
            callable: None,
            kind: SirDiagnosticKind::InvalidGeneratorSend {
                message: refusal.message,
                site: SourceSite {
                    span: refusal.span.unwrap_or(0..0),
                    source: refusal.source,
                },
            },
        })
        .collect()
}

/// A checked single-binder `T -> T` contract cannot manufacture another T.
/// Every T-valued input remains a possible result. Nested occurrences (such
/// as `fn() -> T`) can introduce new values and deliberately get no summary.
fn forwarded_inputs(module: &SemModule, callable: &crate::SemCallable) -> Option<Vec<usize>> {
    let crate::CallableInstance::Generic(instance) = &callable.instance else {
        return None;
    };
    if callable.kind != crate::SemCallableKind::HewDirect
        || callable.signature.return_ty.generator_parts().is_none()
    {
        return None;
    }
    let template = module.generic_template(&instance.template)?;
    let ResolvedTy::TypeParam { name: parameter } = &template.signature.return_ty else {
        return None;
    };
    if !template.unconstrained_parameters || template.type_params.as_slice() != [*parameter] {
        return None;
    }
    let mut inputs = Vec::new();
    for (index, input) in template.signature.params.iter().enumerate() {
        if input.ty == template.signature.return_ty {
            inputs.push(index);
        } else if input.ty.to_ty().mentions_type_param(*parameter) {
            return None;
        }
    }
    (!inputs.is_empty()).then_some(inputs)
}

fn read(
    places_by_id: &HashMap<PlaceId, &PlaceDecl>,
    state: &State,
    value_caps: &HashMap<ValueId, Capability>,
    capture_caps: &[Capability],
    base: PlaceBase,
) -> Capability {
    match base {
        PlaceBase::Value(id) => value_caps.get(&id).cloned().unwrap_or_default(),
        PlaceBase::Place(id) => {
            if let Some(value) = state.get(&id) {
                return value.clone();
            }
            let Some(place) = places_by_id.get(&id) else {
                return Capability::default();
            };
            match place.origin {
                PlaceOrigin::Capture { field, .. } => capture_caps
                    .get(field as usize)
                    .cloned()
                    .unwrap_or_else(Capability::known),
                PlaceOrigin::Aggregate { base, field, .. } => {
                    read(places_by_id, state, value_caps, capture_caps, base).field(field)
                }
                _ => Capability::default(),
            }
        }
    }
}

fn write_place_leaves(
    analysis: &CheckedFunction,
    state: &mut State,
    actor_state_places: &HashSet<PlaceId>,
    root: OwnerRoot,
    value: &Capability,
) {
    if let Some(leaves) = analysis.place_plan().leaves(root) {
        for leaf in leaves {
            if actor_state_places.contains(leaf) {
                continue;
            }
            let Some(projection) = analysis.place_plan().projection(*leaf) else {
                continue;
            };
            let mut member = value.clone();
            for step in &projection.path {
                member = member.field(step.field);
            }
            state.insert(*leaf, member);
        }
    } else if let OwnerRoot::Local(id) = root {
        // Assignment to a subtree updates its declared leaf partition.
        if let Some(projection) = analysis.place_plan().projection(id) {
            for leaf in &projection.leaves {
                if actor_state_places.contains(leaf) {
                    continue;
                }
                let Some(child) = analysis.place_plan().projection(*leaf) else {
                    continue;
                };
                let mut member = value.clone();
                for step in child.path.iter().skip(projection.path.len()) {
                    member = member.field(step.field);
                }
                state.insert(*leaf, member);
            }
        }
    }
}

fn write_place(
    analysis: &CheckedFunction,
    state: &mut State,
    actor_state_places: &HashSet<PlaceId>,
    id: PlaceId,
    value: &Capability,
) {
    if !actor_state_places.contains(&id) {
        state.insert(id, value.clone());
    }
    write_place_leaves(
        analysis,
        state,
        actor_state_places,
        OwnerRoot::Local(id),
        value,
    );
}

fn write_value(
    analysis: &CheckedFunction,
    state: &mut State,
    value_caps: &mut HashMap<ValueId, Capability>,
    actor_state_places: &HashSet<PlaceId>,
    id: ValueId,
    value: &Capability,
) -> bool {
    let changed = value_caps.get(&id) != Some(value);
    value_caps.insert(id, value.clone());
    write_place_leaves(
        analysis,
        state,
        actor_state_places,
        OwnerRoot::Value(id),
        value,
    );
    changed
}

fn record_value_cap(
    value_caps: &mut HashMap<ValueId, Capability>,
    id: ValueId,
    cap: &Capability,
) -> bool {
    if let Some(existing) = value_caps.get_mut(&id) {
        existing.join(cap)
    } else {
        value_caps.insert(id, cap.clone());
        true
    }
}

fn join_state(previous: &mut State, incoming_state: &State) -> bool {
    let mut changed = false;
    for (&place, cap) in incoming_state {
        if let Some(existing) = previous.get_mut(&place) {
            changed |= existing.join(cap);
        } else {
            previous.insert(place, cap.clone());
            changed = true;
        }
    }
    changed
}

#[expect(
    clippy::too_many_arguments,
    clippy::too_many_lines,
    reason = "single forward dataflow pass computing per-block, per-value, return, and capture capabilities"
)]
fn capability_states(
    module: &SemModule,
    function: &SemFunction,
    analysis: &CheckedFunction,
    closures_by_id: &HashMap<ClosureId, &SemClosure>,
    closure_by_body: &HashMap<CallableId, ClosureId>,
    callables_by_id: &HashMap<CallableId, &SemCallable>,
    forwarding: &HashMap<CallableId, Vec<usize>>,
    factory_returns: &HashMap<CallableId, Capability>,
    closure_capture_caps: &HashMap<ClosureId, Vec<Capability>>,
    param_mode: ParamMode,
    collect_outgoing: bool,
) -> FunctionCapabilities {
    let places_by_id: HashMap<PlaceId, &PlaceDecl> = function
        .places
        .iter()
        .map(|place| (place.id, place))
        .collect();
    let actor_state_places: HashSet<PlaceId> = function
        .places
        .iter()
        .filter(|place| matches!(place.origin, PlaceOrigin::ActorState { .. }))
        .map(|place| place.id)
        .collect();
    let capture_caps = closure_by_body
        .get(&function.callable)
        .and_then(|closure_id| closure_capture_caps.get(closure_id))
        .map_or(&[][..], Vec::as_slice);
    let residency_blocks: HashSet<BlockId> = if collect_outgoing {
        analysis
            .place_lifetimes()
            .generator_residency()
            .keys()
            .copied()
            .collect()
    } else {
        HashSet::new()
    };

    let mut initial = State::new();
    let mut value_caps = HashMap::new();
    for param in &function.params {
        let cap = param_capability(module, &param.ty, param_mode);
        write_value(
            analysis,
            &mut initial,
            &mut value_caps,
            &actor_state_places,
            param.value,
            &cap,
        );
    }
    let blocks: HashMap<_, _> = function
        .blocks
        .iter()
        .map(|block| (block.id, block))
        .collect();
    let mut incoming = HashMap::from([(function.entry, initial)]);
    let mut outgoing = HashMap::new();
    let mut return_caps = Vec::new();
    let mut closure_makes: BTreeMap<ClosureId, Vec<Capability>> = BTreeMap::new();
    let mut value_closures: HashMap<ValueId, ClosureId> = HashMap::new();
    let mut pending = BTreeSet::from([function.entry]);
    while let Some(id) = pending.pop_first() {
        let block = blocks[&id];
        let mut state = incoming[&id].clone();
        for operation in block.operations() {
            if let SemOpKind::ClosureMake { closure, fields } = &operation.kind {
                if let Some(result) = operation.results.first() {
                    value_closures.insert(result.id, *closure);
                }
                let field_caps: Vec<_> = fields
                    .iter()
                    .map(|field| {
                        read(
                            &places_by_id,
                            &state,
                            &value_caps,
                            capture_caps,
                            PlaceBase::Value(field.value),
                        )
                    })
                    .collect();
                closure_makes
                    .entry(*closure)
                    .and_modify(|existing| {
                        for (left, right) in existing.iter_mut().zip(&field_caps) {
                            left.join(right);
                        }
                    })
                    .or_insert(field_caps);
            }
            apply_operation(
                module,
                analysis,
                &places_by_id,
                &actor_state_places,
                closures_by_id,
                capture_caps,
                operation,
                &mut state,
                &mut value_caps,
                &mut value_closures,
                factory_returns,
            );
        }
        if collect_outgoing && residency_blocks.contains(&id) {
            outgoing.insert(id, state.clone());
        }
        let call_result = call_result_capability(
            module,
            &places_by_id,
            &state,
            &value_caps,
            callables_by_id,
            forwarding,
            factory_returns,
            &block.terminator,
        );
        let handled_result = call_result.as_ref().map(|(id, _)| *id);
        if !matches!(block.terminator, SemTerminator::Materialize { .. }) {
            block.terminator.visit_results(|result| {
                if handled_result == Some(result.id) {
                    return;
                }
                let cap = static_capability(module, &result.ty);
                write_value(
                    analysis,
                    &mut state,
                    &mut value_caps,
                    &actor_state_places,
                    result.id,
                    &cap,
                );
            });
        }
        if let Some((result, capability)) = call_result {
            write_value(
                analysis,
                &mut state,
                &mut value_caps,
                &actor_state_places,
                result,
                &capability,
            );
        }
        if let SemTerminator::Return {
            value: Some(operand),
        } = &block.terminator
        {
            return_caps.push(read(
                &places_by_id,
                &state,
                &value_caps,
                &[],
                PlaceBase::Value(operand.operand.value),
            ));
        }
        block.terminator.visit_successors(|edge| {
            if !analysis.place_lifetimes().is_reachable(edge.target) {
                return;
            }
            let target_args = &blocks[&edge.target].args;
            let mut value_changed = false;
            let mut next_places: Option<State> = None;
            if let SemTerminator::Materialize {
                operation, normal, ..
            } = &block.terminator
            {
                if edge.target == normal.target {
                    if let (Some(op_res), Some(target_arg)) =
                        (operation.results.first(), target_args.first())
                    {
                        let value = read(
                            &places_by_id,
                            &state,
                            &value_caps,
                            &[],
                            PlaceBase::Value(op_res.id),
                        );
                        value_changed |=
                            record_value_cap(&mut value_caps, target_arg.value, &value);
                        if analysis
                            .place_plan()
                            .leaves(OwnerRoot::Value(target_arg.value))
                            .is_some()
                        {
                            let next = next_places.get_or_insert_with(|| state.clone());
                            write_place_leaves(
                                analysis,
                                next,
                                &actor_state_places,
                                OwnerRoot::Value(target_arg.value),
                                &value,
                            );
                        }
                        if let Some(&closure_id) = value_closures.get(&op_res.id) {
                            value_closures.insert(target_arg.value, closure_id);
                        }
                    }
                }
            }
            for (source, target) in edge.args.iter().zip(target_args) {
                let value = read(
                    &places_by_id,
                    &state,
                    &value_caps,
                    &[],
                    PlaceBase::Value(source.value),
                );
                value_changed |= record_value_cap(&mut value_caps, target.value, &value);
                if analysis
                    .place_plan()
                    .leaves(OwnerRoot::Value(target.value))
                    .is_some()
                {
                    let next = next_places.get_or_insert_with(|| state.clone());
                    write_place_leaves(
                        analysis,
                        next,
                        &actor_state_places,
                        OwnerRoot::Value(target.value),
                        &value,
                    );
                }
                if let Some(&closure_id) = value_closures.get(&source.value) {
                    value_closures.insert(target.value, closure_id);
                }
                if let Ok(leaves) = analysis.place_plan().transfer(source.value, target.value) {
                    let next = next_places.get_or_insert_with(|| state.clone());
                    for (source, target) in leaves {
                        if !actor_state_places.contains(&target) {
                            next.insert(
                                target,
                                read(
                                    &places_by_id,
                                    &state,
                                    &value_caps,
                                    &[],
                                    PlaceBase::Place(source),
                                ),
                            );
                        }
                    }
                }
            }
            let source_state = next_places.as_ref().unwrap_or(&state);
            let place_changed = match incoming.get_mut(&edge.target) {
                None => {
                    incoming.insert(edge.target, next_places.unwrap_or_else(|| state.clone()));
                    true
                }
                Some(previous) => join_state(previous, source_state),
            };
            if place_changed || value_changed {
                pending.insert(edge.target);
            }
        });
    }
    FunctionCapabilities {
        outgoing,
        value_caps,
        return_cap: Capability::join_all(&return_caps),
        closure_makes: closure_makes.into_iter().collect(),
    }
}

#[expect(
    clippy::too_many_arguments,
    reason = "resolves generator-producing call return capabilities in a single helper"
)]
fn call_result_capability(
    module: &SemModule,
    places_by_id: &HashMap<PlaceId, &PlaceDecl>,
    state: &State,
    value_caps: &HashMap<ValueId, Capability>,
    callables_by_id: &HashMap<CallableId, &SemCallable>,
    forwarding: &HashMap<CallableId, Vec<usize>>,
    factory_returns: &HashMap<CallableId, Capability>,
    terminator: &SemTerminator,
) -> Option<(ValueId, Capability)> {
    let SemTerminator::Call {
        callee,
        args,
        result: CallResult::Value(result),
        ..
    } = terminator
    else {
        return None;
    };
    if let Some(inputs) = forwarding.get(callee) {
        let mut value = Capability::aggregate(
            inputs
                .iter()
                .map(|index| {
                    read(
                        places_by_id,
                        state,
                        value_caps,
                        &[],
                        PlaceBase::Value(args[*index].operand.value),
                    )
                })
                .collect(),
        );
        value.members.clear();
        return Some((result.id, value));
    }
    let target = callables_by_id.get(callee)?;
    let arg_cap = || {
        Capability::aggregate(
            args.iter()
                .map(|argument| {
                    read(
                        places_by_id,
                        state,
                        value_caps,
                        &[],
                        PlaceBase::Value(argument.operand.value),
                    )
                })
                .collect(),
        )
    };
    if let ResolvedTy::Generator { producers, .. } = &result.ty {
        if !producers.is_empty()
            && producers.iter().all(|producer| {
                producer.body == hew_types::ty::EffectBody::Generator(target.declaration)
            })
        {
            let mut value = arg_cap();
            value.members.clear();
            for closure in &module.closures {
                if matches!(
                    &closure.generator_type,
                    Some(ResolvedTy::Generator { producers: known, .. })
                    if known.iter().any(|producer| producers.contains(producer))
                ) {
                    value.generators.insert(closure.id);
                }
            }
            value.safe &= !value.generators.is_empty();
            return Some((result.id, value));
        }
    }
    let summary = factory_returns.get(callee)?;
    let input_cap = arg_cap();
    let mut combined = summary.clone();
    combined.safe &= input_cap.safe;
    combined.generators.extend(input_cap.generators);
    Some((result.id, combined))
}

fn task_spawn_capability(
    closures_by_id: &HashMap<ClosureId, &SemClosure>,
    callable: ValueId,
    mut cap: Capability,
    value_closures: &HashMap<ValueId, ClosureId>,
    factory_returns: &HashMap<CallableId, Capability>,
) -> Capability {
    if let Some(closure_id) = value_closures.get(&callable) {
        if let Some(closure) = closures_by_id.get(closure_id) {
            for entry in &closure.entries {
                if let Some(ret) = factory_returns.get(&entry.body) {
                    cap.safe &= ret.safe;
                    cap.generators.extend(&ret.generators);
                }
            }
        }
    }
    cap.members.clear();
    cap
}

#[expect(
    clippy::too_many_arguments,
    reason = "tracks capture, factory return, and closure-value capabilities in one pass"
)]
fn apply_operation(
    module: &SemModule,
    analysis: &CheckedFunction,
    places_by_id: &HashMap<PlaceId, &PlaceDecl>,
    actor_state_places: &HashSet<PlaceId>,
    closures_by_id: &HashMap<ClosureId, &SemClosure>,
    capture_caps: &[Capability],
    operation: &SemOp,
    state: &mut State,
    value_caps: &mut HashMap<ValueId, Capability>,
    value_closures: &mut HashMap<ValueId, ClosureId>,
    factory_returns: &HashMap<CallableId, Capability>,
) {
    let operand = |source: &Operand| {
        read(
            places_by_id,
            state,
            value_caps,
            capture_caps,
            PlaceBase::Value(source.value),
        )
    };
    if let SemOpKind::Move { source }
    | SemOpKind::CopyValue { source }
    | SemOpKind::CallableCoerce { source, .. } = &operation.kind
    {
        if let (Some(&closure_id), Some(result)) =
            (value_closures.get(&source.value), operation.results.first())
        {
            value_closures.insert(result.id, closure_id);
        }
    }
    let derived = match &operation.kind {
        SemOpKind::FunctionMake { .. } => Capability::known(),
        SemOpKind::Move { source }
        | SemOpKind::CopyValue { source }
        | SemOpKind::Fork { source }
        | SemOpKind::CallableCoerce { source, .. }
        | SemOpKind::GeneratorCoerce { source }
        | SemOpKind::DynMake { value: source, .. }
        | SemOpKind::BeginBorrow { owner: source } => operand(source),
        SemOpKind::TaskSpawn { callable, .. } => task_spawn_capability(
            closures_by_id,
            callable.value,
            operand(callable),
            value_closures,
            factory_returns,
        ),
        SemOpKind::ClosureMake { fields, .. }
        | SemOpKind::AggregateMake { fields, .. }
        | SemOpKind::ArrayMake { fields }
        | SemOpKind::VariantMake { fields, .. }
        | SemOpKind::TupleMake { elements: fields } => {
            Capability::aggregate(fields.iter().map(operand).collect())
        }
        SemOpKind::GeneratorMake { callable, closure } => {
            let mut value = operand(callable);
            value.generators.insert(*closure);
            value.members.clear();
            value
        }
        SemOpKind::TupleGet { tuple, index } => operand(tuple).field(*index),
        SemOpKind::AggregateProjectCopy {
            aggregate, field, ..
        }
        | SemOpKind::AggregateProjectBorrow {
            aggregate, field, ..
        } => operand(aggregate).field(*field),
        SemOpKind::VariantProjectCopy { source, field, .. }
        | SemOpKind::VariantProjectBorrow { source, field, .. } => operand(source).field(*field),
        SemOpKind::Destructure { aggregate, .. }
        | SemOpKind::VariantDestructure {
            source: aggregate, ..
        } => operand(aggregate),
        SemOpKind::LoadBorrow { place }
        | SemOpKind::LoadCopy { place }
        | SemOpKind::LoadTake { place } => read(
            places_by_id,
            state,
            value_caps,
            capture_caps,
            PlaceBase::Place(*place),
        ),
        SemOpKind::StoreInit { place, value } | SemOpKind::StoreAssign { place, value } => {
            let value = operand(value);
            let ty = &places_by_id.get(place).expect("checked place").ty;
            write_place(
                analysis,
                state,
                actor_state_places,
                *place,
                &refine(module, ty, value),
            );
            Capability::default()
        }
        SemOpKind::EndLifetime { place } | SemOpKind::AllocPlace { place } => {
            state.remove(place);
            Capability::default()
        }
        _ => Capability::default(),
    };
    write_operation_results(
        module,
        analysis,
        actor_state_places,
        operation,
        &derived,
        state,
        value_caps,
    );
}

fn write_operation_results(
    module: &SemModule,
    analysis: &CheckedFunction,
    actor_state_places: &HashSet<PlaceId>,
    operation: &SemOp,
    derived: &Capability,
    state: &mut State,
    value_caps: &mut HashMap<ValueId, Capability>,
) {
    for (index, result) in operation.results.iter().enumerate() {
        let value = if matches!(
            operation.kind,
            SemOpKind::Destructure { .. } | SemOpKind::VariantDestructure { .. }
        ) {
            derived.field(u32::try_from(index).expect("checked aggregate result index exceeds u32"))
        } else {
            derived.clone()
        };
        let refined = refine(module, &result.ty, value);
        write_value(
            analysis,
            state,
            value_caps,
            actor_state_places,
            result.id,
            &refined,
        );
    }
}
