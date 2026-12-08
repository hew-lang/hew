//! Conditional generator Send from checked captures and retained SIR ownership.

use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet, VecDeque};

use hew_types::check::effects::SendProjection;
use hew_types::{ResolvedTy, SendFact, TypeInstanceKey};

use crate::{
    BlockId, CallResult, CallableId, CheckedFunction, ClosureId, FunctionSourceOrigin, Operand,
    OwnerRoot, PlaceBase, PlaceDecl, PlaceId, PlaceOrigin, SemClosure, SemFunction, SemModule,
    SemOp, SemOpKind, SemTerminator, SirDiagnostic, SirDiagnosticKind, SirOwnershipError,
    SirSourceRefusal, SourceSite, ValueId,
};

#[derive(Debug, Clone)]
pub(crate) struct GeneratorSendDemand {
    pub(crate) owner: CallableId,
    pub(crate) site: SourceSite,
    pub(crate) values: Vec<ValueId>,
    pub(crate) projection: Vec<SendProjection>,
    pub(crate) producers: Vec<hew_types::ty::GeneratorProducer<ResolvedTy>>,
    pub(crate) missing_frame: bool,
}

#[derive(Default)]
pub(crate) struct GeneratorSendCheck {
    pub(crate) refusals: Vec<SirSourceRefusal>,
    pub(crate) producer_sites: Vec<(ClosureId, SourceSite)>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
enum PathStep {
    Field(u32),
    CallReturn,
}

type InputPath = (CallableId, usize, Vec<PathStep>);

#[derive(Clone, Debug, Default, PartialEq, Eq)]
struct Capability {
    safe: bool,
    generators: BTreeSet<ClosureId>,
    /// Formal parameters and projections on which this return capability depends.
    inputs: BTreeSet<InputPath>,
    /// The return forwards one of the input projections in its entirety.
    forwards_inputs: bool,
    /// `None` is unexpanded. An empty vector also represents collapsed, incompatible shapes.
    members: Option<Vec<Self>>,
    /// Invocation evidence is independent of whether the callable itself is Send.
    callable: Option<CallableCapability>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
enum CallableCapability {
    Targets(BTreeSet<CallableId>),
    /// The caller's generic Send obligation proves these returned values.
    BoundedReturn(Box<Capability>),
}

impl Capability {
    fn known() -> Self {
        Self {
            safe: true,
            ..Self::default()
        }
    }

    fn input(owner: CallableId, index: usize, path: Vec<PathStep>) -> Self {
        Self {
            inputs: BTreeSet::from([(owner, index, path)]),
            forwards_inputs: true,
            ..Self::known()
        }
    }

    fn aggregate(members: Vec<Self>) -> Self {
        Self {
            safe: members.iter().all(|member| member.safe),
            generators: members
                .iter()
                .flat_map(|member| member.generators.iter().copied())
                .collect(),
            inputs: members
                .iter()
                .flat_map(|member| member.inputs.iter().cloned())
                .collect(),
            forwards_inputs: false,
            members: Some(members),
            callable: None,
        }
    }

    fn instantiate(
        &self,
        module: &SemModule,
        factory_returns: &HashMap<CallableId, Self>,
        callee: CallableId,
        arguments: &[Self],
    ) -> Self {
        let project_argument = |index: usize, path: &[PathStep]| {
            path.iter().fold(
                arguments.get(index).cloned().unwrap_or_default(),
                |cap, step| match *step {
                    PathStep::Field(field) => cap.field(field),
                    PathStep::CallReturn => cap.call_return(module, factory_returns, &[], &[]),
                },
            )
        };
        if self.forwards_inputs {
            let mut forwarded = self.inputs.iter().map(|(owner, index, path)| {
                if *owner == callee {
                    project_argument(*index, path)
                } else {
                    Self::input(*owner, *index, path.clone())
                }
            });
            let mut result = forwarded.next().expect("a forwarding summary has an input");
            for argument in forwarded {
                result.join(&argument);
            }
            return result;
        }

        let mut result = self.clone();
        result.inputs.retain(|(owner, _, _)| *owner != callee);
        for (_, index, path) in self.inputs.iter().filter(|(owner, _, _)| *owner == callee) {
            let argument = project_argument(*index, path);
            result.safe &= argument.safe;
            result.generators.extend(argument.generators);
            result.inputs.extend(argument.inputs);
        }
        for member in result.members.iter_mut().flatten() {
            *member = member.instantiate(module, factory_returns, callee, arguments);
        }
        result
    }

    fn join(&mut self, other: &Self) -> bool {
        let mut changed = self.join_members(other);
        changed |= self.join_callable(other);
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
        let prev_input_len = self.inputs.len();
        self.inputs.extend(other.inputs.iter().cloned());
        changed |= self.inputs.len() != prev_input_len;
        if self.forwards_inputs && !other.forwards_inputs {
            self.forwards_inputs = false;
            changed = true;
        }
        changed
    }

    fn join_callable(&mut self, other: &Self) -> bool {
        match (&mut self.callable, &other.callable) {
            (Some(CallableCapability::Targets(left)), Some(CallableCapability::Targets(right))) => {
                let len = left.len();
                left.extend(right);
                left.len() != len
            }
            (
                Some(CallableCapability::BoundedReturn(left)),
                Some(CallableCapability::BoundedReturn(right)),
            ) => left.join(right),
            (None, _) => false,
            (Some(_), _) => {
                self.callable = None;
                true
            }
        }
    }

    fn join_members(&mut self, other: &Self) -> bool {
        // Project each unexpanded alternative using its own whole-value facts
        // before merging those facts with the structured alternative.
        match (&mut self.members, &other.members) {
            (None, None) => false,
            (None, Some(right)) => {
                self.members = Some(
                    right
                        .iter()
                        .enumerate()
                        .map(|(index, member)| {
                            let mut left = self.field(member_index(index));
                            left.join(member);
                            left
                        })
                        .collect(),
                );
                true
            }
            (Some(left), None) => {
                let mut changed = false;
                for (index, member) in left.iter_mut().enumerate() {
                    changed |= member.join(&other.field(member_index(index)));
                }
                changed
            }
            (Some(left), Some(right)) if left.len() == right.len() => {
                let mut changed = false;
                for (left, right) in left.iter_mut().zip(right) {
                    changed |= left.join(right);
                }
                changed
            }
            (Some(left), Some(_)) => {
                let changed = !left.is_empty();
                left.clear();
                changed
            }
        }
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
        if let Some(member) = self
            .members
            .as_ref()
            .and_then(|fields| fields.get(index as usize))
        {
            return member.clone();
        }
        let mut projected = self.clone();
        projected.members = None;
        projected.callable = None;
        // Only forwarded inputs describe the value being projected. Other
        // input dependencies can describe values it captures.
        if projected.forwards_inputs {
            projected.inputs = self.project_inputs(PathStep::Field(index));
        }
        projected
    }

    fn project_inputs(&self, step: PathStep) -> BTreeSet<InputPath> {
        self.inputs
            .iter()
            .cloned()
            .map(|(owner, parameter, mut path)| {
                path.push(step);
                (owner, parameter, path)
            })
            .collect()
    }

    fn without_structure(mut self) -> Self {
        self.members = None;
        self.forwards_inputs = false;
        self.callable = None;
        self
    }

    fn project(
        mut self,
        projection: &[SendProjection],
        module: &SemModule,
        factory_returns: &HashMap<CallableId, Self>,
    ) -> Self {
        for &step in projection {
            self = match step {
                SendProjection::TupleField(field) => self.field(member_index(field)),
                SendProjection::CallableReturn => {
                    self.call_return(module, factory_returns, &[], &[])
                }
            };
        }
        self
    }

    fn call_return(
        &self,
        module: &SemModule,
        factory_returns: &HashMap<CallableId, Self>,
        targets: &[CallableId],
        args: &[Self],
    ) -> Self {
        // A nullary call can be projected from its callee alone. Resolve that
        // projection when the actual argument is substituted into the summary.
        if self.forwards_inputs && args.is_empty() {
            return Self {
                inputs: self.project_inputs(PathStep::CallReturn),
                forwards_inputs: true,
                ..Self::known()
            };
        }
        if !targets.is_empty() {
            return join_call_returns(
                module,
                factory_returns,
                targets.iter().copied(),
                Some(self),
                args,
            );
        }
        match &self.callable {
            Some(CallableCapability::Targets(targets)) => join_call_returns(
                module,
                factory_returns,
                targets.iter().copied(),
                Some(self),
                args,
            ),
            Some(CallableCapability::BoundedReturn(cap)) => (**cap).clone(),
            None => Self::default(),
        }
    }
}

fn member_index(index: usize) -> u32 {
    u32::try_from(index).expect("checked aggregate field index exceeds u32")
}

type State = BTreeMap<PlaceId, Capability>;

#[derive(Clone, Copy)]
enum ParamMode<'a> {
    Symbolic(CallableId),
    GeneratorFrame,
    FromType,
    Incoming(&'a [Capability]),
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

fn param_capability(
    module: &SemModule,
    ty: &ResolvedTy,
    mode: ParamMode<'_>,
    index: usize,
    template: Option<&crate::SemGenericTemplate>,
) -> Capability {
    match mode {
        ParamMode::GeneratorFrame if index == 0 => Capability::known(),
        ParamMode::Symbolic(owner) => {
            refine(module, ty, Capability::input(owner, index, Vec::new()))
        }
        ParamMode::Incoming(inputs) if index > 0 => {
            inputs.get(index - 1).cloned().unwrap_or_default()
        }
        ParamMode::FromType => {
            let formal = template.and_then(|template| {
                let parameter = template.signature.params.get(index)?;
                Some((&parameter.ty, template.send_parameters.as_slice()))
            });
            typed_param_capability(module, ty, formal)
        }
        ParamMode::Incoming(_) | ParamMode::GeneratorFrame => {
            typed_param_capability(module, ty, None)
        }
    }
}

fn typed_param_capability(
    module: &SemModule,
    ty: &ResolvedTy,
    formal: Option<(&ResolvedTy, &[hew_types::TypeParamId])>,
) -> Capability {
    match (ty, formal) {
        // Only an exact bounded binder supplies a proof for the whole value.
        // Mentioning it inside a different constructor (such as Rc<T>) does not.
        (_, Some((ResolvedTy::TypeParam { name }, bounded))) if bounded.contains(&name.id) => {
            return Capability::known();
        }
        (ResolvedTy::Tuple(fields), Some((ResolvedTy::Tuple(formals), bounded))) => {
            return Capability::aggregate(
                fields
                    .iter()
                    .zip(formals)
                    .map(|(field, formal)| {
                        typed_param_capability(module, field, Some((formal, bounded)))
                    })
                    .collect(),
            );
        }
        (
            ResolvedTy::Function { ret, .. },
            Some((
                ResolvedTy::Function {
                    ret: formal_ret, ..
                },
                bounded,
            )),
        ) => {
            let mut cap = static_capability(module, ty);
            cap.callable = Some(CallableCapability::BoundedReturn(Box::new(
                typed_param_capability(module, ret, Some((formal_ret, bounded))),
            )));
            return cap;
        }
        _ => {}
    }
    if let ResolvedTy::Generator { producers, .. } = ty {
        let generators: BTreeSet<_> = closures_for_producers(module, producers)
            .into_iter()
            .collect();
        if !generators.is_empty() {
            return Capability {
                generators,
                ..Capability::known()
            };
        }
    }
    static_capability(module, ty)
}

fn refine(module: &SemModule, ty: &ResolvedTy, mut value: Capability) -> Capability {
    let fact = module
        .type_facts
        .get(&TypeInstanceKey(ty.clone()))
        .map(|facts| facts.send);
    if let ResolvedTy::Tuple(fields) = ty {
        // Project symbolic inputs while the whole tuple's provenance is available.
        let members = fields
            .iter()
            .enumerate()
            .map(|(index, field)| refine(module, field, value.field(member_index(index))))
            .collect();
        if fact == Some(SendFact::Known(true)) {
            return Capability::aggregate(members);
        }
        value.members = Some(members);
    } else if fact == Some(SendFact::Known(true)) {
        return Capability::known();
    }
    match fact {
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
) -> GeneratorSendCheck {
    if demands.is_empty() {
        return GeneratorSendCheck::default();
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
    let functions_by_callable: HashMap<CallableId, &SemFunction> = module
        .functions
        .iter()
        .map(|function| (function.callable, function))
        .collect();
    let generator_bodies: HashSet<CallableId> = module
        .closures
        .iter()
        .filter(|closure| closure.generator_type.is_some())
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
                &factory_returns,
                &HashMap::new(),
                ParamMode::Symbolic(function.callable),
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
        let mode = if factory_returns.contains_key(&function.callable) {
            ParamMode::Symbolic(function.callable)
        } else {
            ParamMode::FromType
        };
        let caps = capability_states(
            module,
            function,
            analysis,
            &closures_by_id,
            &closure_by_body,
            &factory_returns,
            &closure_capture_caps,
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

    let incoming = local_closure_inputs(
        module,
        checked,
        &closures_by_id,
        &closure_by_body,
        &factory_returns,
        &closure_capture_caps,
    );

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
            ParamMode::GeneratorFrame
        } else {
            incoming
                .get(&function.callable)
                .map_or(ParamMode::FromType, |inputs| ParamMode::Incoming(inputs))
        };
        let collect_outgoing =
            is_generator_body && !analysis.place_lifetimes().generator_residency().is_empty();
        let caps = capability_states(
            module,
            function,
            analysis,
            &closures_by_id,
            &closure_by_body,
            &factory_returns,
            &closure_capture_caps,
            mode,
            collect_outgoing,
        );
        fn_caps.insert(function.callable, caps);
    }

    let refusal = |closure: Option<ClosureId>, site: &SourceSite, message| {
        let generator = closure.and_then(|id| {
            let producer = closures_by_id.get(&id)?;
            Some((producer.origin.clone()?, producer.generator_type.clone()?))
        });
        SirSourceRefusal {
            kind: SirOwnershipError::InvalidGeneratorSend,
            message,
            span: Some(site.span.clone()),
            step: None,
            generator,
            source: site.source.clone(),
        }
    };
    let mut refused: BTreeSet<(Option<ClosureId>, FunctionSourceOrigin, usize, usize)> =
        BTreeSet::new();
    let mut refusals = Vec::new();
    let mut emit_refusal = |closure: Option<ClosureId>, site: &SourceSite, message: String| {
        if refused.insert((closure, site.source.clone(), site.span.start, site.span.end)) {
            refusals.push(refusal(closure, site, message));
        }
    };

    let mut pending: VecDeque<(ClosureId, SourceSite)> = VecDeque::new();
    let mut fallback_refusals: Vec<(Vec<ClosureId>, SourceSite)> = Vec::new();
    for demand in demands {
        let site = &demand.site;
        let owner_caps = fn_caps.get(&demand.owner);
        let mut saw_value = false;
        let mut needs_producers = demand.values.is_empty();
        let mut missing_frame = false;
        for value in &demand.values {
            let Some(cap) = owner_caps
                .and_then(|caps| caps.value_caps.get(value))
                .cloned()
            else {
                needs_producers = true;
                continue;
            };
            let cap = cap.project(&demand.projection, module, &factory_returns);
            saw_value = true;
            let unproven = !cap.safe || !cap.inputs.is_empty();
            needs_producers |= unproven || !cap.generators.is_empty();
            if unproven {
                if cap.generators.is_empty() {
                    missing_frame = true;
                } else {
                    fallback_refusals
                        .push((cap.generators.iter().copied().collect(), site.clone()));
                }
            }
            pending.extend(cap.generators.iter().map(|&id| (id, site.clone())));
        }
        // A complete value proof can come from a formal Send bound. Its
        // concrete producer is already checked where the caller supplies it.
        if needs_producers {
            for producer in &demand.producers {
                let closures = closures_for_producers(module, std::slice::from_ref(producer));
                missing_frame |= closures.is_empty();
                pending.extend(closures.into_iter().map(|id| (id, site.clone())));
            }
        }
        let missing_return =
            !saw_value && demand.projection.contains(&SendProjection::CallableReturn);
        if missing_frame || missing_return || (demand.missing_frame && !saw_value) {
            emit_refusal(
                None,
                site,
                "cannot prove generator Send: the producer has no checked concrete frame".into(),
            );
        }
    }

    let mut verified: BTreeSet<(ClosureId, FunctionSourceOrigin, usize, usize)> = BTreeSet::new();
    let mut producer_sites = Vec::new();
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
        producer_sites.push((id, site.clone()));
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
                    refusals.push(refusal(
                        Some(target),
                        &site,
                        "generator cannot be sent: its captures are not proven Send".into(),
                    ));
                }
            }
        }
    }
    GeneratorSendCheck {
        refusals,
        producer_sites,
    }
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
                projection: Vec::new(),
                producers: producers.clone(),
                missing_frame: false,
            });
        }
    }
    check_module(module, checked, &demands)
        .refusals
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

/// Use the checked invocation targets only for closures that cannot escape
/// their lexical scope. An erased parameter of an open callable has no proof.
fn local_closure_inputs(
    module: &SemModule,
    checked: &BTreeMap<CallableId, CheckedFunction>,
    closures_by_id: &HashMap<ClosureId, &SemClosure>,
    closure_by_body: &HashMap<CallableId, ClosureId>,
    factory_returns: &HashMap<CallableId, Capability>,
    capture_caps: &HashMap<ClosureId, Vec<Capability>>,
) -> HashMap<CallableId, Vec<Capability>> {
    let local: HashSet<_> = module
        .closures
        .iter()
        .filter(|closure| closure.locally_invoked)
        .flat_map(|closure| closure.entries.iter().map(|entry| entry.body))
        .collect();
    let calls: Vec<_> = module
        .functions
        .iter()
        .filter_map(|function| {
            let analysis = checked.get(&function.callable)?;
            let sites: Vec<_> = function
                .blocks
                .iter()
                .filter_map(|block| {
                    let SemTerminator::IndirectCall { targets, args, .. } = &block.terminator
                    else {
                        return None;
                    };
                    if !analysis.place_lifetimes().is_reachable(block.id)
                        || !targets.known.iter().any(|id| local.contains(id))
                    {
                        return None;
                    }
                    Some((targets, args))
                })
                .collect();
            (!sites.is_empty()).then_some((function, analysis, sites))
        })
        .collect();
    let mut inputs = HashMap::new();
    for _ in 0..=local.len() {
        let mut next = HashMap::<CallableId, Vec<Capability>>::new();
        for (function, analysis, sites) in &calls {
            let mode = inputs
                .get(&function.callable)
                .map_or(ParamMode::FromType, |inputs: &Vec<_>| {
                    ParamMode::Incoming(inputs)
                });
            let caps = capability_states(
                module,
                function,
                analysis,
                closures_by_id,
                closure_by_body,
                factory_returns,
                capture_caps,
                mode,
                false,
            );
            for (targets, args) in sites {
                let arguments: Vec<_> = args
                    .iter()
                    .map(|arg| {
                        caps.value_caps
                            .get(&arg.operand.value)
                            .cloned()
                            .unwrap_or_default()
                    })
                    .collect();
                for &target in &targets.known {
                    if local.contains(&target) {
                        next.entry(target)
                            .and_modify(|existing| {
                                for (left, right) in existing.iter_mut().zip(&arguments) {
                                    left.join(right);
                                }
                            })
                            .or_insert_with(|| arguments.clone());
                    }
                }
            }
        }
        if next == inputs {
            return inputs;
        }
        inputs = next;
    }
    // No stable closed call graph yielded an incoming proof.
    HashMap::new()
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
                    .unwrap_or_default(),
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
    factory_returns: &HashMap<CallableId, Capability>,
    closure_capture_caps: &HashMap<ClosureId, Vec<Capability>>,
    param_mode: ParamMode<'_>,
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
    let closure_id = closure_by_body.get(&function.callable);
    // Closure summaries use the same environment argument as calls to the
    // closure body. Captured fields can then be substituted at each call site.
    let symbolic_captures = closure_id
        .and_then(|id| closures_by_id.get(id))
        .filter(|_| matches!(param_mode, ParamMode::Symbolic(_)))
        .map(|closure| {
            closure
                .fields
                .iter()
                .enumerate()
                .map(|(field, capture)| {
                    refine(
                        module,
                        &capture.ty,
                        Capability::input(
                            function.callable,
                            0,
                            vec![PathStep::Field(member_index(field))],
                        ),
                    )
                })
                .collect::<Vec<_>>()
        });
    let capture_caps = symbolic_captures
        .as_ref()
        .or_else(|| closure_id.and_then(|id| closure_capture_caps.get(id)))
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
    let template = module.callable(function.callable).and_then(|callable| {
        if let crate::CallableInstance::Generic(key) = &callable.instance {
            module.generic_template(&key.template)
        } else {
            None
        }
    });
    for (index, param) in function.params.iter().enumerate() {
        let cap = param_capability(module, &param.ty, param_mode, index, template);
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
    let mut return_caps = BTreeMap::new();
    let mut closure_makes: BTreeMap<ClosureId, Vec<Capability>> = BTreeMap::new();
    let mut pending = BTreeSet::from([function.entry]);
    while let Some(id) = pending.pop_first() {
        let block = blocks[&id];
        let mut state = incoming[&id].clone();
        for operation in block.operations() {
            if let SemOpKind::ClosureMake { closure, fields } = &operation.kind {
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
                factory_returns,
            );
        }
        if collect_outgoing && residency_blocks.contains(&id) {
            outgoing.insert(id, state.clone());
        }
        let call_result =
            call_result_capability(module, &value_caps, factory_returns, &block.terminator);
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
            return_caps.insert(
                id,
                value_caps
                    .get(&operand.operand.value)
                    .cloned()
                    .unwrap_or_default(),
            );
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
        return_cap: Capability::join_all(return_caps.values()),
        closure_makes: closure_makes.into_iter().collect(),
    }
}

fn call_result_capability(
    module: &SemModule,
    value_caps: &HashMap<ValueId, Capability>,
    factory_returns: &HashMap<CallableId, Capability>,
    terminator: &SemTerminator,
) -> Option<(ValueId, Capability)> {
    let unknown_environment = Capability::default();
    let (targets, environment, args, result) = match terminator {
        SemTerminator::Call {
            callee,
            args,
            result: CallResult::Value(result),
            ..
        } => (std::slice::from_ref(callee), None, args, result),
        SemTerminator::IndirectCall {
            targets,
            callee,
            args,
            result: CallResult::Value(result),
            ..
        } => (
            if targets.may_be_unknown {
                &[]
            } else {
                targets.known.as_slice()
            },
            Some(
                value_caps
                    .get(&callee.operand.value)
                    .unwrap_or(&unknown_environment),
            ),
            args,
            result,
        ),
        _ => return None,
    };
    if !result.ty.contains_generator() {
        return None;
    }
    let arguments: Vec<_> = args
        .iter()
        .map(|arg| {
            value_caps
                .get(&arg.operand.value)
                .cloned()
                .unwrap_or_default()
        })
        .collect();
    let cap = if let Some(environment) = environment {
        environment.call_return(module, factory_returns, targets, &arguments)
    } else {
        join_call_returns(
            module,
            factory_returns,
            targets.iter().copied(),
            None,
            &arguments,
        )
    };
    Some((result.id, refine(module, &result.ty, cap)))
}

fn join_call_returns(
    module: &SemModule,
    factory_returns: &HashMap<CallableId, Capability>,
    targets: impl Iterator<Item = CallableId>,
    environment: Option<&Capability>,
    arguments: &[Capability],
) -> Capability {
    let capability = targets.map(|target| {
        let Some(summary) = factory_returns.get(&target) else {
            return Capability::default();
        };
        let receiver = environment.filter(|_| {
            module.callable(target).is_some_and(|callable| {
                matches!(callable.instance, crate::CallableInstance::Closure(_))
            })
        });
        if let Some(receiver) = receiver {
            let with_receiver = std::iter::once(receiver)
                .chain(arguments)
                .cloned()
                .collect::<Vec<_>>();
            summary.instantiate(module, factory_returns, target, &with_receiver)
        } else {
            summary.instantiate(module, factory_returns, target, arguments)
        }
    });
    capability
        .reduce(|mut combined, next| {
            combined.join(&next);
            combined
        })
        .unwrap_or_default()
}

fn task_spawn_capability(
    module: &SemModule,
    mut cap: Capability,
    factory_returns: &HashMap<CallableId, Capability>,
) -> Capability {
    if matches!(&cap.callable, Some(CallableCapability::Targets(targets))
        if targets.iter().any(|target| factory_returns.contains_key(target)))
    {
        cap.join(&cap.call_return(module, factory_returns, &[], &[]));
    }
    cap.without_structure()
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
    let derived = match &operation.kind {
        SemOpKind::FunctionMake { callable } => Capability {
            callable: Some(CallableCapability::Targets(BTreeSet::from([*callable]))),
            ..Capability::known()
        },
        SemOpKind::Move { source }
        | SemOpKind::CopyValue { source }
        | SemOpKind::Fork { source }
        | SemOpKind::CallableCoerce { source, .. }
        | SemOpKind::GeneratorCoerce { source }
        | SemOpKind::BeginBorrow { owner: source } => operand(source),
        SemOpKind::DynMake { value: source, .. } => operand(source).without_structure(),
        SemOpKind::TaskSpawn { callable, .. } => {
            task_spawn_capability(module, operand(callable), factory_returns)
        }
        SemOpKind::ClosureMake { closure, fields } => {
            let mut cap = Capability::aggregate(fields.iter().map(operand).collect());
            cap.callable = Some(CallableCapability::Targets(
                closures_by_id[closure]
                    .entries
                    .iter()
                    .map(|entry| entry.body)
                    .collect(),
            ));
            cap
        }
        SemOpKind::AggregateMake { fields, .. }
        | SemOpKind::ArrayMake { fields }
        | SemOpKind::VariantMake { fields, .. }
        | SemOpKind::TupleMake { elements: fields } => {
            Capability::aggregate(fields.iter().map(operand).collect())
        }
        SemOpKind::GeneratorMake { callable, closure } => {
            let mut value = operand(callable).without_structure();
            value.generators.insert(*closure);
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
            derived.field(member_index(index))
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

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn mixed_tuple_join_projects_nested_fields_and_stabilizes() {
        let direct = Capability::input(CallableId(0), 0, Vec::new());
        let first = direct.field(0).field(0);
        let second = direct.field(1);
        let rebuilt = Capability::aggregate(vec![
            Capability::aggregate(vec![first.clone()]),
            second.clone(),
        ]);

        let mut joined = direct.clone();
        assert!(joined.join(&rebuilt));
        assert_eq!(joined.field(0).field(0), first);
        assert_eq!(joined.field(1), second);
        assert!(!joined.join(&direct));
        assert!(!joined.join(&rebuilt));

        let mut reversed = rebuilt;
        assert!(reversed.join(&direct));
        assert_eq!(reversed, joined);
    }

    #[test]
    fn incompatible_member_shapes_stay_collapsed() {
        let one = Capability::aggregate(vec![Capability::known()]);
        let two = Capability::aggregate(vec![Capability::known(), Capability::default()]);
        let mut joined = one.clone();
        assert!(joined.join(&two));
        assert!(!joined.field(0).safe);
        assert!(!joined.join(&one));
        assert!(!joined.join(&two));
    }
}
