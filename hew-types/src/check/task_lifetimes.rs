use super::cleanup_effects::{CleanupSession, CleanupTarget};
use super::effects::{EffectBody, EffectCallSite, EffectGraph};
use super::types::PendingCallableTarget;
use super::{
    CallTarget, CallableArgumentFlow, CallableCandidate, Checker, IndirectCallCandidates,
    MethodCallRewrite, SpanKey, TypeErrorKind,
};
use crate::env::TypeBindingId;
use hew_parser::ast::{Block, Expr, Span, Spanned};
use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};
use std::collections::VecDeque;

#[derive(Clone, Debug, PartialEq, Eq)]
struct TaskLifetime {
    owner: Option<EffectBody>,
    scope: Option<SpanKey>,
}

#[derive(Clone, Debug)]
struct LifetimeScope {
    lifetime: TaskLifetime,
    outer: Vec<TypeBindingId>,
}

#[derive(Clone, Debug)]
enum Boundary {
    Actor(crate::Ty),
    Return(TaskLifetime),
}

#[derive(Clone, Debug)]
struct TaskEscape {
    site: SpanKey,
    candidates: IndirectCallCandidates,
    binding_type: Option<crate::Ty>,
    boundary: Boundary,
    module: Option<String>,
}

#[derive(Clone, Debug, Default)]
pub(super) struct TaskLifetimes {
    scopes: Vec<LifetimeScope>,
    producers: HashMap<SpanKey, (TaskLifetime, IndirectCallCandidates)>,
    pub(super) scope_results: HashSet<SpanKey>,
    pub(super) discarded_values: HashSet<SpanKey>,
    escapes: Vec<TaskEscape>,
}

impl TaskLifetimes {
    pub(super) fn resolve_library_types(&mut self, close: impl Fn(&mut crate::Ty)) {
        for escape in &mut self.escapes {
            escape.binding_type.iter_mut().for_each(&close);
        }
    }

    pub(in crate::check) fn take_body_rows(&mut self) -> impl Fn(&mut Self) + use<> {
        take_body_rows!(self; producers, scope_results, discarded_values, escapes)
    }
}

impl TaskLifetimes {
    pub(super) fn checked_results(&self) -> HashSet<SpanKey> {
        self.producers.keys().cloned().collect()
    }
}

type Actuals = HashMap<TypeBindingId, ActualSource>;

#[derive(Clone, PartialEq, Eq, Hash)]
struct ActualSource {
    candidates: IndirectCallCandidates,
    // Actual expressions resolve in the caller's environment, even when a
    // recursive call binds the same checked formal again.
    actuals: usize,
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
enum Projection {
    TaskResult,
    ErasureBoundary,
    Field(crate::NominalId, u32),
    Element(usize),
    SequenceItem,
    /// Recursive projection growth requires a conservative value summary.
    Descendants,
}

type Visit = (CallableCandidate, Vec<Projection>, usize);

#[derive(Clone, PartialEq, Eq, Hash)]
pub(super) struct ValueOrigin {
    pub(super) candidate: CallableCandidate,
    pub(super) actuals: usize,
}

#[derive(Clone)]
struct OriginEnvironment {
    bindings: Actuals,
    types: HashMap<crate::ParamHead, crate::Ty>,
    parent: Option<usize>,
}

type EnvironmentKey = (
    Option<usize>,
    Vec<(TypeBindingId, ActualSource)>,
    Vec<(crate::ParamHead, crate::Ty)>,
);

#[derive(Clone, Copy)]
enum RecursiveCall {
    None,
    Exact(usize),
    Expanding,
}

struct CallTargetBinding<'a> {
    owner: &'a EffectBody,
    callee_actuals: usize,
    arguments: Vec<(TypeBindingId, ActualSource)>,
    call_types: HashMap<crate::ParamHead, crate::Ty>,
}

#[derive(Clone, Copy)]
enum OriginCarrierQuery<'a> {
    TaskEscape,
    Effects(&'a CleanupSession<'a>),
}

#[derive(Clone, Default)]
pub(super) struct OriginEnvironments {
    /// Send proofs stop at a declared generator input or field. Effect and
    /// lifetime queries can still follow the producer through those views.
    generator_send: bool,
    incomplete: usize,
    values: Vec<OriginEnvironment>,
    identities: HashMap<EnvironmentKey, usize>,
    task_carriers: HashMap<crate::Ty, bool>,
    effect_carriers: HashMap<crate::Ty, bool>,
    formal_sources: HashMap<TypeBindingId, Vec<IndirectCallCandidates>>,
    /// Formals whose context-free sources some query has read.
    read_formals: HashSet<TypeBindingId>,
    origins: OriginGraph,
    recursive_sources: HashMap<(TypeBindingId, usize), HashSet<ActualSource>>,
    prepared_captures: HashSet<ValueOrigin>,
    recursive_parents: HashMap<usize, HashSet<usize>>,
}

impl OriginEnvironments {
    pub(super) fn types(&self, actuals: usize) -> &HashMap<crate::ParamHead, crate::Ty> {
        &self.values[actuals].types
    }

    pub(super) fn read_formals(&self) -> &HashSet<TypeBindingId> {
        &self.read_formals
    }
}

#[derive(Clone, Default)]
struct OriginGraph {
    // Origin sets grow monotonically. Callee discoveries add dependencies,
    // and changes wake only dependent queries until every cycle is settled.
    nodes: Vec<OriginNode>,
    identities: HashMap<Visit, usize>,
    queries: HashMap<(CallableCandidate, usize), Vec<usize>>,
    environment_formals: HashMap<usize, HashSet<TypeBindingId>>,
    pending: VecDeque<usize>,
    current: Option<usize>,
    call_contexts: HashMap<usize, HashMap<(EffectBody, usize), usize>>,
}

#[derive(Clone)]
struct OriginNode {
    query: Visit,
    origins: HashSet<ValueOrigin>,
    dependents: HashSet<usize>,
    queued: bool,
    incomplete: bool,
}

impl OriginGraph {
    fn read(
        &mut self,
        candidate: &CallableCandidate,
        projections: &[Projection],
        actuals: usize,
    ) -> (Vec<ValueOrigin>, bool) {
        let request = (candidate.clone(), projections.to_vec(), actuals);
        let mut query = request.clone();
        if !self.identities.contains_key(&query) {
            if let Some(current) = self.current {
                if self.growing_projection(candidate, actuals, projections.len(), current) {
                    query.1 = vec![Projection::Descendants];
                }
            }
        }
        let id = if let Some(id) = self.identities.get(&query) {
            *id
        } else {
            let id = self.nodes.len();
            self.queries
                .entry((candidate.clone(), actuals))
                .or_default()
                .push(id);
            if let CallableCandidate::Formal(formal) = candidate {
                self.environment_formals
                    .entry(actuals)
                    .or_default()
                    .insert(*formal);
            }
            self.identities.insert(query.clone(), id);
            self.nodes.push(OriginNode {
                query,
                origins: HashSet::default(),
                dependents: HashSet::default(),
                queued: true,
                incomplete: false,
            });
            self.pending.push_back(id);
            id
        };
        self.identities.insert(request, id);
        if let Some(current) = self.current {
            self.nodes[id].dependents.insert(current);
        }
        let node = &self.nodes[id];
        (node.origins.iter().cloned().collect(), node.incomplete)
    }

    fn recursive_call_context(
        &self,
        owner: &EffectBody,
        call_types: &HashMap<crate::ParamHead, crate::Ty>,
        current: usize,
        values: &[OriginEnvironment],
    ) -> RecursiveCall {
        let mut pending: VecDeque<_> = self.nodes[current].dependents.iter().copied().collect();
        let mut seen = HashSet::from_iter([current]);
        while let Some(id) = pending.pop_front() {
            if !seen.insert(id) {
                continue;
            }
            if let Some(contexts) = self.call_contexts.get(&id) {
                for ((candidate, _), context) in contexts {
                    if candidate != owner {
                        continue;
                    }
                    let previous_types = &values[*context].types;
                    if previous_types == call_types {
                        return RecursiveCall::Exact(*context);
                    }
                    if previous_types.len() == call_types.len()
                        && previous_types.iter().all(|(param, old)| {
                            call_types.get(param).is_some_and(|ty| {
                                super::effects::effect_solver::contains_type(ty, old)
                            })
                        })
                    {
                        return RecursiveCall::Expanding;
                    }
                }
            }
            pending.extend(self.nodes[id].dependents.iter().copied());
        }
        RecursiveCall::None
    }

    fn invalidate_environment(&mut self, actuals: usize) {
        let formals: Vec<_> = self
            .environment_formals
            .get(&actuals)
            .into_iter()
            .flatten()
            .copied()
            .collect();
        for formal in formals {
            self.invalidate_formal(formal, actuals);
        }
    }

    fn invalidate_formal(&mut self, formal: TypeBindingId, actuals: usize) {
        if let Some(queries) = self
            .queries
            .get(&(CallableCandidate::Formal(formal), actuals))
        {
            for id in queries {
                if !self.nodes[*id].queued {
                    self.nodes[*id].queued = true;
                    self.pending.push_back(*id);
                }
            }
        }
    }

    fn growing_projection(
        &self,
        candidate: &CallableCandidate,
        actuals: usize,
        length: usize,
        current: usize,
    ) -> bool {
        let Some(peers) = self.queries.get(&(candidate.clone(), actuals)) else {
            return false;
        };
        let shorter: HashSet<_> = peers
            .iter()
            .copied()
            .filter(|id| {
                let path = &self.nodes[*id].query.1;
                path.last() != Some(&Projection::Descendants) && path.len() < length
            })
            .collect();
        if shorter.is_empty() {
            return false;
        }
        // Only a dependency cycle may widen a projection. Distinct finite field
        // selections at independent call sites retain their exact paths.
        let mut pending = vec![current];
        let mut seen = HashSet::default();
        while let Some(id) = pending.pop() {
            if shorter.contains(&id) {
                return true;
            }
            if seen.insert(id) {
                pending.extend(self.nodes[id].dependents.iter().copied());
            }
        }
        false
    }
}

impl OriginEnvironments {
    pub(super) fn expands(&self, current: usize, previous: usize) -> bool {
        if current == previous {
            return false;
        }
        let current = &self.values[current];
        let previous = &self.values[previous];
        if current.bindings.len() != previous.bindings.len()
            || current.types.len() != previous.types.len()
        {
            return false;
        }
        let mut grew = false;
        for (formal, source) in &current.bindings {
            let Some(old) = previous.bindings.get(formal) else {
                return false;
            };
            if source.candidates != old.candidates || !self.contains(source.actuals, old.actuals) {
                return false;
            }
            grew |= source.actuals != old.actuals;
        }
        for (param, ty) in &current.types {
            let Some(old) = previous.types.get(param) else {
                return false;
            };
            if !super::effects::effect_solver::contains_type(ty, old) {
                return false;
            }
            grew |= ty != old;
        }
        match (current.parent, previous.parent) {
            (Some(current), Some(previous)) => {
                if !self.contains(current, previous) {
                    return false;
                }
                grew |= current != previous;
            }
            (None, None) => {}
            _ => return false,
        }
        grew
    }

    fn contains(&self, current: usize, previous: usize) -> bool {
        let mut pending = vec![current];
        let mut seen = HashSet::default();
        while let Some(id) = pending.pop() {
            if id == previous {
                return true;
            }
            if seen.insert(id) {
                pending.extend(self.values[id].parent);
                pending.extend(
                    self.values[id]
                        .bindings
                        .values()
                        .map(|source| source.actuals),
                );
            }
        }
        false
    }

    fn intern(
        &mut self,
        actuals: Actuals,
        types: HashMap<crate::ParamHead, crate::Ty>,
        parent: Option<usize>,
    ) -> usize {
        let mut identity: Vec<_> = actuals
            .iter()
            .map(|(binding, candidates)| (*binding, candidates.clone()))
            .collect();
        identity.sort_by_key(|(binding, _)| binding.0);
        let mut type_key: Vec<_> = types
            .iter()
            .map(|(param, ty)| (*param, ty.clone()))
            .collect();
        type_key.sort_by_key(|(param, _)| param.id);
        let identity = (parent, identity, type_key);
        if let Some(id) = self.identities.get(&identity) {
            return *id;
        }
        let id = self.values.len();
        self.values.push(OriginEnvironment {
            bindings: actuals,
            types,
            parent,
        });
        self.identities.insert(identity, id);
        id
    }
}

impl Checker {
    fn seed_value_sources(
        flows: &HashMap<SpanKey, Vec<CallableArgumentFlow>>,
        environments: &mut OriginEnvironments,
    ) {
        Self::extend_value_sources(flows.values().flatten(), environments);
    }

    /// Add callable arguments to their formals' context-free sources.
    pub(super) fn extend_value_sources<'f>(
        flows: impl IntoIterator<Item = &'f CallableArgumentFlow>,
        environments: &mut OriginEnvironments,
    ) {
        for flow in flows {
            environments
                .formal_sources
                .entry(flow.formal)
                .or_default()
                .push(flow.candidates.clone());
        }
    }

    pub(super) fn value_environments(
        flows: &HashMap<SpanKey, Vec<CallableArgumentFlow>>,
    ) -> OriginEnvironments {
        let mut environments = OriginEnvironments::default();
        Self::seed_value_sources(flows, &mut environments);
        environments.intern(Actuals::default(), HashMap::default(), None);
        environments
    }

    pub(super) fn origin_type_environment(
        types: &HashMap<crate::ParamHead, crate::Ty>,
        actuals: usize,
        environments: &mut OriginEnvironments,
    ) -> usize {
        if types.is_empty() || environments.values[actuals].types == *types {
            return actuals;
        }
        let existing = environments.values[actuals].clone();
        let mut merged_types = existing.types;
        merged_types.extend(types.iter().map(|(param, ty)| (*param, ty.clone())));
        environments.intern(existing.bindings, merged_types, existing.parent)
    }

    pub(super) fn resolve_callable_values(
        &self,
        candidates: &IndirectCallCandidates,
        actuals: usize,
        environments: &mut OriginEnvironments,
        graph: Option<&EffectGraph>,
    ) -> (Vec<ValueOrigin>, bool) {
        self.solve_task_origins(candidates, actuals, environments, graph);
        let incomplete = environments.incomplete;
        let values = Self::task_value_origins(candidates, actuals, &[], environments);
        (values, incomplete == environments.incomplete)
    }

    pub(super) fn resolve_erased_values(
        &self,
        candidates: &IndirectCallCandidates,
        actuals: usize,
        environments: &mut OriginEnvironments,
        graph: Option<&EffectGraph>,
    ) -> (Vec<ValueOrigin>, bool) {
        let projections = &[Projection::ErasureBoundary];
        self.solve_value_origins(candidates, actuals, projections, environments, graph);
        let incomplete = environments.incomplete;
        let values = Self::task_value_origins(candidates, actuals, projections, environments);
        (values, incomplete == environments.incomplete)
    }

    fn generic_call_arguments(
        &self,
        owner: &EffectBody,
        site: &SpanKey,
        actuals: usize,
    ) -> Vec<(TypeBindingId, ActualSource)> {
        let Some(formals) = self.callable_formals.get(owner) else {
            return Vec::new();
        };
        self.generic_trait_call_arguments
            .get(site)
            .into_iter()
            .flatten()
            .filter_map(|actual| {
                formals.get(actual.slot).map(|formal| {
                    (
                        *formal,
                        ActualSource {
                            candidates: actual.candidates.clone(),
                            actuals,
                        },
                    )
                })
            })
            .collect()
    }

    /// Check the implementation of a stored callable independently of
    /// waits contributed by its transparent arguments. An empty, complete
    /// source contributes no wait and survives ordinary argument forwarding.
    pub(super) fn transparent_environment(
        &self,
        owner: &EffectBody,
        actuals: usize,
        environments: &mut OriginEnvironments,
    ) -> usize {
        let Some(formals) = self.callable_formals.get(owner) else {
            return actuals;
        };
        let params = match owner {
            EffectBody::Declaration(id) => self.fn_sigs.get(id).map(|sig| sig.params.as_slice()),
            EffectBody::Closure(site) => self
                .expr_types
                .get(site)
                .and_then(crate::Ty::callable_signature)
                .map(|(_, params, _)| params),
            _ => None,
        };
        let Some(params) = params else { return actuals };
        let mut bindings = environments.values[actuals].bindings.clone();
        for (formal, param) in formals.iter().rev().zip(params.iter().rev()) {
            if param
                .ty
                .callable_signature()
                .is_some_and(|(caps, _, _)| caps.wait == crate::CallableWait::Parameter)
            {
                bindings.insert(
                    *formal,
                    ActualSource {
                        candidates: IndirectCallCandidates {
                            known: Vec::new(),
                            may_be_unknown: false,
                        },
                        actuals: 0,
                    },
                );
            }
        }
        environments.intern(bindings, environments.types(actuals).clone(), None)
    }

    fn current_task_lifetime(&self) -> TaskLifetime {
        let owner = self.effect_graph.current_body.clone();
        self.task_lifetimes
            .scopes
            .iter()
            .rev()
            .find(|scope| scope.lifetime.owner == owner)
            .map(|scope| scope.lifetime.clone())
            .unwrap_or(TaskLifetime { owner, scope: None })
    }

    pub(super) fn record_task_producer(&mut self, expr: &Expr, span: &Span) {
        let result = match expr {
            Expr::ForkChild { expr } => self.callable_candidates_for_expr(&expr.0, &expr.1),
            Expr::ForkBlock { .. } => self
                .callable_return_candidates
                .get(&EffectBody::Closure(SpanKey::in_module(
                    span,
                    self.current_module_idx,
                )))
                .cloned()
                .unwrap_or_else(IndirectCallCandidates::unknown),
            _ => return,
        };
        self.task_lifetimes.producers.insert(
            SpanKey::in_module(span, self.current_module_idx),
            (self.current_task_lifetime(), result),
        );
    }

    pub(super) fn enter_task_lifetime_scope(&mut self, span: &Span) {
        self.task_lifetimes.scopes.push(LifetimeScope {
            lifetime: TaskLifetime {
                owner: self.effect_graph.current_body.clone(),
                scope: Some(SpanKey::in_module(span, self.current_module_idx)),
            },
            outer: self
                .env
                .visible_bindings()
                .map(|binding| binding.id)
                .collect(),
        });
    }

    pub(super) fn leave_task_lifetime_scope(&mut self, block: &Block, span: &Span) {
        let key = SpanKey::in_module(span, self.current_module_idx);
        let discarded = self.task_lifetimes.discarded_values.contains(&key);
        if let Some(tail) = &block.trailing_expr {
            if !discarded {
                self.record_task_escape(
                    tail,
                    Boundary::Return(TaskLifetime {
                        owner: self.effect_graph.current_body.clone(),
                        scope: Some(SpanKey::in_module(span, self.current_module_idx)),
                    }),
                );
            }
        }
        if block.trailing_expr.is_none() || discarded {
            self.task_lifetimes
                .scope_results
                .insert(SpanKey::in_module(span, self.current_module_idx));
        }
        let scope = self
            .task_lifetimes
            .scopes
            .pop()
            .expect("entered task lifetime");
        for id in scope.outer {
            let Some(binding) = self.env.binding_by_id(id) else {
                continue;
            };
            if binding.is_moved || binding.released_at.is_some() {
                continue;
            }
            let candidates = self.live_task_value_candidates(
                &binding.ty,
                &binding.value_candidates,
                &binding.moved_places,
            );
            self.task_lifetimes.escapes.push(TaskEscape {
                site: SpanKey::in_module(span, self.current_module_idx),
                candidates,
                binding_type: Some(binding.ty.clone()),
                boundary: Boundary::Return(scope.lifetime.clone()),
                module: self.current_module.clone(),
            });
        }
    }

    fn live_task_value_candidates(
        &self,
        ty: &crate::Ty,
        source: &IndirectCallCandidates,
        moved: &[crate::env::MovedPlace],
    ) -> IndirectCallCandidates {
        if moved.is_empty() {
            return source.clone();
        }
        let ty = self.subst.resolve(ty);
        let crate::Ty::Named { head, args } = &ty else {
            return source.clone();
        };
        let (Some(owner), Some(definition)) = (head.nominal(), self.ty_type_def(&ty)) else {
            return source.clone();
        };
        let mut retained = Vec::new();
        for (index, name) in definition.field_order.iter().enumerate() {
            let selected: Vec<_> = moved
                .iter()
                .filter(|place| place.path.first() == Some(name))
                .collect();
            if selected.iter().any(|place| place.path.len() == 1) {
                continue;
            }
            let candidates = source.project_member(Some(owner), index);
            let nested: Vec<_> = selected
                .iter()
                .map(|place| crate::env::MovedPlace {
                    path: place.path[1..].to_vec(),
                    moved_at: place.moved_at.clone(),
                })
                .collect();
            if let Some(field) = definition.fields.get(name) {
                retained.push(self.live_task_value_candidates(
                    &self.instantiate_type_def_member(field, &definition.type_params, args),
                    &candidates,
                    &nested,
                ));
            }
        }
        IndirectCallCandidates::sequence(retained)
    }

    pub(super) fn record_task_actor_transfer(&mut self, expr: &Expr, span: &Span) {
        let ty = if matches!(expr, Expr::SpawnLambdaActor { .. }) {
            crate::Ty::Unit
        } else {
            self.expr_types
                .get(&SpanKey::in_module(span, self.current_module_idx))
                .cloned()
                .unwrap_or(crate::Ty::Error)
        };
        self.record_task_escape(&(expr.clone(), span.clone()), Boundary::Actor(ty));
    }

    pub(super) fn record_task_return(&mut self, value: &Spanned<Expr>) {
        if matches!(&value.0, Expr::Block(body) if body.trailing_expr.is_none()) {
            return;
        }
        if let Some(owner) = self.effect_graph.current_body.clone() {
            let candidates = self.callable_candidates_for_expr(&value.0, &value.1);
            self.callable_return_candidates
                .entry(owner)
                .and_modify(|existing| existing.join(candidates.clone()))
                .or_insert(candidates);
        }
        self.record_task_escape(
            value,
            Boundary::Return(TaskLifetime {
                owner: self.effect_graph.current_body.clone(),
                scope: None,
            }),
        );
    }

    fn record_task_escape(&mut self, value: &Spanned<Expr>, boundary: Boundary) {
        let candidates = self.callable_candidates_for_expr(&value.0, &value.1);
        self.task_lifetimes.escapes.push(TaskEscape {
            site: SpanKey::in_module(&value.1, self.current_module_idx),
            candidates,
            binding_type: None,
            boundary,
            module: self.current_module.clone(),
        });
    }

    pub(super) fn finish_task_lifetimes(
        &mut self,
        flows: &HashMap<SpanKey, Vec<CallableArgumentFlow>>,
    ) {
        let mut environments = OriginEnvironments::default();
        for flow in flows.values().flatten() {
            environments
                .formal_sources
                .entry(flow.formal)
                .or_default()
                .push(flow.candidates.clone());
        }
        let actuals = environments.intern(Actuals::default(), HashMap::default(), None);
        let mut escapes = std::mem::take(&mut self.task_lifetimes.escapes);
        let recorded_escapes = escapes.len();
        // Library bodies settled their own escapes without an
        // error. Unless a root callable reaches a dependency formal, a root
        // escape is the only one whose origins can differ.
        let memo = self.finalization_memo.shared();
        if let Some(memo) = memo
            .as_ref()
            .filter(|memo| memo.effects.flows_hold_for(flows))
        {
            escapes.drain(..memo.task_escapes);
            self.task_lifetimes
                .scope_results
                .extend(memo.task_scope_results.iter().cloned());
        }
        if !self.task_lifetimes.producers.is_empty() {
            // Settle every root before emitting diagnostics. A later root may
            // contribute another incoming edge to a shared recursive context.
            for escape in &escapes {
                if escape
                    .binding_type
                    .as_ref()
                    .or_else(|| self.expr_types.get(&escape.site))
                    .is_none_or(|ty| self.task_carrier_type(ty, &mut environments.task_carriers))
                {
                    self.solve_task_origins(&escape.candidates, actuals, &mut environments, None);
                }
            }
        }
        for TaskEscape {
            site,
            candidates,
            binding_type,
            boundary,
            module,
        } in escapes
        {
            let structural =
                matches!(&boundary, Boundary::Actor(ty) if self.subst.resolve(ty).contains_task());
            let may_carry_task = binding_type
                .as_ref()
                .or_else(|| self.expr_types.get(&site))
                .is_none_or(|ty| self.task_carrier_type(ty, &mut environments.task_carriers));
            if !structural
                && (!may_carry_task
                    || !self.task_candidates_escape(
                        &candidates,
                        &boundary,
                        actuals,
                        &mut environments,
                    ))
            {
                if let Boundary::Return(TaskLifetime {
                    scope: Some(scope), ..
                }) = &boundary
                {
                    self.task_lifetimes.scope_results.insert(scope.clone());
                }
                continue;
            }
            let message = match boundary {
                Boundary::Actor(_) => "a scoped task handle cannot escape to an actor, including through a captured callable or aggregate. Await the task in its scope and send the result",
                Boundary::Return(_) => "a task handle cannot outlive its scope, including through a returned callable or aggregate. Await the task before leaving its scope and return the result",
            };
            let mut error = crate::error::TypeError::new(
                TypeErrorKind::TaskEscape,
                site.start..site.end,
                message,
            );
            error.source_module = module;
            self.errors.push(error);
        }
        if let Some(memo) = self.finalization_memo.record() {
            memo.task_escapes = recorded_escapes;
            memo.task_scope_results
                .clone_from(&self.task_lifetimes.scope_results);
        }
    }

    fn task_carrier_type(&self, ty: &crate::Ty, known: &mut HashMap<crate::Ty, bool>) -> bool {
        self.origin_carrier_type(ty, known, OriginCarrierQuery::TaskEscape)
    }

    fn origin_carrier_type(
        &self,
        ty: &crate::Ty,
        known: &mut HashMap<crate::Ty, bool>,
        query: OriginCarrierQuery,
    ) -> bool {
        let root = self.subst.resolve(ty);
        if let Some(carries) = known.get(&root) {
            return *carries;
        }
        let mut dependents: HashMap<crate::Ty, Vec<crate::Ty>> = HashMap::default();
        let mut carries = HashSet::default();
        let mut expanded = HashSet::default();
        let mut active: HashMap<crate::NominalId, crate::Ty> = HashMap::default();
        let mut pending = vec![(root.clone(), false)];
        while let Some((ty, leaving)) = pending.pop() {
            let nominal = match &ty {
                crate::Ty::Named { head, .. } => head.nominal(),
                _ => None,
            };
            if leaving {
                if let Some(nominal) = nominal {
                    active.remove(&nominal);
                }
                continue;
            }
            if !expanded.insert(ty.clone()) {
                continue;
            }
            dependents.entry(ty.clone()).or_default();
            if let Some(known) = known.get(&ty) {
                if *known {
                    carries.insert(ty);
                }
                continue;
            }
            if nominal.is_some_and(|nominal| active.get(&nominal).is_some_and(|other| other != &ty))
            {
                // Expansive generic recursion cannot establish absence of a
                // relevant origin. Exact recursive types remain graph cycles.
                carries.insert(ty);
                continue;
            }
            let (direct, children) = self.origin_carrier_members(&ty, query);
            if direct {
                carries.insert(ty.clone());
            }
            if let Some(nominal) = nominal {
                active.insert(nominal, ty.clone());
                pending.push((ty.clone(), true));
            }
            for child in children {
                dependents
                    .entry(child.clone())
                    .or_default()
                    .push(ty.clone());
                // A dependency row is not evidence that its type was expanded.
                pending.push((child, false));
            }
        }
        let mut pending: Vec<_> = carries.iter().cloned().collect();
        while let Some(ty) = pending.pop() {
            for dependent in &dependents[&ty] {
                if carries.insert(dependent.clone()) {
                    pending.push(dependent.clone());
                }
            }
        }
        for ty in dependents.keys() {
            known.insert(ty.clone(), carries.contains(ty));
        }
        known[&root]
    }

    fn origin_carrier_members(
        &self,
        ty: &crate::Ty,
        query: OriginCarrierQuery,
    ) -> (bool, Vec<crate::Ty>) {
        use crate::{BuiltinType, Ty};
        let session = match query {
            OriginCarrierQuery::Effects(session) => Some(session),
            OriginCarrierQuery::TaskEscape => None,
        };
        let effects = session.is_some();
        if session.is_some_and(|session| {
            session
                .cleanup_type_targets(ty, &HashMap::default(), true)
                .iter()
                .any(|target| {
                    matches!(
                        target,
                        CleanupTarget::Callable { .. }
                            | CleanupTarget::Body { .. }
                            | CleanupTarget::Unknown(_)
                    )
                })
        }) {
            return (true, Vec::new());
        }
        match ty {
            Ty::Function { .. } | Ty::GenericCallable { .. } => (true, Vec::new()),
            Ty::Tuple(values) => (false, values.clone()),
            Ty::Array(value, _) | Ty::Slice(value) => (false, vec![(**value).clone()]),
            Ty::Named { head, args } => {
                if (effects && (head.is_actor() || head.builtin().is_some()))
                    || matches!(
                        head.builtin(),
                        Some(
                            BuiltinType::Option
                                | BuiltinType::Result
                                | BuiltinType::Vec
                                | BuiltinType::HashMap
                                | BuiltinType::HashSet
                                | BuiltinType::Rc
                                | BuiltinType::Weak
                        )
                    )
                {
                    return (false, args.clone());
                }
                let Some(nominal) = head.nominal() else {
                    return (true, Vec::new());
                };
                let Some(declaration) = crate::value_class::ClassDeclarations::declared_type(
                    &self.class_declarations(),
                    nominal,
                )
                .map(std::borrow::Cow::into_owned) else {
                    return (true, Vec::new());
                };
                if declaration.type_params.len() != args.len()
                    || (!effects
                        && (declaration.is_opaque
                            || declaration.marker != crate::DeclarationMarker::None))
                {
                    return (true, Vec::new());
                }
                (
                    false,
                    declaration
                        .members
                        .iter()
                        .map(|field| {
                            self.instantiate_type_def_member(
                                &field.to_ty(),
                                &declaration.type_params,
                                args,
                            )
                        })
                        .collect(),
                )
            }
            Ty::String | Ty::Bytes | Ty::CancellationToken | Ty::Never => (false, Vec::new()),
            ty if ty.is_primitive() => (false, Vec::new()),
            _ if effects => {
                let mut children = Vec::new();
                ty.for_each_child(&mut |child| children.push(child.clone()));
                (false, children)
            }
            _ => (true, Vec::new()),
        }
    }

    pub(super) fn value_candidates_have_marker(
        &self,
        ty: &crate::Ty,
        candidates: &IndirectCallCandidates,
        marker: crate::traits::MarkerTrait,
        flows: &HashMap<SpanKey, Vec<CallableArgumentFlow>>,
        graph: &EffectGraph,
    ) -> bool {
        let mut environments = OriginEnvironments {
            generator_send: marker == crate::traits::MarkerTrait::Send,
            ..OriginEnvironments::default()
        };
        Self::seed_value_sources(flows, &mut environments);
        let actuals = environments.intern(Actuals::default(), HashMap::default(), None);
        self.value_marker(
            ty,
            candidates,
            marker,
            actuals,
            &mut HashSet::default(),
            &mut environments,
            graph,
        )
    }

    #[expect(
        clippy::too_many_lines,
        clippy::too_many_arguments,
        reason = "reuse canonical value projections and their exact call environments"
    )]
    fn value_marker(
        &self,
        ty: &crate::Ty,
        candidates: &IndirectCallCandidates,
        marker: crate::traits::MarkerTrait,
        actuals: usize,
        seen: &mut HashSet<(SpanKey, usize)>,
        environments: &mut OriginEnvironments,
        graph: &EffectGraph,
    ) -> bool {
        let ty = self.subst.resolve(ty);
        if self.type_has_marker(&ty, marker) {
            return true;
        }
        let captures_have_marker =
            |site: &SpanKey,
             actuals,
             seen: &mut HashSet<_>,
             environments: &mut OriginEnvironments| {
                if !seen.insert((site.clone(), actuals)) {
                    return false;
                }
                let proven = self
                    .closure_capture_facts
                    .get(site)
                    .is_some_and(|captures| {
                        captures.iter().all(|capture| {
                            self.value_marker(
                                &capture.ty,
                                &capture.value_candidates,
                                marker,
                                actuals,
                                seen,
                                environments,
                                graph,
                            )
                        })
                    });
                seen.remove(&(site.clone(), actuals));
                proven
            };
        if let crate::Ty::Closure {
            identity: EffectBody::Closure(site),
            ..
        } = ty.callable_body()
        {
            return captures_have_marker(site, actuals, seen, environments);
        }
        match &ty {
            generator
                if generator.as_generator().is_some()
                    && marker == crate::traits::MarkerTrait::Send =>
            {
                let Some(source) =
                    self.generator_value_type(generator, candidates, actuals, environments, graph)
                else {
                    return false;
                };
                self.type_has_marker(&source, marker)
            }
            crate::Ty::Function { .. } | crate::Ty::GenericCallable { .. }
                if marker != crate::traits::MarkerTrait::Send =>
            {
                let (origins, complete) =
                    self.resolve_callable_values(candidates, actuals, environments, Some(graph));
                complete
                    && !origins.is_empty()
                    && origins.iter().all(|origin| match &origin.candidate {
                        CallableCandidate::Declaration(_) => true,
                        CallableCandidate::Closure(site) => {
                            captures_have_marker(site, origin.actuals, seen, environments)
                        }
                        _ => false,
                    })
            }
            crate::Ty::Tuple(fields) => fields.iter().enumerate().all(|(index, ty)| {
                let projected = candidates.project_member(None, index);
                self.value_marker(ty, &projected, marker, actuals, seen, environments, graph)
            }),
            crate::Ty::Named { head, args } => {
                if self.registry.denies_marker(*head, marker) {
                    return false;
                }
                let Some(owner) = head.nominal() else {
                    return false;
                };
                let Some(definition) = self.head_type_def(*head) else {
                    return false;
                };
                if !matches!(
                    definition.kind,
                    super::TypeDefKind::Struct | super::TypeDefKind::Record
                ) || definition.fields.is_empty()
                {
                    return false;
                }
                definition
                    .field_order
                    .iter()
                    .enumerate()
                    .all(|(index, name)| {
                        let Some(ty) = definition.fields.get(name) else {
                            return false;
                        };
                        let ty =
                            self.instantiate_type_def_member(ty, &definition.type_params, args);
                        let projected = candidates.project_member(Some(owner), index);
                        self.value_marker(
                            &ty,
                            &projected,
                            marker,
                            actuals,
                            seen,
                            environments,
                            graph,
                        )
                    })
            }
            _ => false,
        }
    }

    fn task_candidates_escape(
        &self,
        candidates: &IndirectCallCandidates,
        boundary: &Boundary,
        actuals: usize,
        environments: &mut OriginEnvironments,
    ) -> bool {
        if self.task_lifetimes.producers.is_empty() {
            return false;
        }
        let mut pending = self.solve_task_origins(candidates, actuals, environments, None);
        let mut seen = HashSet::default();
        while let Some(origin) = pending.pop() {
            if !seen.insert(origin.clone()) {
                continue;
            }
            match &origin.candidate {
                CallableCandidate::TaskProducer(site) => {
                    if self
                        .task_lifetimes
                        .producers
                        .get(site)
                        .is_some_and(|(lifetime, _)| match boundary {
                            Boundary::Actor(_) => true,
                            Boundary::Return(closing) => {
                                lifetime.owner == closing.owner
                                    && (closing.scope.is_none() || lifetime.scope == closing.scope)
                            }
                        })
                    {
                        return true;
                    }
                }
                CallableCandidate::Closure(site) => {
                    if let Some(captures) = self.closure_capture_facts.get(site) {
                        for capture in captures {
                            pending.extend(self.solve_task_origins(
                                &capture.value_candidates,
                                origin.actuals,
                                environments,
                                None,
                            ));
                        }
                    }
                }
                _ => {}
            }
        }
        false
    }

    fn solve_task_origins(
        &self,
        candidates: &IndirectCallCandidates,
        actuals: usize,
        environments: &mut OriginEnvironments,
        graph: Option<&EffectGraph>,
    ) -> Vec<ValueOrigin> {
        self.solve_value_origins(candidates, actuals, &[], environments, graph)
    }

    fn solve_value_origins(
        &self,
        candidates: &IndirectCallCandidates,
        actuals: usize,
        projections: &[Projection],
        environments: &mut OriginEnvironments,
        graph: Option<&EffectGraph>,
    ) -> Vec<ValueOrigin> {
        Self::task_value_origins(candidates, actuals, projections, environments);
        while let Some(id) = environments.origins.pending.pop_front() {
            environments.origins.nodes[id].queued = false;
            let (candidate, projections, actuals) = environments.origins.nodes[id].query.clone();
            environments.origins.current = Some(id);
            let incomplete = environments.incomplete;
            let origins =
                self.task_value_origin(&candidate, actuals, &projections, environments, graph);
            let incomplete = environments.incomplete != incomplete;
            environments.origins.current = None;
            for origin in &origins {
                if let CallableCandidate::Closure(site) = &origin.candidate {
                    if environments.prepared_captures.insert(origin.clone()) {
                        if let Some(captures) = self.closure_capture_facts.get(site) {
                            for capture in captures {
                                Self::task_value_origins(
                                    &capture.value_candidates,
                                    origin.actuals,
                                    &[],
                                    environments,
                                );
                            }
                        }
                    }
                }
            }
            let node = &mut environments.origins.nodes[id];
            let before = node.origins.len();
            node.origins.extend(origins);
            let changed = incomplete && !node.incomplete;
            node.incomplete |= incomplete;
            if changed || node.origins.len() != before {
                let dependents: Vec<_> = node.dependents.iter().copied().collect();
                for dependent in dependents {
                    let node = &mut environments.origins.nodes[dependent];
                    if !node.queued {
                        node.queued = true;
                        environments.origins.pending.push_back(dependent);
                    }
                }
            }
        }
        Self::task_value_origins(candidates, actuals, projections, environments)
    }

    /// Read a settled origin node and carry its incompleteness to the reader.
    fn read_origins(
        candidate: &CallableCandidate,
        projections: &[Projection],
        actuals: usize,
        environments: &mut OriginEnvironments,
    ) -> Vec<ValueOrigin> {
        let (origins, incomplete) = environments.origins.read(candidate, projections, actuals);
        if incomplete {
            environments.incomplete += 1;
        }
        origins
    }

    fn task_value_origins(
        candidates: &IndirectCallCandidates,
        actuals: usize,
        projections: &[Projection],
        environments: &mut OriginEnvironments,
    ) -> Vec<ValueOrigin> {
        if candidates.may_be_unknown {
            environments.incomplete += 1;
        }
        let mut origins: Vec<_> = candidates
            .known
            .iter()
            .flat_map(|candidate| Self::read_origins(candidate, projections, actuals, environments))
            .collect();
        let mut unique = HashSet::default();
        origins.retain(|origin| unique.insert(origin.clone()));
        origins
    }

    #[expect(
        clippy::too_many_lines,
        reason = "exhaustive checked value projection graph"
    )]
    fn task_value_origin(
        &self,
        candidate: &CallableCandidate,
        actuals: usize,
        projections: &[Projection],
        environments: &mut OriginEnvironments,
        graph: Option<&EffectGraph>,
    ) -> Vec<ValueOrigin> {
        let descendants = projections.last() == Some(&Projection::Descendants);
        match candidate {
            CallableCandidate::Erasure { .. }
                if projections.last() == Some(&Projection::ErasureBoundary) =>
            {
                vec![ValueOrigin {
                    candidate: candidate.clone(),
                    actuals,
                }]
            }
            CallableCandidate::Erasure { value, .. } => {
                Self::task_value_origins(value, actuals, projections, environments)
            }
            CallableCandidate::Formal(formal) => {
                let mut sources =
                    if let Some(source) = environments.values[actuals].bindings.get(formal) {
                        vec![source.clone()]
                    } else {
                        let mut parents = environments
                            .recursive_parents
                            .get(&actuals)
                            .cloned()
                            .unwrap_or_default();
                        parents.extend(environments.values[actuals].parent);
                        if parents.is_empty() {
                            environments.read_formals.insert(*formal);
                            environments
                                .formal_sources
                                .get(formal)
                                .into_iter()
                                .flatten()
                                .map(|candidates| ActualSource {
                                    candidates: candidates.clone(),
                                    actuals,
                                })
                                .collect()
                        } else {
                            parents
                                .into_iter()
                                .map(|actuals| ActualSource {
                                    candidates: IndirectCallCandidates::single(
                                        CallableCandidate::Formal(*formal),
                                    ),
                                    actuals,
                                })
                                .collect()
                        }
                    };
                if let Some(recursive) = environments.recursive_sources.get(&(*formal, actuals)) {
                    sources.extend(recursive.iter().cloned());
                }
                if sources.is_empty() {
                    environments.incomplete += 1;
                }
                sources
                    .iter()
                    .flat_map(|source| {
                        Self::task_value_origins(
                            &source.candidates,
                            source.actuals,
                            projections,
                            environments,
                        )
                    })
                    .collect()
            }
            CallableCandidate::LoopInput { site, binding } => self
                .loop_value_candidates
                .get(&(site.clone(), *binding))
                .map_or_else(Vec::new, |candidates| {
                    Self::task_value_origins(candidates, actuals, projections, environments)
                }),
            CallableCandidate::CallResult(_) | CallableCandidate::CallWriteback(_) => {
                self.task_call_origins(candidate, actuals, projections, environments, graph)
            }
            CallableCandidate::Field {
                receiver,
                owner,
                index,
            } => {
                if environments.generator_send
                    && self
                        .type_defs
                        .get(owner)
                        .and_then(|definition| {
                            let name = definition.field_order.get(*index as usize)?;
                            definition.fields.get(name)
                        })
                        .is_some_and(|field| field.as_generator().is_some())
                {
                    environments.incomplete += 1;
                    return Vec::new();
                }
                let mut path = projections.to_vec();
                if !descendants {
                    path.push(Projection::Field(*owner, *index));
                }
                Self::read_origins(receiver, &path, actuals, environments)
            }
            CallableCandidate::AnyMember(receiver) => {
                environments.incomplete += 1;
                let mut origins = vec![ValueOrigin {
                    candidate: candidate.clone(),
                    actuals,
                }];
                origins.extend(Self::read_origins(
                    receiver,
                    &[Projection::Descendants],
                    actuals,
                    environments,
                ));
                origins
            }
            CallableCandidate::SequenceItem(receiver) => {
                let mut path = projections.to_vec();
                if !descendants {
                    path.push(Projection::SequenceItem);
                }
                Self::read_origins(receiver, &path, actuals, environments)
            }
            CallableCandidate::Element { receiver, index } => {
                let mut path = projections.to_vec();
                if !descendants {
                    path.push(Projection::Element(*index));
                }
                Self::read_origins(receiver, &path, actuals, environments)
            }
            CallableCandidate::TaskResult(task) => {
                let mut path = projections.to_vec();
                if !descendants {
                    path.push(Projection::TaskResult);
                }
                Self::read_origins(task, &path, actuals, environments)
            }
            CallableCandidate::Sequence(values) => {
                if let Some((Projection::Element(index), rest)) = projections.split_last() {
                    values.get(*index).map_or_else(Vec::new, |value| {
                        Self::task_value_origins(value, actuals, rest, environments)
                    })
                } else {
                    let path = projections
                        .strip_suffix(&[Projection::SequenceItem])
                        .unwrap_or(projections);
                    values
                        .iter()
                        .flat_map(|value| {
                            Self::task_value_origins(value, actuals, path, environments)
                        })
                        .collect()
                }
            }
            CallableCandidate::Aggregate(site)
                if self.expr_types.get(site).is_some_and(|ty| {
                    !self.task_carrier_type(ty, &mut environments.task_carriers)
                }) =>
            {
                Vec::new()
            }
            CallableCandidate::Aggregate(site) => self
                .aggregate_field_candidates
                .get(site)
                .map_or_else(Vec::new, |fields| {
                    let selected = projections.split_last();
                    fields
                        .iter()
                        .filter(|field| match selected {
                            Some((Projection::Field(owner, index), _)) => {
                                field.owner == *owner && field.index == *index
                            }
                            Some((Projection::Element(index), _)) => field.index as usize == *index,
                            _ => true,
                        })
                        .flat_map(|field| {
                            Self::task_value_origins(
                                &field.candidates,
                                actuals,
                                if descendants {
                                    projections
                                } else {
                                    selected.map_or(projections, |(_, rest)| rest)
                                },
                                environments,
                            )
                        })
                        .collect()
                }),
            CallableCandidate::TaskProducer(site) if descendants => {
                let mut origins = vec![ValueOrigin {
                    candidate: candidate.clone(),
                    actuals,
                }];
                if let Some((_, result)) = self.task_lifetimes.producers.get(site) {
                    origins.extend(Self::task_value_origins(
                        result,
                        actuals,
                        projections,
                        environments,
                    ));
                }
                origins
            }
            CallableCandidate::TaskProducer(site)
                if projections.last() == Some(&Projection::TaskResult) =>
            {
                self.task_lifetimes
                    .producers
                    .get(site)
                    .map_or_else(Vec::new, |(_, result)| {
                        Self::task_value_origins(
                            result,
                            actuals,
                            &projections[..projections.len() - 1],
                            environments,
                        )
                    })
            }
            CallableCandidate::TaskProducer(_)
            | CallableCandidate::Closure(_)
            | CallableCandidate::GeneratorBlock(_)
            | CallableCandidate::Generator(_)
            | CallableCandidate::GeneratorCall(_)
            | CallableCandidate::Declaration(_)
                if projections.is_empty() || descendants =>
            {
                vec![ValueOrigin {
                    candidate: candidate.clone(),
                    actuals,
                }]
            }
            _ => Vec::new(),
        }
    }

    fn dynamic_iterator_receiver(&self, site: &SpanKey) -> Option<&IndirectCallCandidates> {
        let CallTarget::DynamicVtable { method, .. } =
            self.dyn_trait_method_calls.get(site)?.target
        else {
            return None;
        };
        if self
            .lang_items
            .get(crate::LangItem::IteratorNext.key())?
            .method_id
            != Some(method)
        {
            return None;
        }
        self.generic_trait_call_arguments
            .get(site)?
            .iter()
            .find(|arg| arg.slot == 0)
            .map(|arg| &arg.candidates)
    }

    fn task_call_origins(
        &self,
        candidate: &CallableCandidate,
        actuals: usize,
        projections: &[Projection],
        environments: &mut OriginEnvironments,
        graph: Option<&EffectGraph>,
    ) -> Vec<ValueOrigin> {
        let (site, receiver_output) = match candidate {
            CallableCandidate::CallResult(site) => (site, false),
            CallableCandidate::CallWriteback(site) => (site, true),
            _ => return Vec::new(),
        };
        if receiver_output && projections.last() == Some(&Projection::ErasureBoundary) {
            if let Some(receiver) = self.dynamic_iterator_receiver(site) {
                let origins =
                    Self::task_value_origins(receiver, actuals, projections, environments);
                // Iterator.next advances a generator in place. Keep the
                // producer for close. Other mutable implementations may
                // replace their contents.
                if origins.iter().all(|origin| {
                    matches!(&origin.candidate,
                    CallableCandidate::Erasure { site, .. }
                    if self.dyn_trait_coercions.get(site).is_some_and(|coercion|
                        coercion.concrete_type.as_generator().is_some()))
                }) {
                    return origins;
                }
            }
        }
        if let Some(pending) = self.pending_callable_arguments.get(site) {
            return self.task_pending_call_origins(
                site,
                receiver_output,
                pending,
                actuals,
                projections,
                environments,
                graph,
            );
        }
        self.task_static_trait_call_origins(
            site,
            receiver_output,
            actuals,
            projections,
            environments,
        )
    }

    #[expect(
        clippy::too_many_arguments,
        reason = "forwards checked call context and projection state"
    )]
    fn task_pending_call_origins(
        &self,
        site: &SpanKey,
        receiver_output: bool,
        pending: &super::types::PendingCallableArguments,
        actuals: usize,
        projections: &[Projection],
        environments: &mut OriginEnvironments,
        graph: Option<&EffectGraph>,
    ) -> Vec<ValueOrigin> {
        let callees = match &pending.callee {
            PendingCallableTarget::Declaration(id) => {
                IndirectCallCandidates::single(CallableCandidate::Declaration(*id))
            }
            PendingCallableTarget::Indirect(callees) => callees.clone(),
        };
        Self::task_value_origins(&callees, actuals, &[], environments)
            .into_iter()
            .flat_map(|callee| {
                let (owner, call_types) = match callee.candidate {
                    CallableCandidate::Declaration(id) => {
                        let caller_types = environments.values[actuals].types.clone();
                        let receiver_ty = graph
                            .and_then(|graph| {
                                graph.calls.get(&EffectCallSite::Authored(site.clone()))
                            })
                            .and_then(|invocation| invocation.receiver.as_ref());
                        let call_types = self.call_cleanup_substitutions(
                            id,
                            &EffectCallSite::Authored(site.clone()),
                            receiver_ty,
                            &caller_types,
                        );
                        (EffectBody::Declaration(id), call_types)
                    }
                    CallableCandidate::Closure(closure_site) => (
                        EffectBody::Closure(closure_site),
                        environments.values[callee.actuals].types.clone(),
                    ),
                    CallableCandidate::AnyMember(_) => {
                        environments.incomplete += 1;
                        return vec![callee];
                    }
                    _ => return Vec::new(),
                };
                let arguments = self.task_call_arguments(&owner, pending, actuals);
                self.resolve_call_target_origins(
                    site,
                    receiver_output,
                    CallTargetBinding {
                        owner: &owner,
                        callee_actuals: callee.actuals,
                        arguments,
                        call_types,
                    },
                    projections,
                    environments,
                )
            })
            .collect()
    }

    fn task_static_trait_call_origins(
        &self,
        site: &SpanKey,
        receiver_output: bool,
        actuals: usize,
        projections: &[Projection],
        environments: &mut OriginEnvironments,
    ) -> Vec<ValueOrigin> {
        let Some((declaring_trait, method, receiver_param, trait_args)) =
            (match self.method_call_rewrites.get(site) {
                Some(MethodCallRewrite::StaticTraitDispatch {
                    target:
                        CallTarget::StaticTraitMethod {
                            declaring_trait,
                            method,
                        },
                    receiver_type_param,
                    trait_args,
                    ..
                }) => Some((
                    *declaring_trait,
                    *method,
                    *receiver_type_param,
                    trait_args.as_slice(),
                )),
                Some(MethodCallRewrite::BinderStaticCall(call)) => {
                    if let CallTarget::StaticTraitMethod {
                        declaring_trait,
                        method,
                    } = call.target
                    {
                        Some((
                            declaring_trait,
                            method,
                            call.self_param,
                            call.trait_args.as_slice(),
                        ))
                    } else {
                        None
                    }
                }
                _ => None,
            })
        else {
            environments.incomplete += 1;
            return Vec::new();
        };
        let caller_types = environments.values[actuals].types.clone();
        let Some((declaration, applied_types)) = self.instantiate_static_trait_target(
            &EffectCallSite::Authored(site.clone()),
            declaring_trait,
            method,
            &crate::Ty::param(receiver_param),
            trait_args,
            &caller_types,
        ) else {
            environments.incomplete += 1;
            return Vec::new();
        };
        let owner = EffectBody::Declaration(declaration);
        let arguments = self.generic_call_arguments(&owner, site, actuals);
        self.resolve_call_target_origins(
            site,
            receiver_output,
            CallTargetBinding {
                owner: &owner,
                callee_actuals: 0,
                arguments,
                call_types: applied_types,
            },
            projections,
            environments,
        )
    }

    /// A helper can return a fresh generator with an inferred frame, but
    /// returning a written input cannot recover the caller's original proof.
    fn erase_written_generator_inputs(
        &self,
        owner: &EffectBody,
        arguments: &mut [(TypeBindingId, ActualSource)],
    ) {
        let EffectBody::Declaration(id) = owner else {
            return;
        };
        let (Some(formals), Some(sig)) = (self.callable_formals.get(owner), self.fn_sigs.get(id))
        else {
            return;
        };
        for (formal, param) in formals.iter().rev().zip(sig.params.iter().rev()) {
            if param.ty.as_generator().is_none() {
                continue;
            }
            if let Some((_, source)) = arguments.iter_mut().find(|(binding, _)| binding == formal) {
                source.candidates = IndirectCallCandidates::unknown();
            }
        }
    }

    fn resolve_call_target_origins(
        &self,
        site: &SpanKey,
        receiver_output: bool,
        binding: CallTargetBinding<'_>,
        projections: &[Projection],
        environments: &mut OriginEnvironments,
    ) -> Vec<ValueOrigin> {
        let CallTargetBinding {
            owner,
            callee_actuals,
            mut arguments,
            call_types,
        } = binding;
        if environments.generator_send {
            self.erase_written_generator_inputs(owner, &mut arguments);
        }
        let outputs = if receiver_output {
            &self.callable_receiver_outputs
        } else {
            &self.callable_return_candidates
        };
        let Some(returns) = outputs.get(owner) else {
            environments.incomplete += 1;
            return Vec::new();
        };
        let Some(call_actuals) =
            Self::task_call_context(owner, callee_actuals, arguments, call_types, environments)
        else {
            environments.incomplete += 1;
            return Vec::new();
        };
        if !receiver_output
            && projections.is_empty()
            && returns
                .known
                .iter()
                .any(|candidate| matches!(candidate, CallableCandidate::Generator(_)))
        {
            return vec![ValueOrigin {
                candidate: CallableCandidate::GeneratorCall(site.clone()),
                actuals: call_actuals,
            }];
        }
        Self::task_value_origins(returns, call_actuals, projections, environments)
    }

    fn task_call_arguments(
        &self,
        owner: &EffectBody,
        pending: &super::types::PendingCallableArguments,
        actuals: usize,
    ) -> Vec<(TypeBindingId, ActualSource)> {
        let mut arguments = Vec::new();
        if let Some(formals) = self.callable_formals.get(owner) {
            let offset = usize::from(
                pending.receiver.is_some() && formals.len() == pending.arguments.len() + 1,
            );
            if offset != 0 {
                arguments.push((
                    formals[0],
                    ActualSource {
                        candidates: pending.receiver.clone().expect("receiver offset"),
                        actuals,
                    },
                ));
            }
            for (index, actual) in pending.arguments.iter().enumerate() {
                let slot = index + offset;
                if let Some(formal) = formals.get(slot) {
                    arguments.push((
                        *formal,
                        ActualSource {
                            candidates: actual.clone(),
                            actuals,
                        },
                    ));
                }
            }
        }
        arguments
    }

    fn task_call_context(
        owner: &EffectBody,
        actuals: usize,
        arguments: Vec<(TypeBindingId, ActualSource)>,
        call_types: HashMap<crate::ParamHead, crate::Ty>,
        environments: &mut OriginEnvironments,
    ) -> Option<usize> {
        let current = environments.origins.current.expect("call origin transfer");
        let context_key = (owner.clone(), actuals);
        if let Some(context) = environments
            .origins
            .call_contexts
            .get(&current)
            .and_then(|contexts| contexts.get(&context_key))
        {
            return Some(*context);
        }
        let context = match environments.origins.recursive_call_context(
            owner,
            &call_types,
            current,
            &environments.values,
        ) {
            RecursiveCall::Exact(context) => {
                // Recursive applications add incoming edges to the existing context.
                // Caller bindings and captured lexical environments retain their
                // identities instead of being overwritten by a new invocation.
                for (formal, source) in arguments {
                    if environments
                        .recursive_sources
                        .entry((formal, context))
                        .or_default()
                        .insert(source)
                    {
                        environments.origins.invalidate_formal(formal, context);
                    }
                }
                if matches!(owner, EffectBody::Closure(_))
                    && actuals != context
                    && environments
                        .recursive_parents
                        .entry(context)
                        .or_default()
                        .insert(actuals)
                {
                    environments.origins.invalidate_environment(context);
                }
                context
            }
            RecursiveCall::Expanding => return None,
            RecursiveCall::None => {
                let parent = matches!(owner, EffectBody::Closure(_)).then_some(actuals);
                environments.intern(arguments.into_iter().collect(), call_types, parent)
            }
        };
        environments
            .origins
            .call_contexts
            .entry(current)
            .or_default()
            .insert(context_key, context);
        Some(context)
    }
}

impl Checker {
    /// Only a closure invoked entirely in its lexical scope has a closed
    /// set of arguments. A declaration's parameters are symbolic until a
    /// call binds them in the value graph.
    pub(super) fn generator_environments(&self) -> OriginEnvironments {
        let mut environments = Self::value_environments(&HashMap::default());
        environments.generator_send = true;
        for call in self.pending_callable_arguments.values() {
            let PendingCallableTarget::Indirect(targets) = &call.callee else {
                continue;
            };
            for target in &targets.known {
                let CallableCandidate::Closure(site) = target else {
                    continue;
                };
                if !self
                    .closure_escape_facts
                    .get(site)
                    .is_some_and(|fact| fact.kind == super::ClosureEscapeKind::Local)
                {
                    continue;
                }
                let Some(formals) = self
                    .callable_formals
                    .get(&EffectBody::Closure(site.clone()))
                else {
                    continue;
                };
                for (formal, argument) in formals.iter().zip(&call.arguments) {
                    environments
                        .formal_sources
                        .entry(*formal)
                        .or_default()
                        .push(argument.clone());
                }
            }
        }
        environments
    }
}

impl CleanupSession<'_> {
    pub(super) fn callable_environment(
        &self,
        owner: &EffectBody,
        site: Option<&SpanKey>,
        (types, actuals): (&HashMap<crate::ParamHead, crate::Ty>, usize),
        receiver: Option<IndirectCallCandidates>,
        environments: &mut OriginEnvironments,
    ) -> usize {
        let mut arguments = site
            .and_then(|site| {
                self.pending_callable_arguments
                    .get(site)
                    .map(|pending| self.task_call_arguments(owner, pending, actuals))
            })
            .unwrap_or_default();
        if let Some(receiver) = receiver {
            if let Some(formal) = self
                .callable_formals
                .get(owner)
                .and_then(|formals| formals.first())
            {
                arguments.retain(|(binding, _)| binding != formal);
                arguments.push((
                    *formal,
                    ActualSource {
                        candidates: receiver,
                        actuals,
                    },
                ));
            }
        }
        if arguments.is_empty() {
            if let Some(site) = site {
                arguments = self.generic_call_arguments(owner, site, actuals);
            }
        }
        let parameters = match owner {
            EffectBody::Declaration(declaration) => self
                .fn_sigs
                .get(declaration)
                .map(|signature| signature.params.clone()),
            EffectBody::Closure(site) => self
                .expr_types
                .get(site)
                .and_then(|ty| ty.callable_signature())
                .map(|(_, params, _)| params.to_vec()),
            _ => None,
        };
        if let (Some(formals), Some(parameters)) = (self.callable_formals.get(owner), parameters) {
            if let Some(offset) = formals.len().checked_sub(parameters.len()) {
                let closed: HashSet<_> = formals
                    .iter()
                    .skip(offset)
                    .zip(parameters)
                    .filter_map(|(formal, parameter)| {
                        let ty = self
                            .subst
                            .resolve(&parameter.ty)
                            .substitute_type_params_parallel(types);
                        (!self.effect_origin_carrier_type(&ty, &mut environments.effect_carriers))
                            .then_some(*formal)
                    })
                    .collect();
                arguments.retain(|(formal, _)| !closed.contains(formal));
            }
        }
        // Forwarding a formal preserves its existing source environment. This
        // also makes ordinary recursive forwarding a finite instance.
        for (_, source) in &mut arguments {
            if source.candidates.known.is_empty() && !source.candidates.may_be_unknown {
                source.actuals = 0;
            }
            let mut seen = HashSet::default();
            while let [CallableCandidate::Formal(formal)] = source.candidates.known.as_slice() {
                if source.candidates.may_be_unknown || !seen.insert((*formal, source.actuals)) {
                    break;
                }
                let Some(parent) = environments.values[source.actuals].bindings.get(formal) else {
                    break;
                };
                *source = parent.clone();
            }
        }
        let parent = matches!(owner, EffectBody::Closure(_)).then_some(actuals);
        environments.intern(arguments.into_iter().collect(), types.clone(), parent)
    }

    /// The effect query reads cleanup targets through this session, whose
    /// class facts persist while the checker is frozen for effect solving.
    fn effect_origin_carrier_type(
        &self,
        ty: &crate::Ty,
        cache: &mut HashMap<crate::Ty, bool>,
    ) -> bool {
        self.origin_carrier_type(ty, cache, OriginCarrierQuery::Effects(self))
    }
}
