//! Instantiate effect dependencies once and propagate suspension to their users.

use super::super::task_lifetimes::OriginEnvironments;
use super::super::CallableCandidate;
use super::{
    CallTarget, Checker, EffectBody, EffectCallSite, EffectGraph, Invocation, MethodCallRewrite,
    SpanKey,
};
use crate::check::cleanup_effects::{CleanupSession, CleanupTarget};
use crate::check::expressions::ty_specialization_bound_violation;
use crate::{layered::Rows, LayeredMap, ParamHead, Ty};
use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};
use std::cell::RefCell;
use std::collections::{BTreeMap, VecDeque};

type Actuals = HashMap<ParamHead, Ty>;
/// Type arguments by binder, in binder order.
type Arguments = Vec<(ParamHead, Ty)>;

#[derive(Clone, Copy)]
struct Application<'a> {
    types: &'a Actuals,
    values: usize,
    unknown: bool,
}

pub(in crate::check) fn contains_type(ty: &Ty, needle: &Ty) -> bool {
    let mut pending = vec![ty];
    while let Some(ty) = pending.pop() {
        if ty == needle {
            return true;
        }
        ty.for_each_child(&mut |child| pending.push(child));
    }
    false
}

/// How many times one chain of instances may ask for a larger instance of the
/// same body before it counts as polymorphic recursion.
const MAX_INSTANCE_GROWTH: usize = 4;

/// The instances on refused chains whose search for the specialization
/// bound is kept. Past it, an instance is solved in full.
const MAX_BOUND_SEARCH: usize = 1024;

/// The instances solved in their own caller's value environment, on top of
/// [`CONTEXTS_PER_CALL`] for each call in the program.
///
/// An argument that is a call result keeps its caller's environment, so two
/// calls in each function of a chain give the last one an environment for
/// every path. Past the budget, an instance is solved in the context-free
/// environment (see [`EffectSolver::widen_values`]).
const CONTEXT_BUDGET: usize = 4096;
const CONTEXTS_PER_CALL: usize = 32;

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
enum Demand {
    Cleanup,
    Exact,
}

type Parameters = HashMap<ParamHead, Demand>;

fn type_parameters(ty: &Ty, parameters: &mut Parameters, demand: Demand) {
    let mut pending = vec![ty];
    while let Some(ty) = pending.pop() {
        if let Ty::Named {
            head: crate::TypeHead::Param(parameter),
            ..
        } = ty
        {
            parameters
                .entry(*parameter)
                .and_modify(|current| *current = (*current).max(demand))
                .or_insert(demand);
        }
        ty.for_each_child(&mut |child| pending.push(child));
    }
}

fn cleanup_parameters(targets: impl IntoIterator<Item = CleanupTarget>) -> Parameters {
    let mut parameters = Parameters::default();
    for target in targets {
        match target {
            CleanupTarget::Body { type_args, .. } => {
                // A user-defined close can dispatch on the concrete receiver.
                for ty in type_args {
                    type_parameters(&ty, &mut parameters, Demand::Exact);
                }
            }
            CleanupTarget::Unknown(ty) => type_parameters(&ty, &mut parameters, Demand::Cleanup),
            CleanupTarget::Callable { ty, .. } if ty.as_generator().is_some() => {
                type_parameters(&ty, &mut parameters, Demand::Exact);
            }
            CleanupTarget::Callable { .. } | CleanupTarget::Suspends => {}
        }
    }
    parameters
}

struct ParameterTransfer {
    owner: EffectBody,
    actuals: Actuals,
    inherited: bool,
}

/// Demand flows backwards through checked substitutions. Cleanup-only
/// parameters need their release effects; executable dispatch retains types.
///
/// `settled` owners already carry their final demands in `parameters` and
/// `values`: library bodies never call a root body, so demand
/// only flows from them to the new owners scanned here.
fn effect_parameters(
    checker: &CleanupSession<'_>,
    graph: &EffectGraph,
    (mut parameters, mut values): (HashMap<EffectBody, Parameters>, HashSet<EffectBody>),
    settled: &HashSet<EffectBody>,
) -> (HashMap<EffectBody, Parameters>, HashSet<EffectBody>) {
    let mut users: HashMap<EffectBody, Vec<ParameterTransfer>> = HashMap::default();
    let empty = Actuals::default();
    for release in graph
        .releases
        .iter()
        .filter(|release| !settled.contains(&release.owner))
    {
        let targets = checker.cleanup_effect_targets(release, &empty, true);
        if targets.iter().any(|target| {
            matches!(
                target,
                CleanupTarget::Callable { .. } | CleanupTarget::Body { .. }
            )
        }) {
            values.insert(release.owner.clone());
        }
        for (parameter, demand) in cleanup_parameters(targets) {
            parameters
                .entry(release.owner.clone())
                .or_default()
                .entry(parameter)
                .and_modify(|current| *current = (*current).max(demand))
                .or_insert(demand);
        }
    }
    for body in graph
        .once_releases
        .keys()
        .filter(|body| !settled.contains(*body))
    {
        let targets = checker.once_cleanup_targets(body, graph, &empty, true);
        if targets.iter().any(|target| {
            matches!(
                target,
                CleanupTarget::Callable { .. } | CleanupTarget::Body { .. }
            )
        }) {
            values.insert(body.clone());
        }
        for (parameter, demand) in cleanup_parameters(targets) {
            parameters
                .entry(body.clone())
                .or_default()
                .entry(parameter)
                .and_modify(|current| *current = (*current).max(demand))
                .or_insert(demand);
        }
    }
    for (site, call) in &graph.calls {
        let Some(owner) = call
            .owner
            .as_ref()
            .filter(|owner| !settled.contains(*owner))
        else {
            continue;
        };
        let demands = parameters.entry(owner.clone()).or_default();
        if let Some(ty) = graph.generator_pull(site) {
            values.insert(owner.clone());
            type_parameters(ty, demands, Demand::Exact);
        }
        if matches!(
            checker.effect_call_target(site),
            Some(CallTarget::IndirectFunctionValue | CallTarget::StaticTraitMethod { .. })
        ) || (checker.effect_call_target(site).is_none()
            && matches!(
                site.authored_span()
                    .and_then(|key| checker.method_call_rewrites.get(key)),
                Some(
                    MethodCallRewrite::RecordFnFieldCall { .. }
                        | MethodCallRewrite::BuiltinVecHigherOrder { .. }
                )
            ))
        {
            values.insert(owner.clone());
        }
        let target = call_parameter_transfer(checker, site, call, demands);
        if let Some((body, actuals, inherited)) = target {
            users.entry(body).or_default().push(ParameterTransfer {
                owner: owner.clone(),
                actuals,
                inherited,
            });
        }
    }
    add_default_transfers(graph, &mut users);
    propagate_parameter_demands(checker, &mut parameters, &users);
    let mut pending: Vec<_> = values.iter().cloned().collect();
    while let Some(body) = pending.pop() {
        for user in users.get(&body).into_iter().flatten() {
            if values.insert(user.owner.clone()) {
                pending.push(user.owner.clone());
            }
        }
    }
    (parameters, values)
}

/// A default forwards the receiver and trait arguments to its source
/// body. Method parameters retain their original identities.
fn add_default_transfers(
    graph: &EffectGraph,
    users: &mut HashMap<EffectBody, Vec<ParameterTransfer>>,
) {
    for (owner, (body, actuals)) in &graph.defaults {
        users
            .entry(body.clone())
            .or_default()
            .push(ParameterTransfer {
                owner: owner.clone(),
                actuals: actuals.clone(),
                inherited: true,
            });
    }
}

fn call_parameter_transfer(
    checker: &CleanupSession<'_>,
    site: &EffectCallSite,
    call: &Invocation,
    parameters: &mut Parameters,
) -> Option<(EffectBody, Actuals, bool)> {
    let empty = Actuals::default();
    if matches!(
        checker.effect_call_target(site),
        Some(CallTarget::StaticTraitMethod { .. })
    ) {
        if let Some(receiver) = &call.receiver {
            type_parameters(&checker.subst.resolve(receiver), parameters, Demand::Exact);
        }
        if let Some(trait_args) = checker.effect_trait_args(site) {
            for ty in trait_args {
                type_parameters(ty, parameters, Demand::Exact);
            }
        }
    }
    if let Some(element) = try_send_element(checker, site, call) {
        type_parameters(&element, parameters, Demand::Exact);
    }
    match checker.effect_call_target(site) {
        Some(
            CallTarget::User(id)
            | CallTarget::ImplMethod(id)
            | CallTarget::StaticTraitMethod { method: id, .. },
        ) => Some((
            EffectBody::Declaration(*id),
            checker.call_cleanup_substitutions(*id, site, call.receiver.as_ref(), &empty),
            false,
        )),
        target
            if matches!(target, Some(CallTarget::IndirectFunctionValue))
                || (target.is_none()
                    && matches!(
                        site.authored_span()
                            .and_then(|key| checker.method_call_rewrites.get(key)),
                        Some(
                            MethodCallRewrite::RecordFnFieldCall { .. }
                                | MethodCallRewrite::BuiltinVecHigherOrder { .. }
                        )
                    )) =>
        {
            call.callee.as_ref().and_then(|ty| {
                let ty = checker.subst.resolve(ty);
                type_parameters(&ty, parameters, Demand::Exact);
                match ty.callable_body() {
                    Ty::Closure { identity, .. } => {
                        Some((identity.clone(), Actuals::default(), true))
                    }
                    _ => None,
                }
            })
        }
        _ => None,
    }
}

/// A failed non-parking send destroys the element it acquired.
fn try_send_element(checker: &Checker, site: &EffectCallSite, call: &Invocation) -> Option<Ty> {
    match checker.effect_call_target(site)? {
        CallTarget::Runtime(crate::RuntimeCallFamily::StreamTrySendLayout)
        | CallTarget::DeclaredRuntime {
            family: crate::RuntimeCallFamily::StreamTrySendLayout,
            ..
        } => checker
            .subst
            .resolve(call.receiver.as_ref()?)
            .as_sink()
            .cloned(),
        _ => None,
    }
}

fn propagate_parameter_demands(
    checker: &CleanupSession<'_>,
    parameters: &mut HashMap<EffectBody, Parameters>,
    users: &HashMap<EffectBody, Vec<ParameterTransfer>>,
) {
    let empty = Actuals::default();
    let mut pending: VecDeque<_> = parameters
        .iter()
        .flat_map(|(body, parameters)| {
            parameters
                .iter()
                .map(|(parameter, demand)| (body.clone(), *parameter, *demand))
        })
        .collect();
    while let Some((body, parameter, demand)) = pending.pop_front() {
        if let Some(users) = users.get(&body) {
            for user in users {
                let mut demanded = Parameters::default();
                if let Some(ty) = user.actuals.get(&parameter) {
                    if demand == Demand::Exact {
                        type_parameters(ty, &mut demanded, Demand::Exact);
                    } else {
                        demanded =
                            cleanup_parameters(checker.cleanup_type_targets(ty, &empty, true));
                    }
                } else if user.inherited {
                    demanded.insert(parameter, demand);
                }
                for (parameter, demand) in demanded {
                    let current = parameters.entry(user.owner.clone()).or_default();
                    if current
                        .get(&parameter)
                        .is_none_or(|previous| *previous < demand)
                    {
                        current.insert(parameter, demand);
                        pending.push_back((user.owner.clone(), parameter, demand));
                    }
                }
            }
        }
    }
}

fn cleanup_argument(checker: &CleanupSession<'_>, ty: &Ty) -> Ty {
    let mut pending = vec![ty];
    let mut parts = Vec::new();
    let mut seen = HashSet::default();
    while let Some(ty) = pending.pop() {
        match ty {
            Ty::Tuple(fields) => pending.extend(fields.iter().rev()),
            Ty::Array(element, size) if *size != 0 => pending.push(element),
            Ty::Named { head, args }
                if matches!(
                    head.builtin(),
                    Some(
                        crate::BuiltinType::Vec
                            | crate::BuiltinType::VecIter
                            | crate::BuiltinType::HashMapIter
                            | crate::BuiltinType::HashMap
                            | crate::BuiltinType::HashSet
                            | crate::BuiltinType::Rc
                            | crate::BuiltinType::Option
                            | crate::BuiltinType::Result
                    )
                ) =>
            {
                pending.extend(args.iter().rev());
            }
            Ty::Var(_) | Ty::AssocType { .. } => {
                if seen.insert(ty.clone()) {
                    parts.push(ty.clone());
                }
            }
            _ => {
                // A type that only releases its parameters stands for them.
                let targets = checker.cleanup_type_targets(ty, &Actuals::default(), true);
                let released: Option<Vec<_>> = targets
                    .iter()
                    .map(|target| match target {
                        CleanupTarget::Unknown(part) => Checker::bare_param(part).map(|_| part),
                        _ => None,
                    })
                    .collect();
                for part in released.unwrap_or_else(|| vec![ty]) {
                    if seen.insert(part.clone()) {
                        parts.push(part.clone());
                    }
                }
            }
        }
    }
    match parts.len() {
        0 => Ty::Unit,
        1 => parts.pop().expect("one cleanup component"),
        _ => Ty::Tuple(parts),
    }
}

fn body_order(body: &EffectBody) -> (u8, u32, usize, usize) {
    match body {
        EffectBody::Declaration(id) => (0, id.index_u32(), 0, 0),
        EffectBody::Generator(id) => (1, id.index_u32(), 0, 0),
        EffectBody::Closure(key) => (2, key.module_idx, key.start, key.end),
        EffectBody::GeneratorBlock(key) => (3, key.module_idx, key.start, key.end),
    }
}

/// An authored method ends before the runtime releases its remaining fields.
/// Check what its calls can do independently of the conservative effects
/// used to schedule destruction of streams, tasks and generic payloads.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
enum EffectScope {
    Full,
    Calls,
    Captures,
    Interceptor,
}

impl EffectScope {
    fn for_slot(slot: &super::ObligationSlot) -> Self {
        use super::{MethodContract, ObligationSlot};
        match slot {
            ObligationSlot::Method(MethodContract::ResourceClose | MethodContract::RuntimeHook) => {
                Self::Calls
            }
            ObligationSlot::Method(MethodContract::Interceptor) => Self::Interceptor,
            _ => Self::Full,
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
struct Instance {
    body: EffectBody,
    arguments: Vec<(ParamHead, Ty)>,
    unknown: bool,
    scope: EffectScope,
    values: usize,
}

#[derive(Clone, Default)]
struct Node {
    users: Vec<(usize, Option<String>)>,
    witness: Option<String>,
    parent: Option<usize>,
    expanding: bool,
    /// The instance is solved in the context-free value environment.
    widened: bool,
    /// The size of the instance's arguments.
    size: usize,
}

#[derive(Clone, Default)]
struct Dependencies {
    intrinsic: Option<String>,
    bodies: Vec<(Instance, Option<String>)>,
}

/// Most contracts need one witness for the body. Interceptors need one
/// per expression, even when a loop or a release has several edges.
enum DependencySink<'a> {
    Body(&'a mut Dependencies),
    Sites(&'a mut BTreeMap<SpanKey, Dependencies>, &'a SpanKey),
}

impl DependencySink<'_> {
    fn at(&mut self, key: Option<&SpanKey>) -> &mut Dependencies {
        match self {
            Self::Body(all) => all,
            Self::Sites(sites, fallback) => {
                sites.entry(key.unwrap_or(fallback).clone()).or_default()
            }
        }
    }
}

impl Dependencies {
    fn restrict_to_calls(&mut self) {
        self.bodies.retain_mut(|(dependency, _)| {
            if dependency.scope == EffectScope::Captures {
                return false;
            }
            dependency.scope = EffectScope::Calls;
            true
        });
    }

    fn suspends(&mut self, witness: &str) {
        self.intrinsic.get_or_insert_with(|| witness.to_string());
    }

    fn body(&mut self, instance: Instance, witness: &str) {
        self.bodies.push((instance, Some(witness.to_string())));
    }

    fn forward_body(&mut self, instance: Instance) {
        self.bodies.push((instance, None));
    }
}

/// A solved graph's owned answers: the demands, every interned instance and
/// its witness, and the value environments they were solved in. A library revision
/// shares the settled prefix. A new specialization appends its own rows.
#[derive(Clone, Default)]
pub(super) struct EffectProgress {
    parameters: HashMap<EffectBody, Parameters>,
    value_parameters: HashSet<EffectBody>,
    identities: LayeredMap<Instance, usize>,
    body_instances: HashSet<(EffectBody, bool, EffectScope)>,
    instances: Rows<Instance>,
    nodes: Rows<Node>,
    values: OriginEnvironments,
}

impl EffectProgress {
    /// Formals whose context-free sources answered a query in this progress.
    pub(super) fn read_formals(&self) -> &HashSet<crate::env::TypeBindingId> {
        self.values.read_formals()
    }
}

impl std::fmt::Debug for EffectProgress {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("EffectProgress")
            .field("instances", &self.instances.len())
            .finish_non_exhaustive()
    }
}

/// All inputs are frozen after body checking. Node identities include the
/// substitution and unknown-cleanup policy; answers never leak between them.
pub(super) struct EffectSolver<'a> {
    checker: CleanupSession<'a>,
    graph: &'a EffectGraph,
    calls: HashMap<EffectBody, Vec<(&'a EffectCallSite, &'a Invocation)>>,
    releases: HashMap<EffectBody, Vec<&'a super::super::cleanup_effects::CleanupEffect>>,
    parameters: HashMap<EffectBody, Parameters>,
    value_parameters: HashSet<EffectBody>,
    identities: LayeredMap<Instance, usize>,
    body_instances: HashSet<(EffectBody, bool, EffectScope)>,
    instances: Rows<Instance>,
    nodes: Rows<Node>,
    expanded: usize,
    /// How many more instances may keep their caller's value environment.
    contexts_left: usize,
    changed: VecDeque<usize>,
    values: RefCell<OriginEnvironments>,
    /// Whether the calls of an instance on a refused chain reach the
    /// specialization bound, by its body and arguments.
    reaching: RefCell<HashMap<(crate::DefId, Arguments), bool>>,
    /// The instances that construct each obligation's owner, once asked for.
    constructed: Option<super::ConstructionContexts>,
}

impl<'a> EffectSolver<'a> {
    /// A generic library body has no knowledge of the callbacks supplied
    /// by its importers. The concrete call still supplies its own bindings.
    fn local_sources<'f>(
        checker: &'f Checker,
        flows: &'f HashMap<SpanKey, Vec<super::super::CallableArgumentFlow>>,
        settled: Option<&'f HashSet<SpanKey>>,
    ) -> impl Iterator<Item = &'f super::super::CallableArgumentFlow> {
        flows
            .iter()
            .filter(move |(site, _)| settled.is_none_or(|s| !s.contains(*site)))
            .flat_map(move |(site, flows)| {
                flows.iter().filter(move |flow| {
                    flow.callee
                        .library_row()
                        .is_none_or(|(file, _)| checker.span_file_of(file) == Some(site.module_idx))
                })
            })
    }

    pub(super) fn new(
        checker: &'a Checker,
        graph: &'a EffectGraph,
        flows: &HashMap<SpanKey, Vec<super::super::CallableArgumentFlow>>,
    ) -> Self {
        let mut values = Checker::value_environments(&HashMap::default());
        Checker::extend_value_sources(Self::local_sources(checker, flows, None), &mut values);
        Self::start(
            checker,
            graph,
            EffectProgress {
                values,
                ..EffectProgress::default()
            },
            &HashSet::default(),
        )
    }

    /// Continue the library’s solved dependency graph with a root's bodies.
    /// `settled` names the dependency bodies whose answers `progress` holds;
    /// the root's flows must reach only its own formals (the caller checks).
    pub(super) fn resume(
        checker: &'a Checker,
        graph: &'a EffectGraph,
        flows: &HashMap<SpanKey, Vec<super::super::CallableArgumentFlow>>,
        mut progress: EffectProgress,
        settled: &HashSet<EffectBody>,
        settled_flows: &HashSet<SpanKey>,
    ) -> Self {
        Checker::extend_value_sources(
            Self::local_sources(checker, flows, Some(settled_flows)),
            &mut progress.values,
        );
        Self::start(checker, graph, progress, settled)
    }

    /// The owned answers so far, for a library revision to share with programs.
    pub(super) fn into_progress(mut self) -> EffectProgress {
        debug_assert!(self.changed.is_empty() && self.expanded == self.nodes.len());
        self.identities.freeze();
        self.instances.freeze();
        self.nodes.freeze();
        EffectProgress {
            parameters: self.parameters,
            value_parameters: self.value_parameters,
            identities: self.identities,
            body_instances: self.body_instances,
            instances: self.instances,
            nodes: self.nodes,
            values: self.values.into_inner(),
        }
    }

    fn start(
        checker: &'a Checker,
        graph: &'a EffectGraph,
        progress: EffectProgress,
        settled: &HashSet<EffectBody>,
    ) -> Self {
        let checker = CleanupSession::new(checker);
        let mut calls: HashMap<_, Vec<_>> = HashMap::default();
        for (site, invocation) in &graph.calls {
            if let Some(owner) = &invocation.owner {
                calls
                    .entry(owner.clone())
                    .or_default()
                    .push((site, invocation));
            }
        }
        // Source order makes the selected witness stable across hash seeds.
        for calls in calls.values_mut() {
            calls.sort_by_key(|(site, _)| {
                let key = site.diagnostic_span();
                (key.module_idx, key.start, key.end, site.order())
            });
        }
        let mut releases: HashMap<_, Vec<_>> = HashMap::default();
        for release in &graph.releases {
            releases
                .entry(release.owner.clone())
                .or_default()
                .push(release);
        }
        for releases in releases.values_mut() {
            releases.sort_by(|left, right| left.witness.cmp(&right.witness));
        }
        let EffectProgress {
            parameters,
            value_parameters,
            identities,
            body_instances,
            instances,
            nodes,
            values,
        } = progress;
        let (parameters, value_parameters) =
            effect_parameters(&checker, graph, (parameters, value_parameters), settled);
        let mut solver = Self {
            checker,
            graph,
            calls,
            releases,
            parameters,
            value_parameters,
            identities,
            body_instances,
            instances,
            expanded: nodes.len(),
            nodes,
            contexts_left: CONTEXT_BUDGET + CONTEXTS_PER_CALL * graph.calls.len(),
            changed: VecDeque::new(),
            values: RefCell::new(values),
            reaching: RefCell::default(),
            constructed: None,
        };
        // Seed roots before answering any query, so hash-map iteration cannot
        // change which suspending dependency supplies a diagnostic witness.
        let mut bodies: Vec<_> = graph
            .bodies
            .keys()
            .filter(|body| !settled.contains(*body))
            .collect();
        bodies.sort_by_key(|body| body_order(body));
        for body in bodies {
            for unknown in [false, true] {
                solver.intern(Self::instance(
                    body,
                    &Actuals::default(),
                    unknown,
                    EffectScope::Full,
                ));
            }
        }
        solver
    }

    fn instance(
        body: &EffectBody,
        actuals: &Actuals,
        unknown: bool,
        scope: EffectScope,
    ) -> Instance {
        let mut arguments: Vec<_> = actuals.iter().map(|(key, ty)| (*key, ty.clone())).collect();
        arguments.sort_by_key(|(key, _)| key.id);
        Instance {
            body: body.clone(),
            arguments,
            unknown,
            scope,
            values: 0,
        }
    }

    fn instance_size(&self, instance: &Instance) -> usize {
        let schemas = &self.checker.registry.associated_types;
        instance
            .arguments
            .iter()
            .map(|(_, ty)| schemas.type_size(ty))
            .sum()
    }

    fn intern(&mut self, instance: Instance) -> usize {
        self.intern_dependency(instance, None)
    }

    /// Keep the arguments that the effects of `body` depend on.
    fn demanded_arguments(&self, body: &EffectBody, arguments: &mut Vec<(ParamHead, Ty)>) {
        arguments.retain_mut(|(parameter, ty)| {
            match self
                .parameters
                .get(body)
                .and_then(|parameters| parameters.get(parameter))
            {
                Some(Demand::Cleanup) => {
                    *ty = cleanup_argument(&self.checker, ty);
                    true
                }
                Some(Demand::Exact) => true,
                None => false,
            }
        });
    }

    /// Keep the arguments of `instance` that its body's effects depend on.
    /// Whether the instance meets the specialization bound, now or through
    /// the calls of a chain the program is refused for.
    fn erase_arguments(&self, instance: &mut Instance) -> bool {
        // The program is refused for a type this large, and classifying it
        // takes time that grows with it.
        let mut oversized = instance
            .arguments
            .iter()
            .any(|(_, ty)| ty_specialization_bound_violation(ty).is_some());
        if !oversized {
            self.demanded_arguments(&instance.body, &mut instance.arguments);
            // Following such a chain to the bound classifies types of a
            // thousand parts at each call; the answer is the one at the bound.
            oversized = match &instance.body {
                EffectBody::Declaration(body) => {
                    !instance.arguments.is_empty()
                        && self
                            .checker
                            .unbounded_instantiations
                            .declarations
                            .contains(body)
                        && self.reaches_bound(*body, {
                            let mut arguments = instance.arguments.clone();
                            arguments.sort_by_key(|(parameter, _)| parameter.id);
                            arguments
                        })
                }
                _ => false,
            };
        }
        if oversized {
            instance.arguments.clear();
            instance.values = 0;
            instance.unknown = true;
        }
        oversized
    }

    /// Whether the generic calls from `body` with `arguments` reach an
    /// instance past the specialization bound, keeping at each call only
    /// the arguments its effects depend on, as the solver does. An instance
    /// still being searched, or one past the search budget, answers no: it
    /// is then solved in full.
    fn reaches_bound(&self, body: crate::DefId, arguments: Arguments) -> bool {
        let key = (body, arguments);
        if let Some(reaches) = self.reaching.borrow().get(&key) {
            return *reaches;
        }
        if self.reaching.borrow().len() >= MAX_BOUND_SEARCH {
            return false;
        }
        self.reaching.borrow_mut().insert(key.clone(), false);
        let actuals = key.1.iter().cloned().collect::<Actuals>();
        // Only the calls this body makes itself: a closure in it is a body
        // of its own, which need not run.
        let calls = self
            .calls
            .get(&EffectBody::Declaration(body))
            .into_iter()
            .flatten()
            .filter_map(|(site, _)| site.authored_span())
            .map(|span| (span.start, span.end))
            .collect::<HashSet<_>>();
        let reaches = self
            .checker
            .unbounded_callees(body, &actuals)
            .into_iter()
            .filter(|(call, _)| calls.contains(call))
            .any(|(_, (callee, substitution))| {
                let mut arguments: Vec<_> = substitution.into_iter().collect();
                if arguments
                    .iter()
                    .any(|(_, ty)| ty_specialization_bound_violation(ty).is_some())
                {
                    return true;
                }
                self.demanded_arguments(&EffectBody::Declaration(callee), &mut arguments);
                arguments.sort_by_key(|(parameter, _)| parameter.id);
                !arguments.is_empty() && self.reaches_bound(callee, arguments)
            });
        self.reaching.borrow_mut().insert(key, reaches);
        reaches
    }

    /// Whether the effects of `instance` depend on its value environment.
    fn reads_values(&self, instance: &Instance) -> bool {
        self.value_parameters.contains(&instance.body)
            || instance.arguments.iter().any(|(_, ty)| {
                self.checker
                    .cleanup_type_targets(ty, &Actuals::default(), true)
                    .iter()
                    .any(|target| {
                        matches!(
                            target,
                            CleanupTarget::Callable { .. } | CleanupTarget::Body { .. }
                        )
                    })
            })
    }

    fn intern_dependency(&mut self, mut instance: Instance, parent: Option<usize>) -> usize {
        if let EffectBody::Declaration(id) | EffectBody::Generator(id) = instance.body {
            self.checker.defs.require_checked_body(id);
        }
        let oversized = self.erase_arguments(&mut instance);
        if !self.reads_values(&instance) {
            instance.values = 0;
        }
        // Everything a context-free instance reaches is context-free too, so
        // a recursion is solved once for each body and type arguments.
        let mut widened = parent.is_some_and(|parent| self.nodes[parent].widened);
        if widened {
            self.widen_values(&mut instance);
        }
        if let Some(id) = self.identities.get(&instance) {
            return *id;
        }
        if !widened && instance.values != 0 && self.contexts_left == 0 {
            widened = true;
            if let Some(id) = self.widen_values(&mut instance) {
                return id;
            }
        }
        let repeated =
            !self
                .body_instances
                .insert((instance.body.clone(), instance.unknown, instance.scope));
        let mut ancestor = if repeated && (!instance.arguments.is_empty() || instance.values != 0) {
            parent
        } else {
            None
        };
        let mut expanding = oversized;
        // The sizes of this body's instances on the way here, newest first.
        let size = self.instance_size(&instance);
        let mut sizes = vec![size];
        while let Some(id) = ancestor {
            let previous = &self.instances[id];
            if previous.body == instance.body
                && previous.unknown == instance.unknown
                && previous.scope == instance.scope
                && self
                    .values
                    .borrow()
                    .expands(instance.values, previous.values)
            {
                if previous.arguments == instance.arguments {
                    if let Some(id) = self.widen_values(&mut instance) {
                        return id;
                    }
                    // The widened instance is new: it is solved like any
                    // other, and no ancestor's environment nests in its own.
                    widened = true;
                    break;
                }
                expanding = true;
                break;
            }
            if previous.body == instance.body
                && previous.unknown == instance.unknown
                && previous.scope == instance.scope
                && previous.arguments.len() == instance.arguments.len()
                && previous.arguments != instance.arguments
                && previous.arguments.iter().zip(&instance.arguments).all(
                    |((old_parameter, old), (parameter, ty))| {
                        old_parameter == parameter && contains_type(ty, old)
                    },
                )
            {
                expanding = true;
                break;
            }
            if previous.body == instance.body {
                sizes.push(self.nodes[id].size);
            }
            ancestor = self.nodes[id].parent;
        }
        // The arguments of an endless recursion need not contain the previous
        // ones, but their size has no limit.
        let growth = crate::check::generic_schema::count_growth(sizes.into_iter().rev());
        expanding |= growth > MAX_INSTANCE_GROWTH;
        // The program is already refused, and following every call of an
        // endless recursion takes exponential time.
        expanding |= matches!(
            &instance.body,
            EffectBody::Declaration(body)
                if self.checker.registry.associated_types.unbounded.contains(body)
        );
        if !widened && instance.values != 0 {
            self.contexts_left = self.contexts_left.saturating_sub(1);
        }
        let id = self.nodes.len();
        self.identities.insert(instance.clone(), id);
        self.instances.push(instance);
        self.nodes.push(Node {
            parent,
            expanding,
            widened,
            size,
            ..Node::default()
        });
        id
    }

    /// Replace the value environment of a recursive instance, which nests
    /// its caller's, with the context-free one, and answer the instance
    /// already interned there.
    ///
    /// Recursion that wraps a callback at each call, as in
    /// `go(n - 1, move || f() + 1)`, binds its formal to a closure whose own
    /// environment is the caller's, so each level has a new environment and
    /// the instances never repeat. The context-free environment binds no
    /// formal. A formal read in it resolves to every argument any call site
    /// passes for that formal, each read again in the same environment
    /// (`formal_sources` in `task_value_origins`). Every environment a call
    /// chain can build binds a formal to one of those arguments, so the
    /// callables this instance can reach include the ones any level of the
    /// recursion reaches. Suspension only grows with the callables reached,
    /// so the answer here is no less than at any level, and a formal with no
    /// recorded argument still counts as waiting. The environment is finite,
    /// so the recursion closes on this instance and the least fixed point
    /// decides it. The type arguments stay as they are.
    ///
    /// The instances a context-free instance reaches are widened the same
    /// way. Their own environments would nest in the context-free one and
    /// differ along every call path, and the recursion would be solved again
    /// for each of them.
    fn widen_values(&mut self, instance: &mut Instance) -> Option<usize> {
        let mut values = self.values.borrow_mut();
        let types = values.types(instance.values).clone();
        instance.values = Checker::origin_type_environment(&types, 0, &mut values);
        self.identities.get(instance).copied()
    }

    fn mark(&mut self, id: usize, witness: String) {
        if self.nodes[id].witness.is_none() {
            self.nodes.adopt(id).witness = Some(witness);
            self.changed.push_back(id);
        }
    }

    /// A boolean least fixed point: cycles start false and become true only
    /// through a suspending dependency. Each node and edge is processed once.
    fn solve(&mut self) {
        while self.expanded < self.nodes.len() {
            let id = self.expanded;
            self.expanded += 1;
            if self.nodes[id].expanding {
                // Polymorphic recursion can require infinitely many concrete
                // instances. Preserve safety with a conservative effect at
                // that edge; irrelevant arguments have already been erased.
                self.mark(
                    id,
                    "generic recursion with growing type arguments".to_string(),
                );
                continue;
            }
            let instance = self.instances[id].clone();
            let mut dependencies = Dependencies::default();
            self.dependencies(&instance, DependencySink::Body(&mut dependencies));
            if let Some(witness) = dependencies.intrinsic {
                self.mark(id, witness);
                continue;
            }
            if instance.scope == EffectScope::Calls {
                dependencies.restrict_to_calls();
            }
            for (dependency, witness) in dependencies.bodies {
                let dependency = self.intern_dependency(dependency, Some(id));
                // A settled library node can never change its answer. Read
                // its witness below without adding a program-owned reverse
                // edge to the shared graph.
                if let Some(node) = self.nodes.local_row_mut(dependency) {
                    node.users.push((id, witness.clone()));
                }
                if let Some(dep_witness) = self.nodes[dependency].witness.clone() {
                    self.mark(id, witness.unwrap_or(dep_witness));
                }
            }
        }
        while let Some(id) = self.changed.pop_front() {
            let Some(dep_witness) = self.nodes[id].witness.clone() else {
                continue;
            };
            for (user, witness) in self.nodes[id].users.clone() {
                self.mark(user, witness.unwrap_or_else(|| dep_witness.clone()));
            }
        }
    }

    pub(super) fn body(&mut self, body: &EffectBody, unknown: bool) -> Option<String> {
        let id = self.intern(Self::instance(
            body,
            &Actuals::default(),
            unknown,
            EffectScope::Full,
        ));
        self.solve();
        self.nodes[id].witness.clone()
    }

    pub(super) fn invocation(&mut self, site: &EffectCallSite, invocation: &Invocation) -> bool {
        let mut dependencies = Dependencies::default();
        self.invocation_dependencies(
            site,
            invocation,
            Application {
                types: &Actuals::default(),
                values: 0,
                unknown: false,
            },
            &mut dependencies,
        );
        self.wait_witness(dependencies).is_some()
    }

    pub(super) fn generator_may_wait(
        &mut self,
        candidates: &super::super::IndirectCallCandidates,
    ) -> bool {
        let mut dependencies = Dependencies::default();
        self.generator_dependencies(
            Some(candidates),
            Application {
                types: &Actuals::default(),
                values: 0,
                unknown: true,
            },
            "generator release",
            &mut dependencies,
        );
        self.wait_witness(dependencies).is_some()
    }

    /// A stored generator parameter can have both waiting and non-waiting
    /// callers. Identify the actuals that introduced the wait.
    pub(super) fn generator_obligation(
        &mut self,
        obligation: &super::SuspensionObligation,
        flows: &HashMap<SpanKey, Vec<super::super::CallableArgumentFlow>>,
    ) -> Vec<(SpanKey, Option<String>, String)> {
        let mut failures = Vec::new();
        if let (Some(EffectBody::Declaration(owner)), Some(candidates)) = (
            &obligation.owner,
            self.checker
                .expression_value_candidates
                .get(&obligation.key)
                .cloned(),
        ) {
            // Only attribute a wait to a call if the erased value depends on
            // one of that call's actuals. An unconditional wait belongs here.
            let mut open = Checker::value_environments(&HashMap::default());
            self.checker
                .resolve_callable_values(&candidates, 0, &mut open, Some(self.graph));
            for (site, arguments) in flows {
                if !arguments.iter().any(|argument| {
                    argument.callee == *owner && open.read_formals().contains(&argument.formal)
                }) {
                    continue;
                }
                let types = Actuals::default();
                let values = self.checker.callable_environment(
                    &EffectBody::Declaration(*owner),
                    Some(site),
                    (&types, 0),
                    None,
                    &mut self.values.borrow_mut(),
                );
                let mut dependencies = Dependencies::default();
                self.generator_dependencies(
                    Some(&candidates),
                    Application {
                        types: &types,
                        values,
                        unknown: true,
                    },
                    "next()",
                    &mut dependencies,
                );
                if self.wait_witness(dependencies).is_some() {
                    let source = self
                        .checker
                        .expr_type_source_modules
                        .get(site)
                        .cloned()
                        .flatten();
                    failures.push((site.clone(), source, "next()".into()));
                }
            }
        }
        if failures.is_empty() {
            failures.push((
                obligation.key.clone(),
                obligation.source_module.clone(),
                "next()".into(),
            ));
        }
        failures.sort_by_key(|(site, _, _)| site.start);
        failures
    }

    fn wait_witness(&mut self, dependencies: Dependencies) -> Option<String> {
        let ids: Vec<_> = dependencies
            .bodies
            .into_iter()
            .map(|(instance, witness)| (self.intern(instance), witness))
            .collect();
        self.solve();
        dependencies.intrinsic.or_else(|| {
            ids.into_iter().find_map(|(id, witness)| {
                self.nodes[id]
                    .witness
                    .as_ref()
                    .map(|dep_witness| witness.unwrap_or_else(|| dep_witness.clone()))
            })
        })
    }

    fn apply_obligation_substitutions(
        &self,
        obligation: &super::SuspensionObligation,
        actuals: &mut Actuals,
    ) {
        let EffectBody::Declaration(id) = &obligation.body else {
            return;
        };
        match &obligation.slot {
            // The coercion site selects the trait implementation for a
            // generic function value independently of its enclosing body.
            super::ObligationSlot::Callable(_) => {
                let site = EffectCallSite::Authored(obligation.key.clone());
                if matches!(self.checker.effect_call_target(&site),
                    Some(CallTarget::User(target) | CallTarget::ImplMethod(target)) if target == id)
                {
                    actuals.extend(
                        self.checker
                            .call_cleanup_substitutions(*id, &site, None, actuals),
                    );
                }
            }
            super::ObligationSlot::Dyn {
                receiver,
                impl_args,
                ..
            } => {
                let impl_args: Vec<_> = impl_args
                    .iter()
                    .map(|(parameter, ty)| {
                        let ty = self.checker.subst.resolve(ty);
                        (
                            *parameter,
                            self.checker.instantiate_schema_type(&ty, actuals),
                        )
                    })
                    .collect();
                actuals.extend(
                    self.checker
                        .receiver_cleanup_substitutions(*id, receiver, actuals),
                );
                actuals.extend(impl_args);
                self.checker
                    .complete_associated_schema_substitutions(actuals);
            }
            _ => {}
        }
    }

    /// The instances that construct `owner`, and why they may not be all
    /// of them. The table is built on the first question.
    #[expect(
        clippy::type_complexity,
        reason = "one substitution and entry site for each constructing instance"
    )]
    fn owner_contexts(
        &mut self,
        owner: Option<&EffectBody>,
    ) -> (
        Vec<(Actuals, Option<(SpanKey, Option<String>)>)>,
        Option<(super::Unproven, Option<(SpanKey, Option<String>)>)>,
    ) {
        let Some(owner) = owner else {
            return (vec![(Actuals::default(), None)], None);
        };
        let constructed = self.constructed.get_or_insert_with(|| {
            self.checker.construction_contexts(
                self.graph,
                self.graph
                    .obligations
                    .iter()
                    .filter_map(|obligation| obligation.owner.clone()),
            )
        });
        let (contexts, unproven) = constructed.of(owner);
        (contexts.to_vec(), unproven.cloned())
    }

    pub(super) fn obligation(
        &mut self,
        obligation: &super::SuspensionObligation,
    ) -> Vec<(SpanKey, Option<String>, String)> {
        // Check the open declaration independently of construction. The
        // abstract solve follows all concrete calls, deferring only effects
        // that need a substitution. Report an unconditional wait once.
        if matches!(
            obligation.slot,
            super::ObligationSlot::Method(super::MethodContract::Nowait)
        ) && matches!(obligation.owner, Some(EffectBody::Declaration(id))
                if self.checker.fn_sigs.get(&id).is_some_and(|sig| !sig.type_params.is_empty()))
        {
            if let Some(witness) = self.body(&obligation.body, false) {
                return vec![(
                    obligation.key.clone(),
                    obligation.source_module.clone(),
                    witness,
                )];
            }
        }
        let (contexts, unproven) = self.owner_contexts(obligation.owner.as_ref());
        let mut instances = Vec::new();
        let mut sites = BTreeMap::new();
        let scope = EffectScope::for_slot(&obligation.slot);
        for (mut actuals, boundary) in contexts {
            self.apply_obligation_substitutions(obligation, &mut actuals);
            let mut instance = Self::instance(&obligation.body, &actuals, true, scope);
            let value_types = self.body_value_types(&obligation.body, &actuals);
            if !value_types.is_empty() && self.value_parameters.contains(&obligation.body) {
                instance.values = super::super::Checker::origin_type_environment(
                    &value_types,
                    0,
                    &mut self.values.borrow_mut(),
                );
            }
            if matches!(
                obligation.slot,
                super::ObligationSlot::Callable(_) | super::ObligationSlot::Dyn { .. }
            ) {
                instance.values = self.checker.transparent_environment(
                    &obligation.body,
                    instance.values,
                    &mut self.values.borrow_mut(),
                );
            }
            if scope == EffectScope::Interceptor {
                self.dependencies(
                    &instance,
                    DependencySink::Sites(&mut sites, &obligation.key),
                );
                continue;
            }
            let body = self.intern(instance);
            let captures = obligation.once.then(|| {
                let mut instance =
                    Self::instance(&obligation.body, &actuals, true, EffectScope::Captures);
                if !value_types.is_empty() && self.value_parameters.contains(&obligation.body) {
                    instance.values = super::super::Checker::origin_type_environment(
                        &value_types,
                        0,
                        &mut self.values.borrow_mut(),
                    );
                }
                self.intern(instance)
            });
            instances.push((boundary, body, captures));
        }
        self.solve();
        let mut failures: Vec<_> = instances
            .into_iter()
            .filter_map(|(boundary, body, captures)| {
                let witness = self.nodes[body]
                    .witness
                    .as_ref()
                    .or_else(|| captures.and_then(|id| self.nodes[id].witness.as_ref()))?
                    .clone();
                let (key, source) = boundary
                    .unwrap_or_else(|| (obligation.key.clone(), obligation.source_module.clone()));
                Some((key, source, witness))
            })
            .collect();
        // An instance this could not list may wait.
        if let Some((unproven, entered)) = unproven {
            let (key, source) = entered
                .unwrap_or_else(|| (obligation.key.clone(), obligation.source_module.clone()));
            failures.push((key, source, unproven.reason().to_string()));
        }
        failures.extend(
            self.interceptor_waits(sites)
                .into_iter()
                .map(|(key, witness)| (key, obligation.source_module.clone(), witness)),
        );
        failures
    }

    fn interceptor_waits(
        &mut self,
        sites: BTreeMap<SpanKey, Dependencies>,
    ) -> BTreeMap<SpanKey, String> {
        let mut waits = BTreeMap::new();
        for (key, dependencies) in sites {
            let origin = self.graph.cleanup_origin(&key);
            if origin != &key {
                // A call may wait in its own right, independently of releasing
                // the value it returns. Keep that call at its authored site.
                let mut calls = dependencies.clone();
                calls.restrict_to_calls();
                if let Some(witness) = self.wait_witness(calls) {
                    waits.insert(key, witness);
                    continue;
                }
            }
            if let Some(witness) = self.wait_witness(dependencies) {
                waits.insert(origin.clone(), witness);
            }
        }
        waits
    }

    fn dependencies(&self, instance: &Instance, mut sink: DependencySink<'_>) {
        let actuals = instance.arguments.iter().cloned().collect();
        if instance.scope == EffectScope::Captures {
            for target in self.checker.once_cleanup_targets(
                &instance.body,
                self.graph,
                &actuals,
                instance.unknown,
            ) {
                self.cleanup_dependency(
                    target,
                    Application {
                        types: &actuals,
                        values: instance.values,
                        unknown: instance.unknown,
                    },
                    "implicit release of captured values",
                    sink.at(None),
                );
            }
            return;
        }
        if let Some((source, substitutions)) = self.graph.defaults.get(&instance.body) {
            let mut applied = actuals.clone();
            applied.extend(substitutions.iter().map(|(parameter, ty)| {
                (
                    *parameter,
                    self.checker.instantiate_schema_type(ty, &actuals),
                )
            }));
            let mut body = Self::instance(source, &applied, instance.unknown, instance.scope);
            body.values = instance.values;
            sink.at(None).forward_body(body);
            return;
        }
        if let Some(sites) = self.graph.bodies.get(&instance.body) {
            for (site, witness) in sites {
                sink.at(Some(&site.key)).suspends(witness);
            }
        } else {
            sink.at(None).suspends("an unchecked body");
        }
        if let Some(releases) = self
            .releases
            .get(&instance.body)
            .filter(|_| matches!(instance.scope, EffectScope::Full | EffectScope::Interceptor))
        {
            for release in releases {
                let site = release
                    .site
                    .as_ref()
                    .map(|key| self.graph.cleanup_origin(key));
                for target in
                    self.checker
                        .cleanup_effect_targets(release, &actuals, instance.unknown)
                {
                    self.cleanup_dependency(
                        target,
                        Application {
                            types: &actuals,
                            values: instance.values,
                            unknown: instance.unknown,
                        },
                        &release.witness,
                        sink.at(site),
                    );
                }
            }
        }
        if let Some(calls) = self.calls.get(&instance.body) {
            for (site, invocation) in calls {
                // Handing the turn to the intercepted handler is permitted.
                // Its physical continuation still belongs to the full body.
                if instance.scope == EffectScope::Interceptor
                    && site.authored_span().is_some_and(|key| {
                        matches!(
                            self.checker.actor_delivery_calls.get(key),
                            Some(crate::actor_delivery::ActorDeliveryCall::Intercept(
                                crate::actor_delivery::InterceptorOperation::Proceed
                            ))
                        )
                    })
                {
                    continue;
                }
                // try_send never waits. Its element may need cleanup on refusal.
                if instance.scope == EffectScope::Calls
                    && try_send_element(&self.checker, site, invocation).is_some()
                {
                    continue;
                }
                self.invocation_dependencies(
                    site,
                    invocation,
                    Application {
                        types: &actuals,
                        values: instance.values,
                        unknown: instance.unknown,
                    },
                    sink.at(Some(site.diagnostic_span())),
                );
            }
        }
    }

    fn cleanup_dependency(
        &self,
        target: CleanupTarget,
        application: Application<'_>,
        witness: &str,
        result: &mut Dependencies,
    ) {
        self.cleanup_dependency_inner(
            target,
            application,
            witness,
            result,
            &mut HashSet::default(),
        );
    }

    fn body_value_types(&self, body: &EffectBody, types: &Actuals) -> Actuals {
        let Some(demanded) = self.parameters.get(body) else {
            return Actuals::default();
        };
        let mut filtered: Actuals = types
            .iter()
            .filter(|(parameter, _)| demanded.contains_key(parameter))
            .map(|(parameter, ty)| (*parameter, ty.clone()))
            .collect();
        self.checker
            .complete_associated_schema_substitutions(&mut filtered);
        filtered
    }

    fn cleanup_body_instance(
        &self,
        body: &EffectBody,
        type_args: &[Ty],
        candidates: super::super::IndirectCallCandidates,
        application: Application<'_>,
    ) -> Instance {
        let actuals = match body {
            EffectBody::Declaration(id) => self
                .checker
                .fn_sigs
                .get(id)
                .and_then(|signature| signature.impl_method.as_ref())
                .and_then(|method| {
                    crate::method_resolution::impl_receiver_substitution(
                        &method.receiver_parameters,
                        &method.receiver_args,
                        type_args,
                    )
                })
                .unwrap_or_default(),
            EffectBody::Closure(_) | EffectBody::Generator(_) | EffectBody::GeneratorBlock(_) => {
                Actuals::default()
            }
        };
        let mut applied = application.types.clone();
        applied.extend(actuals);
        let mut instance = Self::instance(body, &applied, application.unknown, EffectScope::Full);
        let value_types = self.body_value_types(body, &applied);
        instance.values = self.checker.callable_environment(
            body,
            None,
            (&value_types, application.values),
            Some(candidates),
            &mut self.values.borrow_mut(),
        );
        instance
    }

    fn cleanup_dependency_inner(
        &self,
        target: CleanupTarget,
        application: Application<'_>,
        witness: &str,
        result: &mut Dependencies,
        active: &mut HashSet<(SpanKey, usize)>,
    ) {
        let Application {
            types: enclosing,
            values,
            ..
        } = application;
        match target {
            CleanupTarget::Body {
                body,
                type_args,
                candidates,
                ..
            } => {
                result.body(
                    self.cleanup_body_instance(&body, &type_args, candidates, application),
                    witness,
                );
            }
            CleanupTarget::Callable { ty, candidates } if ty.as_generator().is_some() => {
                self.generator_dependencies(Some(&candidates), application, witness, result);
            }
            CleanupTarget::Callable { ty, candidates } => {
                if let Ty::Closure { identity, .. } = ty.callable_body() {
                    let mut instance =
                        Self::instance(identity, enclosing, true, EffectScope::Captures);
                    instance.values = values;
                    result.body(instance, witness);
                    return;
                }
                let erased = matches!(ty.callable_body(), Ty::TraitObject { .. });
                let (origins, complete) = if erased {
                    self.checker.resolve_erased_values(
                        &candidates,
                        values,
                        &mut self.values.borrow_mut(),
                        Some(self.graph),
                    )
                } else {
                    self.checker.resolve_callable_values(
                        &candidates,
                        values,
                        &mut self.values.borrow_mut(),
                        Some(self.graph),
                    )
                };
                if !complete || origins.is_empty() {
                    result.suspends(witness);
                }
                for origin in origins {
                    match origin.candidate {
                        CallableCandidate::Declaration(_) if !erased => {}
                        CallableCandidate::Erasure { site, value } => {
                            let key = (site.clone(), origin.actuals);
                            if !active.insert(key.clone()) {
                                result.suspends(witness);
                                continue;
                            }
                            if let Some(coercion) = self.checker.dyn_trait_coercions.get(&site) {
                                for target in self.checker.cleanup_known_value_targets(
                                    &coercion.concrete_type,
                                    *value,
                                    enclosing,
                                    true,
                                ) {
                                    self.cleanup_dependency_inner(
                                        target,
                                        Application {
                                            values: origin.actuals,
                                            ..application
                                        },
                                        witness,
                                        result,
                                        active,
                                    );
                                }
                            } else {
                                result.suspends(witness);
                            }
                            active.remove(&key);
                        }
                        CallableCandidate::Closure(site) if !erased => {
                            let mut instance = Self::instance(
                                &EffectBody::Closure(site),
                                enclosing,
                                true,
                                EffectScope::Captures,
                            );
                            instance.values = origin.actuals;
                            result.body(instance, witness);
                        }
                        _ => result.suspends(witness),
                    }
                }
            }
            CleanupTarget::Unknown(_) | CleanupTarget::Suspends => {
                result.suspends(witness);
            }
        }
    }

    /// A pull and an early release both enter the lazy producer. Use the
    /// constructor's bindings, including callbacks passed through helpers.
    fn generator_dependencies(
        &self,
        candidates: Option<&super::super::IndirectCallCandidates>,
        application: Application<'_>,
        witness: &str,
        result: &mut Dependencies,
    ) {
        let Some(candidates) = candidates else {
            result.suspends(witness);
            return;
        };
        let mut values = self.values.borrow_mut();
        let context =
            Checker::origin_type_environment(application.types, application.values, &mut values);
        let (origins, complete) = self.checker.resolve_callable_values(
            candidates,
            context,
            &mut values,
            Some(self.graph),
        );
        if !complete || origins.is_empty() {
            result.suspends(witness);
        }
        for origin in origins {
            let mut add = |body: &EffectBody| {
                let mut instance = Self::instance(
                    body,
                    values.types(origin.actuals),
                    application.unknown,
                    EffectScope::Full,
                );
                instance.values = origin.actuals;
                result.body(instance, witness);
            };
            match origin.candidate {
                CallableCandidate::Generator(id) => add(&EffectBody::Generator(id)),
                CallableCandidate::GeneratorBlock(site) => add(&EffectBody::GeneratorBlock(site)),
                CallableCandidate::GeneratorCall(site) => {
                    match self
                        .checker
                        .expr_types
                        .get(&site)
                        .map(|ty| self.checker.normalize_for_use(ty))
                    {
                        Some(Ty::Generator { producers, .. }) if !producers.is_empty() => {
                            for producer in producers {
                                add(&producer.body);
                            }
                        }
                        _ => result.suspends(witness),
                    }
                }
                _ => result.suspends(witness),
            }
        }
    }

    fn callback_dependencies(
        &self,
        candidates: &super::super::IndirectCallCandidates,
        site: Option<&SpanKey>,
        application: Application<'_>,
        name: &str,
        result: &mut Dependencies,
    ) {
        // Storage, fork and defer constraints are discharged on the incoming
        // argument edges. Do not blame a wrapper for the same wait.
        if !candidates.may_be_unknown && !candidates.known.is_empty() && candidates.known.iter().all(|candidate| matches!(candidate, CallableCandidate::Formal(id) if self.graph.constrained.contains_key(id))) {
            return;
        }
        let (origins, complete) = self.checker.resolve_callable_values(
            candidates,
            application.values,
            &mut self.values.borrow_mut(),
            Some(self.graph),
        );
        if !complete {
            result.suspends(name);
        }
        for origin in origins {
            let body = match origin.candidate {
                CallableCandidate::Declaration(id) => EffectBody::Declaration(id),
                CallableCandidate::Closure(key) => EffectBody::Closure(key),
                _ => {
                    result.suspends(name);
                    continue;
                }
            };
            let mut instance = Self::instance(
                &body,
                application.types,
                application.unknown,
                EffectScope::Full,
            );
            instance.values = if let Some(site) = site {
                let value_types = self.body_value_types(&body, application.types);
                self.checker.callable_environment(
                    &body,
                    Some(site),
                    (&value_types, origin.actuals),
                    None,
                    &mut self.values.borrow_mut(),
                )
            } else {
                origin.actuals
            };
            result.body(instance, name);
        }
    }

    fn callee_dependencies(
        &self,
        site: &EffectCallSite,
        invocation: &Invocation,
        application: Application<'_>,
        result: &mut Dependencies,
    ) {
        let Application {
            types: actuals,
            values,
            unknown,
        } = application;
        match invocation.callee.as_ref().map(|ty| {
            self.checker
                .instantiate_schema_type(&self.checker.subst.resolve(ty), actuals)
                .callable_body()
                .clone()
        }) {
            Some(Ty::Function {
                capabilities,
                params,
                ..
            }) => {
                if capabilities.wait == crate::CallableWait::Parameter {
                    let Some(candidates) = site
                        .authored_span()
                        .and_then(|key| self.checker.indirect_call_candidates.get(key))
                    else {
                        result.suspends(&invocation.name);
                        return;
                    };
                    self.callback_dependencies(
                        candidates,
                        site.authored_span(),
                        application,
                        &invocation.name,
                        result,
                    );
                } else if capabilities.wait == crate::CallableWait::Suspends {
                    result.suspends(&invocation.name);
                } else if let Some(key) = site.authored_span() {
                    // A stored function guarantees its own effect. Its
                    // transparent parameters still contribute at application.
                    for (slot, param) in params.iter().enumerate() {
                        if param
                            .ty
                            .callable_signature()
                            .is_none_or(|(caps, _, _)| caps.wait != crate::CallableWait::Parameter)
                        {
                            continue;
                        }
                        let Some(argument) = self
                            .checker
                            .generic_trait_call_arguments
                            .get(key)
                            .and_then(|args| args.iter().find(|arg| arg.slot == slot))
                        else {
                            result.suspends(&invocation.name);
                            continue;
                        };
                        self.callback_dependencies(
                            &argument.candidates,
                            None,
                            application,
                            &invocation.name,
                            result,
                        );
                    }
                }
            }
            Some(Ty::Closure {
                identity,
                capabilities,
                ..
            }) => {
                let mut instance = Self::instance(&identity, actuals, unknown, EffectScope::Full);
                let value_types = self.body_value_types(&identity, actuals);
                instance.values = self.checker.callable_environment(
                    &identity,
                    site.authored_span(),
                    (&value_types, values),
                    None,
                    &mut self.values.borrow_mut(),
                );
                result.body(instance, &invocation.name);
                if capabilities.call == crate::CallableCallMode::Once {
                    let mut instance =
                        Self::instance(&identity, actuals, unknown, EffectScope::Captures);
                    instance.values = values;
                    result.body(instance, &invocation.name);
                }
            }
            _ => result.suspends(&invocation.name),
        }
    }

    fn direct_call_dependency(
        &self,
        site: &EffectCallSite,
        invocation: &Invocation,
        application: Application<'_>,
        result: &mut Dependencies,
    ) {
        let Some((id, applied)) =
            self.checker
                .instantiated_effect_target(site, invocation, application.types)
        else {
            // A trait bound whose receiver is still a parameter has no
            // selected implementation in the abstract declaration.
            if !application.unknown
                && matches!(
                    self.checker.effect_call_target(site),
                    Some(CallTarget::StaticTraitMethod { .. })
                )
                && invocation
                    .receiver
                    .iter()
                    .chain(self.checker.effect_trait_args(site).into_iter().flatten())
                    .any(|ty| {
                        self.checker
                            .instantiate_schema_type(
                                &self.checker.subst.resolve(ty),
                                application.types,
                            )
                            .has_type_parameters()
                    })
            {
                return;
            }
            result.suspends(&invocation.name);
            return;
        };
        let body = EffectBody::Declaration(id);
        let mut instance = Self::instance(&body, &applied, application.unknown, EffectScope::Full);
        let value_types = self.body_value_types(&body, &applied);
        instance.values = self.checker.callable_environment(
            &body,
            site.authored_span(),
            (&value_types, application.values),
            None,
            &mut self.values.borrow_mut(),
        );
        result.body(instance, &invocation.name);
    }

    fn invocation_dependencies(
        &self,
        site: &EffectCallSite,
        invocation: &Invocation,
        application: Application<'_>,
        result: &mut Dependencies,
    ) {
        if self.graph.generator_pull(site).is_some() {
            let receiver = self
                .checker
                .generic_trait_call_arguments
                .get(site.diagnostic_span())
                .and_then(|args| args.iter().find(|arg| arg.slot == 0))
                .map(|arg| &arg.candidates);
            self.generator_dependencies(receiver, application, &invocation.name, result);
            return;
        }
        if let Some(suspends) = site
            .authored_span()
            .and_then(|key| self.graph.submission_effects.get(key))
        {
            if *suspends {
                result.suspends(&invocation.name);
            }
            return;
        }
        if let Some(element) = try_send_element(&self.checker, site, invocation) {
            for target in
                self.checker
                    .cleanup_type_targets(&element, application.types, application.unknown)
            {
                self.cleanup_dependency(target, application, &invocation.name, result);
            }
            return;
        }
        match self.checker.effect_call_target(site) {
            Some(target) if self.graph.builtin_suspensions.contains(target) => {
                result.suspends(&invocation.name);
            }
            // Every impl is checked at its declaration, even when a generic
            // caller has no concrete receiver yet (e.g. Sink.framed).
            Some(CallTarget::StaticTraitMethod {
                declaring_trait,
                method,
            }) if self
                .checker
                .is_runtime_hook(*declaring_trait, self.checker.defs.name(*method).as_str()) => {}
            Some(CallTarget::IndirectFunctionValue) => {
                self.callee_dependencies(site, invocation, application, result);
            }
            Some(
                CallTarget::User(_)
                | CallTarget::ImplMethod(_)
                | CallTarget::StaticTraitMethod { .. },
            ) => {
                self.direct_call_dependency(site, invocation, application, result);
            }
            Some(CallTarget::Runtime(family) | CallTarget::DeclaredRuntime { family, .. }) => {
                if family.is_async_suspending().is_some() {
                    result.suspends(&invocation.name);
                }
            }
            Some(CallTarget::Extern { declaration, .. }) => {
                if self.checker.extern_table.is_offload(*declaration) {
                    result.suspends(&invocation.name);
                }
            }
            Some(
                CallTarget::RecordConstructor(_)
                | CallTarget::RangeAdapter(_)
                | CallTarget::Builtin { .. }
                | CallTarget::NumericMath(_)
                | CallTarget::RuntimeCollection(_),
            ) => {}
            Some(CallTarget::DynamicVtable { method, .. }) => {
                let effect = site
                    .authored_span()
                    .and_then(|key| self.checker.dyn_trait_method_calls.get(key))
                    .map(|call| call.effect)
                    .or_else(|| match invocation.receiver.as_ref()? {
                        Ty::TraitObject { traits } => self.checker.dyn_slot_effect(traits, *method),
                        _ => None,
                    });
                if effect.is_none_or(|effect| effect == super::super::SlotEffect::Suspends) {
                    result.suspends(&invocation.name);
                }
            }
            Some(CallTarget::Unsupported { .. }) => result.suspends(&invocation.name),
            None => match site
                .authored_span()
                .and_then(|key| self.checker.method_call_rewrites.get(key))
            {
                Some(
                    MethodCallRewrite::RecordFnFieldCall { .. }
                    | MethodCallRewrite::BuiltinVecHigherOrder { .. },
                ) => self.callee_dependencies(site, invocation, application, result),
                Some(MethodCallRewrite::GeneratorNext { .. }) => result.suspends(&invocation.name),
                Some(_) => {}
                None if self.actor_request_is_lazy(site) => {}
                None => result.suspends(&invocation.name),
            },
        }
    }

    /// Constructing a stream does not submit its request until the first pull.
    fn actor_request_is_lazy(&self, site: &EffectCallSite) -> bool {
        use super::super::ActorMethodKind;
        matches!(
            site.authored_span()
                .and_then(|key| self.checker.actor_method_dispatch.get(key)),
            Some(ActorMethodKind::Message { .. } | ActorMethodKind::StreamProducer(..))
        )
    }
}
