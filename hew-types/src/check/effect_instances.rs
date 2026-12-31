//! Discharge written callable effects in the constructing generic instance.

use super::{
    CallTarget, Checker, EffectBody, EffectCallSite, EffectGraph, HashMap, HashSet, Invocation,
    SpanKey, Ty,
};
use crate::check::expressions::ty_specialization_bound_violation;
use std::collections::{BTreeMap, BTreeSet, VecDeque};
use std::rc::Rc;

type Actuals = HashMap<crate::ParamHead, Ty>;
type Entry = (SpanKey, Option<String>);
type Boundary = (Actuals, Option<Entry>);
type Arguments = Vec<(crate::ParamHead, Ty)>;
/// Bodies that build another; `None` owns the calls outside every body.
/// Every method that may fill a trait slot shares the slot's one list.
type Owners = Rc<[Option<EffectBody>]>;

/// The instances of one generic body on a call cycle that this lists before
/// it stops. A body no cycle reaches has as many instances as the program
/// writes, and all of them are listed.
const MAX_RECURSIVE_INSTANCES: usize = 1024;

/// Why the instances that construct a body are not all known. An obligation
/// in such a body is not proven, so it fails.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(in crate::check) enum Unproven {
    /// An instance's type arguments pass the specialization limit.
    Unbounded,
    /// A call cycle builds more instances of the body than are listed.
    Recursive,
    /// A call whose receiver is still a type parameter may reach the body.
    Unselected,
    /// No body is recorded as constructing this closure.
    Unowned,
}

impl Unproven {
    /// What the diagnostic says stands between the obligation and its proof.
    pub(in crate::check) fn reason(self) -> &'static str {
        match self {
            Self::Unbounded => {
                "generic instances whose type arguments grow past the specialization limit"
            }
            Self::Recursive => {
                "more instances than are checked of a generic function that recursion builds"
            }
            Self::Unselected => "an instance whose trait implementation is not selected",
            Self::Unowned => "a closure or generator block with no known constructing body",
        }
    }
}

/// Whether `part` is `whole` or a type inside it.
fn within(part: &Ty, whole: &Ty) -> bool {
    part == whole || whole.any_child(&|child| within(part, child))
}

/// Where the instance `applied` enters generic code, for the diagnostic. An
/// edge that only hands on its own instance's types, whole or in part, keeps
/// the place that instance entered. An edge that brings in a type of its own
/// is the place to look, so a recursive call or a coercion that introduces
/// the type is named instead of the first call of the chain.
fn entering(
    boundary: Option<&Entry>,
    actuals: &Actuals,
    applied: &Actuals,
    here: impl FnOnce() -> Entry,
) -> Entry {
    match boundary {
        Some(boundary)
            if applied
                .values()
                .all(|ty| actuals.values().any(|held| within(ty, held))) =>
        {
            boundary.clone()
        }
        _ => here(),
    }
}

enum TargetSelection {
    Selected(crate::DefId, Actuals),
    /// The call runs another body, or none that the program wrote.
    Other,
    Unresolved,
}

#[derive(Default)]
struct Edges {
    /// Indices of the calls the body makes, in source order.
    calls: BTreeSet<usize>,
    uses: BTreeSet<(SpanKey, crate::DefId)>,
    /// Impl methods the body puts in a trait object's table.
    erasures: BTreeSet<(SpanKey, crate::DefId)>,
    /// Closures and generators the body constructs, which run in its
    /// instance.
    bodies: BTreeSet<EffectBody>,
    /// The trait default body this materialized default runs.
    defaults: BTreeSet<EffectBody>,
}

#[derive(Default)]
struct BodyContexts {
    /// No generic call builds this body: it has the one empty substitution.
    fixed: bool,
    contexts: Vec<Boundary>,
    seen: HashSet<(Arguments, Option<Entry>)>,
    instances: HashSet<Arguments>,
    /// Whether a call cycle builds this body, once that is asked.
    recursive: Option<bool>,
    unproven: Option<(Unproven, Option<Entry>)>,
}

impl BodyContexts {
    fn mark(&mut self, unproven: Unproven, entered: Option<Entry>) {
        if self.unproven.is_none() {
            self.unproven = Some((unproven, entered));
        }
    }
}

/// The generic instances that construct each solved body.
#[derive(Default)]
pub(in crate::check) struct ConstructionContexts {
    bodies: HashMap<EffectBody, BodyContexts>,
    /// The bodies whose instances build each body.
    owners: HashMap<EffectBody, Vec<Owners>>,
}

impl Unproven {
    /// The listed instances stop short of the ones a recursion builds, so
    /// one error for each of them says nothing more.
    pub(in crate::check) fn cuts_instances(self) -> bool {
        matches!(self, Self::Unbounded | Self::Recursive)
    }
}

impl ConstructionContexts {
    /// The instances of `body` and where each enters generic code, with the
    /// reason and call if some instance is missing from them.
    pub(in crate::check) fn of(
        &self,
        body: &EffectBody,
    ) -> (&[Boundary], Option<&(Unproven, Option<Entry>)>) {
        self.bodies.get(body).map_or((&[], None), |entry| {
            (entry.contexts.as_slice(), entry.unproven.as_ref())
        })
    }

    fn insert(
        &mut self,
        body: &EffectBody,
        actuals: Actuals,
        entered: Option<Entry>,
        queue: &mut VecDeque<(Option<EffectBody>, Boundary)>,
    ) {
        // Only a body that can reach a root was discovered.
        let Some(entry) = self.bodies.get_mut(body) else {
            return;
        };
        if entry.fixed
            || entry
                .unproven
                .as_ref()
                .is_some_and(|(unproven, _)| unproven.cuts_instances())
        {
            return;
        }
        let mut arguments: Arguments = actuals.iter().map(|(key, ty)| (*key, ty.clone())).collect();
        arguments.sort_by_key(|(key, _)| key.id);
        if arguments
            .iter()
            .any(|(_, ty)| ty_specialization_bound_violation(ty).is_some())
        {
            entry.unproven = Some((Unproven::Unbounded, entered));
            return;
        }
        if !entry.seen.insert((arguments.clone(), entered.clone())) {
            return;
        }
        entry.instances.insert(arguments);
        if entry.instances.len() > MAX_RECURSIVE_INSTANCES {
            let owners = &self.owners;
            let recursive = *entry.recursive.get_or_insert_with(|| {
                let mut reached = HashSet::default();
                let mut pending = vec![body];
                while let Some(built) = pending.pop() {
                    let lists = owners.get(built).into_iter().flatten();
                    for owner in lists.flat_map(|list| list.iter().flatten()) {
                        if owner == body {
                            return true;
                        }
                        if reached.insert(owner) {
                            pending.push(owner);
                        }
                    }
                }
                false
            });
            if recursive {
                entry.unproven = Some((Unproven::Recursive, entered));
                return;
            }
        }
        entry.contexts.push((actuals.clone(), entered.clone()));
        queue.push_back((Some(body.clone()), (actuals, entered)));
    }
}

/// A coercion site and impl method, with the body that coerces.
type ErasureSite<'a> = (&'a (SpanKey, crate::DefId), &'a Option<EffectBody>);

/// What can build an instance of each declaration.
#[derive(Default)]
struct InstanceSources<'a> {
    /// The calls that name the declaration, as indices into the call list.
    direct: HashMap<crate::DefId, Vec<usize>>,
    /// The calls that name a trait method slot.
    slots: BTreeMap<(crate::DefId, crate::DefId), Vec<usize>>,
    /// The bodies that call each trait method slot a method was matched to.
    slot_owners: HashMap<(crate::DefId, crate::DefId), Owners>,
    /// The places the declaration is used as a value.
    uses: HashMap<crate::DefId, Vec<&'a SpanKey>>,
    /// The coercions that put the declaration in a trait object's table,
    /// each with the body that coerces.
    erasures: HashMap<crate::DefId, Vec<ErasureSite<'a>>>,
    /// The materialized defaults that run each trait default body.
    inheriting: HashMap<&'a EffectBody, Vec<&'a EffectBody>>,
}

/// The worklist state of [`Checker::construction_contexts`].
struct Construction<'a> {
    /// Every call, in source order.
    calls: Vec<(&'a EffectCallSite, &'a Invocation)>,
    solved: ConstructionContexts,
    /// What each owner builds; `None` owns the calls outside every body.
    edges: HashMap<Option<EffectBody>, Edges>,
    /// Each discovered body with the bodies that build it.
    dependencies: Vec<(EffectBody, Owners)>,
    queue: VecDeque<(Option<EffectBody>, Boundary)>,
}

impl Construction<'_> {
    /// A body built from an unproven one has instances this did not list.
    fn inherit_unproven(&mut self) {
        let mut changed = true;
        while changed {
            changed = false;
            for (body, owners) in &self.dependencies {
                if self.solved.bodies[body].unproven.is_some() {
                    continue;
                }
                let Some(inherited) = owners
                    .iter()
                    .flatten()
                    .filter_map(|owner| self.solved.bodies.get(owner))
                    .find_map(|entry| entry.unproven.clone())
                else {
                    continue;
                };
                let entry = self.solved.bodies.get_mut(body).expect("discovered body");
                entry.unproven = Some(inherited);
                changed = true;
            }
        }
    }
}

impl Checker {
    /// A bound call can reach only implementations of the same slot.
    /// Concrete selection follows once the caller's arguments are known.
    pub(super) fn effect_target_candidate(
        &self,
        site: &EffectCallSite,
        declaration: crate::DefId,
    ) -> bool {
        match self.effect_call_target(site) {
            Some(CallTarget::User(id) | CallTarget::ImplMethod(id)) => *id == declaration,
            Some(CallTarget::StaticTraitMethod {
                declaring_trait,
                method,
            }) => self.may_fill_trait_slot(declaration, (*declaring_trait, *method)),
            _ => false,
        }
    }

    /// Generic declarations whose call sites can construct an obligation's
    /// context: the same upward walk `construction_contexts` takes.
    pub(super) fn obligation_context_declarations(
        &self,
        graph: &EffectGraph,
    ) -> HashSet<crate::DefId> {
        let mut declarations = HashSet::default();
        let mut visited = HashSet::default();
        let mut pending: Vec<_> = graph
            .obligations
            .iter()
            .filter_map(|obligation| obligation.owner.clone())
            .collect();
        while let Some(body) = pending.pop() {
            if !visited.insert(body.clone()) {
                continue;
            }
            match &body {
                EffectBody::Declaration(declaration)
                    if self
                        .fn_sigs
                        .get(declaration)
                        .is_some_and(|sig| !sig.type_params.is_empty()) =>
                {
                    declarations.insert(*declaration);
                    pending.extend(graph.calls.iter().filter_map(|(site, call)| {
                        self.effect_target_candidate(site, *declaration)
                            .then(|| call.owner.clone())
                            .flatten()
                    }));
                    pending.extend(graph.value_uses.iter().filter_map(|(site, owner)| {
                        (owner == declaration)
                            .then(|| graph.expression_owners.get(site).cloned())
                            .flatten()
                    }));
                }
                EffectBody::Closure(span) => {
                    pending.extend(graph.expression_owners.get(span).cloned());
                }
                _ => {}
            }
        }
        declarations
    }

    /// The instances that construct each of `roots`, as a least fixed point:
    /// a body that no generic call builds starts with the empty substitution,
    /// and each call adds its callee's substitution for every instance of
    /// the body that makes the call, until no call adds another. An instance
    /// exists only if a finite chain of calls builds it, so the result is
    /// exact unless a body is marked [`Unproven`].
    pub(in crate::check) fn construction_contexts(
        &self,
        graph: &EffectGraph,
        roots: impl IntoIterator<Item = EffectBody>,
    ) -> ConstructionContexts {
        let mut calls: Vec<_> = graph.calls.iter().collect();
        calls.sort_by_key(|(site, _)| {
            let key = site.diagnostic_span();
            (key.module_idx, key.start, key.end, site.order())
        });
        let mut construction = Construction {
            calls,
            solved: ConstructionContexts::default(),
            edges: HashMap::default(),
            dependencies: Vec::new(),
            queue: VecDeque::new(),
        };
        self.discover_constructing_bodies(graph, roots, &mut construction);
        for (body, owners) in &construction.dependencies {
            construction
                .solved
                .owners
                .entry(body.clone())
                .or_default()
                .push(owners.clone());
        }
        // A call outside every body is made once, with no substitution.
        if construction.edges.contains_key(&None) {
            construction
                .queue
                .push_back((None, (Actuals::default(), None)));
        }
        self.propagate_construction(graph, &mut construction);
        construction.inherit_unproven();
        construction.solved
    }

    /// Index the calls, value uses and coercions by the declaration each
    /// can build an instance of.
    fn index_instance_sources<'a>(
        &self,
        graph: &'a EffectGraph,
        calls: &[(&EffectCallSite, &Invocation)],
    ) -> InstanceSources<'a> {
        let mut sources = InstanceSources::default();
        for (index, (site, _)) in calls.iter().enumerate() {
            match self.effect_call_target(site) {
                Some(CallTarget::User(id) | CallTarget::ImplMethod(id)) => {
                    sources.direct.entry(*id).or_default().push(index);
                }
                Some(CallTarget::StaticTraitMethod {
                    declaring_trait,
                    method,
                }) => sources
                    .slots
                    .entry((*declaring_trait, *method))
                    .or_default()
                    .push(index),
                _ => {}
            }
        }
        for (site, declaration) in &graph.value_uses {
            sources.uses.entry(*declaration).or_default().push(site);
        }
        for sites in sources.uses.values_mut() {
            sites.sort();
        }
        for (site, entries) in &graph.erased_methods {
            sources
                .erasures
                .entry(site.1)
                .or_default()
                .extend(entries.iter().map(|(owner, _)| (site, owner)));
        }
        for sites in sources.erasures.values_mut() {
            sites.sort();
        }
        for (owner, (source, _)) in &graph.defaults {
            sources.inheriting.entry(source).or_default().push(owner);
        }
        for owners in sources.inheriting.values_mut() {
            owners.sort();
        }
        sources
    }

    /// Record the edges that build an instance of the generic function
    /// `declaration`, and answer the bodies they start from.
    fn generic_declaration_owners(
        &self,
        graph: &EffectGraph,
        declaration: crate::DefId,
        sources: &mut InstanceSources<'_>,
        calls: &[(&EffectCallSite, &Invocation)],
        edges: &mut HashMap<Option<EffectBody>, Edges>,
    ) -> Vec<Owners> {
        let mut callers = |named: &[usize]| -> Owners {
            let mut owners = Vec::new();
            let mut listed = HashSet::default();
            for &index in named {
                let owner = &calls[index].1.owner;
                edges.entry(owner.clone()).or_default().calls.insert(index);
                if listed.insert(owner) {
                    owners.push(owner.clone());
                }
            }
            owners.into()
        };
        let mut lists = Vec::new();
        if let Some(named) = sources.direct.get(&declaration) {
            lists.push(callers(named));
        }
        for (slot, named) in &sources.slots {
            if self.may_fill_trait_slot(declaration, *slot) {
                let owners = sources
                    .slot_owners
                    .entry(*slot)
                    .or_insert_with(|| callers(named));
                lists.push(owners.clone());
            }
        }
        let mut owners = Vec::new();
        for site in sources.uses.get(&declaration).into_iter().flatten() {
            let owner = graph.expression_owners.get(*site).cloned();
            edges
                .entry(owner.clone())
                .or_default()
                .uses
                .insert(((*site).clone(), declaration));
            owners.push(owner);
        }
        for (site, owner) in sources.erasures.get(&declaration).into_iter().flatten() {
            edges
                .entry((*owner).clone())
                .or_default()
                .erasures
                .insert((*site).clone());
            owners.push((*owner).clone());
        }
        lists.push(owners.into());
        lists
    }

    /// Find the bodies whose instances can reach a root, and the edges that
    /// carry an instance from one to the next.
    fn discover_constructing_bodies(
        &self,
        graph: &EffectGraph,
        roots: impl IntoIterator<Item = EffectBody>,
        construction: &mut Construction<'_>,
    ) {
        let mut sources = self.index_instance_sources(graph, &construction.calls);
        let generic = |declaration: &crate::DefId| {
            self.fn_sigs
                .get(declaration)
                .is_some_and(|sig| !sig.type_params.is_empty())
        };
        let Construction {
            calls,
            solved,
            edges,
            dependencies,
            queue,
        } = construction;
        let mut pending: Vec<EffectBody> = roots.into_iter().collect();
        while let Some(body) = pending.pop() {
            if solved.bodies.contains_key(&body) {
                continue;
            }
            let mut entry = BodyContexts::default();
            let mut lists: Vec<Owners> = Vec::new();
            let mut owners: Vec<Option<EffectBody>> = Vec::new();
            match &body {
                // A trait's default body runs once for each impl that
                // inherits it, with that impl's receiver and trait arguments.
                _ if sources.inheriting.contains_key(&body) => {
                    for owner in &sources.inheriting[&body] {
                        edges
                            .entry(Some((*owner).clone()))
                            .or_default()
                            .defaults
                            .insert(body.clone());
                        owners.push(Some((*owner).clone()));
                    }
                }
                EffectBody::Declaration(declaration) if generic(declaration) => {
                    lists = self.generic_declaration_owners(
                        graph,
                        *declaration,
                        &mut sources,
                        calls,
                        edges,
                    );
                }
                // A generator function's deferred body runs in the instance
                // of the call that made the generator.
                EffectBody::Generator(declaration) => {
                    let owner = EffectBody::Declaration(*declaration);
                    edges
                        .entry(Some(owner.clone()))
                        .or_default()
                        .bodies
                        .insert(body.clone());
                    owners.push(Some(owner));
                }
                EffectBody::Closure(span) | EffectBody::GeneratorBlock(span) => {
                    // A body recorded as its own owner has no constructing
                    // instance, like one with no owner at all.
                    if let Some(owner) = graph
                        .expression_owners
                        .get(span)
                        .filter(|owner| **owner != body)
                    {
                        edges
                            .entry(Some(owner.clone()))
                            .or_default()
                            .bodies
                            .insert(body.clone());
                        owners.push(Some(owner.clone()));
                    } else {
                        entry.unproven = Some((Unproven::Unowned, None));
                    }
                }
                EffectBody::Declaration(_) => {
                    entry.fixed = true;
                    entry.contexts.push((Actuals::default(), None));
                    queue.push_back((Some(body.clone()), (Actuals::default(), None)));
                }
            }
            solved.bodies.insert(body.clone(), entry);
            lists.push(owners.into());
            for list in lists {
                let owners = list.iter().flatten();
                pending.extend(
                    owners
                        .filter(|owner| !solved.bodies.contains_key(owner))
                        .cloned(),
                );
                dependencies.push((body.clone(), list));
            }
        }
    }

    /// Whether a call of the trait method `slot` may run `declaration`: an
    /// impl of that method, or a type's own method that an impl takes for it.
    /// The receiver's type decides which.
    fn may_fill_trait_slot(
        &self,
        declaration: crate::DefId,
        (declaring_trait, method): (crate::DefId, crate::DefId),
    ) -> bool {
        self.fn_sigs
            .get(&declaration)
            .and_then(|sig| sig.impl_method.as_ref())
            .is_some_and(|implementation| {
                implementation.trait_method == Some((declaring_trait, method))
                    || self.own_method_slots.contains(&(declaration, method))
            })
    }

    /// Carry each instance of an owner through its calls, the generic
    /// functions it uses as values and the closures it builds, until no edge
    /// adds an instance.
    fn propagate_construction(&self, graph: &EffectGraph, construction: &mut Construction<'_>) {
        let inherited: HashSet<&EffectBody> =
            graph.defaults.values().map(|(source, _)| source).collect();
        let Construction {
            calls,
            solved,
            edges,
            queue,
            ..
        } = construction;
        while let Some((owner, (actuals, boundary))) = queue.pop_front() {
            let Some(out) = edges.get(&owner) else {
                continue;
            };
            let runs = !owner
                .as_ref()
                .is_some_and(|owner| self.in_uninherited_default(graph, &inherited, owner));
            // What a body that never runs passes on is an instance only where
            // it names every type itself.
            let builds = |applied: &Actuals| runs || !applied.values().any(Ty::has_type_parameters);
            for &index in &out.calls {
                let (site, call) = calls[index];
                let target = self.select_effect_target(site, call, &actuals);
                if match &target {
                    TargetSelection::Selected(_, applied) => builds(applied),
                    TargetSelection::Other | TargetSelection::Unresolved => runs,
                } {
                    let caller = (&actuals, boundary.as_ref());
                    self.propagate_call(site, call, target, caller, solved, queue);
                }
            }
            for (site, declaration) in &out.uses {
                let applied = self.call_cleanup_substitutions(
                    *declaration,
                    &EffectCallSite::Authored(site.clone()),
                    None,
                    &actuals,
                );
                if !builds(&applied) {
                    continue;
                }
                let entered = entering(boundary.as_ref(), &actuals, &applied, || {
                    (
                        site.clone(),
                        self.expr_type_source_modules.get(site).cloned().flatten(),
                    )
                });
                solved.insert(
                    &EffectBody::Declaration(*declaration),
                    applied,
                    Some(entered),
                    queue,
                );
            }
            for site in &out.erasures {
                let entries = graph.erased_methods.get(site).into_iter().flatten();
                for (_, arguments) in entries.filter(|(erasing, _)| *erasing == owner) {
                    let applied: Actuals = arguments
                        .iter()
                        .map(|(parameter, ty)| {
                            (*parameter, self.instantiate_schema_type(ty, &actuals))
                        })
                        .collect();
                    if !builds(&applied) {
                        continue;
                    }
                    let entered = entering(boundary.as_ref(), &actuals, &applied, || {
                        (
                            site.0.clone(),
                            self.expr_type_source_modules
                                .get(&site.0)
                                .cloned()
                                .flatten(),
                        )
                    });
                    solved.insert(
                        &EffectBody::Declaration(site.1),
                        applied,
                        Some(entered),
                        queue,
                    );
                }
            }
            if let Some((_, arguments)) = owner.as_ref().and_then(|owner| graph.defaults.get(owner))
            {
                for body in &out.defaults {
                    let mut applied = actuals.clone();
                    applied.extend(arguments.iter().map(|(parameter, ty)| {
                        (*parameter, self.instantiate_schema_type(ty, &actuals))
                    }));
                    solved.insert(body, applied, boundary.clone(), queue);
                }
            }
            for body in &out.bodies {
                solved.insert(body, actuals.clone(), boundary.clone(), queue);
            }
        }
    }

    /// Whether `body` is a trait default that no impl inherits, or is written
    /// inside one. No receiver runs it, so its open types are never chosen.
    fn in_uninherited_default(
        &self,
        graph: &EffectGraph,
        inherited: &HashSet<&EffectBody>,
        body: &EffectBody,
    ) -> bool {
        let mut visited = HashSet::default();
        let mut body = body;
        while visited.insert(body) {
            match body {
                EffectBody::Declaration(declaration) | EffectBody::Generator(declaration) => {
                    return self.defs.kind(*declaration) == crate::DeclarationKind::TraitMethod
                        && !inherited.contains(&EffectBody::Declaration(*declaration));
                }
                EffectBody::Closure(span) | EffectBody::GeneratorBlock(span) => {
                    let Some(owner) = graph.expression_owners.get(span) else {
                        return false;
                    };
                    body = owner;
                }
            }
        }
        false
    }

    /// Carry one instance of a caller through one of its calls.
    fn propagate_call(
        &self,
        site: &EffectCallSite,
        call: &Invocation,
        target: TargetSelection,
        (actuals, boundary): (&Actuals, Option<&Entry>),
        solved: &mut ConstructionContexts,
        queue: &mut VecDeque<(Option<EffectBody>, Boundary)>,
    ) {
        let here = || (site.diagnostic_span().clone(), call.source_module.clone());
        let entered = || boundary.cloned().unwrap_or_else(here);
        match target {
            TargetSelection::Selected(declaration, applied) => {
                let entered = entering(boundary, actuals, &applied, here);
                solved.insert(
                    &EffectBody::Declaration(declaration),
                    applied,
                    Some(entered),
                    queue,
                );
            }
            TargetSelection::Other => {}
            TargetSelection::Unresolved => {
                // Any implementation of the slot may be the callee.
                let Some(CallTarget::StaticTraitMethod {
                    declaring_trait,
                    method,
                }) = self.effect_call_target(site)
                else {
                    return;
                };
                for (body, entry) in &mut solved.bodies {
                    let EffectBody::Declaration(declaration) = body else {
                        continue;
                    };
                    if self.may_fill_trait_slot(*declaration, (*declaring_trait, *method)) {
                        entry.mark(Unproven::Unselected, Some(entered()));
                    }
                }
            }
        }
    }

    /// The implementation a call reaches in the instance `actuals`.
    fn select_effect_target(
        &self,
        site: &EffectCallSite,
        call: &Invocation,
        actuals: &Actuals,
    ) -> TargetSelection {
        match self.effect_call_target(site) {
            Some(CallTarget::User(id) | CallTarget::ImplMethod(id)) => TargetSelection::Selected(
                *id,
                self.call_cleanup_substitutions(*id, site, call.receiver.as_ref(), actuals),
            ),
            Some(CallTarget::StaticTraitMethod {
                declaring_trait,
                method,
            }) => {
                let (Some(receiver), Some(trait_args)) =
                    (call.receiver.as_ref(), self.effect_trait_args(site))
                else {
                    return TargetSelection::Unresolved;
                };
                if let Some((declaration, applied)) = self.instantiate_static_trait_target(
                    site,
                    *declaring_trait,
                    *method,
                    receiver,
                    trait_args,
                    actuals,
                ) {
                    return TargetSelection::Selected(declaration, applied);
                }
                // A closed receiver with no written implementation runs a
                // built-in one. An open receiver has not chosen yet.
                let open = std::iter::once(receiver).chain(trait_args).any(|ty| {
                    let ty = self.instantiate_schema_type(&self.subst.resolve(ty), actuals);
                    ty.has_type_parameters() || crate::ResolvedTy::from_ty(&ty).is_err()
                });
                if open {
                    TargetSelection::Unresolved
                } else {
                    TargetSelection::Other
                }
            }
            _ => TargetSelection::Other,
        }
    }

    pub(super) fn instantiated_effect_target(
        &self,
        site: &EffectCallSite,
        call: &Invocation,
        actuals: &Actuals,
    ) -> Option<(crate::DefId, Actuals)> {
        match self.effect_call_target(site)? {
            CallTarget::User(id) | CallTarget::ImplMethod(id) => Some((
                *id,
                self.call_cleanup_substitutions(*id, site, call.receiver.as_ref(), actuals),
            )),
            CallTarget::StaticTraitMethod {
                declaring_trait,
                method,
            } => self.instantiate_static_trait_target(
                site,
                *declaring_trait,
                *method,
                call.receiver.as_ref()?,
                self.effect_trait_args(site)?,
                actuals,
            ),
            _ => None,
        }
    }

    pub(in crate::check) fn instantiate_static_trait_target(
        &self,
        site: &EffectCallSite,
        declaring_trait: crate::DefId,
        method: crate::DefId,
        raw_receiver: &Ty,
        raw_trait_args: &[Ty],
        actuals: &Actuals,
    ) -> Option<(crate::DefId, Actuals)> {
        let receiver_ty = self
            .instantiate_schema_type(&self.subst.resolve(raw_receiver), actuals)
            .materialize_literal_defaults();
        // Invocation receivers retain their inference-time types.
        // Apply the settled numeric defaults before crossing the
        // resolved-type boundary, just as finalized call arguments do.
        let receiver = crate::ResolvedTy::from_ty(&receiver_ty).ok()?;
        let trait_args = raw_trait_args
            .iter()
            .map(|ty| {
                let ty = self
                    .instantiate_schema_type(&self.subst.resolve(ty), actuals)
                    .materialize_literal_defaults();
                crate::ResolvedTy::from_ty(&ty).ok()
            })
            .collect::<Option<Vec<_>>>()?;
        let selected = self
            .trait_selection
            .as_ref()?
            .lock()
            .ok()?
            .select_trait_method(declaring_trait, method, &receiver, &trait_args)?;
        let declaration = selected.declaration;
        let binders = self.impl_method_binders.get(&declaration)?;
        let mut applied =
            self.call_cleanup_substitutions(declaration, site, Some(raw_receiver), actuals);
        applied.extend(
            binders
                .impl_params
                .iter()
                .copied()
                .zip(selected.impl_arguments.iter().map(crate::ResolvedTy::to_ty)),
        );
        Some((declaration, applied))
    }
}
