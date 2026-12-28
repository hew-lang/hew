//! Discharge written callable effects in the constructing generic instance.

use super::{
    CallTarget, Checker, EffectBody, EffectCallSite, EffectGraph, HashMap, HashSet, Invocation,
    SpanKey, Ty,
};
use crate::check::expressions::ty_specialization_bound_violation;
use std::collections::{BTreeSet, VecDeque};

type Actuals = HashMap<crate::ParamHead, Ty>;
type Entry = (SpanKey, Option<String>);
type Boundary = (Actuals, Option<Entry>);
type Arguments = Vec<(crate::ParamHead, Ty)>;

/// The instances of one generic body that this lists before it stops. The
/// program is refused past as many instances of a function.
const MAX_CONSTRUCTION_INSTANCES: usize = 1024;

/// Why the instances that construct a body are not all known. An obligation
/// in such a body is not proven, so it fails.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(in crate::check) enum Unproven {
    /// Generic recursion keeps building larger or further instances.
    Unbounded,
    /// A call whose receiver is still a type parameter may reach the body.
    Unselected,
    /// No body is recorded as constructing this closure.
    Unowned,
}

impl Unproven {
    /// What the diagnostic says stands between the obligation and its proof.
    pub(in crate::check) fn reason(self) -> &'static str {
        match self {
            Self::Unbounded => "instances that generic recursion builds without a bound",
            Self::Unselected => "an instance whose trait implementation is not selected",
            Self::Unowned => "a closure with no known constructing body",
        }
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
    /// Closures the body constructs, which run in its instance.
    bodies: BTreeSet<EffectBody>,
}

#[derive(Default)]
struct BodyContexts {
    /// No generic call builds this body: it has the one empty substitution.
    fixed: bool,
    contexts: Vec<Boundary>,
    seen: HashSet<(Arguments, Option<Entry>)>,
    instances: HashSet<Arguments>,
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
        if entry.fixed || matches!(entry.unproven, Some((Unproven::Unbounded, _))) {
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
        if entry.instances.len() > MAX_CONSTRUCTION_INSTANCES {
            entry.unproven = Some((Unproven::Unbounded, entered));
            return;
        }
        entry.contexts.push((actuals.clone(), entered.clone()));
        queue.push_back((Some(body.clone()), (actuals, entered)));
    }
}

/// The worklist state of [`Checker::construction_contexts`].
struct Construction<'a> {
    /// Every call, in source order.
    calls: Vec<(&'a EffectCallSite, &'a Invocation)>,
    solved: ConstructionContexts,
    /// What each owner builds; `None` owns the calls outside every body.
    edges: HashMap<Option<EffectBody>, Edges>,
    /// Each discovered body with an owner that builds it.
    dependencies: Vec<(EffectBody, Option<EffectBody>)>,
    queue: VecDeque<(Option<EffectBody>, Boundary)>,
}

impl Construction<'_> {
    /// A body built from an unproven one has instances this did not list.
    fn inherit_unproven(&mut self) {
        let mut changed = true;
        while changed {
            changed = false;
            for (body, owner) in &self.dependencies {
                let Some(inherited) = owner
                    .as_ref()
                    .and_then(|owner| self.solved.bodies.get(owner))
                    .and_then(|entry| entry.unproven.clone())
                else {
                    continue;
                };
                let entry = self.solved.bodies.get_mut(body).expect("discovered body");
                if entry.unproven.is_none() {
                    entry.unproven = Some(inherited);
                    changed = true;
                }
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
            }) => {
                self.fn_sigs
                    .get(&declaration)
                    .and_then(|sig| sig.impl_method.as_ref())
                    .and_then(|implementation| implementation.trait_method)
                    == Some((*declaring_trait, *method))
            }
            _ => false,
        }
    }

    /// Generic declarations whose call sites can construct an obligation's
    /// context: the same upward walk `construction_contexts` takes.
    pub(super) fn obligation_context_declarations(
        &self,
        graph: &EffectGraph,
    ) -> HashSet<crate::DefId> {
        let mut declarations = HashSet::new();
        let mut visited = HashSet::new();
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
            edges: HashMap::new(),
            dependencies: Vec::new(),
            queue: VecDeque::new(),
        };
        self.discover_constructing_bodies(graph, roots, &mut construction);
        // A call outside every body is made once, with no substitution.
        if construction.edges.contains_key(&None) {
            construction.queue.push_back((None, (Actuals::new(), None)));
        }
        self.propagate_construction(graph, &mut construction);
        construction.inherit_unproven();
        construction.solved
    }

    /// The calls that name each declaration, and the calls that name each
    /// trait method slot, as indices into `calls`.
    #[expect(
        clippy::type_complexity,
        reason = "two indices over the same call list"
    )]
    fn index_call_targets(
        &self,
        calls: &[(&EffectCallSite, &Invocation)],
    ) -> (
        HashMap<crate::DefId, Vec<usize>>,
        HashMap<(crate::DefId, crate::DefId), Vec<usize>>,
    ) {
        let mut direct: HashMap<crate::DefId, Vec<usize>> = HashMap::new();
        let mut slots: HashMap<(crate::DefId, crate::DefId), Vec<usize>> = HashMap::new();
        for (index, (site, _)) in calls.iter().enumerate() {
            match self.effect_call_target(site) {
                Some(CallTarget::User(id) | CallTarget::ImplMethod(id)) => {
                    direct.entry(*id).or_default().push(index);
                }
                Some(CallTarget::StaticTraitMethod {
                    declaring_trait,
                    method,
                }) => slots
                    .entry((*declaring_trait, *method))
                    .or_default()
                    .push(index),
                _ => {}
            }
        }
        (direct, slots)
    }

    /// Find the bodies whose instances can reach a root, and the edges that
    /// carry an instance from one to the next.
    fn discover_constructing_bodies(
        &self,
        graph: &EffectGraph,
        roots: impl IntoIterator<Item = EffectBody>,
        construction: &mut Construction<'_>,
    ) {
        let (direct, slots) = self.index_call_targets(&construction.calls);
        let mut uses: HashMap<crate::DefId, Vec<&SpanKey>> = HashMap::new();
        for (site, declaration) in &graph.value_uses {
            uses.entry(*declaration).or_default().push(site);
        }
        for sites in uses.values_mut() {
            sites.sort();
        }
        let generic = |declaration: &crate::DefId| {
            self.fn_sigs
                .get(declaration)
                .is_some_and(|sig| !sig.type_params.is_empty())
        };
        let candidates = |declaration: &crate::DefId| {
            let slot = self.implemented_trait_method(*declaration);
            direct
                .get(declaration)
                .into_iter()
                .chain(slot.and_then(|slot| slots.get(&slot)))
                .flatten()
                .copied()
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
            let mut owners: Vec<Option<EffectBody>> = Vec::new();
            match &body {
                EffectBody::Declaration(declaration) if generic(declaration) => {
                    for index in candidates(declaration) {
                        let owner = calls[index].1.owner.clone();
                        edges.entry(owner.clone()).or_default().calls.insert(index);
                        owners.push(owner);
                    }
                    for site in uses.get(declaration).into_iter().flatten() {
                        let owner = graph.expression_owners.get(*site).cloned();
                        edges
                            .entry(owner.clone())
                            .or_default()
                            .uses
                            .insert(((*site).clone(), *declaration));
                        owners.push(owner);
                    }
                    for (site, (owner, _)) in &graph.erased_methods {
                        if site.1 == *declaration {
                            edges
                                .entry(owner.clone())
                                .or_default()
                                .erasures
                                .insert(site.clone());
                            owners.push(owner.clone());
                        }
                    }
                }
                EffectBody::Closure(span) => {
                    if let Some(owner) = graph.expression_owners.get(span) {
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
                _ => {
                    entry.fixed = true;
                    entry.contexts.push((Actuals::new(), None));
                    queue.push_back((Some(body.clone()), (Actuals::new(), None)));
                }
            }
            solved.bodies.insert(body.clone(), entry);
            for owner in owners {
                pending.extend(owner.clone());
                dependencies.push((body.clone(), owner));
            }
        }
    }

    /// The trait method slot an impl method fills.
    fn implemented_trait_method(
        &self,
        declaration: crate::DefId,
    ) -> Option<(crate::DefId, crate::DefId)> {
        self.fn_sigs
            .get(&declaration)
            .and_then(|sig| sig.impl_method.as_ref())
            .and_then(|implementation| implementation.trait_method)
    }

    /// Carry each instance of an owner through its calls, the generic
    /// functions it uses as values and the closures it builds, until no edge
    /// adds an instance.
    fn propagate_construction(&self, graph: &EffectGraph, construction: &mut Construction<'_>) {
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
            for &index in &out.calls {
                let (site, call) = calls[index];
                let entered = || {
                    boundary.clone().unwrap_or_else(|| {
                        (site.diagnostic_span().clone(), call.source_module.clone())
                    })
                };
                match self.select_effect_target(site, call, &actuals) {
                    TargetSelection::Selected(declaration, applied) => solved.insert(
                        &EffectBody::Declaration(declaration),
                        applied,
                        Some(entered()),
                        queue,
                    ),
                    TargetSelection::Other => {}
                    TargetSelection::Unresolved => {
                        // Any implementation of the slot may be the callee.
                        let Some(CallTarget::StaticTraitMethod {
                            declaring_trait,
                            method,
                        }) = self.effect_call_target(site)
                        else {
                            continue;
                        };
                        for (body, entry) in &mut solved.bodies {
                            let EffectBody::Declaration(declaration) = body else {
                                continue;
                            };
                            if self.implemented_trait_method(*declaration)
                                == Some((*declaring_trait, *method))
                            {
                                entry.mark(Unproven::Unselected, Some(entered()));
                            }
                        }
                    }
                }
            }
            for (site, declaration) in &out.uses {
                let applied = self.call_cleanup_substitutions(
                    *declaration,
                    &EffectCallSite::Authored(site.clone()),
                    None,
                    &actuals,
                );
                let entered = boundary.clone().unwrap_or_else(|| {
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
                let Some((_, arguments)) = graph.erased_methods.get(site) else {
                    continue;
                };
                let applied = arguments
                    .iter()
                    .map(|(parameter, ty)| (*parameter, self.instantiate_schema_type(ty, &actuals)))
                    .collect();
                let entered = boundary.clone().unwrap_or_else(|| {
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
            for body in &out.bodies {
                solved.insert(body, actuals.clone(), boundary.clone(), queue);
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
