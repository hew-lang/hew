//! Project checked value origins through admitted semantic instances.

use super::{CallableId, DefId, HashMap, InstanceService, OpId, TypeCheckOutput};
use hew_types::check::effects::SuspensionEffect;
use hew_types::ty::EffectBody;
use hew_types::{CallableCandidate, IndirectCallCandidates, SpanKey};
use rustc_hash::FxHashSet as HashSet;

pub(super) struct CallableFacts<'a> {
    pub(super) checked: &'a TypeCheckOutput,
    pub(super) nonwaiting_applications: std::collections::BTreeSet<(CallableId, OpId, CallableId)>,
    pub(super) nonwaiting_generators: std::collections::BTreeSet<(CallableId, crate::ValueId)>,
    calls: HashMap<(CallableId, SpanKey), Vec<CallableId>>,
    values: HashMap<(CallableId, DefId), Vec<CallableId>>,
    pub(super) opaque_entries: HashSet<CallableId>,
    pub(super) indirect_sites: HashMap<(CallableId, OpId), SpanKey>,
}

impl<'a> CallableFacts<'a> {
    pub(super) fn unconstrained_parameters(&self, declaration: DefId) -> bool {
        self.checked
            .fn_sigs
            .get(&declaration)
            .is_some_and(|signature| {
                signature.bounds.is_empty() && signature.receiver_obligations.is_empty()
            })
    }

    pub(super) fn literal_expect_role(
        &self,
        declaration: DefId,
    ) -> Option<crate::RuntimeVariantRole> {
        [
            (
                hew_types::LangItem::OptionExpect,
                crate::RuntimeVariantRole::OptionSome,
            ),
            (
                hew_types::LangItem::ResultExpect,
                crate::RuntimeVariantRole::ResultOk,
            ),
        ]
        .into_iter()
        .find_map(|(item, role)| {
            self.checked
                .lang_items
                .get(item.key())
                .filter(|binding| binding.method_id == Some(declaration))
                .map(|_| role)
        })
    }

    fn iterator_next(&self) -> Option<(DefId, DefId)> {
        let binding = self
            .checked
            .lang_items
            .get(hew_types::LangItem::IteratorNext.key())?;
        binding.trait_id.zip(binding.method_id)
    }

    pub(super) fn iterator_next_method(&self) -> Option<DefId> {
        self.iterator_next().map(|(_, method)| method)
    }

    pub(super) fn is_iterator_next(&self, target: &hew_types::CallTarget) -> bool {
        matches!(target, hew_types::CallTarget::StaticTraitMethod { declaring_trait, method }
            if self.iterator_next() == Some((*declaring_trait, *method)))
    }

    pub(super) fn new(checked: &'a TypeCheckOutput) -> Self {
        Self {
            checked,
            calls: HashMap::default(),
            values: HashMap::default(),
            opaque_entries: HashSet::default(),
            nonwaiting_applications: std::collections::BTreeSet::new(),
            nonwaiting_generators: std::collections::BTreeSet::new(),
            indirect_sites: HashMap::default(),
        }
    }

    /// Drop what a discarded lowering of `owner` recorded against operation
    /// and value ids, which the next lowering gives to other instructions.
    pub(super) fn discard_body(&mut self, owner: CallableId) {
        self.nonwaiting_applications
            .retain(|(caller, ..)| *caller != owner);
        self.nonwaiting_generators
            .retain(|(caller, _)| *caller != owner);
        self.indirect_sites
            .retain(|(caller, _), _| *caller != owner);
    }

    pub(super) fn record_value(
        &mut self,
        owner: CallableId,
        declaration: DefId,
        target: CallableId,
    ) {
        let values = self.values.entry((owner, declaration)).or_default();
        if !values.contains(&target) {
            values.push(target);
        }
        // The checked direct-call argument rows do not describe invocations
        // through this value. Its formal arguments must remain open.
        self.opaque_entries.insert(target);
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
enum Projection {
    Field(hew_types::NominalId, u32),
    Element(usize),
}

/// A value origin in one semantic instance, and the parts to take out of it.
type Visit = (CallableId, CallableCandidate, Vec<Projection>);

/// The most parts taken out of one origin. A recursive function that hands
/// itself a part of its argument asks for one more part on each round.
const MAX_PROJECTIONS: usize = 32;

/// The most origins followed for one call. A recursive function that hands
/// itself two parts of its argument doubles them on each round.
const MAX_ORIGINS: usize = 4096;

/// What one origin contributes: targets, and the origins it takes values from.
#[derive(Default)]
struct Origin {
    known: Vec<CallableId>,
    may_be_unknown: bool,
    from: Vec<Visit>,
}

impl Origin {
    fn unknown() -> Self {
        Self {
            may_be_unknown: true,
            ..Self::default()
        }
    }

    fn take(
        &mut self,
        owner: CallableId,
        candidates: &IndirectCallCandidates,
        projections: &[Projection],
    ) {
        self.may_be_unknown |= candidates.may_be_unknown;
        self.from.extend(
            candidates
                .known
                .iter()
                .map(|candidate| (owner, candidate.clone(), projections.to_vec())),
        );
    }

    /// Take `candidates`, or an unknown value if the checker recorded none.
    fn take_recorded(
        &mut self,
        owner: CallableId,
        candidates: Option<&IndirectCallCandidates>,
        projections: &[Projection],
    ) {
        match candidates {
            Some(candidates) => self.take(owner, candidates, projections),
            None => self.may_be_unknown = true,
        }
    }
}

/// Follows values back to the callables they can hold.
struct Origins<'s, 'a> {
    service: &'s InstanceService<'a>,
    callers: HashMap<CallableId, Vec<(CallableId, &'s SpanKey)>>,
    /// Callables that something other than a recorded call can enter.
    open: HashSet<CallableId>,
}

impl InstanceService<'_> {
    pub(super) fn nonwaiting_generator(&self, site: hew_hir::SiteId) -> bool {
        let proofs = &self
            .callable_facts
            .checked
            .suspension_effects
            .nonwaiting_generators;
        self.module
            .checked_sites
            .get(&site)
            .is_some_and(|key| proofs.contains(key))
    }

    pub(super) fn record_application_effect(
        &mut self,
        caller: CallableId,
        operation: OpId,
        site: hew_hir::SiteId,
        target: CallableId,
    ) {
        let Some(key) = self.module.checked_sites.get(&site) else {
            return;
        };
        let effects = &self.callable_facts.checked.suspension_effects;
        let Some(body) = self.checked_body(target) else {
            return;
        };
        if effects.calls.get(key) != Some(&SuspensionEffect::Never) {
            return;
        }
        let Some(header) = self.callable(target) else {
            return;
        };
        // Inferred passing can make a copied callback an owned parameter.
        // Its erased type no longer says what the actual environment drops,
        // even when the checker proved the whole source body synchronous.
        let owns_copyable_callback = header.signature.params.iter().any(|param| {
            param.passing == crate::SemParamPassing::Consume
                && matches!(param.ty.callable_body(), hew_types::ResolvedTy::Function { capabilities, .. }
                    if capabilities.clone)
        });
        if owns_copyable_callback
            || (header.signature.has_transparent_callback()
                && effects.bodies.get(&body) == Some(&SuspensionEffect::MaySuspend))
        {
            self.callable_facts
                .nonwaiting_applications
                .insert((caller, operation, target));
        }
    }

    pub(super) fn record_checked_call(
        &mut self,
        caller: CallableId,
        site: hew_hir::SiteId,
        target: CallableId,
    ) {
        if let Some(key) = self.module.checked_sites.get(&site) {
            let targets = self
                .callable_facts
                .calls
                .entry((caller, key.clone()))
                .or_default();
            if !targets.contains(&target) {
                targets.push(target);
            }
        } else {
            self.callable_facts.opaque_entries.insert(target);
        }
    }

    pub(super) fn checked_body(&self, callable: CallableId) -> Option<EffectBody> {
        let target = self.callable(callable)?;
        match target.instance {
            super::CallableInstance::Closure(id) => {
                if let Some(hew_types::ResolvedTy::Generator { producers, .. }) =
                    &self.closures.get(id.0 as usize)?.generator_type
                {
                    let [producer] = producers.as_slice() else {
                        return None;
                    };
                    return Some(producer.body.clone());
                }
                let (source, _) = self.closure_sources.get(id.0 as usize)?;
                Some(EffectBody::Closure(
                    self.module.checked_sites.get(&source.site)?.clone(),
                ))
            }
            super::CallableInstance::Monomorphic | super::CallableInstance::Generic(_) => {
                Some(EffectBody::Declaration(target.declaration))
            }
            _ => Some(EffectBody::Declaration(target.declaration)),
        }
    }

    pub(super) fn project_callable_targets(&mut self) {
        let origins = Origins::new(self);
        let mut projected = HashMap::default();
        for function in &self.functions {
            for block in &function.blocks {
                let crate::SemTerminator::IndirectCall { id, signature, .. } = &block.terminator
                else {
                    continue;
                };
                let owner = function.callable;
                let Some(site) = self.callable_facts.indirect_sites.get(&(owner, *id)) else {
                    continue;
                };
                let checked = self.callable_facts.checked;
                let mut targets = checked
                    .indirect_call_candidates
                    .get(site)
                    .map_or_else(crate::CallableTargets::default, |candidates| {
                        origins.targets(owner, candidates)
                    });
                if signature.has_transparent_callback() {
                    targets.application = checked.suspension_effects.calls.get(site).copied();
                }
                targets.known.retain(|id| {
                    self.callable(*id).is_some_and(|target| {
                        let receiver = usize::from(matches!(
                            target.instance,
                            super::CallableInstance::Closure(_)
                        ));
                        target.signature.params.get(receiver..) == Some(signature.params.as_slice())
                            && target.signature.return_ty == signature.return_ty
                    })
                });
                targets.known.sort_unstable();
                // An empty expansion proves no callable target.
                targets.may_be_unknown |= targets.known.is_empty();
                projected.insert((owner, *id), targets);
            }
        }
        for function in &mut self.functions {
            for block in &mut function.blocks {
                if let crate::SemTerminator::IndirectCall { id, targets, .. } =
                    &mut block.terminator
                {
                    if let Some(projected) = projected.remove(&(function.callable, *id)) {
                        *targets = projected;
                    }
                }
            }
        }
    }
}

impl<'s, 'a> Origins<'s, 'a> {
    fn new(service: &'s InstanceService<'a>) -> Self {
        let facts = &service.callable_facts;
        let mut callers: HashMap<_, Vec<_>> = HashMap::default();
        for ((caller, site), callees) in &facts.calls {
            for callee in callees {
                callers.entry(*callee).or_default().push((*caller, site));
            }
        }
        let mut open = facts.opaque_entries.clone();
        open.extend(
            service
                .vtables
                .iter()
                .flat_map(|table| &table.slots)
                .map(|slot| slot.callee),
        );
        open.extend(
            service
                .value_capabilities
                .values()
                .filter_map(|selected| selected.callable),
        );
        open.extend(
            service
                .structural_display
                .values()
                .filter_map(|selected| selected.display),
        );
        Self {
            service,
            callers,
            open,
        }
    }

    /// Every callable that reaches `candidates`, each origin followed once.
    fn targets(
        &self,
        owner: CallableId,
        candidates: &IndirectCallCandidates,
    ) -> crate::CallableTargets {
        let mut entry = Origin::default();
        entry.take(owner, candidates, &[]);
        let mut may_be_unknown = entry.may_be_unknown;
        let mut known = std::collections::BTreeSet::new();
        let mut seen: HashMap<Visit, usize> = HashMap::default();
        let mut pending = Vec::new();
        for visit in entry.from {
            let next = seen.len();
            if let std::collections::hash_map::Entry::Vacant(slot) = seen.entry(visit.clone()) {
                slot.insert(next);
                pending.push((next, visit));
            }
        }
        let mut sources: Vec<Vec<usize>> = vec![Vec::new(); pending.len()];
        let mut loop_inputs = HashSet::default();
        while let Some((index, (owner, candidate, projections))) = pending.pop() {
            if matches!(candidate, CallableCandidate::LoopInput { .. }) {
                loop_inputs.insert(index);
            }
            let origin = self.origin(owner, &candidate, &projections);
            may_be_unknown |= origin.may_be_unknown;
            known.extend(origin.known);
            for visit in origin.from {
                let next = seen.len();
                match seen.entry(visit.clone()) {
                    std::collections::hash_map::Entry::Occupied(earlier) => {
                        sources[index].push(*earlier.get());
                    }
                    std::collections::hash_map::Entry::Vacant(_)
                        if next == MAX_ORIGINS || visit.2.len() > MAX_PROJECTIONS =>
                    {
                        may_be_unknown = true;
                    }
                    std::collections::hash_map::Entry::Vacant(slot) => {
                        slot.insert(next);
                        sources[index].push(next);
                        sources.push(Vec::new());
                        pending.push((next, visit));
                    }
                }
            }
        }
        crate::CallableTargets {
            known: known.into_iter().collect(),
            may_be_unknown: may_be_unknown || has_unfed_cycle(&sources, &loop_inputs),
            application: None,
        }
    }

    fn formal(
        &self,
        owner: CallableId,
        formal: hew_types::env::TypeBindingId,
        projections: &[Projection],
    ) -> Origin {
        let service = self.service;
        let checked = service.callable_facts.checked;
        let mut origin = Origin::default();
        let target = service.callable(owner);
        if let Some(super::CallableInstance::Closure(id)) = target.map(|target| &target.instance) {
            let closure = &service.closures[id.0 as usize];
            if let Some(EffectBody::Closure(site)) = service.checked_body(owner) {
                let captures = checked.closure_capture_facts.get(&site);
                if let Some(capture) = captures.and_then(|captures| {
                    captures.iter().find(|capture| capture.binding_id == formal)
                }) {
                    origin.take(
                        closure.instance.enclosing,
                        &capture.value_candidates,
                        projections,
                    );
                    return origin;
                }
            }
        }
        if self.open.contains(&owner)
            || target.is_none_or(|target| target.kind != super::SemCallableKind::HewDirect)
        {
            return Origin::unknown();
        }
        let Some(callers) = self.callers.get(&owner) else {
            return Origin::unknown();
        };
        for (caller, site) in callers {
            let candidates = checked
                .callable_argument_flows
                .get(site)
                .and_then(|flows| flows.iter().find(|flow| flow.formal == formal))
                .map(|flow| &flow.candidates)
                .or_else(|| {
                    let body = service.checked_body(owner)?;
                    let slot = checked
                        .callable_formals
                        .get(&body)?
                        .iter()
                        .position(|binding| *binding == formal)?;
                    checked
                        .generic_trait_call_arguments
                        .get(site)?
                        .iter()
                        .find(|actual| actual.slot == slot)
                        .map(|actual| &actual.candidates)
                });
            origin.take_recorded(*caller, candidates, projections);
        }
        origin
    }

    /// What `candidate` itself is, and where else its value comes from.
    fn origin(
        &self,
        owner: CallableId,
        candidate: &CallableCandidate,
        projections: &[Projection],
    ) -> Origin {
        let service = self.service;
        let facts = &service.callable_facts;
        let checked = facts.checked;
        let mut origin = Origin::default();
        match candidate {
            CallableCandidate::Declaration(declaration) if projections.is_empty() => {
                match facts.values.get(&(owner, *declaration)) {
                    Some(known) => origin.known.clone_from(known),
                    None => origin.may_be_unknown = true,
                }
            }
            CallableCandidate::Closure(site) if projections.is_empty() => {
                origin.known = service
                    .closures
                    .iter()
                    .filter(|closure| closure.instance.enclosing == owner)
                    .filter(|closure| {
                        service
                            .module
                            .checked_sites
                            .get(&service.closure_sources[closure.id.0 as usize].0.site)
                            == Some(site)
                    })
                    .flat_map(|closure| closure.entries.iter().map(|entry| entry.body))
                    .collect();
                origin.may_be_unknown = origin.known.is_empty();
            }
            CallableCandidate::Formal(formal) => return self.formal(owner, *formal, projections),
            CallableCandidate::LoopInput { site, binding } => origin.take_recorded(
                owner,
                checked.loop_value_candidates.get(&(site.clone(), *binding)),
                projections,
            ),
            CallableCandidate::CallWriteback(site) | CallableCandidate::CallResult(site) => {
                let Some(callees) = facts.calls.get(&(owner, site.clone())) else {
                    return Origin::unknown();
                };
                for callee in callees {
                    let returns = service.checked_body(*callee).and_then(|body| {
                        if matches!(candidate, CallableCandidate::CallWriteback(_)) {
                            checked.callable_receiver_outputs.get(&body)
                        } else {
                            checked.callable_return_candidates.get(&body)
                        }
                    });
                    origin.take_recorded(*callee, returns, projections);
                }
            }
            CallableCandidate::Field {
                receiver,
                owner: nominal,
                index,
            } => {
                let mut path = projections.to_vec();
                path.push(Projection::Field(*nominal, *index));
                origin.from.push((owner, (**receiver).clone(), path));
            }
            CallableCandidate::Element { receiver, index } => {
                let mut path = projections.to_vec();
                path.push(Projection::Element(*index));
                origin.from.push((owner, (**receiver).clone(), path));
            }
            CallableCandidate::Sequence(values) => {
                let Some((Projection::Element(index), rest)) = projections.split_last() else {
                    return Origin::unknown();
                };
                origin.take_recorded(owner, values.get(*index), rest);
            }
            CallableCandidate::Aggregate(site) => {
                let Some((projection, rest)) = projections.split_last() else {
                    return Origin::unknown();
                };
                let fields = checked.aggregate_field_candidates.get(site);
                let selected = fields.and_then(|fields| {
                    fields.iter().find(|field| match projection {
                        Projection::Field(nominal, index) => {
                            field.owner == *nominal && field.index == *index
                        }
                        Projection::Element(index) => usize::try_from(field.index) == Ok(*index),
                    })
                });
                origin.take_recorded(owner, selected.map(|field| &field.candidates), rest);
            }
            _ => return Origin::unknown(),
        }
        origin
    }
}

/// Whether some origins take their value only from each other in a ring. The
/// entry and replacement edges of a loop supply the values of one that goes
/// through a loop head.
fn has_unfed_cycle(sources: &[Vec<usize>], loop_inputs: &HashSet<usize>) -> bool {
    let mut users = vec![0_usize; sources.len()];
    for next in sources.iter().flatten() {
        users[*next] += 1;
    }
    let mut ready: Vec<_> = (0..sources.len())
        .filter(|index| users[*index] == 0 || loop_inputs.contains(index))
        .collect();
    let mut left = sources.len();
    while let Some(index) = ready.pop() {
        left -= 1;
        for next in &sources[index] {
            users[*next] -= 1;
            if users[*next] == 0 && !loop_inputs.contains(next) {
                ready.push(*next);
            }
        }
    }
    left != 0
}
