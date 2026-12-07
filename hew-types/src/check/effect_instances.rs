//! Discharge written callable effects in the constructing generic instance.

use super::{
    CallTarget, Checker, EffectBody, EffectCallSite, EffectGraph, HashMap, HashSet, Invocation,
    SpanKey, Ty,
};

type Actuals = HashMap<crate::ParamHead, Ty>;
type Boundary = (Actuals, Option<(SpanKey, Option<String>)>);

impl Checker {
    /// Generic declarations whose call sites can construct an obligation's
    /// context: the same upward walk `effect_construction_contexts` takes.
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
            .chain(
                graph
                    .calls
                    .values()
                    .filter(|call| call.deferred)
                    .filter_map(|call| call.owner.clone()),
            )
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
                        matches!(self.effect_call_target(site), Some(CallTarget::User(id) | CallTarget::ImplMethod(id)) if id == declaration)
                            .then(|| call.owner.clone())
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

    pub(super) fn effect_construction_contexts(
        &self,
        body: &EffectBody,
        graph: &EffectGraph,
        visiting: &mut HashSet<EffectBody>,
    ) -> Vec<Boundary> {
        if !visiting.insert(body.clone()) {
            return Vec::new();
        }
        let mut contexts = Vec::new();
        match body {
            EffectBody::Declaration(declaration)
                if self
                    .fn_sigs
                    .get(declaration)
                    .is_some_and(|sig| !sig.type_params.is_empty()) =>
            {
                for (site, call) in &graph.calls {
                    if !matches!(self.effect_call_target(site), Some(CallTarget::User(id) | CallTarget::ImplMethod(id)) if id == declaration)
                    {
                        continue;
                    }
                    let enclosing = call.owner.as_ref().map_or_else(
                        || vec![(Actuals::new(), None)],
                        |owner| self.effect_construction_contexts(owner, graph, visiting),
                    );
                    for (actuals, boundary) in enclosing {
                        let applied = self.call_cleanup_substitutions(
                            *declaration,
                            site,
                            call.receiver.as_ref(),
                            &actuals,
                        );
                        contexts.push((
                            applied,
                            Some(boundary.unwrap_or_else(|| {
                                (site.diagnostic_span().clone(), call.source_module.clone())
                            })),
                        ));
                    }
                }
            }
            EffectBody::Closure(span) => {
                if let Some(owner) = graph.expression_owners.get(span) {
                    contexts.extend(self.effect_construction_contexts(owner, graph, visiting));
                }
            }
            _ => contexts.push((Actuals::new(), None)),
        }
        visiting.remove(body);
        contexts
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
        use super::super::dispatch_table::MethodOwner;
        let receiver_ty = self
            .subst
            .resolve(raw_receiver)
            .substitute_type_params_parallel(actuals)
            .materialize_literal_defaults();
        // Invocation receivers retain their inference-time types.
        // Apply the settled numeric defaults before crossing the
        // resolved-type boundary, just as finalized call arguments do.
        let receiver = crate::ResolvedTy::from_ty(&receiver_ty).ok()?;
        let trait_args: Vec<_> = raw_trait_args
            .iter()
            .map(|ty| {
                self.subst
                    .resolve(ty)
                    .substitute_type_params_parallel(actuals)
                    .materialize_literal_defaults()
            })
            .collect();
        let instantiate = |declaration| {
            let binders = self.impl_method_binders.get(&declaration)?;
            let arguments = binders.implementation_arguments(
                &self.defs,
                declaration,
                &receiver,
                &trait_args,
            )?;
            let mut applied =
                self.call_cleanup_substitutions(declaration, site, Some(raw_receiver), actuals);
            applied.extend(
                binders
                    .impl_params
                    .iter()
                    .copied()
                    .zip(arguments.iter().map(crate::ResolvedTy::to_ty)),
            );
            Some((declaration, applied))
        };
        // Builtin receivers have no nominal dispatch instance. Use
        // the checker's selected trait-slot identity for the exact
        // receiver, then verify its impl binders as for nominals.
        if Self::canonical_primitive_or_builtin_key(&receiver_ty).is_some() {
            let declaration = self.trait_impl_method_declaration(
                &receiver_ty,
                declaring_trait,
                self.defs.name(method).as_str(),
            )?;
            return instantiate(declaration);
        }
        let instance = receiver.impl_receiver_instance()?;
        let mut candidates = self
            .dispatch
            .candidates(instance.head, Some(&instance), self.defs.name(method))
            .into_iter()
            .filter_map(|(owner, declaration)| {
                let admitted = owner == MethodOwner::Trait(declaring_trait)
                    || (owner == MethodOwner::Inherent
                        && self.structural_witnesses.iter().any(|witness| {
                            witness.self_type == instance.head
                                && witness.declaring_trait == declaring_trait
                                && witness.method == method
                                && witness.inherent == declaration
                        }));
                if !admitted {
                    return None;
                }
                instantiate(declaration)
            });
        let selected = candidates.next()?;
        candidates.next().is_none().then_some(selected)
    }
}
