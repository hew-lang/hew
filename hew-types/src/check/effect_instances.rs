//! Discharge written callable effects in the constructing generic instance.

use super::{
    CallTarget, Checker, EffectBody, EffectCallSite, EffectGraph, HashMap, HashSet, Invocation,
    SpanKey, Ty,
};

type Actuals = HashMap<crate::ParamHead, Ty>;
type Boundary = (Actuals, Option<(SpanKey, Option<String>)>);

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

    pub(in crate::check) fn effect_construction_contexts(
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
                    if !self.effect_target_candidate(site, *declaration) {
                        continue;
                    }
                    let enclosing = call.owner.as_ref().map_or_else(
                        || vec![(Actuals::new(), None)],
                        |owner| self.effect_construction_contexts(owner, graph, visiting),
                    );
                    for (actuals, boundary) in enclosing {
                        let Some((selected, applied)) =
                            self.instantiated_effect_target(site, call, &actuals)
                        else {
                            continue;
                        };
                        if selected != *declaration {
                            continue;
                        }
                        contexts.push((
                            applied,
                            Some(boundary.unwrap_or_else(|| {
                                (site.diagnostic_span().clone(), call.source_module.clone())
                            })),
                        ));
                    }
                }
                for (site, owner) in &graph.value_uses {
                    if owner != declaration {
                        continue;
                    }
                    let enclosing = graph.expression_owners.get(site).map_or_else(
                        || vec![(Actuals::new(), None)],
                        |owner| self.effect_construction_contexts(owner, graph, visiting),
                    );
                    for (actuals, boundary) in enclosing {
                        let applied = self.call_cleanup_substitutions(
                            *declaration,
                            &EffectCallSite::Authored(site.clone()),
                            None,
                            &actuals,
                        );
                        contexts.push((
                            applied,
                            Some(boundary.unwrap_or_else(|| {
                                (
                                    site.clone(),
                                    self.expr_type_source_modules.get(site).cloned().flatten(),
                                )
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
        let receiver_ty = self
            .subst
            .resolve(raw_receiver)
            .substitute_type_params_parallel(actuals)
            .materialize_literal_defaults();
        // Invocation receivers retain their inference-time types.
        // Apply the settled numeric defaults before crossing the
        // resolved-type boundary, just as finalized call arguments do.
        let receiver = crate::ResolvedTy::from_ty(&receiver_ty).ok()?;
        let trait_args = raw_trait_args
            .iter()
            .map(|ty| {
                let ty = self
                    .subst
                    .resolve(ty)
                    .substitute_type_params_parallel(actuals)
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
