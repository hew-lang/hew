use super::{BTreeMap, Checker, HashMap, SpanKey, Symbol, Ty};

#[derive(Debug, Clone, Default)]
/// Implicit declaration-owned binders for associated types in generic bodies.
pub struct AssociatedTypeSchemas {
    pub(super) implementations:
        HashMap<(super::ResolvedTy, crate::DefId, Symbol), Vec<super::types::ImplAssociatedType>>,
    parameters: BTreeMap<(crate::ParamHead, crate::DefId, Symbol), crate::ParamHead>,
}

impl AssociatedTypeSchemas {
    /// Follow declaration-owned projection binders back to their source type
    /// parameter, retaining dependence through chained associated projections.
    pub(crate) fn parameter_source(&self, mut parameter: crate::ParamHead) -> crate::ParamHead {
        while let Some((base, _, _)) = self.projection_of(parameter) {
            parameter = base;
        }
        parameter
    }

    pub(crate) fn instantiate_resolved_member(
        &self,
        member: &super::ResolvedTy,
        parameters: &[crate::ParamHead],
        arguments: &[super::ResolvedTy],
        defs: &crate::DefTable,
    ) -> Result<super::ResolvedTy, crate::value_class::ClassError> {
        let member = self.instantiate_member(&member.to_ty(), parameters, arguments, defs);
        super::ResolvedTy::from_ty(&member).map_err(|_| {
            crate::value_class::ClassError::UnknownDeclaration {
                name: member.user_facing().to_string(),
            }
        })
    }

    pub(crate) fn instantiate_member(
        &self,
        ty: &Ty,
        parameters: &[crate::ParamHead],
        arguments: &[super::ResolvedTy],
        defs: &crate::DefTable,
    ) -> Ty {
        let bindings = parameters
            .iter()
            .copied()
            .zip(arguments.iter().map(super::ResolvedTy::to_ty))
            .collect();
        self.instantiate_member_inner(ty, &bindings, defs, &mut std::collections::HashSet::new())
    }

    fn instantiate_member_inner(
        &self,
        ty: &Ty,
        bindings: &HashMap<crate::ParamHead, Ty>,
        defs: &crate::DefTable,
        expanding: &mut std::collections::HashSet<Ty>,
    ) -> Ty {
        let projected = match ty {
            Ty::Named {
                head: crate::TypeHead::Param(parameter),
                args,
            } if args.is_empty() => {
                if let Some(argument) = bindings.get(parameter) {
                    return argument.clone();
                }
                let Some((base, trait_id, associated)) = self.projection_of(*parameter) else {
                    return ty.clone();
                };
                let Some(base) = bindings.get(&base) else {
                    return ty.clone();
                };
                if let Ty::Named {
                    head: crate::TypeHead::Param(parameter),
                    args,
                } = base
                {
                    if args.is_empty() {
                        if let Some(projected) =
                            self.parameters.get(&(*parameter, trait_id, associated))
                        {
                            return Ty::param(*projected);
                        }
                    }
                }
                Ty::AssocType {
                    base: Box::new(base.clone()),
                    trait_id,
                    trait_name: defs.path(trait_id).into(),
                    assoc_name: associated.as_str().into(),
                }
            }
            _ => ty.map_children(&mut |child| {
                self.instantiate_member_inner(child, bindings, defs, expanding)
            }),
        };
        let Ty::AssocType {
            base,
            trait_id,
            assoc_name,
            ..
        } = &projected
        else {
            return projected;
        };
        let Some(binding) = self.implementation(base, *trait_id, None, Symbol::intern(assoc_name))
        else {
            return projected;
        };
        if !expanding.insert(projected.clone()) {
            return projected;
        }
        let result = self.instantiate_member_inner(&binding, bindings, defs, expanding);
        expanding.remove(&projected);
        result
    }

    pub(crate) fn implementation(
        &self,
        receiver: &Ty,
        trait_id: crate::DefId,
        trait_args: Option<&[Ty]>,
        associated: Symbol,
    ) -> Option<Ty> {
        let mut matches = self
            .implementations
            .get(&(Checker::impl_self_key(receiver)?, trait_id, associated))?
            .iter()
            .filter_map(|binding| binding.instantiate(receiver, trait_args));
        let binding = matches.next()?;
        // An argument-free projection carrier can only identify a unique row.
        matches.next().is_none().then_some(binding)
    }

    pub(super) fn projection_of(
        &self,
        parameter: crate::ParamHead,
    ) -> Option<(crate::ParamHead, crate::DefId, Symbol)> {
        self.parameters
            .iter()
            .find_map(|(projection, binder)| (*binder == parameter).then_some(*projection))
    }

    pub(super) fn projection_for_id(
        &self,
        id: crate::TypeParamId,
    ) -> Option<(crate::ParamHead, crate::DefId, Symbol)> {
        self.parameters
            .iter()
            .find_map(|(projection, binder)| (binder.id == id).then_some(*projection))
    }

    /// Project implicit associated binders through a method's checked receiver.
    #[must_use]
    pub fn instantiate_receiver_type(
        &self,
        ty: &Ty,
        obligations: &[super::ReceiverObligation],
        defs: &crate::DefTable,
    ) -> Ty {
        if let Ty::Named {
            head: crate::TypeHead::Param(parameter),
            args,
        } = ty
        {
            if args.is_empty() {
                for ((base, trait_id, associated), binder) in &self.parameters {
                    if parameter == binder {
                        if let Some(receiver) = obligations.iter().find(|item| item.param == *base)
                        {
                            return Ty::AssocType {
                                base: Box::new(receiver.arg.clone()),
                                trait_id: *trait_id,
                                trait_name: defs.path(*trait_id).into(),
                                assoc_name: associated.as_str().into(),
                            };
                        }
                    }
                }
            }
        }
        ty.map_children_pub(&|child| self.instantiate_receiver_type(child, obligations, defs))
    }

    /// Expand source binders into the body's checked substitution schema.
    #[must_use]
    pub fn binders(&self, parameters: &[crate::ParamHead]) -> Vec<crate::ParamHead> {
        let mut expanded = Vec::new();
        for parameter in parameters {
            if !expanded.contains(parameter) {
                expanded.push(*parameter);
            }
            for ((base, _, _), binder) in &self.parameters {
                if base == parameter && !expanded.contains(binder) {
                    expanded.push(*binder);
                }
            }
        }
        expanded
    }
}

impl Checker {
    /// Complete an effect instance's type actuals with the declaration-owned
    /// binders for associated projections such as `I.IntoIter`.
    pub(super) fn complete_associated_schema_substitutions(
        &self,
        substitutions: &mut HashMap<crate::ParamHead, Ty>,
    ) {
        // A projection can itself be the base of another projection. Each
        // pass adds only declaration-owned binders not already supplied, so
        // completion terminates after at most the number of registered keys.
        loop {
            let associated = self
                .associated_schema_parameters
                .parameters
                .iter()
                .filter_map(|((base, trait_id, associated), parameter)| {
                    if substitutions.contains_key(parameter) {
                        return None;
                    }
                    let actual = substitutions.get(base)?;
                    let projected = self.project_associated_type(actual, *trait_id, *associated);
                    Some((*parameter, self.finalize_type_for_handoff(&projected)))
                })
                .collect::<Vec<_>>();
            if associated.is_empty() {
                break;
            }
            substitutions.extend(associated);
        }
    }

    pub(super) fn prepare_associated_schema_parameters(&mut self) {
        let mut projections = std::collections::BTreeSet::new();
        let saved_module = self.current_module.clone();
        for (ty, module) in self.annotation_types.values() {
            self.current_module.clone_from(module);
            self.collect_associated_schema_projections(
                &self.normalize_for_use(ty),
                &mut projections,
            );
        }
        for (site, ty) in &self.expr_types {
            self.current_module = self.expr_type_source_modules.get(site).cloned().flatten();
            self.collect_associated_schema_projections(
                &self.normalize_for_use(ty),
                &mut projections,
            );
        }
        self.current_module = saved_module;
        for projection in projections {
            self.intern_associated_schema_parameter(projection);
        }
        self.prepare_call_associated_schema_parameters();
    }

    fn prepare_call_associated_schema_parameters(&mut self) {
        // A generic body can forward an associated type to a callee without
        // naming the projection itself. Repeat until callers of those bodies
        // also carry the required projections.
        loop {
            let mut projections = std::collections::BTreeSet::new();
            for (site, arguments) in &self.call_type_args {
                let arguments: Vec<_> = arguments
                    .iter()
                    .map(|ty| self.normalize_for_use(ty))
                    .collect();
                let expanded = self
                    .expand_call_associated_schema_arguments(site, &arguments)
                    .unwrap_or(arguments);
                for argument in expanded {
                    self.collect_associated_schema_projections(
                        &self.normalize_for_use(&argument),
                        &mut projections,
                    );
                }
            }
            projections.retain(|projection| {
                !self
                    .associated_schema_parameters
                    .parameters
                    .contains_key(projection)
            });
            if projections.is_empty() {
                break;
            }
            for projection in projections {
                self.intern_associated_schema_parameter(projection);
            }
        }
    }

    fn intern_associated_schema_parameter(
        &mut self,
        projection: (crate::ParamHead, crate::DefId, Symbol),
    ) -> crate::ParamHead {
        if let Some(parameter) = self
            .associated_schema_parameters
            .parameters
            .get(&projection)
        {
            return *parameter;
        }
        let (base, _, associated) = projection;
        let Some(declaration) = base.id.declaration_owner() else {
            return base;
        };
        let index = self
            .associated_schema_parameters
            .parameters
            .values()
            .filter(|parameter| parameter.id.owner == base.id.owner)
            .map(|parameter| usize::from(parameter.id.index) + 1)
            .max()
            .unwrap_or_else(|| self.scopes.declaration_parameters(declaration).len());
        let parameter = crate::ParamHead::new(
            crate::TypeParamId::new(base.id.owner, index),
            Symbol::intern(&format!("{}.{}", base.spelling, associated)),
        );
        self.associated_schema_parameters
            .parameters
            .insert(projection, parameter);
        parameter
    }

    /// Use the same declaration-owned binder for a projection's written bounds
    /// and the generic body's specialization schema.
    pub(super) fn register_projection_bound_subject(
        &mut self,
        ty: &Ty,
    ) -> Option<crate::ParamHead> {
        let normalized = self.normalize_for_use(ty);
        Self::bare_param(&normalized).or_else(|| {
            let projection = self
                .associated_schema_key(&normalized)
                .or_else(|| self.associated_schema_key(ty))?;
            Some(self.intern_associated_schema_parameter(projection))
        })
    }

    pub(super) fn bound_parameter(&self, ty: &Ty) -> Option<crate::ParamHead> {
        Self::bare_param(ty).or_else(|| {
            self.associated_schema_key(ty)
                .and_then(|projection| {
                    self.associated_schema_parameters
                        .parameters
                        .get(&projection)
                })
                .copied()
        })
    }

    fn collect_associated_schema_projections(
        &self,
        ty: &Ty,
        out: &mut std::collections::BTreeSet<(crate::ParamHead, crate::DefId, Symbol)>,
    ) {
        if let Some(key) = self.associated_schema_key(ty) {
            out.insert(key);
        }
        ty.map_children(&mut |child| {
            self.collect_associated_schema_projections(child, out);
            child.clone()
        });
    }

    fn associated_schema_key(&self, ty: &Ty) -> Option<(crate::ParamHead, crate::DefId, Symbol)> {
        let Ty::AssocType {
            base,
            trait_id,
            assoc_name,
            ..
        } = ty
        else {
            return None;
        };
        let Ty::Named {
            head: crate::TypeHead::Param(parameter),
            args,
        } = base.as_ref()
        else {
            return None;
        };
        if !args.is_empty() || parameter.is_receiver() {
            return None;
        }
        let owners = self.associated_type_owners(*trait_id, assoc_name);
        let [owner] = owners.as_slice() else {
            return None;
        };
        Some((*parameter, *owner, Symbol::intern(assoc_name)))
    }

    pub(super) fn bind_associated_schema_type(&self, ty: &Ty) -> Ty {
        if let Some(parameter) = self
            .associated_schema_key(ty)
            .and_then(|key| self.associated_schema_parameters.parameters.get(&key))
        {
            return Ty::param(*parameter);
        }
        ty.map_children_pub(&|child| self.bind_associated_schema_type(child))
    }

    pub(super) fn complete_associated_schema_arguments(
        &self,
        calls: &mut HashMap<SpanKey, Vec<Ty>>,
    ) {
        for (site, arguments) in calls {
            if let Some(expanded) = self.expand_call_associated_schema_arguments(site, arguments) {
                *arguments = expanded
                    .iter()
                    .map(|ty| self.finalize_type_for_handoff(ty))
                    .collect();
            }
        }
    }

    fn expand_call_associated_schema_arguments(
        &self,
        site: &SpanKey,
        arguments: &[Ty],
    ) -> Option<Vec<Ty>> {
        let declaration = self.selected_callable_declaration_at(site)?;
        let signature = self.fn_sigs.get(&declaration)?;
        let mut expanded = Vec::new();
        for (parameter, argument) in signature.type_params.iter().zip(arguments) {
            expanded.push(argument.clone());
            for (base, trait_id, associated) in self.associated_schema_parameters.parameters.keys()
            {
                if base == parameter {
                    expanded.push(self.project_associated_type(argument, *trait_id, *associated));
                }
            }
        }
        (!expanded.is_empty()).then_some(expanded)
    }
}
