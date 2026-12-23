use super::{BTreeMap, Checker, HashMap, SpanKey, Symbol, Ty};

type ProjectionKey = (crate::ParamHead, crate::DefId, Symbol);
type CollectedProjections = BTreeMap<ProjectionKey, Vec<Box<[Ty]>>>;

#[derive(Debug, Clone)]
struct ProjectionParameter {
    binder: crate::ParamHead,
    trait_args: Box<[Ty]>,
}

#[derive(Debug, Clone, Default)]
/// Implicit declaration-owned binders for associated types in generic bodies.
pub struct AssociatedTypeSchemas {
    pub(super) implementations:
        HashMap<(super::ResolvedTy, crate::DefId, Symbol), Vec<super::types::ImplAssociatedType>>,
    parameters: BTreeMap<ProjectionKey, Vec<ProjectionParameter>>,
}

impl AssociatedTypeSchemas {
    /// Follow declaration-owned projection binders back to their source type
    /// parameter, retaining dependence through chained associated projections.
    pub(crate) fn parameter_source(&self, mut parameter: crate::ParamHead) -> crate::ParamHead {
        while let Some(((base, _, _), _)) = self.projection_for_id(parameter.id) {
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
                let Some(((base, trait_id, associated), args)) =
                    self.projection_for_id(parameter.id)
                else {
                    return ty.clone();
                };
                // The base may itself be a projection's binder.
                let base = &if let Some(base) = bindings.get(&base) {
                    base.clone()
                } else {
                    let abstract_base = Ty::param(base);
                    let base =
                        self.instantiate_member_inner(&abstract_base, bindings, defs, expanding);
                    if base == abstract_base {
                        return ty.clone();
                    }
                    base
                };
                let trait_args = substitute_projection_arguments(args, bindings);
                Ty::AssocType {
                    base: Box::new(base.clone()),
                    trait_id,
                    trait_name: defs.path(trait_id).into(),
                    trait_args,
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
            trait_args,
            assoc_name,
            ..
        } = &projected
        else {
            return projected;
        };
        let associated = Symbol::intern(assoc_name);
        let Some(binding) = self.implementation(
            base,
            *trait_id,
            (!trait_args.is_empty()).then_some(trait_args),
            associated,
        ) else {
            // An impl row can project the impl's own parameter, as in
            // `type Item = W.Item`, which its body names by a binder.
            return Checker::bare_param(base)
                .and_then(|base| self.binder_for((base, *trait_id, associated), trait_args))
                .map_or(projected, Ty::param);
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

    fn projections(&self) -> impl Iterator<Item = (ProjectionKey, &ProjectionParameter)> {
        self.parameters.iter().flat_map(|(key, projections)| {
            projections.iter().map(move |projection| (*key, projection))
        })
    }

    fn binder_for(&self, key: ProjectionKey, args: &[Ty]) -> Option<crate::ParamHead> {
        self.parameters.get(&key)?.iter().find_map(|projection| {
            (projection.trait_args.as_ref() == args).then_some(projection.binder)
        })
    }

    pub(super) fn projection_for_id(
        &self,
        id: crate::TypeParamId,
    ) -> Option<(ProjectionKey, &[Ty])> {
        self.projections().find_map(|(key, projection)| {
            (projection.binder.id == id).then_some((key, projection.trait_args.as_ref()))
        })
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
                if let Some(((base, trait_id, associated), args)) =
                    self.projection_for_id(parameter.id)
                {
                    if let Some(receiver) = obligations.iter().find(|item| item.param == base) {
                        let substitutions = obligations
                            .iter()
                            .map(|obligation| (obligation.param, obligation.arg.clone()))
                            .collect();
                        return Ty::AssocType {
                            base: Box::new(receiver.arg.clone()),
                            trait_id,
                            trait_name: defs.path(trait_id).into(),
                            trait_args: substitute_projection_arguments(args, &substitutions),
                            assoc_name: associated.as_str().into(),
                        };
                    }
                }
            }
        }
        ty.map_children_pub(&|child| self.instantiate_receiver_type(child, obligations, defs))
    }

    /// Expand source binders into the body's checked substitution schema: each
    /// parameter, then the binders of its projections and of theirs.
    #[must_use]
    pub fn binders(&self, parameters: &[crate::ParamHead]) -> Vec<crate::ParamHead> {
        let mut expanded = Vec::new();
        let mut pending: Vec<_> = parameters.iter().rev().copied().collect();
        while let Some(parameter) = pending.pop() {
            if expanded.contains(&parameter) {
                continue;
            }
            expanded.push(parameter);
            let first = pending.len();
            pending.extend(
                self.projections()
                    .filter(|((base, _, _), _)| *base == parameter)
                    .map(|(_, projection)| projection.binder),
            );
            pending[first..].reverse();
        }
        expanded
    }
}

pub(super) fn substitute_projection_arguments(
    args: &[Ty],
    substitutions: &HashMap<crate::ParamHead, Ty>,
) -> Box<[Ty]> {
    args.iter()
        .map(|arg| arg.substitute_type_params_parallel(substitutions))
        .collect()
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
                .projections()
                .filter_map(|((base, trait_id, associated), projection)| {
                    if substitutions.contains_key(&projection.binder) {
                        return None;
                    }
                    let actual = substitutions.get(&base)?;
                    let args =
                        substitute_projection_arguments(&projection.trait_args, substitutions);
                    let projected =
                        self.project_associated_type(actual, trait_id, &args, associated);
                    Some((
                        projection.binder,
                        self.finalize_type_for_handoff(&projected),
                    ))
                })
                .collect::<Vec<_>>();
            if associated.is_empty() {
                break;
            }
            substitutions.extend(associated);
        }
    }

    /// Mint every binder a generic body needs for the projections it names,
    /// passes to a callee or inherits through a trait default.
    pub(super) fn prepare_associated_schema_parameters(&mut self) {
        loop {
            self.prepare_written_associated_schema_parameters();
            self.prepare_call_associated_schema_parameters();
            let projections = self.default_body_projections();
            if projections.is_empty() {
                break;
            }
            self.intern_associated_schema_projections(projections);
        }
    }

    /// The projections of an impl's own parameters that its inherited defaults
    /// need and that have no binder yet.
    fn default_body_projections(&self) -> CollectedProjections {
        let mut projections = CollectedProjections::new();
        let mut bodies: Vec<_> = self
            .impl_method_binders
            .iter()
            .filter(|(body, _)| self.defs.kind(**body) == crate::DeclarationKind::DefaultImplMethod)
            .collect();
        bodies.sort_by_key(|(body, _)| **body);
        for (_, binders) in bodies {
            let Some(implemented) = &binders.implemented_trait else {
                continue;
            };
            let Some(info) = self.trait_info(implemented.trait_id) else {
                continue;
            };
            let mut parameters = vec![crate::ParamHead::receiver(implemented.trait_id)];
            parameters.extend(&info.type_params);
            let Some(arguments) = std::iter::once(&binders.receiver)
                .chain(&implemented.args)
                .map(|ty| super::ResolvedTy::from_ty(ty).ok())
                .collect::<Option<Vec<_>>>()
            else {
                continue;
            };
            let schemas = &self.associated_schema_parameters;
            for binder in schemas.binders(&parameters) {
                let bound = schemas.instantiate_member(
                    &Ty::param(binder),
                    &parameters,
                    &arguments,
                    &self.defs,
                );
                self.collect_associated_schema_projections(&bound, &mut projections);
            }
        }
        projections
    }

    fn prepare_written_associated_schema_parameters(&mut self) {
        // Interning a projection exposes the projections of it, so repeat until
        // a pass finds none.
        loop {
            let mut projections = CollectedProjections::new();
            let saved_module = self.current_module.clone();
            // Visit sites in source order so distinct applications of one trait
            // receive stable binder positions.
            let annotations: BTreeMap<_, _> = self.annotation_types.iter().collect();
            for (ty, module) in annotations.into_values() {
                self.current_module.clone_from(module);
                self.collect_associated_schema_projections(
                    &self.normalize_for_use(ty),
                    &mut projections,
                );
            }
            let expressions: BTreeMap<_, _> = self.expr_types.iter().collect();
            for (site, ty) in expressions {
                self.current_module = self.expr_type_source_modules.get(site).cloned().flatten();
                self.collect_associated_schema_projections(
                    &self.normalize_for_use(ty),
                    &mut projections,
                );
            }
            self.current_module = saved_module;
            if projections.is_empty() {
                break;
            }
            self.intern_associated_schema_projections(projections);
        }
    }

    fn prepare_call_associated_schema_parameters(&mut self) {
        // A generic body can forward an associated type to a callee without
        // naming the projection itself. Repeat until callers of those bodies
        // also carry the required projections.
        loop {
            let mut projections = CollectedProjections::new();
            let calls: BTreeMap<_, _> = self.call_type_args.iter().collect();
            for (site, arguments) in calls {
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
            if projections.is_empty() {
                break;
            }
            self.intern_associated_schema_projections(projections);
        }
    }

    fn intern_associated_schema_projections(&mut self, projections: CollectedProjections) {
        for (key, applications) in projections {
            for args in applications {
                self.intern_associated_schema_parameter(key, args);
            }
        }
    }

    fn intern_associated_schema_parameter(
        &mut self,
        key: ProjectionKey,
        trait_args: Box<[Ty]>,
    ) -> crate::ParamHead {
        if let Some(binder) = self
            .associated_schema_parameters
            .binder_for(key, &trait_args)
        {
            return binder;
        }
        let (base, _, associated) = key;
        let Some(declaration) = base.id.declaration_owner() else {
            return base;
        };
        let index = self
            .associated_schema_parameters
            .projections()
            .map(|(_, projection)| projection.binder.id)
            .filter(|id| id.owner == base.id.owner)
            .map(|id| usize::from(id.index) + 1)
            .max()
            .unwrap_or_else(|| self.scopes.declaration_parameters(declaration).len());
        let parameter = crate::ParamHead::new(
            crate::TypeParamId::new(base.id.owner, index),
            Symbol::intern(&format!("{}.{}", base.spelling, associated)),
        );
        self.associated_schema_parameters
            .parameters
            .entry(key)
            .or_default()
            .push(ProjectionParameter {
                binder: parameter,
                trait_args,
            });
        parameter
    }

    /// Use the same declaration-owned binder for a projection's written bounds
    /// and the generic body's specialization schema.
    pub(super) fn register_projection_bound_subject(
        &mut self,
        ty: &Ty,
    ) -> Option<crate::ParamHead> {
        let normalized = self.normalize_for_use(ty);
        let bound = self.intern_associated_schema_type(&normalized);
        Self::bare_param(&bound).or_else(|| {
            let (key, args) = self.associated_schema_projection(ty)?;
            Some(self.intern_associated_schema_parameter(key, args.into()))
        })
    }

    pub(super) fn bound_parameter(&self, ty: &Ty) -> Option<crate::ParamHead> {
        Self::bare_param(ty).or_else(|| {
            self.associated_schema_projection(ty)
                .and_then(|(key, args)| self.associated_schema_parameters.binder_for(key, args))
        })
    }

    /// Every projection in `ty` that has no binder yet.
    fn collect_associated_schema_projections(&self, ty: &Ty, out: &mut CollectedProjections) {
        if let Some((key, args)) = self.associated_schema_projection(ty).filter(|(key, args)| {
            self.associated_schema_parameters
                .binder_for(*key, args)
                .is_none()
        }) {
            let applications = out.entry(key).or_default();
            if !applications.iter().any(|known| known.as_ref() == args) {
                applications.push(args.into());
            }
        }
        ty.for_each_child(&mut |child| self.collect_associated_schema_projections(child, out));
    }

    fn associated_schema_projection<'a>(&self, ty: &'a Ty) -> Option<(ProjectionKey, &'a [Ty])> {
        let Ty::AssocType {
            base,
            trait_id,
            trait_args,
            assoc_name,
            ..
        } = ty
        else {
            return None;
        };
        // A projection of a projection (`S.In.Item`) is keyed by the inner
        // one's binder.
        let parameter = self.bound_parameter(base)?;
        let owners = self.associated_type_owners(*trait_id, assoc_name);
        let [owner] = owners.as_slice() else {
            return None;
        };
        Some(((parameter, *owner, Symbol::intern(assoc_name)), trait_args))
    }

    /// `ty` as the checked-type tables spell it: inference and literals
    /// settled, every projection under its binder.
    pub(super) fn resolved_value_type(&self, ty: &Ty) -> Option<super::ResolvedTy> {
        let ty = self.bind_associated_schema_type(&self.normalize_preserving_aliases(ty));
        super::ResolvedTy::from_ty(&ty.materialize_literal_defaults()).ok()
    }

    /// Bind every projection in `ty`, minting the binders it still lacks.
    pub(super) fn intern_associated_schema_type(&mut self, ty: &Ty) -> Ty {
        let ty = self.normalize_preserving_aliases(ty);
        loop {
            let mut projections = CollectedProjections::new();
            self.collect_associated_schema_projections(&ty, &mut projections);
            if projections.is_empty() {
                return self.bind_associated_schema_type(&ty);
            }
            self.intern_associated_schema_projections(projections);
        }
    }

    pub(super) fn bind_associated_schema_type(&self, ty: &Ty) -> Ty {
        if let Some(binder) = self
            .associated_schema_projection(ty)
            .and_then(|(key, args)| self.associated_schema_parameters.binder_for(key, args))
        {
            return Ty::param(binder);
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
        let mut substitutions: HashMap<_, _> = signature
            .type_params
            .iter()
            .copied()
            .zip(arguments.iter().cloned())
            .collect();
        let mut expanded = Vec::new();
        let schemas = &self.associated_schema_parameters;
        // A projection's binder follows its base's.
        for binder in schemas.binders(&signature.type_params) {
            let argument = if let Some(argument) = substitutions.get(&binder) {
                argument.clone()
            } else {
                let ((base, trait_id, associated), args) = schemas.projection_for_id(binder.id)?;
                let args = substitute_projection_arguments(args, &substitutions);
                self.project_associated_type(substitutions.get(&base)?, trait_id, &args, associated)
            };
            substitutions.insert(binder, argument.clone());
            expanded.push(argument);
        }
        (!expanded.is_empty()).then_some(expanded)
    }
}
