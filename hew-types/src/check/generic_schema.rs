use super::{BTreeMap, Checker, HashMap, SpanKey, Symbol, Ty};

type ProjectionKey = (crate::ParamHead, crate::DefId, Symbol);
/// How many projections calls may add before the specialization counts as
/// unbounded.
const MAX_CALL_PROJECTIONS: usize = 256;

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
    /// Where each binder's projection is in `parameters`.
    binder_positions: HashMap<crate::TypeParamId, (ProjectionKey, usize)>,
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

    /// How many projections lead from a source parameter to `parameter`.
    pub(super) fn projection_depth(&self, mut parameter: crate::ParamHead) -> usize {
        let mut depth = 0;
        while let Some(((base, _, _), _)) = self.projection_for_id(parameter.id) {
            parameter = base;
            depth += 1;
        }
        depth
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
        let expanding = std::cell::RefCell::new(std::collections::HashSet::new());
        self.instantiate(ty, &bindings, defs, &|projection| {
            self.project_implementation(projection, defs, &expanding)
        })
    }

    /// Where every associated type meets the actual types: substitute
    /// `bindings` in `ty`, then replace each projection this leaves with its
    /// binder while its base is still a parameter, or with the type `project`
    /// finds for it.
    fn instantiate(
        &self,
        ty: &Ty,
        bindings: &HashMap<crate::ParamHead, Ty>,
        defs: &crate::DefTable,
        project: &dyn Fn(&Ty) -> Option<Ty>,
    ) -> Ty {
        let instantiate = |ty: &Ty| self.instantiate(ty, bindings, defs, project);
        let projection = match ty {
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
                let abstract_base = Ty::param(base);
                let base = instantiate(&abstract_base);
                let trait_args: Box<[_]> = args.iter().map(instantiate).collect();
                if base == abstract_base && trait_args.as_ref() == args {
                    return ty.clone();
                }
                Ty::AssocType {
                    base: Box::new(base),
                    trait_id,
                    trait_name: defs.path(trait_id).into(),
                    trait_args,
                    assoc_name: associated.as_str().into(),
                }
            }
            Ty::AssocType { .. } => ty.map_children_pub(&instantiate),
            _ => return ty.map_children_pub(&instantiate),
        };
        self.projection_binder(&projection)
            .map(Ty::param)
            .or_else(|| project(&projection))
            .unwrap_or(projection)
    }

    /// The binder of a projection of a parameter.
    fn projection_binder(&self, projection: &Ty) -> Option<crate::ParamHead> {
        let Ty::AssocType {
            base,
            trait_id,
            trait_args,
            assoc_name,
            ..
        } = projection
        else {
            return None;
        };
        let base = Checker::bare_param(base)?;
        self.binder_for((base, *trait_id, Symbol::intern(assoc_name)), trait_args)
    }

    /// The type an impl supplies for `projection`. A row can project the
    /// impl's own parameters, as `type Item = W.Item` does.
    fn project_implementation(
        &self,
        projection: &Ty,
        defs: &crate::DefTable,
        expanding: &std::cell::RefCell<std::collections::HashSet<Ty>>,
    ) -> Option<Ty> {
        let Ty::AssocType {
            base,
            trait_id,
            trait_args,
            assoc_name,
            ..
        } = projection
        else {
            return None;
        };
        let supplied = self.implementation(
            base,
            *trait_id,
            (!trait_args.is_empty()).then_some(trait_args),
            Symbol::intern(assoc_name),
        )?;
        if !expanding.borrow_mut().insert(projection.clone()) {
            return None;
        }
        let result = self.instantiate(&supplied, &HashMap::new(), defs, &|projection| {
            self.project_implementation(projection, defs, expanding)
        });
        expanding.borrow_mut().remove(projection);
        Some(result)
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
        let (key, position) = self.binder_positions.get(&id)?;
        let projection = &self.parameters.get(key)?[*position];
        Some((*key, projection.trait_args.as_ref()))
    }

    /// Project implicit associated binders through a method's checked receiver.
    #[must_use]
    pub fn instantiate_receiver_type(
        &self,
        ty: &Ty,
        obligations: &[super::ReceiverObligation],
        defs: &crate::DefTable,
    ) -> Ty {
        // The signature's own parameters are already applied.
        if Checker::bare_param(ty).is_some_and(|binder| self.projection_for_id(binder.id).is_some())
        {
            let bindings = obligations
                .iter()
                .map(|obligation| (obligation.param, obligation.arg.clone()))
                .collect();
            return self.instantiate(ty, &bindings, defs, &|_| None);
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

impl Checker {
    /// `ty` with `bindings` for its parameters, every associated type
    /// projected from them or under its binder.
    pub(super) fn instantiate_schema_type(
        &self,
        ty: &Ty,
        bindings: &HashMap<crate::ParamHead, Ty>,
    ) -> Ty {
        let instantiated = self.associated_schema_parameters.instantiate(
            ty,
            bindings,
            &self.defs,
            &|projection| Some(self.project_assoc_types(projection)),
        );
        self.bind_associated_schema_type(&instantiated)
    }

    /// Complete an instance's type actuals with the declaration-owned binders
    /// for associated projections such as `I.IntoIter`.
    pub(super) fn complete_associated_schema_substitutions(
        &self,
        substitutions: &mut HashMap<crate::ParamHead, Ty>,
    ) {
        let mut parameters: Vec<_> = substitutions.keys().copied().collect();
        parameters.sort_by_key(|parameter| parameter.id);
        self.extend_schema_bindings(&parameters, substitutions);
    }

    /// Bind every projection of `parameters` in `bindings`, and return the
    /// binders in schema order.
    fn extend_schema_bindings(
        &self,
        parameters: &[crate::ParamHead],
        bindings: &mut HashMap<crate::ParamHead, Ty>,
    ) -> Vec<crate::ParamHead> {
        // A projection's binder follows its base's.
        let binders = self.associated_schema_parameters.binders(parameters);
        for binder in &binders {
            if !bindings.contains_key(binder) {
                let actual = self.instantiate_schema_type(&Ty::param(*binder), bindings);
                bindings.insert(*binder, self.finalize_type_for_handoff(&actual));
            }
        }
        binders
    }

    /// Mint every binder a generic body needs for the projections it names,
    /// passes to a callee or inherits through a trait default.
    pub(super) fn prepare_associated_schema_parameters(&mut self) {
        loop {
            self.prepare_written_associated_schema_parameters();
            if !self.prepare_call_associated_schema_parameters() {
                return;
            }
            let projections = self.default_body_projections();
            if projections.is_empty() {
                break;
            }
            self.intern_associated_schema_projections(projections);
        }
        self.settle_default_body_bindings();
    }

    /// What the trait binders of each inherited default mean in its impl.
    fn default_body_bindings(&self) -> Vec<(crate::DefId, HashMap<crate::ParamHead, Ty>)> {
        let mut bodies: Vec<_> = self
            .effect_graph
            .defaults
            .iter()
            .filter_map(|(body, (_, bindings))| match body {
                crate::ty::EffectBody::Declaration(body) => Some((*body, bindings)),
                _ => None,
            })
            .collect();
        bodies.sort_by_key(|(body, _)| *body);
        bodies
            .into_iter()
            .map(|(body, bindings)| {
                let mut bindings = bindings
                    .iter()
                    .map(|(parameter, ty)| {
                        (
                            *parameter,
                            self.instantiate_schema_type(ty, &HashMap::new()),
                        )
                    })
                    .collect();
                self.complete_associated_schema_substitutions(&mut bindings);
                (body, bindings)
            })
            .collect()
    }

    /// The projections of an impl's own parameters that its inherited defaults
    /// need and that have no binder yet.
    fn default_body_projections(&self) -> CollectedProjections {
        let mut projections = CollectedProjections::new();
        for (_, bindings) in self.default_body_bindings() {
            for ty in bindings.values() {
                self.collect_associated_schema_projections(ty, &mut projections);
            }
        }
        projections
    }

    /// Publish the settled meaning of each inherited default's trait binders
    /// to the effect solver and to the facts lowering reads.
    fn settle_default_body_bindings(&mut self) {
        for (body, bindings) in self.default_body_bindings() {
            if let Some(binders) = self.impl_method_binders.get_mut(&body) {
                binders.default_bindings = bindings
                    .iter()
                    .map(|(parameter, ty)| (*parameter, ty.clone()))
                    .collect();
                binders
                    .default_bindings
                    .sort_by_key(|(parameter, _)| parameter.id);
            }
            if let Some((_, settled)) = self
                .effect_graph
                .defaults
                .get_mut(&crate::ty::EffectBody::Declaration(body))
            {
                *settled = bindings;
            }
        }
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

    /// Mint the binders calls need. `false` once a call needs an unbounded
    /// number of them, which is reported.
    fn prepare_call_associated_schema_parameters(&mut self) -> bool {
        let calls: BTreeMap<_, _> = self
            .call_type_args
            .iter()
            .map(|(site, arguments)| {
                let arguments: Vec<_> = arguments
                    .iter()
                    .map(|ty| self.normalize_for_use(ty))
                    .collect();
                (site.clone(), arguments)
            })
            .collect();
        // The callee's binder each minted one supplies.
        let mut demanded_by = HashMap::new();
        // A generic body can forward an associated type to a callee without
        // naming the projection itself. Repeat until callers of those bodies
        // also carry the required projections.
        loop {
            let minted = demanded_by.len();
            for (site, arguments) in &calls {
                let expanded = self
                    .expand_call_associated_schema_arguments(site, arguments)
                    .unwrap_or_else(|| arguments.iter().map(|ty| (None, ty.clone())).collect());
                for (formal, argument) in expanded {
                    let mut projections = CollectedProjections::new();
                    self.collect_associated_schema_projections(
                        &self.normalize_for_use(&argument),
                        &mut projections,
                    );
                    let unbounded = demanded_by.len() > MAX_CALL_PROJECTIONS
                        || projections.keys().any(|(base, _, _)| {
                            self.projection_recurs(*base, formal, &demanded_by)
                        });
                    if unbounded {
                        self.report_unbounded_projection(site);
                        return false;
                    }
                    for (key, applications) in projections {
                        for args in applications {
                            let binder = self.intern_associated_schema_parameter(key, args);
                            demanded_by.insert(binder.id, formal);
                        }
                    }
                }
            }
            if demanded_by.len() == minted {
                return true;
            }
        }
    }

    /// Whether supplying `formal` with a projection of `base` repeats forever:
    /// the chain of calls that asks for it already passed a shorter projection
    /// of the same parameter, so each turn asks for a longer one.
    fn projection_recurs(
        &self,
        base: crate::ParamHead,
        mut formal: Option<crate::ParamHead>,
        demanded_by: &HashMap<crate::TypeParamId, Option<crate::ParamHead>>,
    ) -> bool {
        let schemas = &self.associated_schema_parameters;
        let source = schemas.parameter_source(base);
        let depth = schemas.projection_depth(base) + 1;
        while let Some(binder) = formal {
            let shorter = schemas.projection_depth(binder);
            if shorter > 0 && shorter < depth && schemas.parameter_source(binder) == source {
                return true;
            }
            formal = demanded_by.get(&binder.id).copied().flatten();
        }
        false
    }

    fn report_unbounded_projection(&mut self, site: &SpanKey) {
        let callee = self.selected_callable_declaration_at(site);
        let source_module = self.expr_type_source_modules.get(site).cloned().flatten();
        let error = self.specialization_limit_error(
            callee.as_slice(),
            "needs a longer associated type for each nested call",
            site.start..site.end,
            source_module,
        );
        self.errors.push(error);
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
        let schemas = &mut self.associated_schema_parameters;
        let applications = schemas.parameters.entry(key).or_default();
        schemas
            .binder_positions
            .insert(parameter.id, (key, applications.len()));
        applications.push(ProjectionParameter {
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
                    .map(|(_, ty)| self.finalize_type_for_handoff(ty))
                    .collect();
            }
        }
    }

    /// The callee's binders at a call, each with its actual type.
    fn expand_call_associated_schema_arguments(
        &self,
        site: &SpanKey,
        arguments: &[Ty],
    ) -> Option<Vec<(Option<crate::ParamHead>, Ty)>> {
        let declaration = self.selected_callable_declaration_at(site)?;
        let signature = self.fn_sigs.get(&declaration)?;
        if signature.type_params.is_empty() || arguments.len() < signature.type_params.len() {
            return None;
        }
        let mut bindings = signature
            .type_params
            .iter()
            .copied()
            .zip(arguments.iter().cloned())
            .collect();
        Some(
            self.extend_schema_bindings(&signature.type_params, &mut bindings)
                .into_iter()
                .map(|binder| (Some(binder), bindings[&binder].clone()))
                .collect(),
        )
    }
}
