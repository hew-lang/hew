use super::{BTreeMap, Checker, HashMap, SpanKey, Symbol, Ty};

type ProjectionKey = (crate::ParamHead, crate::DefId, Symbol);
/// How many times one demand chain may ask for a larger projection of the same
/// parameter. A chain visits a parameter twice only through recursion, and each
/// turn of a recursion that needs a longer projection asks for a longer one
/// again. A chain without recursion never counts, however many calls it has.
const MAX_PROJECTION_GROWTH: usize = 4;

type CollectedProjections = BTreeMap<ProjectionKey, Vec<Box<[Ty]>>>;

#[derive(Debug, Clone)]
struct ProjectionParameter {
    binder: crate::ParamHead,
    trait_name: Box<str>,
    trait_args: Box<[Ty]>,
}

/// A generic instantiation that supplies a callee's binders: a call, or an
/// impl inheriting a trait default.
struct SchemaDemand {
    /// The parameters the callee declares.
    formals: Vec<crate::ParamHead>,
    /// Their actual types here.
    actuals: Vec<Ty>,
    /// The call, unless an impl inherits the callee.
    site: Option<SpanKey>,
}

/// Why a binder was minted: the callee's binder it supplies, and where.
struct BinderDemand {
    formal: crate::ParamHead,
    demand: usize,
}

#[derive(Debug, Clone, Default)]
/// Implicit declaration-owned binders for associated types in generic bodies.
pub struct AssociatedTypeSchemas {
    pub(super) implementations:
        HashMap<(super::ResolvedTy, crate::DefId, Symbol), Vec<super::types::ImplAssociatedType>>,
    /// The projections of each parameter, by declaring trait and name.
    parameters:
        BTreeMap<crate::ParamHead, BTreeMap<(crate::DefId, Symbol), Vec<ProjectionParameter>>>,
    /// The index after each owner's last minted binder.
    next_index: HashMap<crate::def_table::ParamOwner, usize>,
    /// Where each binder's projection is in `parameters`.
    binder_positions: HashMap<crate::TypeParamId, (ProjectionKey, usize)>,
    /// The functions refused because each call needs a longer projection.
    pub(super) unbounded: rustc_hash::FxHashSet<crate::DefId>,
}

/// How many of `sizes` exceed every size before them.
pub(super) fn count_growth(mut sizes: impl Iterator<Item = usize>) -> usize {
    let mut largest = sizes.next().unwrap_or(usize::MAX);
    sizes
        .filter(|size| {
            let grew = *size > largest;
            largest = largest.max(*size);
            grew
        })
        .count()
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

    /// Whether `parameter` stands for an associated type and not one a
    /// declaration writes.
    pub(crate) fn is_projection(&self, parameter: crate::ParamHead) -> bool {
        self.projection_for_id(parameter.id).is_some()
    }

    /// The size of `ty`, each projection's binder counted as the projection.
    pub(super) fn type_size(&self, ty: &Ty) -> usize {
        let mut size = 1;
        if let Some(((base, _, _), args)) =
            Checker::bare_param(ty).and_then(|binder| self.projection_for_id(binder.id))
        {
            size += self.type_size(&Ty::param(base));
            size += args.iter().map(|arg| self.type_size(arg)).sum::<usize>();
        }
        ty.for_each_child(&mut |child| size += self.type_size(child));
        size
    }

    pub(crate) fn instantiate_resolved_member(
        &self,
        member: &super::ResolvedTy,
        parameters: &[crate::ParamHead],
        arguments: &[super::ResolvedTy],
    ) -> Result<super::ResolvedTy, crate::value_class::ClassError> {
        // A closure argument keeps its captures only in the boundary form.
        let substituted = crate::resolved_ty::substitute_type_params(member, parameters, arguments);
        if !substituted.to_ty().has_type_parameters() {
            return Ok(substituted);
        }
        let member = self.instantiate_member(&member.to_ty(), parameters, arguments);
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
    ) -> Ty {
        let bindings = parameters
            .iter()
            .copied()
            .zip(arguments.iter().map(super::ResolvedTy::to_ty))
            .collect();
        self.instantiate_stored(ty, &bindings)
    }

    /// The type of a declaration's stored member under `bindings`.
    pub(crate) fn instantiate_stored(
        &self,
        ty: &Ty,
        bindings: &HashMap<crate::ParamHead, Ty>,
    ) -> Ty {
        let expanding = std::cell::RefCell::new(rustc_hash::FxHashSet::default());
        self.instantiate(ty, bindings, &|projection| {
            self.project_implementation(projection, &expanding)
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
        project: &dyn Fn(&Ty) -> Option<Ty>,
    ) -> Ty {
        let instantiate = |ty: &Ty| self.instantiate(ty, bindings, project);
        let projection = match ty {
            Ty::Named {
                head: crate::TypeHead::Param(parameter),
                args,
            } if args.is_empty() => {
                if let Some(argument) = bindings.get(parameter) {
                    return argument.clone();
                }
                let Some(((base, trait_id, associated), projection)) =
                    self.projection_of(parameter.id)
                else {
                    return ty.clone();
                };
                let args = projection.trait_args.as_ref();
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
                    trait_name: projection.trait_name.clone(),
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
        expanding: &std::cell::RefCell<rustc_hash::FxHashSet<Ty>>,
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
        let result = self.instantiate(&supplied, &HashMap::default(), &|projection| {
            self.project_implementation(projection, expanding)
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
        let own = Checker::impl_self_key(receiver)?;
        let blanket = (own != Checker::BLANKET_KEY).then_some(Checker::BLANKET_KEY);
        let mut matches = std::iter::once(own)
            .chain(blanket)
            .filter_map(|key| self.implementations.get(&(key, trait_id, associated)))
            .flatten()
            .filter_map(|binding| binding.instantiate(receiver, trait_args));
        let binding = matches.next()?;
        // An argument-free projection carrier can only identify a unique row.
        matches.next().is_none().then_some(binding)
    }

    fn binder_for(&self, key: ProjectionKey, args: &[Ty]) -> Option<crate::ParamHead> {
        let (base, trait_id, associated) = key;
        self.parameters
            .get(&base)?
            .get(&(trait_id, associated))?
            .iter()
            .find_map(|projection| {
                (projection.trait_args.as_ref() == args).then_some(projection.binder)
            })
    }

    pub(super) fn projection_for_id(
        &self,
        id: crate::TypeParamId,
    ) -> Option<(ProjectionKey, &[Ty])> {
        let (key, projection) = self.projection_of(id)?;
        Some((key, projection.trait_args.as_ref()))
    }

    fn projection_of(
        &self,
        id: crate::TypeParamId,
    ) -> Option<(ProjectionKey, &ProjectionParameter)> {
        let (key, position) = self.binder_positions.get(&id)?;
        let (base, trait_id, associated) = key;
        let applications = self.parameters.get(base)?.get(&(*trait_id, *associated))?;
        Some((*key, &applications[*position]))
    }

    /// Project implicit associated binders through a method's checked receiver.
    #[must_use]
    pub fn instantiate_receiver_type(
        &self,
        ty: &Ty,
        obligations: &[super::ReceiverObligation],
    ) -> Ty {
        // The signature's own parameters are already applied.
        if Checker::bare_param(ty).is_some_and(|binder| self.projection_for_id(binder.id).is_some())
        {
            let bindings = obligations
                .iter()
                .map(|obligation| (obligation.param, obligation.arg.clone()))
                .collect();
            return self.instantiate(ty, &bindings, &|_| None);
        }
        ty.map_children_pub(&|child| self.instantiate_receiver_type(child, obligations))
    }

    /// Expand source binders into the body's checked substitution schema: each
    /// parameter, then the binders of its projections and of theirs.
    #[must_use]
    pub fn binders(&self, parameters: &[crate::ParamHead]) -> Vec<crate::ParamHead> {
        let mut expanded = Vec::new();
        let mut known = rustc_hash::FxHashSet::default();
        let mut pending: Vec<_> = parameters.iter().rev().copied().collect();
        while let Some(parameter) = pending.pop() {
            if !known.insert(parameter) {
                continue;
            }
            expanded.push(parameter);
            let projections = self.parameters.get(&parameter).into_iter();
            pending.extend(
                projections
                    .flat_map(|projections| projections.values().rev())
                    .flat_map(|applications| applications.iter().rev())
                    .map(|projection| projection.binder),
            );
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
        let instantiated =
            self.registry
                .associated_types
                .instantiate(ty, bindings, &|projection| {
                    Some(self.project_assoc_types(projection))
                });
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
        let binders = self.registry.associated_types.binders(parameters);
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
        self.prepare_written_associated_schema_parameters();
        self.prepare_demanded_associated_schema_parameters();
        self.settle_default_body_bindings();
    }

    /// What the trait binders of each inherited default mean in its impl.
    pub(super) fn default_body_bindings(
        &self,
    ) -> Vec<(crate::DefId, HashMap<crate::ParamHead, Ty>)> {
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
                            self.instantiate_schema_type(ty, &HashMap::default()),
                        )
                    })
                    .collect();
                self.complete_associated_schema_substitutions(&mut bindings);
                (body, bindings)
            })
            .collect()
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
            // Only a projection, inferred type or alias can introduce a
            // new associated binder. Order just those sites, before rebuilding
            // any types or changing the lexical module.
            let annotations: BTreeMap<_, _> = self
                .annotation_types
                .iter()
                .filter(|(_, (ty, _))| self.needs_normalization(ty))
                .collect();
            for (ty, module) in annotations.into_values() {
                self.current_module.clone_from(module);
                self.collect_associated_schema_projections(
                    &self.normalize_for_use(ty),
                    &mut projections,
                );
            }
            let expressions: BTreeMap<_, _> = self
                .expr_types
                .iter()
                .filter(|(site, ty)| {
                    self.needs_normalization(ty)
                        && self
                            .finalization_memo
                            .reuse()
                            .is_none_or(|facts| !facts.expressions.contains_key(*site))
                })
                .collect();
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

    /// Every place that supplies a callee's binders, calls in source order
    /// before inherited defaults.
    fn schema_demands(&self) -> Vec<SchemaDemand> {
        let calls: BTreeMap<_, _> = self.call_type_args.iter().collect();
        let calls = calls.into_iter().map(|(site, arguments)| SchemaDemand {
            formals: self
                .call_schema_parameters(site, arguments)
                .unwrap_or_default(),
            actuals: arguments
                .iter()
                .map(|ty| self.normalize_for_use(ty))
                .collect(),
            site: Some(site.clone()),
        });
        let defaults: BTreeMap<_, _> = self
            .effect_graph
            .defaults
            .iter()
            .filter_map(|(body, (_, bindings))| match body {
                crate::ty::EffectBody::Declaration(body) => Some((*body, bindings)),
                _ => None,
            })
            .collect();
        let defaults = defaults.into_values().map(|bindings| {
            let bindings: BTreeMap<_, _> = bindings.iter().collect();
            SchemaDemand {
                formals: bindings.keys().map(|parameter| **parameter).collect(),
                actuals: bindings
                    .into_values()
                    .map(|ty| self.normalize_for_use(ty))
                    .collect(),
                site: None,
            }
        });
        calls.chain(defaults).collect()
    }

    /// Mint the binders calls and inherited defaults need. A generic body can
    /// forward an associated type to a callee without naming the projection
    /// itself, so each binder minted for a parameter revisits the places that
    /// supply that parameter.
    ///
    /// Each binder is followed to its end before its siblings. A recursion that
    /// never ends then meets the growth limit after a few steps, and its
    /// parameter is followed no further, however many projections a turn asks
    /// for.
    fn prepare_demanded_associated_schema_parameters(&mut self) {
        let demands = self.schema_demands();
        let mut suppliers: HashMap<crate::ParamHead, Vec<usize>> = HashMap::default();
        let mut pending = Vec::new();
        for (index, demand) in demands.iter().enumerate().rev() {
            for formal in &demand.formals {
                suppliers.entry(*formal).or_default().push(index);
            }
            let binders = self.registry.associated_types.binders(&demand.formals);
            if demand.actuals.len() > demand.formals.len() {
                pending.push((index, None));
            }
            pending.extend(
                binders
                    .into_iter()
                    .rev()
                    .map(|binder| (index, Some(binder))),
            );
        }
        let mut reasons: HashMap<crate::TypeParamId, BinderDemand> = HashMap::default();
        let mut refused = rustc_hash::FxHashSet::default();
        while let Some((index, formal)) = pending.pop() {
            let demand = &demands[index];
            let supplied = match formal {
                Some(formal) => {
                    let bindings = demand
                        .formals
                        .iter()
                        .copied()
                        .zip(demand.actuals.iter().cloned())
                        .collect();
                    let actual = self.instantiate_schema_type(&Ty::param(formal), &bindings);
                    vec![self.normalize_for_use(&self.finalize_type_for_handoff(&actual))]
                }
                None => demand.actuals[demand.formals.len()..].to_vec(),
            };
            for actual in supplied {
                // Binding a projection exposes the projections of it.
                loop {
                    let mut projections = CollectedProjections::new();
                    self.collect_associated_schema_projections(&actual, &mut projections);
                    projections.retain(|(base, _, _), _| {
                        !refused.contains(&self.registry.associated_types.parameter_source(*base))
                    });
                    if projections.is_empty() {
                        break;
                    }
                    for (key, args) in projections
                        .into_iter()
                        .flat_map(|(key, all)| all.into_iter().map(move |args| (key, args)))
                    {
                        let binder = self.intern_associated_schema_parameter(key, args);
                        let source = self.registry.associated_types.parameter_source(binder);
                        if let Some(formal) = formal {
                            reasons.insert(
                                binder.id,
                                BinderDemand {
                                    formal,
                                    demand: index,
                                },
                            );
                            if !refused.contains(&source)
                                && self.projection_recurs(binder, &reasons)
                            {
                                refused.insert(source);
                                self.report_unbounded_projection(binder, &reasons, &demands);
                            }
                        }
                        if refused.contains(&source) {
                            continue;
                        }
                        for &supplier in suppliers.get(&source).into_iter().flatten() {
                            pending.push((supplier, Some(binder)));
                        }
                    }
                }
            }
        }
    }

    /// The binders whose demand led to `binder`, newest first.
    fn demand_chain(
        binder: crate::ParamHead,
        reasons: &HashMap<crate::TypeParamId, BinderDemand>,
    ) -> impl Iterator<Item = (crate::ParamHead, Option<&BinderDemand>)> {
        let mut next = Some(binder);
        std::iter::from_fn(move || {
            let binder = next?;
            let reason = reasons.get(&binder.id);
            next = reason.map(|reason| reason.formal);
            Some((binder, reason))
        })
    }

    /// Whether the chain of demands behind `binder` repeats forever: every
    /// turn asks for a larger projection of the parameter `binder` projects.
    fn projection_recurs(
        &self,
        binder: crate::ParamHead,
        reasons: &HashMap<crate::TypeParamId, BinderDemand>,
    ) -> bool {
        let schemas = &self.registry.associated_types;
        let source = schemas.parameter_source(binder);
        let sizes: Vec<_> = Self::demand_chain(binder, reasons)
            .filter(|(binder, _)| schemas.parameter_source(*binder) == source)
            .map(|(binder, _)| schemas.type_size(&Ty::param(binder)))
            .collect();
        count_growth(sizes.into_iter().rev()) > MAX_PROJECTION_GROWTH
    }

    /// Refuse the call that asks for the projection. An impl inheriting a
    /// default repeats a demand but does not start one.
    fn report_unbounded_projection(
        &mut self,
        binder: crate::ParamHead,
        reasons: &HashMap<crate::TypeParamId, BinderDemand>,
        demands: &[SchemaDemand],
    ) {
        let site = Self::demand_chain(binder, reasons)
            .find_map(|(_, reason)| demands[reason?.demand].site.as_ref())
            .expect("only a call can repeat a demand");
        let callee = self.selected_callable_declaration_at(site);
        self.registry.associated_types.unbounded.extend(callee);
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
        if let Some(binder) = self.registry.associated_types.binder_for(key, &trait_args) {
            return binder;
        }
        let (base, _, associated) = key;
        let Some(declaration) = base.id.declaration_owner() else {
            return base;
        };
        let declared = self.scopes.declaration_parameters(declaration).len();
        let trait_name = self.defs.path(key.1).into();
        let schemas = &mut self.registry.associated_types;
        let index = schemas.next_index.entry(base.id.owner).or_insert(declared);
        let parameter = crate::ParamHead::new(
            crate::TypeParamId::new(base.id.owner, *index),
            Symbol::intern(&format!("{}.{}", base.spelling, associated)),
        );
        *index += 1;
        let applications = schemas
            .parameters
            .entry(base)
            .or_default()
            .entry((key.1, key.2))
            .or_default();
        schemas
            .binder_positions
            .insert(parameter.id, (key, applications.len()));
        applications.push(ProjectionParameter {
            binder: parameter,
            trait_name,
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
                .and_then(|(key, args)| self.registry.associated_types.binder_for(key, args))
        })
    }

    /// Every projection in `ty` that has no binder yet.
    fn collect_associated_schema_projections(&self, ty: &Ty, out: &mut CollectedProjections) {
        if let Some((key, args)) = self.associated_schema_projection(ty).filter(|(key, args)| {
            self.registry
                .associated_types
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
            .and_then(|(key, args)| self.registry.associated_types.binder_for(key, args))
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
            if let Some(expanded) = self
                .selected_callable_declaration_at(site)
                .and_then(|callee| self.expand_associated_schema_arguments(callee, arguments))
            {
                *arguments = expanded;
            }
        }
    }

    /// The type parameters a call's arguments bind, when it calls a generic
    /// declaration with all of them.
    fn call_schema_parameters(
        &self,
        site: &SpanKey,
        arguments: &[Ty],
    ) -> Option<Vec<crate::ParamHead>> {
        let declaration = self.selected_callable_declaration_at(site)?;
        self.schema_parameters(declaration, arguments)
    }

    fn schema_parameters(
        &self,
        declaration: crate::DefId,
        arguments: &[Ty],
    ) -> Option<Vec<crate::ParamHead>> {
        let parameters = &self.fn_sigs.get(&declaration)?.type_params;
        (!parameters.is_empty() && arguments.len() >= parameters.len()).then(|| parameters.clone())
    }

    /// The settled actuals of every binder `declaration`'s body is generic
    /// over, projections of its own parameters included, when `arguments`
    /// supplies all of its type parameters.
    pub(super) fn expand_associated_schema_arguments(
        &self,
        declaration: crate::DefId,
        arguments: &[Ty],
    ) -> Option<Vec<Ty>> {
        let formals = self.schema_parameters(declaration, arguments)?;
        let mut bindings = formals
            .iter()
            .copied()
            .zip(arguments.iter().cloned())
            .collect();
        Some(
            self.extend_schema_bindings(&formals, &mut bindings)
                .iter()
                .map(|binder| self.finalize_type_for_handoff(&bindings[binder]))
                .collect(),
        )
    }
}
