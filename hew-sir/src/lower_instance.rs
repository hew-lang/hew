//! Instance admission: type-fact and shape requests, monomorphization and closure/vtable requests.

use crate::SirLoweringError;

use super::{
    callable_signature, callable_signature_with_substitution, dyn_boundary_passing,
    dyn_passing_admits, function_source_origin, is_supported_instance_type_arg, project_type_facts,
    require_aggregate_shape, require_variant_shape, AggregateShapeRef, BTreeMap, BTreeSet,
    BodySource, Builder, BytesLiteralId, CallableId, CallableInstance, CallableState,
    CallableTable, Cow, DefId, EntryAdapter, EntryExitAction, FunctionSourceOrigin, HashMap,
    HashSet, HirExpr, HirExprKind, HirFn, HirItem, HirModule, InstanceService, LoweringInput,
    OwnKind, ResolvedTy, SemAbiParam, SemCallConv, SemCallable, SemCallableKind, SemFunction,
    SemGenericTemplate, SemModule, SemParamPassing, SemSignature, SirInstanceKey,
    SirLoweringStatus, SirRootSelectionError, StringLiteralId, TypeCheckOutput, TypeFactService,
    TypeInstanceKey, TypeSubstitution, VariantShapeId, VecDeque, SIR_GENERIC_INSTANCE_CAP,
};

impl<'a> InstanceService<'a> {
    pub(super) fn new(module: &'a HirModule, facts: &'a TypeCheckOutput) -> Self {
        let checked_facts =
            TypeFactService::new(facts.type_fact_context.clone(), facts.type_facts.clone());
        Self {
            module,
            callable_facts: super::callable_facts::CallableFacts::new(facts),
            pointer_width: facts.pointer_width,
            checked_facts,
            passing: super::passing::Plan::default(),
            direct_bodies: HashMap::new(),
            table: CallableTable::from_hir(module),
            states: Vec::new(),
            statuses: Vec::new(),
            by_instance: HashMap::new(),
            closures: Vec::new(),
            actors: Vec::new(),
            lambda_instances: HashMap::new(),
            awaiting_lambda: false,
            actor_sources: HashMap::new(),
            supervisors: Vec::new(),
            synthetic_sources: HashMap::new(),
            metadata_bindings: BTreeSet::new(),
            closures_by_instance: HashMap::new(),
            closure_sources: Vec::new(),
            specialized_closure_entries: 0,
            value_instances: 0,
            callable_specializations: Vec::new(),
            callable_demands: BTreeMap::new(),
            callable_coercions: BTreeSet::new(),
            loop_headers: HashMap::new(),
            whole_matches: Vec::new(),
            loaned_matches: HashSet::new(),
            loop_header_widened: false,
            vtables: Vec::new(),
            vtables_by_erasure: HashMap::new(),
            offloads: Vec::new(),
            offloads_by_declaration: HashMap::new(),
            entry_adapters: HashMap::new(),
            test_entries: Vec::new(),
            used_templates: std::collections::HashSet::new(),
            scanned_record_closes: 0,
            demanded_opaque_closes: std::collections::HashSet::new(),
            pending: VecDeque::new(),
            functions: Vec::new(),
            aggregate_shapes: Vec::new(),
            aggregate_shapes_by_type: HashMap::new(),
            variant_shapes: Vec::new(),
            variant_shapes_by_type: HashMap::new(),
            release_effects: std::cell::RefCell::default(),
            completed_shape_closures: std::collections::HashSet::new(),
            string_literals: BTreeMap::new(),
            bytes_literals: BTreeMap::new(),
            clone_impls: BTreeMap::new(),
            value_capabilities: BTreeMap::new(),
            structural_display: BTreeMap::new(),
            wire_plans: HashMap::new(),
            hit_limit: false,
        }
    }

    pub(super) fn release_properties(&self, ty: &ResolvedTy) -> crate::ReleaseProperties {
        let mut known = self.release_effects.borrow_mut();
        if let Some(&properties) = known.get(ty) {
            return properties;
        }
        let properties = crate::resource::release_properties(
            ty,
            &known,
            |ty| crate::resource::release_leaf(self.module, ty),
            |ty, pending| {
                if let Some(id) = self.aggregate_shapes_by_type.get(ty) {
                    pending.extend(
                        self.aggregate_shapes[id.0 as usize]
                            .fields
                            .iter()
                            .map(|field| field.ty.clone()),
                    );
                }
                if let Some(id) = self.variant_shapes_by_type.get(ty) {
                    pending.extend(
                        self.variant_shapes[id.0 as usize]
                            .variants
                            .iter()
                            .flat_map(|variant| &variant.fields)
                            .map(|field| field.ty.clone()),
                    );
                }
            },
        );
        if self.completed_shape_closures.contains(ty) {
            known.insert(ty.clone(), properties);
        }
        properties
    }

    pub(super) fn member_release_properties(&self, ty: &ResolvedTy) -> crate::ReleaseProperties {
        if let Some(id) = self
            .aggregate_shapes_by_type
            .get(ty)
            .filter(|_| crate::resource::record_resource_lifecycle(self.module, ty).is_some())
        {
            self.aggregate_shapes[id.0 as usize]
                .fields
                .iter()
                .map(|field| self.release_properties(&field.ty))
                .fold(
                    crate::ReleaseProperties::default(),
                    crate::ReleaseProperties::union,
                )
        } else {
            self.release_properties(ty)
        }
    }

    pub(super) fn callable(&self, id: CallableId) -> Option<&SemCallable> {
        self.table.callable(id)
    }

    pub(super) fn require_key_capabilities(
        &mut self,
        ty: &ResolvedTy,
    ) -> Result<(), SirLoweringError> {
        for capability in [
            hew_types::ValueCapability::Hash,
            hew_types::ValueCapability::Eq,
        ] {
            self.require_value_capability(ty, capability)?;
        }
        Ok(())
    }

    pub(super) fn require_value_capability(
        &mut self,
        ty: &ResolvedTy,
        capability: hew_types::ValueCapability,
    ) -> Result<(), SirLoweringError> {
        let key = (ty.clone(), capability);
        if self.value_capabilities.contains_key(&key) {
            return Ok(());
        }
        self.require_type_facts(ty)?;
        let mut selected = self
            .checked_facts
            .capability_plan(ty, capability)
            .map_err(|error| {
                SirLoweringError::from(format!(
                    "cannot select {capability:?} for `{}`: {error}",
                    ty.user_facing()
                ))
            })?
            .ok_or_else(|| {
                SirLoweringError::from(format!(
                    "`{}` has no selected {capability:?} implementation",
                    ty.user_facing()
                ))
            })?;
        if let hew_types::ValueMethodPlan::User { method, .. } = selected.plan() {
            if let Some(template) = self.table.templates.get(method) {
                let parameters = &template.function.type_params;
                selected.complete_arguments(self.checked_facts.context(), parameters)?;
            }
        }
        let callable = match selected.plan() {
            hew_types::ValueMethodPlan::Derived => None,
            hew_types::ValueMethodPlan::User { method, type_args } => {
                let callable = if self.table.templates.contains_key(method) {
                    self.request_value_instance(*method, type_args.clone())?
                } else {
                    if !type_args.is_empty() {
                        return Err("selected nongeneric capability has type arguments"
                            .to_string()
                            .into());
                    }
                    let id = self.admit_monomorphic(*method).map_err(|reason| {
                        reason.with_context(&format!(
                            "selected capability `{}` has no admitted HIR callable",
                            self.module.defs.path(*method)
                        ))
                    })?;
                    self.request_body(id);
                    id
                };
                let metadata = self.callable(callable).ok_or_else(|| {
                    SirLoweringError::from(
                        "selected capability callable disappeared from its table".to_string(),
                    )
                })?;
                let facts = self
                    .checked_facts
                    .rows()
                    .get(&TypeInstanceKey(ty.clone()))
                    .ok_or_else(|| {
                        SirLoweringError::from(
                            "selected capability type facts disappeared".to_string(),
                        )
                    })?;
                crate::capability::verify_capability_signature(ty, capability, metadata, *facts)?;
                Some(callable)
            }
        };
        let derived = matches!(selected.plan(), hew_types::ValueMethodPlan::Derived);
        self.value_capabilities.insert(
            key.clone(),
            crate::SemValueMethodPlan {
                selection: selected,
                callable,
            },
        );
        if derived {
            let result = crate::derived_capability_demands(
                ty,
                capability,
                &self.aggregate_shapes,
                &self.variant_shapes,
            )
            .map_err(SirLoweringError::from)
            .and_then(|demands| {
                for (component, component_capability) in demands {
                    self.require_value_capability(&component, component_capability)?;
                }
                Ok(())
            });
            if let Err(reason) = result {
                self.value_capabilities.remove(&key);
                return Err(reason);
            }
        }
        Ok(())
    }

    pub(super) fn require_structural_rendering(
        &mut self,
        key: &crate::StructuralType,
    ) -> Result<(), SirLoweringError> {
        if self.structural_display.contains_key(key) {
            return Ok(());
        }
        self.require_type_facts(&key.value)?;
        self.structural_display
            .insert(key.clone(), crate::SemStructuralRender::default());
        let result = self.select_structural_rendering(key);
        if result.is_err() {
            self.structural_display.remove(key);
        }
        result
    }

    fn select_structural_rendering(
        &mut self,
        key: &crate::StructuralType,
    ) -> Result<(), SirLoweringError> {
        let ty = &key.value;
        if let Some((method, type_args)) = self
            .checked_facts
            .display_method_for_type(ty, &key.source)
            .map_err(|error| {
                SirLoweringError::from(format!(
                    "cannot select Display for `{}`: {error}",
                    ty.user_facing()
                ))
            })?
        {
            let instance = if type_args.is_empty() && !self.table.templates.contains_key(&method) {
                hew_types::EntryCallableInstance::Declared
            } else {
                hew_types::EntryCallableInstance::Generic { type_args }
            };
            let callable = self.resolve_entry_display(method, &instance)?;
            if callable.signature.return_ty != ResolvedTy::String
                || callable.signature.params.len() != 1
                || callable.signature.params[0].ty != *ty
                || !matches!(
                    callable.signature.params[0].passing,
                    SemParamPassing::Borrow | SemParamPassing::ReadOnly
                )
            {
                return Err(
                    "selected Display has an incompatible borrowed formatter signature".into(),
                );
            }
            self.structural_display.insert(
                key.clone(),
                crate::SemStructuralRender {
                    display: Some(callable.id),
                    members: Vec::new(),
                },
            );
            return Ok(());
        }
        let members = self.structural_rendering_members(key)?;
        for member in &members {
            self.require_structural_rendering(member)?;
        }
        self.structural_display.insert(
            key.clone(),
            crate::SemStructuralRender {
                display: None,
                members,
            },
        );
        Ok(())
    }

    pub(super) fn structural_rendering_members(
        &self,
        key: &crate::StructuralType,
    ) -> Result<Vec<crate::StructuralType>, SirLoweringError> {
        let ty = &key.value;
        let source = self.checked_facts.rendering_source(&key.source)?;
        let source_args = match &source {
            ResolvedTy::Tuple(args) | ResolvedTy::Named { args, .. } => args.as_slice(),
            _ => &[],
        };
        Ok(match ty {
            ResolvedTy::Tuple(members) => members
                .iter()
                .enumerate()
                .map(|(index, value)| crate::StructuralType {
                    value: value.clone(),
                    source: source_args.get(index).unwrap_or(value).clone(),
                })
                .collect(),
            ResolvedTy::Array(element, _) => vec![crate::StructuralType {
                value: (**element).clone(),
                source: match &source {
                    ResolvedTy::Array(declared, _) => (**declared).clone(),
                    _ => (**element).clone(),
                },
            }],
            ResolvedTy::Named {
                args,
                head:
                    hew_types::TypeHead::Builtin(
                        hew_types::BuiltinType::Vec | hew_types::BuiltinType::HashMap,
                    ),
                ..
            } => args
                .iter()
                .enumerate()
                .map(|(index, value)| crate::StructuralType {
                    value: value.clone(),
                    source: source_args.get(index).unwrap_or(value).clone(),
                })
                .collect(),
            ResolvedTy::Named {
                is_opaque: true, ..
            } => Vec::new(),
            _ => {
                let mut members = Vec::new();
                if let Some(shape) = self
                    .aggregate_shapes
                    .iter()
                    .find(|shape| shape.aggregate_ty == *ty)
                {
                    for field in &shape.fields {
                        let source = self
                            .checked_facts
                            .rendering_field(&source, None, &field.name)?
                            .unwrap_or_else(|| field.ty.clone());
                        members.push(crate::StructuralType {
                            value: field.ty.clone(),
                            source,
                        });
                    }
                } else if let Some(shape) = self
                    .variant_shapes
                    .iter()
                    .find(|shape| shape.enum_ty == *ty)
                {
                    for (index, variant) in shape.variants.iter().enumerate() {
                        for (position, field) in variant.visible_fields().iter().enumerate() {
                            let declared = self.checked_facts.rendering_field(
                                &source,
                                Some(&variant.name),
                                &field.name,
                            )?;
                            let source_builtin = match &source {
                                ResolvedTy::Named { head, .. } => head.builtin(),
                                _ => None,
                            };
                            let builtin_argument = source_builtin
                                .and_then(hew_types::BuiltinType::generic_enum)
                                .and_then(|decl| decl.variants.get(index))
                                .and_then(|variant| variant.payload_type_args.get(position))
                                .and_then(|argument| source_args.get(*argument));
                            let source = declared
                                .or_else(|| builtin_argument.cloned())
                                .unwrap_or_else(|| field.ty.clone());
                            members.push(crate::StructuralType {
                                value: field.ty.clone(),
                                source,
                            });
                        }
                    }
                }
                members
            }
        })
    }

    /// Whether a value a foreign call returns reaches string, bytes or
    /// collection storage. C builds that storage without the ledger, so a
    /// bounded actor charges it at the call through the value's descriptor;
    /// opaque handles, actors and scalars own nothing the budget counts.
    pub(super) fn foreign_result_charges_budget(
        &mut self,
        ty: &ResolvedTy,
    ) -> Result<bool, SirLoweringError> {
        self.require_type_facts(ty)?;
        let mut pending = vec![ty.clone()];
        let mut seen = BTreeSet::new();
        while let Some(ty) = pending.pop() {
            if !seen.insert(ty.clone()) {
                continue;
            }
            match &ty {
                ResolvedTy::String | ResolvedTy::Bytes => return Ok(true),
                ResolvedTy::Array(element, length) if *length != 0 => {
                    pending.push(element.as_ref().clone());
                }
                ResolvedTy::Tuple(fields) => pending.extend(fields.iter().cloned()),
                ResolvedTy::Named {
                    is_opaque: true, ..
                } => {}
                _ if hew_types::runtime_call::collection_type_arguments(&ty).is_some()
                    || hew_types::runtime_call::shared_handle_payload(&ty).is_some() =>
                {
                    return Ok(true);
                }
                _ => {
                    if let Some(id) = self.aggregate_shapes_by_type.get(&ty) {
                        let shape = &self.aggregate_shapes[id.0 as usize];
                        pending.extend(shape.fields.iter().map(|field| field.ty.clone()));
                    } else if let Some(id) = self.variant_shapes_by_type.get(&ty) {
                        let shape = &self.variant_shapes[id.0 as usize];
                        pending.extend(
                            shape
                                .variants
                                .iter()
                                .flat_map(|variant| variant.fields.iter())
                                .map(|field| field.ty.clone()),
                        );
                    }
                }
            }
        }
        Ok(false)
    }

    /// Admit a complete nested shape graph once per exact checked type.
    /// Single-row interning remains separate from successful closure admission.
    pub(super) fn require_type_facts(&mut self, ty: &ResolvedTy) -> Result<(), SirLoweringError> {
        super::check_type_specialization_bounds(ty, "type instantiation")?;
        if self.completed_shape_closures.contains(ty) {
            return Ok(());
        }
        let mut pending = vec![ty.clone()];
        let mut seen = BTreeSet::new();
        while let Some(ty) = pending.pop() {
            super::check_type_specialization_bounds(&ty, "type instantiation")?;
            if self.completed_shape_closures.contains(&ty) || !seen.insert(ty.clone()) {
                continue;
            }
            super::require_type_facts(&mut self.checked_facts, &ty)?;
            if !matches!(ty, ResolvedTy::Unit | ResolvedTy::Never)
                && !super::is_supported_call_value(self.module, &self.checked_facts, &ty)
            {
                return Err(format!(
                    "nested type `{}` has no semantic value contract",
                    ty.user_facing()
                )
                .into());
            }
            if let ResolvedTy::Array(element, _) = &ty {
                pending.push((**element).clone());
                continue;
            } else if let Some(payload) = hew_types::runtime_call::shared_handle_payload(&ty) {
                pending.push(payload.clone());
                continue;
            } else if let Some((builtin, arguments)) = super::collection_type_arguments(&ty) {
                for argument in arguments {
                    if !super::is_supported_call_value(self.module, &self.checked_facts, argument) {
                        let component = if builtin == hew_types::BuiltinType::Vec {
                            "vector element"
                        } else {
                            "collection component"
                        };
                        return Err(format!(
                            "{component} `{}` has no semantic value contract",
                            argument.user_facing(),
                        )
                        .into());
                    }
                }
                // Copy admissibility is checked separately from value admission.
                pending.extend(arguments.iter().cloned());
                continue;
            } else if super::is_concrete_variant_type(self.module, &self.checked_facts, &ty) {
                let id = self.require_variant_shape(&ty)?;
                pending.extend(
                    self.variant_shapes[id.0 as usize]
                        .variants
                        .iter()
                        .flat_map(|variant| &variant.fields)
                        .map(|field| field.ty.clone()),
                );
                continue;
            } else if super::is_concrete_aggregate_type(self.module, &self.checked_facts, &ty) {
                if let AggregateShapeRef::Record(id) = self.require_aggregate_shape(&ty)? {
                    pending.extend(
                        self.aggregate_shapes[id.0 as usize]
                            .fields
                            .iter()
                            .map(|field| field.ty.clone()),
                    );
                    // Stored members close storage; phantom arguments add no shape.
                    continue;
                }
            }
            // Children and sealed key arguments describe roles, not independently stored values.
            if ty.is_builtin(hew_types::BuiltinType::Children)
                || ty.is_builtin(hew_types::BuiltinType::StartKeys)
            {
                continue;
            }
            if super::actor::declaration(self.module, &ty).is_none()
                && super::supervisor::declaration(self.module, &ty).is_none()
            {
                hew_types::push_type_components(&ty, &mut pending);
            }
        }
        // Publish together: recursive graphs are complete only after every
        // reachable member has succeeded. A failed walk leaves no completion claim.
        self.completed_shape_closures.extend(seen.iter().cloned());
        for concrete in seen {
            if matches!(
                concrete,
                ResolvedTy::Named {
                    head: hew_types::TypeHead::Nominal(_),
                    ..
                }
            ) && self.checked_facts.rows()[&TypeInstanceKey(concrete.clone())].clone
                == hew_types::CloneKind::DeepCopy
            {
                self.require_authored_clone(concrete)?;
            }
        }
        Ok(())
    }

    /// A clone can be reached solely through a value layout. Request its body
    /// after the shape closes so specializing the receiver cannot re-enter it.
    fn require_authored_clone(&mut self, concrete: ResolvedTy) -> Result<(), SirLoweringError> {
        let id = self.authored_clone(&concrete)?.ok_or_else(|| {
            SirLoweringError::from(format!(
                "missing clone implementation for `{}`",
                concrete.user_facing()
            ))
        })?;
        self.clone_impls.insert(concrete, id);
        self.callable_facts.opaque_entries.insert(id);
        self.request_body(id);
        Ok(())
    }

    /// The written `Clone.clone` of `concrete`, when it has one.
    pub(super) fn authored_clone(
        &mut self,
        concrete: &ResolvedTy,
    ) -> Result<Option<CallableId>, SirLoweringError> {
        let context = self.checked_facts.context();
        let Some(selection) = context.select_clone_method(concrete) else {
            return Ok(None);
        };
        let method = selection.declaration;
        let id = if self.table.templates.contains_key(&method) {
            let arguments = context
                .trait_method_instance_arguments(selection, &[])
                .map_err(SirLoweringError::from)?;
            self.request_value_instance(method, arguments)?
        } else {
            self.admit_monomorphic(method)?
        };
        Ok(Some(id))
    }

    /// Intern the exact checker-resolved shape of one concrete aggregate.
    ///
    /// Tuples are structural. Named records resolve through the checker type
    /// service and the declaration identity carried by `NominalInstance`.
    pub(super) fn require_aggregate_shape(
        &mut self,
        aggregate_ty: &ResolvedTy,
    ) -> Result<AggregateShapeRef, SirLoweringError> {
        require_aggregate_shape(
            self.module,
            &mut self.checked_facts,
            &mut self.aggregate_shapes,
            &mut self.aggregate_shapes_by_type,
            aggregate_ty,
        )
    }

    pub(super) fn require_variant_shape(
        &mut self,
        enum_ty: &ResolvedTy,
    ) -> Result<VariantShapeId, SirLoweringError> {
        require_variant_shape(
            self.module,
            &mut self.checked_facts,
            &mut self.variant_shapes,
            &mut self.variant_shapes_by_type,
            enum_ty,
        )
    }

    pub(super) fn require_runtime_variant_result_shapes(
        &mut self,
        kind: hew_types::RuntimeVariantResultKind,
        result_ty: &ResolvedTy,
    ) -> Result<(), SirLoweringError> {
        let (_, error_ty) = kind
            .payload_types(&self.module.defs, result_ty)
            .ok_or_else(|| {
                SirLoweringError::from(format!(
                    "runtime variant result contract does not admit `{}`",
                    result_ty.user_facing()
                ))
            })?;
        self.require_variant_shape(result_ty)?;
        let AggregateShapeRef::Record(error_shape) = self.require_aggregate_shape(error_ty)? else {
            return Err("runtime variant error must be an exact named record"
                .to_string()
                .into());
        };
        let error_len_ty = self
            .aggregate_shapes
            .get(usize::try_from(error_shape.0).map_err(|_| {
                SirLoweringError::from(format!(
                    "runtime variant error shape {} is out of range",
                    error_shape.0
                ))
            })?)
            .and_then(|shape| shape.fields.iter().find(|field| field.name == "error_len"))
            .map(|field| field.ty.clone())
            .ok_or_else(|| {
                SirLoweringError::from("runtime variant error has no error_len field".to_string())
            })?;
        self.require_variant_shape(&error_len_ty)?;
        crate::runtime_variant_shape_refs(
            &self.module.defs,
            kind,
            result_ty,
            &self.aggregate_shapes,
            &self.variant_shapes,
        )?;
        Ok(())
    }

    pub(super) fn require_signature_shapes(
        &mut self,
        signature: &SemSignature,
    ) -> Result<(), SirLoweringError> {
        let prior_aggregate_count = self.aggregate_shapes.len();
        let prior_variant_count = self.variant_shapes.len();
        let result = signature
            .params
            .iter()
            .map(|parameter| &parameter.ty)
            .chain(std::iter::once(&signature.return_ty))
            .try_for_each(|ty| self.require_type_facts(ty));
        if result.is_err() {
            self.aggregate_shapes.truncate(prior_aggregate_count);
            self.aggregate_shapes_by_type
                .retain(|_, id| usize::try_from(id.0).is_ok_and(|id| id < prior_aggregate_count));
            self.variant_shapes.truncate(prior_variant_count);
            self.variant_shapes_by_type
                .retain(|_, id| usize::try_from(id.0).is_ok_and(|id| id < prior_variant_count));
            self.completed_shape_closures.clear();
        }
        result
    }

    pub(super) fn intern_string(&mut self, value: &str) -> StringLiteralId {
        if let Some((id, _)) = self
            .string_literals
            .iter()
            .find(|(_, existing)| existing.as_str() == value)
        {
            return *id;
        }
        let id = StringLiteralId(
            u32::try_from(self.string_literals.len())
                .expect("SIR string literal count exceeds u32"),
        );
        self.string_literals.insert(id, value.to_string());
        id
    }

    pub(super) fn intern_bytes(&mut self, value: &[u8]) -> BytesLiteralId {
        if let Some((id, _)) = self
            .bytes_literals
            .iter()
            .find(|(_, existing)| existing.as_slice() == value)
        {
            return *id;
        }
        let id = BytesLiteralId(
            u32::try_from(self.bytes_literals.len()).expect("SIR bytes literal count exceeds u32"),
        );
        self.bytes_literals.insert(id, value.to_vec());
        id
    }

    /// Seed the worklist with the module's resolved entry callable.
    ///
    /// A module without one is not an executable program, so it has no demand
    /// and lowers nothing.
    pub(super) fn request_entry(&mut self) {
        if !self.module.test_entry_plans.is_empty() {
            self.request_test_entries();
            return;
        }
        let Some(declaration) = self.table.entry_exit_plan.as_ref().map(|plan| plan.entry) else {
            return;
        };
        let Ok(entry) = self.admit_monomorphic(declaration) else {
            return;
        };
        if let Err(reason) = self.request_actor_codec_roots() {
            self.record_callable_result(entry, Err(reason));
            return;
        }
        let result_plan = self
            .table
            .entry_exit_plan
            .as_ref()
            .is_some_and(|plan| matches!(plan.action, EntryExitAction::Result { .. }));
        if !result_plan {
            self.request_body(entry);
            return;
        }
        // A Result entry exits through a synthesized adapter. SIR consumes the
        // checker's action here; the module publishes the integer status the
        // adapter returns as the physical-facing exit action.
        let source = self
            .table
            .callable(entry)
            .cloned()
            .expect("entry callable exists in its table");
        let id = CallableId(
            u32::try_from(self.table.callables.len())
                .expect("SIR callable count exceeds the module-local ID range"),
        );
        self.table.callables.push(SemCallable {
            id,
            function: source.function,
            declaration: source.declaration,
            instance: CallableInstance::EntryAdapter,
            symbol: "__hew_entry".to_string(),
            source_origin: source.source_origin,
            signature: SemSignature {
                failure_domain: hew_types::CallableFailureDomain::HewFault,
                params: Vec::new(),
                return_ty: ResolvedTy::I64,
            },
            call_conv: SemCallConv::Default,
            kind: SemCallableKind::HewDirect,
        });
        self.states.push(CallableState::Unreached);
        self.statuses.push(None);
        self.table.root_unit_callables.push(id);
        self.table.entry_callable = Some(id);
        let plan = self
            .table
            .entry_exit_plan
            .as_mut()
            .expect("a Result entry plan was just observed");
        let action = std::mem::replace(
            &mut plan.action,
            EntryExitAction::Integer(hew_types::EntryIntegerType::I64),
        );
        self.entry_adapters.insert(
            id,
            EntryAdapter {
                entry,
                action,
                benchmark: false,
            },
        );
        self.request_body(id);
    }

    fn request_test_entries(&mut self) {
        for (ordinal, plan) in self.module.test_entry_plans.iter().enumerate() {
            let Ok(entry) = self.admit_monomorphic(plan.entry) else {
                continue;
            };
            self.request_body(entry);
            let (callable, action) = if !plan.arguments.is_empty()
                || matches!(plan.action, EntryExitAction::Result { .. })
            {
                let Some(source) = self.table.callable(entry).cloned() else {
                    continue;
                };
                let id = CallableId(
                    u32::try_from(self.table.callables.len())
                        .expect("SIR callable count exceeds the module-local ID range"),
                );
                self.table.callables.push(SemCallable {
                    id,
                    function: source.function,
                    declaration: source.declaration,
                    instance: CallableInstance::EntryAdapter,
                    symbol: format!("__hew_test_entry_{ordinal}"),
                    source_origin: source.source_origin,
                    signature: SemSignature {
                        failure_domain: hew_types::CallableFailureDomain::HewFault,
                        params: Vec::new(),
                        return_ty: if matches!(plan.action, EntryExitAction::Result { .. }) {
                            ResolvedTy::I64
                        } else {
                            source.signature.return_ty.clone()
                        },
                    },
                    call_conv: SemCallConv::Default,
                    kind: SemCallableKind::HewDirect,
                });
                self.states.push(CallableState::Unreached);
                self.statuses.push(None);
                self.table.root_unit_callables.push(id);
                self.entry_adapters.insert(
                    id,
                    EntryAdapter {
                        benchmark: plan.benchmark,
                        entry,
                        action: plan.action.clone(),
                    },
                );
                self.request_body(id);
                (
                    id,
                    if matches!(plan.action, EntryExitAction::Result { .. }) {
                        EntryExitAction::Integer(hew_types::EntryIntegerType::I64)
                    } else {
                        plan.action.clone()
                    },
                )
            } else {
                (entry, plan.action.clone())
            };
            let properties = plan
                .arguments
                .iter()
                .filter(|_| !plan.benchmark)
                .map(|ty| {
                    self.property_plans(ty)?
                        .property_shape()
                        .map_err(SirLoweringError::from)
                })
                .collect::<Result<Vec<_>, SirLoweringError>>();
            let Ok(properties) = properties else {
                continue;
            };
            self.test_entries.push(crate::SemTestEntry {
                callable,
                declaration: plan.entry,
                action,
                properties,
            });
        }
    }

    /// The module-local identity of one `#[offload]` extern declaration.
    pub(super) fn request_offload(
        &mut self,
        signature: &crate::ExternSignature,
    ) -> Result<crate::OffloadId, SirLoweringError> {
        if let Some(id) = self.offloads_by_declaration.get(&signature.declaration) {
            return Ok(*id);
        }
        let id = crate::OffloadId(
            u32::try_from(self.offloads.len())
                .map_err(|_| SirLoweringError::from("offload count exceeds u32"))?,
        );
        self.offloads.push(signature.clone());
        self.offloads_by_declaration
            .insert(signature.declaration, id);
        Ok(id)
    }

    #[expect(
        clippy::too_many_lines,
        reason = "one vtable admission resolves its complete slot table"
    )]
    pub(super) fn request_vtable(
        &mut self,
        layout_ty: &ResolvedTy,
        dyn_ty: &ResolvedTy,
        concrete_ty: &ResolvedTy,
        site: hew_hir::SiteId,
        substitution: &TypeSubstitution,
    ) -> Result<crate::SemVtableId, SirLoweringError> {
        crate::model::require_dyn_trait_ids(dyn_ty)?;
        let key = (dyn_ty.clone(), concrete_ty.clone());
        if let Some(id) = self.vtables_by_erasure.get(&key) {
            return Ok(*id);
        }
        self.require_type_facts(dyn_ty)?;
        self.require_type_facts(concrete_ty)?;
        let layout = std::sync::Arc::clone(&self.module.trait_object_layouts);
        let layout = layout.get(layout_ty).ok_or_else(|| {
            SirLoweringError::from(format!(
                "the checker published no layout for `{}`",
                layout_ty.user_facing()
            ))
        })?;
        let mut slots = Vec::with_capacity(layout.slots.len());
        for (index, layout_slot) in layout.slots.iter().enumerate() {
            let slot = u32::try_from(index).map_err(|_| {
                SirLoweringError::from("trait-object method count exceeds u32".to_string())
            })?;
            let trait_args = layout_slot
                .trait_args
                .iter()
                .map(|ty| ResolvedTy::from_ty(ty).map(|ty| substitution.apply(&ty)))
                .collect::<Result<Vec<_>, _>>()
                .map_err(|error| {
                    SirLoweringError::from(format!(
                        "unresolved trait-object slot arguments: {error:?}"
                    ))
                })?;
            if !self.checked_facts.context().dyn_method_is_callable(
                dyn_ty,
                layout_slot.declaring_trait,
                layout_slot.method,
                &trait_args,
            ) {
                continue;
            }
            let target = self.resolve_static_trait_call(
                layout_slot.declaring_trait,
                layout_slot.method,
                concrete_ty,
                &trait_args,
                site,
                substitution,
            )?;
            // Erasure is what obliges the module to carry every slot body:
            // the dispatch edge cannot demand one, because it names an index
            // rather than a declaration.
            let callee = target.id;
            let Some((receiver, arguments)) = target.signature.params.split_first() else {
                return Err(format!(
                    "slot {slot} implementation `{}` takes no receiver",
                    target.symbol
                )
                .into());
            };
            let receiver_passing = match layout_slot.receiver {
                hew_types::DynReceiver::Borrow => SemParamPassing::Borrow,
                hew_types::DynReceiver::BorrowMut => SemParamPassing::BorrowMut,
                hew_types::DynReceiver::Consume => SemParamPassing::Consume,
            };
            if receiver.ty != *concrete_ty {
                return Err(format!(
                    "slot {slot} implementation `{}` does not receive `{}` on the erased boundary",
                    target.symbol,
                    concrete_ty.user_facing()
                )
                .into());
            }
            let return_ty = target
                .signature
                .erased_return_ty(receiver_passing, self.checked_facts.rows())?
                .clone();
            let mut params = Vec::with_capacity(arguments.len());
            for (argument, declared) in arguments.iter().zip(&layout_slot.signature.params) {
                let passing = dyn_boundary_passing(
                    OwnKind::of_ty(&argument.ty, self.checked_facts.rows())?,
                    declared.ownership,
                );
                if !dyn_passing_admits(passing, argument.passing) {
                    return Err(format!(
                        "slot {slot} implementation `{}` changes the erased transfer of `{}`",
                        target.symbol,
                        argument.ty.user_facing()
                    )
                    .into());
                }
                params.push(SemAbiParam {
                    ty: argument.ty.clone(),
                    passing,
                    caller_visible_projection: false,
                });
            }
            slots.push(crate::SemVtableSlot {
                slot,
                method: layout_slot.method,
                effect: layout_slot.effect,
                callee,
                receiver: receiver_passing,
                signature: SemSignature {
                    failure_domain: target.signature.failure_domain,
                    params,
                    return_ty,
                },
            });
        }
        let id = crate::SemVtableId(
            u32::try_from(self.vtables.len())
                .map_err(|_| SirLoweringError::from("SIR vtable count exceeds u32".to_string()))?,
        );
        self.vtables.push(crate::SemVtable {
            id,
            shared: layout.shared,
            dyn_ty: dyn_ty.clone(),
            concrete_ty: concrete_ty.clone(),
            slots,
        });
        self.vtables_by_erasure.insert(key, id);
        Ok(id)
    }

    /// The checker-selected `Display::fmt` body for the entry error type.
    pub(super) fn resolve_entry_display(
        &mut self,
        declaration: DefId,
        instance: &hew_types::EntryCallableInstance,
    ) -> Result<SemCallable, SirLoweringError> {
        let id = match instance {
            hew_types::EntryCallableInstance::Declared => {
                let id = self.admit_monomorphic(declaration).map_err(|reason| {
                    reason.with_context(&format!(
                        "entry Display target `{}` has no SIR callable",
                        self.module.defs.path(declaration)
                    ))
                })?;
                self.request_body(id);
                id
            }
            hew_types::EntryCallableInstance::Generic { type_args } => {
                self.request_value_instance(declaration, type_args.clone())?
            }
        };
        self.callable(id).cloned().ok_or_else(|| {
            SirLoweringError::from(format!(
                "SIR callable {id:?} is absent from its deterministic table"
            ))
        })
    }

    /// Seed exact caller-selected declarations after validating the complete
    /// set. No body is queued until every root is admitted, and a failed
    /// request publishes no module at all, so one bad root cannot leave a
    /// partially selected lowering behind.
    pub(super) fn request_roots(
        &mut self,
        roots: &[DefId],
    ) -> Result<(), Vec<SirRootSelectionError>> {
        let mut callables = Vec::new();
        let mut errors = Vec::new();
        for declaration in roots.iter().collect::<BTreeSet<_>>() {
            if self.table.templates.contains_key(declaration) {
                errors.push(SirRootSelectionError {
                    declaration: (*declaration),
                    reason: "generic declarations require a concrete call-site specialization"
                        .into(),
                });
                continue;
            }
            match self.admit_monomorphic(*declaration) {
                Ok(callable) => callables.push(callable),
                Err(reason) => errors.push(SirRootSelectionError {
                    declaration: (*declaration),
                    reason,
                }),
            }
        }
        if !errors.is_empty() {
            return Err(errors);
        }
        callables.sort_unstable();
        callables.dedup();
        for callable in callables {
            self.callable_facts.opaque_entries.insert(callable);
            self.request_body(callable);
        }
        Ok(())
    }

    /// Seed the worklist with every admitted header, in `CallableId` order.
    ///
    /// Generic templates have no header of their own; their instances are
    /// still minted only by resolved call edges, so an uncalled template stays
    /// unproven and its status says so.
    pub(super) fn request_every_callable(&mut self) {
        for declaration in self.table.admissible_order.clone() {
            if let Ok(id) = self.admit_monomorphic(declaration) {
                self.callable_facts.opaque_entries.insert(id);
                self.request_body(id);
            }
        }
    }

    /// Mint the SIR header for one monomorphic declaration, once.
    ///
    /// A header is what a resolved call names, and publishing one obliges the
    /// module to carry its signature's aggregate shapes, variant shapes and
    /// type-fact rows. Admission is therefore demand-driven in the same way
    /// body lowering is: a prelude declaration nothing reachable calls never
    /// becomes a callable, so it puts no record shape, collection glue or row
    /// into a program that does not use it.
    ///
    /// A refusal is recorded once, keyed by the declaration a call would name,
    /// and reported at the call site that wanted it.
    pub(super) fn admit_monomorphic(
        &mut self,
        declaration: DefId,
    ) -> Result<CallableId, SirLoweringError> {
        if let Some(id) = self.table.monomorphic_by_declaration.get(&declaration) {
            return Ok(*id);
        }
        if let Some(reason) = self.table.ineligible.get(&declaration) {
            return Err(reason.clone());
        }
        let Some(admissible) = self.table.admissible.get(&declaration) else {
            return Err(
                "the declaration is not present as a HIR function in this module"
                    .to_string()
                    .into(),
            );
        };
        let function = admissible.function;
        let symbol = admissible.symbol.clone();
        let signature = callable_signature(self.module, function, &mut self.checked_facts)
            .and_then(|signature| {
                self.require_signature_shapes(&signature)?;
                Ok(signature)
            });
        let signature = match signature {
            Ok(signature) => signature,
            Err(reason) => {
                self.table.ineligible.insert(declaration, reason.clone());
                return Err(reason);
            }
        };
        let id = CallableId(
            u32::try_from(self.table.callables.len())
                .expect("SIR callable count exceeds the module-local ID range"),
        );
        let source_origin = function_source_origin(self.module, function);
        if source_origin == FunctionSourceOrigin::RootUnit {
            self.table.root_unit_callables.push(id);
        }
        // Entry selection joins on HIR's resolved entry declaration. SIR never
        // re-applies the language's entry rule, so it never compares a
        // declaration path or an emitted symbol against "main". A fact that
        // names a non-root declaration is admitted here and rejected by the
        // verifier's entry rule rather than silently dropped.
        if self.module.entry_exit_plan.as_ref().map(|plan| &plan.entry) == Some(&declaration) {
            self.table.entry_callable = Some(id);
        }
        self.table
            .monomorphic_by_declaration
            .insert(declaration, id);
        self.table.callables.push(SemCallable {
            id,
            function: function.id,
            declaration,
            instance: CallableInstance::Monomorphic,
            symbol,
            source_origin,
            signature,
            call_conv: SemCallConv::Default,
            kind: SemCallableKind::HewDirect,
        });
        self.states.push(CallableState::Unreached);
        self.statuses.push(None);
        self.apply_passing(id, &[]);
        Ok(id)
    }

    /// Record demand for one callable's body, once.
    pub(super) fn request_body(&mut self, callable: CallableId) {
        if self.state(callable) != Some(CallableState::Unreached) {
            return;
        }
        self.set_state(callable, CallableState::Queued);
        self.pending.push_back(callable);
        if let Some(&body) = self.direct_bodies.get(&callable) {
            self.request_body(body);
        }
        self.demand_lambda_actors(callable);
    }

    /// The generic lambda actor template with this identity, if the actor is
    /// one.
    pub(super) fn lambda_template(
        &self,
        declaration: DefId,
    ) -> Result<Option<&'a hew_hir::HirActorDecl>, SirLoweringError> {
        let actor = super::actor::actor_item(self.module, declaration)?;
        Ok((actor.lambda_handle_ty.is_some() && !actor.type_params.is_empty()).then_some(actor))
    }

    pub(super) fn lambda_templates(&self) -> impl Iterator<Item = &'a hew_hir::HirActorDecl> {
        let module: &'a HirModule = self.module;
        module.items.iter().filter_map(|item| match item {
            HirItem::Actor(actor)
                if actor.lambda_handle_ty.is_some() && !actor.type_params.is_empty() =>
            {
                Some(actor)
            }
            _ => None,
        })
    }

    /// Admit the lambda actors a specialized body declares as soon as the body
    /// is demanded. A handle it returns or passes on can be called by a body
    /// lowered before it, and that call selects its actor by handle type.
    fn demand_lambda_actors(&mut self, callable: CallableId) {
        if self.lambda_templates().next().is_none() {
            return;
        }
        // A body with no checked source reports that when it is lowered.
        let Ok(input) = self.input_for_callable(callable) else {
            return;
        };
        let span = input.function.span.clone();
        let substitution = input.substitution;
        let enclosed: Vec<_> = self
            .lambda_templates()
            .filter(|actor| {
                span.start <= actor.span.start
                    && actor.span.end <= span.end
                    && actor
                        .type_params
                        .iter()
                        .all(|parameter| substitution.params.contains(parameter))
            })
            .collect();
        for template in enclosed {
            let args = template
                .type_params
                .iter()
                .map(|parameter| substitution.apply(&ResolvedTy::param(*parameter)))
                .collect();
            // A refusal is reported by the spawn that needs this instance.
            let _ = self.require_lambda_instance(template, args);
        }
    }

    /// Demand the `close` body of every newly admitted `#[resource]` record
    /// and the `#[on(abandon)]` body of every `#[linear]` one.
    ///
    /// Drop glue is the only caller of a record's `close`, so the demand
    /// cannot arrive through the call graph: admitting the type is what
    /// obliges the module to carry its release.
    pub(super) fn demand_record_closes(&mut self) {
        let mut closes = Vec::new();
        while self.scanned_record_closes < self.aggregate_shapes.len() {
            let index = self.scanned_record_closes;
            self.scanned_record_closes += 1;
            let shape = &self.aggregate_shapes[index];
            if !matches!(
                shape.marker,
                hew_types::DeclarationMarker::Resource | hew_types::DeclarationMarker::Linear
            ) {
                continue;
            }
            let Some(lifecycle) =
                crate::resource::record_resource_lifecycle(self.module, &shape.aggregate_ty)
            else {
                continue;
            };
            closes.push((lifecycle.close_declaration, shape.aggregate_ty.clone()));
        }
        for (declaration, owner) in closes {
            if let Ok(id) = self.request_record_close(declaration, &owner) {
                self.callable_facts.opaque_entries.insert(id);
                self.request_body(id);
            }
        }
    }

    fn request_record_close(
        &mut self,
        declaration: DefId,
        owner: &ResolvedTy,
    ) -> Result<CallableId, SirLoweringError> {
        let Some(template) = self.table.templates.get(&declaration) else {
            return self.admit_monomorphic(declaration);
        };
        let function = template.function;
        let [receiver] = function.params.as_slice() else {
            return Err("resource close requires one receiver".into());
        };
        let type_args = self
            .checked_facts
            .inherent_method_type_args(declaration, owner)
            .map_err(|error| {
                SirLoweringError::from(format!("cannot bind resource close to its owner: {error}"))
            })?;
        let type_args = self
            .checked_facts
            .context()
            .complete_instance_arguments(&function.type_params, type_args)?;
        let substitution = TypeSubstitution::for_instance(&self.module.defs, function, &type_args)?;
        if substitution.apply(&receiver.ty) != *owner {
            return Err("resource close receiver does not match its exact owner".into());
        }
        self.request_value_instance(declaration, type_args)
    }

    /// Demand the `close` body of every authored opaque `#[resource]` the
    /// module names.
    ///
    /// Drop glue is the only caller of such a close, so like a record's the
    /// demand cannot arrive through the call graph. The projection that
    /// decides which types carry a published release is the same one consulted
    /// here, so a named handle and its executable release always agree. It
    /// runs only once the queue has drained, which bounds the scans to the
    /// number of authored handles the module reaches.
    pub(super) fn demand_opaque_closes(&mut self) {
        let templates: Vec<SemGenericTemplate> = self
            .table
            .generic_templates
            .iter()
            .filter(|template| self.used_templates.contains(&template.id))
            .cloned()
            .collect();
        let mentioned = project_type_facts(
            self.checked_facts.rows(),
            &self.table.callables,
            &templates,
            &self.functions,
            &self.actors,
            &self.aggregate_shapes,
            &self.variant_shapes,
            &self.vtables,
            &self.value_capabilities,
        );
        let mut closes = Vec::new();
        for key in mentioned.keys() {
            let Some(lifecycle) = crate::resource::authored_opaque_lifecycle(self.module, &key.0)
            else {
                continue;
            };
            let declaration = lifecycle.close_declaration;
            if self
                .demanded_opaque_closes
                .insert((declaration, key.0.clone()))
            {
                closes.push((declaration, key.0.clone()));
            }
        }
        for (declaration, owner) in closes {
            if let Ok(id) = self.request_record_close(declaration, &owner) {
                self.callable_facts.opaque_entries.insert(id);
                self.request_body(id);
            }
        }
    }

    pub(super) fn lower_pending(&mut self) {
        // Bodies set aside in a row, waiting for a lambda actor instance.
        let mut waiting = 0;
        loop {
            self.demand_record_closes();
            if self.pending.is_empty() {
                self.demand_opaque_closes();
            }
            let Some(callable) = self.pending.pop_front() else {
                break;
            };
            if self.state(callable) != Some(CallableState::Queued) {
                continue;
            }
            self.set_state(callable, CallableState::Lowering);
            let result = self.lower_callable(callable);
            // A generic body declares the actor; lower the ones still queued
            // before refusing the handle.
            if std::mem::take(&mut self.awaiting_lambda)
                && result.is_err()
                && waiting < self.pending.len()
            {
                waiting += 1;
                self.callable_facts.discard_body(callable);
                self.set_state(callable, CallableState::Queued);
                self.pending.push_back(callable);
                continue;
            }
            waiting = 0;
            let hit_limit = matches!(result, Err(SirLoweringError::Limit(_)));
            self.record_callable_result(callable, result);
            if hit_limit {
                self.hit_limit = true;
                break;
            }
        }
    }

    pub(super) fn lower_callable(
        &mut self,
        callable: CallableId,
    ) -> Result<SemFunction, SirLoweringError> {
        loop {
            self.whole_matches.clear();
            let input = self.input_for_callable(callable)?;
            let result = Builder::new(
                input.function,
                input.callable,
                input.substitution,
                &input.source,
                self,
            )?
            .lower(input.source);
            // A loop header that a back edge widened is lowered again from
            // the joined state; the seat lattice is finite, so this settles.
            if !std::mem::take(&mut self.loop_header_widened) {
                let function = result?;
                if !self.loan_copied_matches(&function) {
                    return Ok(function);
                }
            }
            self.callable_facts.discard_body(callable);
        }
    }

    /// Mark the matches of `function` whose whole read copies rather than
    /// moves. Returns whether there is one, so the body must be lowered
    /// again with those scrutinees on loan.
    fn loan_copied_matches(&mut self, function: &SemFunction) -> bool {
        if self.whole_matches.is_empty() {
            return false;
        }
        let shapes = (
            self.aggregate_shapes.as_slice(),
            self.variant_shapes.as_slice(),
        );
        let facts = self.checked_facts.rows();
        let mut moved =
            crate::optimize::dead_local_reads(&self.module.defs, function, shapes, facts);
        moved.extend(crate::optimize::dead_pattern_reads(
            &self.module.defs,
            function,
            shapes,
            facts,
        ));
        moved.extend(crate::optimize::matched_local_reads(
            &self.module.defs,
            function,
            shapes,
            facts,
            &self.clone_impls,
        ));
        let copied: HashSet<_> = function
            .blocks
            .iter()
            .flat_map(crate::SemBlock::operations)
            .filter(|op| {
                matches!(
                    op.kind,
                    crate::SemOpKind::LoadCopy { .. } | crate::SemOpKind::CopyValue { .. }
                ) && !moved.contains(&op.id)
            })
            .map(|op| op.id.0)
            .collect();
        let mut found = false;
        for (site, ops) in std::mem::take(&mut self.whole_matches) {
            if ops.into_iter().any(|op| copied.contains(&op)) {
                found |= self.loaned_matches.insert((function.callable, site));
            }
        }
        found
    }

    pub(super) fn record_callable_result(
        &mut self,
        callable: CallableId,
        result: Result<SemFunction, SirLoweringError>,
    ) {
        let index = usize::try_from(callable.0).expect("SIR callable id exceeds usize");
        match result {
            Ok(function) => {
                self.states[index] = CallableState::Lowered;
                self.statuses[index] = Some(SirLoweringStatus::Lowered);
                self.functions.push(function);
            }
            Err(reason) => {
                self.states[index] = CallableState::Failed;
                // An ownership refusal carries the source step it refused.
                // Any other failure is attributed to the declaring function.
                // A byte range only indexes the file it was parsed from, so
                // the status names that file's unit with it.
                //
                // `SemCallable::source_origin` is the one authority for that
                // fact — every callable (direct, generic, closure, actor
                // member, entry adapter) sets it once at construction from
                // `function_source_origin`. Actor members register it against
                // the *actor's* HIR item id (their bodies live inside
                // `HirActorDecl`, not the free-function item table), so
                // re-deriving origin here through `functions_by_item` — which
                // only holds free functions and flattened impl methods — gave
                // every actor handler and actor-enclosed closure `None` even
                // when declared in the root file. Trust the stored fact
                // instead of reconstructing it from a table that does not
                // cover every callable shape.
                let source = self
                    .callable(callable)
                    .map(|meta| meta.source_origin.clone())
                    .unwrap_or_default();
                let span = match &reason {
                    SirLoweringError::Ownership {
                        span: Some(span), ..
                    } => Some(span.clone()),
                    _ => self
                        .input_for_callable(callable)
                        .ok()
                        .map(|input| input.function.span.clone()),
                };
                self.statuses[index] = Some(SirLoweringStatus::Failed {
                    reason,
                    span,
                    source,
                });
            }
        }
    }

    #[expect(
        clippy::too_many_lines,
        reason = "each callable instance kind selects its own source and substitution together"
    )]
    pub(super) fn input_for_callable(
        &self,
        callable: CallableId,
    ) -> Result<LoweringInput<'a>, SirLoweringError> {
        let callable_meta = self.callable(callable).cloned().ok_or_else(|| {
            SirLoweringError::from(format!(
                "SIR callable {} is absent from its deterministic table",
                callable.0
            ))
        })?;
        if let CallableInstance::DirectBody { entry } = callable_meta.instance {
            let mut input = self.input_for_callable(entry)?;
            input.callable = callable_meta;
            return Ok(input);
        }
        if let CallableInstance::Closure(id) = callable_meta.instance {
            let closure = self.closures.get(id.0 as usize).ok_or_else(|| {
                SirLoweringError::from("closure body has no enclosing callable".to_string())
            })?;
            let (expression, substitution) =
                self.closure_sources.get(id.0 as usize).ok_or_else(|| {
                    SirLoweringError::from("closure body has no checked literal source".to_string())
                })?;
            // A closure inherits the source of its exact enclosing callable.
            // Actor handlers have synthesized HIR functions outside the
            // ordinary item table; nested closures must retain that source too.
            let parent = self.input_for_callable(closure.instance.enclosing)?;
            let mut substitution = substitution.clone();
            let entry = closure
                .entries
                .iter()
                .find(|entry| entry.body == callable)
                .ok_or_else(|| {
                    SirLoweringError::from("closure body has no invocation entry".to_string())
                })?;
            if let Some(id) = entry.specialization {
                let ResolvedTy::GenericCallable { parameters, .. } = &closure.ty else {
                    return Err("monomorphic closure has a generic entry".to_string().into());
                };
                substitution
                    .params
                    .extend(parameters.iter().map(|parameter| parameter.parameter));
                substitution
                    .args
                    .extend(self.callable_specializations[id.0 as usize].iter().cloned());
            }
            return Ok(LoweringInput {
                function: parent.function,
                callable: callable_meta,
                substitution,
                source: BodySource::Closure(expression.clone()),
            });
        }
        if let SemCallableKind::HewActor(actor) = callable_meta.kind {
            let source = self.actor_sources.get(&callable).ok_or_else(|| {
                SirLoweringError::from("actor body has no checked HIR source".to_string())
            })?;
            return Ok(LoweringInput {
                function: Cow::Owned(source.function.clone()),
                callable: callable_meta,
                substitution: source.substitution.clone(),
                source: BodySource::Actor {
                    actor,
                    state_bindings: source.state_bindings.clone(),
                    stream: source.stream.clone(),
                    weave: source.weave.clone(),
                },
            });
        }
        if let Some((function, substitution)) = self.synthetic_sources.get(&callable) {
            return Ok(LoweringInput {
                function: Cow::Owned(function.clone()),
                callable: callable_meta,
                substitution: substitution.clone(),
                source: BodySource::Function,
            });
        }
        let function = *self
            .table
            .functions_by_item
            .get(&callable_meta.function)
            .ok_or_else(|| {
                SirLoweringError::from(format!(
                    "SIR callable `{}` has no HIR source template for its provenance item",
                    callable_meta.symbol
                ))
            })?;
        if callable_meta.instance == CallableInstance::EntryAdapter {
            let adapter = self
                .entry_adapters
                .get(&callable)
                .cloned()
                .ok_or(SirLoweringError::from("entry adapter has no exit plan"))?;
            return Ok(LoweringInput {
                function: Cow::Borrowed(function),
                callable: callable_meta,
                substitution: TypeSubstitution::empty(),
                source: BodySource::EntryAdapter(adapter),
            });
        }
        let substitution = match &callable_meta.instance {
            CallableInstance::DirectBody { .. }
            | CallableInstance::ActorMember { .. }
            | CallableInstance::ActorInterceptEntry { .. }
            | CallableInstance::ActorSupervisorIntercept { .. }
            | CallableInstance::Closure(_)
            | CallableInstance::EntryAdapter
            | CallableInstance::SupervisorChild { .. }
            | CallableInstance::SupervisorIntensity { .. }
            | CallableInstance::SupervisorSize { .. }
            | CallableInstance::SupervisorMember { .. }
            | CallableInstance::SupervisorBackoff { .. }
            | CallableInstance::SupervisorStopBound { .. }
            | CallableInstance::ActorConstruction { .. } => {
                unreachable!("closure, entry adapter and child spawn inputs are resolved above")
            }
            CallableInstance::Monomorphic => {
                if !function.type_params.is_empty() {
                    return Err(format!(
                        "generic HIR template `{}` was incorrectly admitted as a monomorphic SIR body",
                        self.module.defs.path(function.declaration)
                    ).into());
                }
                TypeSubstitution::empty()
            }
            CallableInstance::Generic(key) => {
                if key.template.declaration != function.declaration
                    || callable_meta.declaration != function.declaration
                {
                    return Err(format!(
                        "SIR generic callable `{}` does not agree with its source template declaration",
                        callable_meta.symbol
                    ).into());
                }
                TypeSubstitution::for_instance(&self.module.defs, function, &key.type_args)?
            }
        };
        Ok(LoweringInput {
            function: Cow::Borrowed(function),
            callable: callable_meta,
            substitution,
            source: self
                .module
                .session_entry
                .as_ref()
                .filter(|entry| entry.declaration == function.declaration)
                .map_or(BodySource::Function, |entry| {
                    BodySource::Session(entry.clone())
                }),
        })
    }

    pub(super) fn resolve_direct_call(
        &mut self,
        declaration: DefId,
        site: hew_hir::SiteId,
        substitution: &TypeSubstitution,
    ) -> Result<SemCallable, SirLoweringError> {
        if self.table.templates.contains_key(&declaration) {
            let raw_args = self.module.call_site_type_args.get(&site).ok_or_else(|| SirLoweringError::from(format!(
                    "generic direct call to `{}` is missing checker-resolved type arguments at SIR site {}",
                    self.module.defs.path(declaration),
                    site.0
                )))?;
            let type_args = raw_args
                .iter()
                .map(|argument| substitution.apply(argument))
                .collect::<Vec<_>>();
            let id = self.request_instance(declaration, type_args)?;
            return self.callable(id).cloned().ok_or_else(|| {
                SirLoweringError::from(format!(
                    "requested SIR generic callable {} disappeared from its table",
                    id.0
                ))
            });
        }
        let id = self.admit_monomorphic(declaration).map_err(|reason| {
            reason.with_context(&format!(
                "direct callee `{}` has no scalar default-call SIR callable",
                self.module.defs.path(declaration)
            ))
        })?;
        // Resolving a call edge is what makes the callee reachable, so this is
        // where its body becomes demanded. Generic callees go through
        // `request_instance`, which queues the instance it mints.
        self.request_body(id);
        self.callable(id).cloned().ok_or_else(|| {
            SirLoweringError::from(format!(
                "SIR callable {id:?} is absent from its deterministic table"
            ))
        })
    }

    /// Select the implementation a static trait call reaches, from the
    /// `Self` type and trait arguments this instance's substitution produced.
    ///
    /// The generic template could not name it until its receiver was bound.
    /// The checker selects the body and binds its impl parameters.
    pub(super) fn resolve_static_trait_call(
        &mut self,
        declaring_trait: DefId,
        method: DefId,
        self_ty: &ResolvedTy,
        trait_args: &[ResolvedTy],
        site: hew_hir::SiteId,
        substitution: &TypeSubstitution,
    ) -> Result<SemCallable, SirLoweringError> {
        let selection = self
            .checked_facts
            .context()
            .select_trait_method(declaring_trait, method, self_ty, trait_args)
            .ok_or_else(|| {
                SirLoweringError::from(format!(
                    "no single implementation of `{}` for `{}` provides `{}`",
                    self.module.defs.path(declaring_trait),
                    self_ty.user_facing(),
                    self.module.defs.path(method)
                ))
            })?;
        let declaration = selection.declaration;
        if !self.table.templates.contains_key(&declaration) {
            let id = self.admit_monomorphic(declaration).map_err(|reason| {
                reason.with_context(&format!(
                    "static trait callee `{}` has no scalar default-call SIR callable",
                    self.module.defs.path(declaration)
                ))
            })?;
            self.request_body(id);
            return self.callable(id).cloned().ok_or_else(|| {
                SirLoweringError::from(format!(
                    "SIR callable {id:?} is absent from its deterministic table"
                ))
            });
        }
        let type_args = self.static_trait_instance_args(selection, site, substitution)?;
        let id = self.request_instance(declaration, type_args)?;
        self.callable(id).cloned().ok_or_else(|| {
            SirLoweringError::from(format!(
                "requested SIR generic callable {} disappeared from its table",
                id.0
            ))
        })
    }

    /// Consume the checker's receiver bindings and expanded body schema for
    /// the selected implementation, retaining explicit method arguments.
    pub(super) fn static_trait_instance_args(
        &self,
        selection: hew_types::type_facts::SelectedTraitMethod,
        site: hew_hir::SiteId,
        substitution: &TypeSubstitution,
    ) -> Result<Vec<ResolvedTy>, SirLoweringError> {
        let method_args: Vec<_> = self
            .module
            .call_site_type_args
            .get(&site)
            .into_iter()
            .flatten()
            .map(|argument| substitution.apply(argument))
            .collect();
        let declaration = selection.declaration;
        self.checked_facts
            .context()
            .trait_method_instance_arguments(selection, &method_args)
            .map_err(|reason| {
                SirLoweringError::from(reason).with_context(&format!(
                    "static trait call to `{}` at SIR site {}",
                    self.module.defs.path(declaration),
                    site.0,
                ))
            })
    }

    pub(super) fn request_closure(
        &mut self,
        enclosing: CallableId,
        expression: &HirExpr,
        substitution: &TypeSubstitution,
    ) -> Result<crate::ClosureId, SirLoweringError> {
        let instance = crate::ClosureInstanceKey {
            enclosing,
            literal: expression.node,
        };
        if let Some(id) = self.closures_by_instance.get(&instance) {
            return Ok(*id);
        }
        let HirExprKind::Closure { captures, .. } = &expression.kind else {
            return Err("closure demand requires a checked literal"
                .to_string()
                .into());
        };
        let ty = substitution.apply(&expression.ty);
        self.require_type_facts(&ty)?;
        let fields: Vec<_> = captures
            .iter()
            .map(|capture| crate::SemCaptureField {
                binding: capture.binding,
                ty: substitution.apply(&capture.ty),
                access: capture.access,
                consumption: capture.consumption,
            })
            .collect();
        for field in &fields {
            self.require_type_facts(&field.ty)?;
        }
        let id = crate::ClosureId(
            u32::try_from(self.closures.len())
                .map_err(|_| SirLoweringError::from("closure count exceeds u32".to_string()))?,
        );
        let origin = self.callable(enclosing).map(|owner| crate::SourceSite {
            span: expression.span.clone(),
            source: owner.source_origin.clone(),
        });
        self.closures.push(crate::SemClosure {
            generator_type: None,
            origin,
            id,
            instance,
            entries: Vec::new(),
            ty: ty.clone(),
            fields,
        });
        self.closure_sources
            .push((Box::new(expression.clone()), substitution.clone()));
        self.closures_by_instance.insert(instance, id);
        if matches!(ty, ResolvedTy::GenericCallable { .. }) {
            self.fulfil_callable_demands()?;
        } else {
            self.request_closure_entry(id, None)?;
        }
        Ok(id)
    }

    pub(super) fn request_closure_entry(
        &mut self,
        closure: crate::ClosureId,
        specialization: Option<crate::CallableSpecializationId>,
    ) -> Result<CallableId, SirLoweringError> {
        let environment = self
            .closures
            .get(closure.0 as usize)
            .cloned()
            .ok_or_else(|| {
                SirLoweringError::from("closure entry has no environment".to_string())
            })?;
        if let Some(entry) = environment
            .entries
            .iter()
            .find(|entry| entry.specialization == specialization)
        {
            return Ok(entry.body);
        }
        if specialization.is_some() {
            if self.specialized_closure_entries >= SIR_GENERIC_INSTANCE_CAP {
                return Err(SirLoweringError::Limit(format!(
                    "the program needs more than {SIR_GENERIC_INSTANCE_CAP} versions of its generic closures"
                )));
            }
            self.specialized_closure_entries += 1;
        }
        let invocation_ty = match specialization {
            Some(id) => environment
                .ty
                .instantiate_callable(
                    self.callable_specializations
                        .get(id.0 as usize)
                        .ok_or_else(|| {
                            SirLoweringError::from(
                                "closure entry has no type arguments".to_string(),
                            )
                        })?,
                )
                .ok_or_else(|| {
                    SirLoweringError::from({
                        "closure entry arguments do not match its quantifiers".to_string()
                    })
                })?,
            None if !matches!(environment.ty, ResolvedTy::GenericCallable { .. }) => {
                environment.ty.clone()
            }
            None => {
                return Err("generic closure entry requires concrete arguments"
                    .to_string()
                    .into())
            }
        };
        super::check_type_specialization_bounds(&invocation_ty, "closure specialization")?;
        self.require_type_facts(&invocation_ty)?;
        let (_, _, capabilities) = crate::callable_parts(&invocation_ty)?;
        let mut signature =
            crate::callable_value_signature(&invocation_ty, self.checked_facts.rows())?;
        signature.params.insert(
            0,
            SemAbiParam {
                ty: environment.ty.clone(),
                passing: match capabilities.call {
                    hew_types::CallableCallMode::Read => SemParamPassing::Borrow,
                    hew_types::CallableCallMode::Var => SemParamPassing::BorrowMut,
                    hew_types::CallableCallMode::Once => SemParamPassing::Consume,
                },
                caller_visible_projection: capabilities.call == hew_types::CallableCallMode::Var,
            },
        );
        self.require_signature_shapes(&signature)?;
        let parent = self
            .callable(environment.instance.enclosing)
            .cloned()
            .ok_or_else(|| {
                SirLoweringError::from("closure entry has no enclosing instance".to_string())
            })?;
        let body = CallableId(
            u32::try_from(self.table.callables.len())
                .map_err(|_| SirLoweringError::from("callable count exceeds u32".to_string()))?,
        );
        let suffix = specialization.map_or_else(String::new, |id| format!("$entry${}", id.0));
        let symbol = format!(
            "{}$closure${}{}",
            parent.symbol, environment.instance.literal.0, suffix
        );
        self.closures[closure.0 as usize]
            .entries
            .push(crate::SemClosureEntry {
                body,
                specialization,
            });
        self.table.callables.push(SemCallable {
            id: body,
            instance: CallableInstance::Closure(closure),
            symbol,
            signature,
            kind: SemCallableKind::HewClosure,
            ..parent
        });
        self.states.push(CallableState::Queued);
        self.statuses.push(None);
        self.pending.push_back(body);
        Ok(body)
    }

    pub(super) fn request_callable_specialization(
        &mut self,
        scheme: &ResolvedTy,
        arguments: Vec<ResolvedTy>,
    ) -> Result<crate::CallableSpecializationId, SirLoweringError> {
        for argument in &arguments {
            super::check_type_specialization_bounds(argument, "callable specialization")?;
        }
        let instantiated = scheme.instantiate_callable(&arguments).ok_or_else(|| {
            SirLoweringError::from(
                "callable specialization disagrees with its checked scheme".to_string(),
            )
        })?;
        super::check_type_specialization_bounds(&instantiated, "callable specialization")?;
        let existing_index = self
            .callable_specializations
            .iter()
            .position(|known| known == &arguments);
        if existing_index.is_none()
            && self.callable_specializations.len() >= SIR_GENERIC_INSTANCE_CAP
        {
            return Err(SirLoweringError::Limit(format!(
                "the program calls its generic function values with more than {SIR_GENERIC_INSTANCE_CAP} lists of type arguments"
            )));
        }
        for argument in &arguments {
            if !is_supported_instance_type_arg(self.module, &self.checked_facts, argument) {
                return Err(
                    "callable specialization requires concrete semantic arguments"
                        .to_string()
                        .into(),
                );
            }
        }
        let index = if let Some(index) = existing_index {
            index
        } else {
            let index = self.callable_specializations.len();
            self.callable_specializations.push(arguments);
            index
        };
        let id = crate::CallableSpecializationId(u32::try_from(index).map_err(|_| {
            SirLoweringError::from("callable specialization count exceeds u32".to_string())
        })?);
        self.callable_demands
            .entry(scheme.clone())
            .or_default()
            .insert(id);
        self.fulfil_callable_demands()?;
        Ok(id)
    }

    pub(super) fn register_callable_coercion(
        &mut self,
        source: &ResolvedTy,
        target: &ResolvedTy,
    ) -> Result<(), SirLoweringError> {
        if matches!(
            (source, target),
            (
                ResolvedTy::GenericCallable { .. },
                ResolvedTy::GenericCallable { .. }
            )
        ) {
            self.callable_coercions
                .insert((source.clone(), target.clone()));
            self.fulfil_callable_demands()?;
        }
        Ok(())
    }

    fn fulfil_callable_demands(&mut self) -> Result<(), SirLoweringError> {
        loop {
            let mut changed = false;
            for (source, target) in &self.callable_coercions {
                let demands = self
                    .callable_demands
                    .get(target)
                    .cloned()
                    .unwrap_or_default();
                let source_demands = self.callable_demands.entry(source.clone()).or_default();
                for demand in demands {
                    changed |= source_demands.insert(demand);
                }
            }
            if !changed {
                break;
            }
        }
        let entries: Vec<_> = self
            .closures
            .iter()
            .flat_map(|closure| {
                self.callable_demands
                    .get(&closure.ty)
                    .into_iter()
                    .flatten()
                    .map(move |id| (closure.id, *id))
            })
            .collect();
        for (closure, specialization) in entries {
            self.request_closure_entry(closure, Some(specialization))?;
        }
        Ok(())
    }

    /// Request a method that a stored value runs without a call in the source:
    /// its clone, equality, hash, `Display` or close. The checker bounds the
    /// instances that calls reach; these follow from the types a body holds.
    fn request_value_instance(
        &mut self,
        declaration: DefId,
        type_args: Vec<ResolvedTy>,
    ) -> Result<CallableId, SirLoweringError> {
        let minted = self.table.callables.len();
        let id = self.request_instance(declaration, type_args)?;
        if id.0 as usize >= minted {
            self.value_instances += 1;
        }
        if self.value_instances > SIR_GENERIC_INSTANCE_CAP {
            return Err(SirLoweringError::Limit(format!(
                "stored values need more than {SIR_GENERIC_INSTANCE_CAP} versions of `{}` and \
                 other clone, equality, hash, Display and close methods",
                self.module.defs.path(declaration)
            )));
        }
        Ok(id)
    }

    pub(super) fn request_instance(
        &mut self,
        declaration: DefId,
        type_args: Vec<ResolvedTy>,
    ) -> Result<CallableId, SirLoweringError> {
        let template = self.table.templates.get(&declaration).ok_or_else(|| {
            SirLoweringError::from(format!(
                "generic direct callee `{}` has no SIR template admission record",
                self.module.defs.path(declaration)
            ))
        })?;
        let template_name = self.module.defs.path(declaration);
        // A call the program does not spell, such as a loop's `next` or a
        // failure edge's `from`, supplies the arguments of the selected impl.
        let type_args = self
            .checked_facts
            .context()
            .complete_instance_arguments(&template.function.type_params, type_args)?;
        if type_args.len() != template.function.type_params.len() {
            return Err(format!(
                "generic direct callee `{template_name}` expects {} type argument(s), HIR supplied {}",
                template.function.type_params.len(),
                type_args.len()
            )
            .into());
        }
        let key = SirInstanceKey {
            template: template.id.clone(),
            type_args,
        };
        // An admitted instance retains its type facts and shapes for this
        // immutable HIR module, including while its body is queued or lowering.
        if let Some(existing) = self.by_instance.get(&key).copied() {
            return Ok(existing);
        }
        let template = template.clone();
        for (index, argument) in key.type_args.iter().enumerate() {
            if !is_supported_instance_type_arg(self.module, &self.checked_facts, argument) {
                return Err(format!(
                    "generic direct callee `{template_name}` type argument {index} is `{}`; SIR generic instances require a concrete semantic value contract",
                    argument.user_facing()
                ).into());
            }
        }
        for argument in &key.type_args {
            if !matches!(argument, ResolvedTy::Unit | ResolvedTy::Never) {
                self.require_type_facts(argument)?;
            }
        }
        self.used_templates.insert(key.template.clone());
        let substitution =
            TypeSubstitution::for_instance(&self.module.defs, template.function, &key.type_args)?;
        let signature = callable_signature_with_substitution(
            self.module,
            template.function,
            &substitution,
            &mut self.checked_facts,
        )?;
        self.require_signature_shapes(&signature)?;
        let id = CallableId(u32::try_from(self.table.callables.len()).map_err(|_| {
            SirLoweringError::from(
                "SIR callable count exceeds the module-local ID range".to_string(),
            )
        })?);
        let symbol = self
            .table
            .generic_templates
            .iter()
            .find(|header| header.id == key.template)
            .expect("admitted generic template has a semantic header")
            .instance_symbol(id);
        self.table.callables.push(SemCallable {
            id,
            function: template.function.id,
            declaration: template.function.declaration,
            instance: CallableInstance::Generic(key.clone()),
            symbol,
            source_origin: template.source_origin,
            signature,
            call_conv: SemCallConv::Default,
            kind: SemCallableKind::HewDirect,
        });
        self.states.push(CallableState::Unreached);
        self.statuses.push(None);
        self.apply_passing(id, &key.type_args);
        self.by_instance.insert(key, id);
        self.request_body(id);
        Ok(id)
    }

    pub(super) fn source_status(&self, function: &HirFn) -> SirLoweringStatus {
        if self.table.templates.contains_key(&function.declaration) {
            let (instances, failed_instances) = self.template_instance_counts(function.declaration);
            return SirLoweringStatus::GenericTemplate {
                instances,
                failed_instances,
            };
        }
        if let Some(callable) = self
            .table
            .monomorphic_by_declaration
            .get(&function.declaration)
            .copied()
        {
            return self.callable_status(callable);
        }
        // No minted header. A recorded refusal means demand did reach the
        // declaration and admission refused it; anything else means nothing
        // asked for it.
        self.table.ineligible.get(&function.declaration).map_or(
            SirLoweringStatus::NotReached,
            |reason| SirLoweringStatus::Failed {
                reason: reason.clone(),
                span: Some(function.span.clone()),
                source: function_source_origin(self.module, function),
            },
        )
    }

    /// The recorded outcome for one admitted callable header.
    ///
    /// A header the entry closure never demanded has no recorded status; that
    /// is [`SirLoweringStatus::NotReached`], never a body failure.
    pub(super) fn callable_status(&self, callable: CallableId) -> SirLoweringStatus {
        let index = usize::try_from(callable.0).expect("SIR callable id exceeds usize");
        self.statuses
            .get(index)
            .cloned()
            .flatten()
            .unwrap_or(SirLoweringStatus::NotReached)
    }

    pub(super) fn template_instance_counts(&self, declaration: DefId) -> (usize, usize) {
        let mut instances = 0;
        let mut failed = 0;
        for (key, callable) in &self.by_instance {
            if key.template.declaration == declaration {
                instances += 1;
                if self.state(*callable) == Some(CallableState::Failed) {
                    failed += 1;
                }
            }
        }
        (instances, failed)
    }

    pub(super) fn state(&self, callable: CallableId) -> Option<CallableState> {
        self.states.get(usize::try_from(callable.0).ok()?).copied()
    }

    pub(super) fn set_state(&mut self, callable: CallableId, state: CallableState) {
        let index = usize::try_from(callable.0).expect("SIR callable id exceeds usize");
        self.states[index] = state;
    }

    #[expect(
        clippy::too_many_lines,
        reason = "construct the semantic module from one completed instance table"
    )]
    pub(super) fn into_module(mut self, debug: crate::SemDebugFacts) -> SemModule {
        self.project_callable_targets();
        let generic_templates: Vec<SemGenericTemplate> =
            std::mem::take(&mut self.table.generic_templates)
                .into_iter()
                .filter(|template| self.used_templates.contains(&template.id))
                .map(|mut template| {
                    template.unconstrained_parameters = self
                        .callable_facts
                        .unconstrained_parameters(template.id.declaration);
                    template
                })
                .collect();
        let type_facts = project_type_facts(
            self.checked_facts.rows(),
            &self.table.callables,
            &generic_templates,
            &self.functions,
            &self.actors,
            &self.aggregate_shapes,
            &self.variant_shapes,
            &self.vtables,
            &self.value_capabilities,
        );
        // Publish in callable order, independently of body discovery order.
        self.functions
            .sort_unstable_by_key(|function| function.callable);
        let Self {
            module,
            table,
            callable_facts,
            test_entries,
            functions,
            closures,
            callable_specializations,
            actors,
            supervisors,
            vtables,
            aggregate_shapes,
            variant_shapes,
            string_literals,
            bytes_literals,
            clone_impls,
            value_capabilities,
            structural_display,
            ..
        } = self;
        let regex_patterns: Vec<String> = module
            .regex_literals
            .iter()
            .map(|literal| literal.pattern.clone())
            .collect();
        let mut resources: BTreeMap<ResolvedTy, crate::ResourceRelease> = type_facts
            .keys()
            .filter_map(|key| {
                crate::resource::resource_release_from_hir(module, &key.0)
                    .map(|release| (key.0.clone(), release))
            })
            .collect();
        // A release that runs an authored `close` - a `#[resource]` record's
        // or an authored opaque handle's - is a semantic callable, so it is
        // published here, where the resolved callable table is in hand. A
        // lifecycle whose close body never reached demand publishes no
        // release: the type then has no value contract at all rather than a
        // release nothing can execute.
        for key in type_facts.keys() {
            let close_of = |declaration: &DefId| {
                table
                    .callables
                    .iter()
                    .find(|callable| {
                        callable.declaration == *declaration
                            && callable.signature.params.len() == 1
                            && callable.signature.params[0].ty == key.0
                    })
                    .map(|callable| callable.id)
            };
            let release = if let Some(lifecycle) =
                crate::resource::record_resource_lifecycle(module, &key.0)
            {
                close_of(&lifecycle.close_declaration).map(|close| {
                    crate::ResourceRelease::RecordClose {
                        lifecycle: Box::new(lifecycle.clone()),
                        close,
                    }
                })
            } else if let Some(lifecycle) =
                crate::resource::authored_opaque_lifecycle(module, &key.0)
            {
                close_of(&lifecycle.close_declaration).map(|close| {
                    crate::ResourceRelease::OpaqueClose {
                        lifecycle: Box::new(lifecycle.clone()),
                        close,
                    }
                })
            } else {
                continue;
            };
            if let Some(release) = release {
                resources.insert(key.0.clone(), release);
            }
        }
        let mut semantic = SemModule {
            c_abi: callable_facts.checked.c_abi.clone(),
            nonwaiting_applications: callable_facts.nonwaiting_applications,
            nonwaiting_generators: callable_facts.nonwaiting_generators,
            coverage: crate::CoveragePlan::new(),
            structural_display,
            debug,
            actors,
            supervisors,
            resources,
            release_effects: BTreeMap::new(),
            closures,
            callable_specializations,
            vtables,
            callables: table.callables,
            generic_templates,
            root_unit_callables: table.root_unit_callables,
            entry_exit_plan: table.entry_exit_plan,
            entry_callable: table.entry_callable,
            test_entries,
            functions,
            aggregate_shapes,
            variant_shapes,
            type_facts,
            string_literals,
            bytes_literals,
            regex_patterns,
            clone_impls,
            value_capabilities,
            defs: std::sync::Arc::clone(&module.defs),
            offloads: self.offloads,
        };
        semantic.release_effects = semantic.derive_release_effects();
        semantic
    }

    pub(super) fn callable_statuses(&self) -> Vec<(CallableId, SirLoweringStatus)> {
        self.table
            .callables
            .iter()
            .map(|callable| (callable.id, self.callable_status(callable.id)))
            .collect()
    }
}
