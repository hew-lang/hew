//! `LowerCtx` construction, checker-fact queries and diagnostic helpers.

use super::*;

impl<'checked> LowerCtx<'checked> {
    /// Mint an item that owns a body and record the file it is lowered from.
    pub(super) fn mint_body_item(&mut self) -> crate::ids::ItemId {
        let id = self.ids.item();
        self.note_item_file(id);
        id
    }

    /// Record the impl receiver `id`'s body is a method of.
    pub(super) fn note_item_receiver(&mut self, id: crate::ids::ItemId) {
        if let Some(receiver) = &self.current_impl_self_ty {
            self.item_receivers.insert(id, receiver.clone());
        }
    }

    /// Record that `id`'s body indexes the file currently being lowered.
    pub(super) fn note_item_file(&mut self, id: crate::ids::ItemId) {
        self.item_files.insert(id, self.current_module_idx);
    }

    #[allow(
        clippy::too_many_lines,
        reason = "initializes the complete checker-to-HIR typed context atomically"
    )]
    pub(super) fn new(tc_output: &'checked TypeCheckOutput, target_arch: TargetArch) -> Self {
        let mut type_classes = crate::value_class::TypeClassTable::default();
        // Compiler-known types (`Sink`, `Stream`, …) have no `TypeDecl`.
        seed_builtin_type_classes(&mut type_classes);
        let mut ids = IdGen::default();
        let extern_method_signatures = tc_output
            .extern_method_signatures
            .iter()
            .map(|(key, signature)| (key.clone(), (ids.item(), signature.clone())))
            .collect();
        let mut context = Self {
            source_origins: tc_output
                .normalized_program
                .as_ref()
                .map(|normalized| normalized.source_origins.as_ref()),
            default_bindings: DefaultBindings::default(),
            ids,
            checked_sites: HashMap::new(),
            binding_scopes: Vec::new(),
            checked_scopes: Vec::new(),
            checked_field_scopes: Vec::new(),
            checked_actor_fields: &tc_output.suspension_effects.actor_fields,
            resolutions: &tc_output.resolutions,
            current_actor_nominal: None,
            fn_registry: HashMap::new(),
            source_fn_entries: HashMap::new(),
            fn_symbol_overrides: HashMap::new(),
            imported_actor_rewrites: None,
            imported_module_consts: None,
            type_classes,
            opaque_resource_candidates: &tc_output.opaque_resource_candidates,
            resource_close: &tc_output.resource_close,
            linear_abandon: &tc_output.linear_abandon,
            diagnostics: Vec::new(),
            // Resolution spellings remain a checker lookup index. Declaration
            // identity comes only from `tc_output.defs`; HIR must never
            // manufacture a second canonical-string namespace here.
            fn_sigs: &tc_output.fn_sigs,
            direct_call_targets: &tc_output.direct_call_targets,
            imported_impl_body_facts: &tc_output.imported_impl_body_facts,
            impl_method_symbol_collisions: impl_method_symbol_collisions(
                &tc_output.defs,
                &tc_output.fn_sigs,
            ),
            consuming_methods: &tc_output.consuming_methods,
            impl_method_body_symbols: HashMap::new(),
            impl_body_plan: ImplBodyPlan::default(),
            method_call_rewrites: &tc_output.method_call_rewrites,
            method_call_discharges_receiver: &tc_output.method_call_discharges_receiver,
            width_cast_lowerings: &tc_output.width_cast_lowerings,
            try_width_cast_lowerings: &tc_output.try_width_cast_lowerings,
            actor_method_dispatch: &tc_output.actor_method_dispatch,
            actor_delivery_calls: &tc_output.actor_delivery_calls,
            tail_ok_coercions: &tc_output.tail_ok_coercions,
            yield_ok_coercions: &tc_output.yield_ok_coercions,
            failing_generators: &tc_output.failing_generators,
            failing_generator_item: None,
            result_return_coercions: &tc_output.result_return_coercions,
            recovery_kinds: &tc_output.recovery_kinds,
            chain_values: Vec::new(),
            call_argument_slots: &tc_output.call_argument_slots,
            call_default_arguments: &tc_output.call_default_arguments,
            spawn_argument_slots: &tc_output.spawn_argument_slots,
            supervisor_wiring: &tc_output.supervisor_wiring,
            supervisor_startup_order: &tc_output.supervisor_startup_order,
            supervisor_restart_budgets: &tc_output.supervisor_restart_budgets,
            checked_call_effects: &tc_output.suspension_effects.calls,
            select_sources: &tc_output.select_sources,
            task_scope_results: &tc_output.task_scope_results,
            task_result_lifetimes: &tc_output.task_result_lifetimes,
            checked_fork_transfers: &tc_output.suspension_effects.fork_transfers,
            fork_call_inputs: None,
            hoisted_place_operands: HashMap::new(),
            method_call_receiver_kinds: &tc_output.method_call_receiver_kinds,
            dyn_trait_coercions: &tc_output.dyn_trait_coercions,
            error_conversions: &tc_output.error_conversions,
            dyn_trait_method_calls: &tc_output.dyn_trait_method_calls,
            trait_object_layouts: std::sync::Arc::new(tc_output.trait_object_layouts.clone()),
            resolved_calls: &tc_output.resolved_calls,
            expr_types: &tc_output.expr_types,
            compile_time_values: &tc_output.compile_time_values,
            typed_constants: &tc_output.typed_constants,
            type_facts: &tc_output.type_facts,
            metadata_snapshot: None,
            metadata_keys: &tc_output.metadata_keys,
            type_declarations: tc_output.type_fact_context.declarations().clone(),
            display_facts: LazyDisplayFacts::new(&tc_output.type_fact_context),
            interpolation_display_types: &tc_output.interpolation_display_types,
            unrendered_assertion_operands: &tc_output.unrendered_assertion_operands,
            unbounded_stops: &tc_output.unbounded_stops,
            defer_body_depth: 0,
            user_comparison_dispatch: &tc_output.user_comparison_dispatch,
            arithmetic_dispatch: &tc_output.arithmetic_dispatch,
            numeric_operand_coercions: &tc_output.numeric_operand_coercions,
            extern_method_signatures,
            resolved_expr_types: &tc_output.resolved_expr_types,
            generator_views: &tc_output.generator_views,
            declaration_type_parameters: &tc_output.declaration_type_parameters,
            resolved_annotation_types: &tc_output.resolved_annotation_types,
            associated_type_schemas: &tc_output.associated_type_schemas,
            is_type_patterns: &tc_output.is_type_patterns,
            closure_capture_facts: &tc_output.closure_capture_facts,
            generator_capture_facts: &tc_output.generator_capture_facts,
            resolved_binding_types: &tc_output.resolved_binding_types,
            closure_escape_facts: &tc_output.closure_escape_facts,
            generator_yield_tys: Vec::new(),
            scope_depth: 0,
            current_scope_id: ScopeId(0),
            current_return_type: None,
            current_actor_self: None,
            actor_self_state_fields: &tc_output.actor_self_state_fields,
            moves_after_arguments: &tc_output.moves_after_arguments,
            actor_deferred_field_decls: &tc_output.actor_deferred_field_decls,
            first_stores: &tc_output.first_stores,
            for_loop_plans: &tc_output.for_loop_plans,
            borrowed_element_index_reads: &tc_output.borrowed_element_index_reads,
            borrowed_element_option_reads: &tc_output.borrowed_element_option_reads,
            call_type_args: &tc_output.call_type_args,
            callable_value_specializations: &tc_output.callable_value_specializations,
            assign_target_kinds: &tc_output.assign_target_kinds,
            checked_indexed_place_operations: &tc_output.indexed_place_operations,
            indexed_place_operations: HashMap::new(),
            actor_handler_state_guards: &tc_output.actor_handler_state_guards,
            cycle_capable_actors: &tc_output.cycle_capable_actors,
            actor_protocol_descriptors: HashMap::new(),
            lambda_actor_declarations: &tc_output.lambda_actor_declarations,
            current_default_body: None,
            unavailable_default_bodies: &tc_output.unavailable_default_bodies,
            pending_lambda_actors: Vec::new(),
            actor_method_inputs: &tc_output.suspension_effects.actor_method_inputs,
            snapshot_methods: Vec::new(),
            call_site_type_args: HashMap::new(),
            record_registry: HashMap::new(),
            extern_backed_record_names: HashSet::new(),
            enum_type_params: HashMap::new(),
            intrinsic_declarations: &tc_output.intrinsic_declarations,
            supervisor_child_slots_checker: &tc_output.supervisor_child_slots,
            supervisor_child_slots: HashMap::new(),
            children_sites_checker: &tc_output.children_sites,
            regex_literals: Vec::new(),
            regex_literal_index: HashMap::new(),
            machine_ctor_registry: HashMap::new(),
            const_registry: HashMap::new(),
            source_const_entries: HashMap::new(),
            enum_variants_by_name: HashMap::new(),
            pattern_resolutions: &tc_output.pattern_resolutions,
            pattern_plans: &tc_output.pattern_plans,
            variant_constructor_plans: &tc_output.variant_constructor_plans,
            lang_items: &tc_output.lang_items,
            target_arch,
            current_impl_self_ty: None,
            current_fn_type_params: HashSet::new(),
            trait_defaults: &tc_output.trait_defaults,
            root_visible_source_type_short_names: HashSet::new(),
            source_type_identities: HashSet::new(),
            // The checker registers both lifecycle owners' declarations at
            // bootstrap, with or without an import, so their canonical source
            // identities are known before any module graph is walked. Without
            // them a prelude-only spelling such as `CrashInfo` resolves to a
            // canonical name with no representation authority, and its
            // declaration facts are then looked up under a name nothing
            // declares.
            canonical_std_source_type_identities: hew_types::SOURCE_OWNED_LIFECYCLE_OWNERS
                .iter()
                .flat_map(|owner| {
                    owner.declares.iter().map(|builtin| {
                        format!("{}.{}", owner.canonical_path, builtin.canonical_name())
                    })
                })
                .collect(),
            checked_type_defs: &tc_output.type_defs,
            current_module_idx: 0,
            item_files: HashMap::new(),
            item_receivers: HashMap::new(),
            current_item_ordinal: 0,
            root_item_ids: HashSet::new(),
            default_source_modules: HashMap::new(),
            lowering_injected_items: false,
            current_module_name: None,
            declaration_module_by_file_index: HashMap::new(),
            module_import_bindings: tc_output.module_import_bindings.clone(),
            published_bare_const_owners: &tc_output.published_bare_const_owners,
            defs: std::sync::Arc::clone(&tc_output.defs),
        };
        // Protocol signatures and body annotations use the same declaration
        // facts at the checker-to-HIR boundary.
        context.actor_protocol_descriptors = tc_output
            .actor_protocol_descriptors
            .iter()
            .map(|(name, descriptor)| {
                let mut descriptor = descriptor.clone();
                for handler in &mut descriptor.handlers {
                    handler.param_tys = handler
                        .param_tys
                        .drain(..)
                        .map(|ty| context.restore_type_declaration_facts(ty))
                        .collect();
                    handler.return_ty =
                        context.restore_type_declaration_facts(handler.return_ty.clone());
                    for receiver in &mut handler.remote_receivers {
                        receiver.args = receiver
                            .args
                            .drain(..)
                            .map(|ty| context.restore_type_declaration_facts(ty))
                            .collect();
                    }
                }
                (name.clone(), descriptor)
            })
            .collect();
        context
    }

    pub(super) fn source_declaration(
        &mut self,
        item_span: &Span,
        kind: hew_types::DeclarationKind,
        ordinal: usize,
    ) -> Option<hew_types::DefId> {
        let module = self
            .declaration_module_by_file_index
            .get(&self.current_module_idx)
            .copied()
            .or_else(|| {
                (self.current_module_idx == 0)
                    .then(|| self.defs.root_module())
                    .flatten()
            });
        let occurrence = hew_types::DeclarationOccurrence::new_with_synthetic_ordinal(
            module,
            item_span,
            self.current_item_ordinal,
            kind,
            ordinal,
        );
        if let Some(declaration) = self.defs.declaration(occurrence) {
            return Some(declaration);
        }
        self.diagnostics.push(
            HirDiagnostic::new(
                HirDiagnosticKind::CheckerBoundaryViolation {
                    name: format!("{kind:?} declaration"),
                    reason: "exact source occurrence is absent from the checker identity view"
                        .to_string(),
                },
                item_span.clone(),
                "checker declaration identity did not survive the HIR boundary",
            )
            .with_source_module(self.current_module_name.clone()),
        );
        None
    }

    /// Materialize a trait default with every binder its trait declares bound
    /// for this impl. Returns `None` after a diagnostic when the checker
    /// published no bindings for the body.
    pub(super) fn with_default_bindings<T>(
        &mut self,
        default: &hew_types::ResolvedTraitDefault,
        body: hew_types::DefId,
        receiver: &ResolvedTy,
        f: impl FnOnce(&mut Self) -> Option<T>,
    ) -> Option<T> {
        let bindings = match self.display_facts.context().default_body_bindings(
            body,
            default.trait_id,
            &default.trait_params,
            receiver,
        ) {
            Ok(bindings) => bindings,
            Err(reason) => {
                self.diagnostics.push(HirDiagnostic::new(
                    HirDiagnosticKind::CheckerBoundaryViolation {
                        name: self.defs.path(body).to_string(),
                        reason,
                    },
                    default.method.span.clone(),
                    "cannot materialize a trait default without its impl's checked bindings",
                ));
                return None;
            }
        };
        let mut active = DefaultBindings::default();
        for (parameter, resolved) in bindings {
            if let Some(resolved) = resolved {
                active.checker.insert(parameter, resolved.to_ty());
                active.parameters.push(parameter);
                active.resolved.push(resolved);
            } else {
                active.unsettled.push(parameter);
            }
        }
        let previous = std::mem::replace(&mut self.default_bindings, active);
        let result = f(self);
        let active = std::mem::replace(&mut self.default_bindings, previous);
        if let Some(parameter) = active.used_unsettled.get() {
            self.diagnostics.push(HirDiagnostic::new(
                HirDiagnosticKind::CheckerBoundaryViolation {
                    name: self.defs.path(body).to_string(),
                    reason: format!("`{}` is not settled in this impl", parameter.spelling),
                },
                default.method.span.clone(),
                "cannot materialize a trait default that uses an unsettled associated type",
            ));
            return None;
        }
        result
    }

    pub(super) fn with_current_return_type<T>(
        &mut self,
        return_ty: ResolvedTy,
        f: impl FnOnce(&mut Self) -> T,
    ) -> T {
        let previous = self.current_return_type.replace(return_ty);
        let result = f(self);
        self.current_return_type = previous;
        result
    }

    /// Read the checker-resolved type for a source expression. Synthesized
    /// expressions and abstract generic bodies may have no recorded type.
    pub(super) fn checked_ty(&self, span: &Span) -> Option<Cow<'checked, ResolvedTy>> {
        self.checked_resolved_type(&self.mk_key(span))
    }

    /// Apply only the active trait-default binders to a queried row.
    /// Ordinary bodies borrow the checker facts without copying their type spines.
    pub(super) fn checked_expr_type(&self, key: &SpanKey) -> Option<Cow<'checked, Ty>> {
        let mut ty = Cow::Borrowed(self.expr_types.get(key)?);
        if self.generator_views.contains(key) {
            let (yields, returns) = ty.as_generator()?;
            ty = Cow::Owned(Ty::generator(yields.clone(), returns.clone()));
        }
        if !self.default_bindings.parameters.is_empty() {
            ty = Cow::Owned(ty.substitute_type_params_parallel(&self.default_bindings.checker));
        }
        Some(ty)
    }

    pub(super) fn checked_resolved_type(&self, key: &SpanKey) -> Option<Cow<'checked, ResolvedTy>> {
        let ty = self.bind_default_type(self.resolved_expr_types.get(key)?);
        if self.generator_views.contains(key) {
            let (yields, returns) = ty.generator_parts()?;
            return Some(Cow::Owned(ResolvedTy::named_builtin(
                hew_types::BuiltinType::Generator,
                vec![yields.clone(), returns.clone()],
            )));
        }
        Some(ty)
    }

    pub(super) fn checked_annotation_type(
        &self,
        key: &SpanKey,
    ) -> Option<Cow<'checked, ResolvedTy>> {
        self.resolved_annotation_types
            .get(key)
            .map(|ty| self.bind_default_type(ty))
    }

    /// Bind the active trait default's binders in a checked type.
    pub(super) fn bind_default_type<'ty>(&self, ty: &'ty ResolvedTy) -> Cow<'ty, ResolvedTy> {
        let DefaultBindings {
            parameters,
            resolved,
            unsettled,
            used_unsettled,
            ..
        } = &self.default_bindings;
        let used = |parameter: &&hew_types::ParamHead| {
            ty.substitute_type_params(&[**parameter], &[ResolvedTy::Never]) != *ty
        };
        if let Some(parameter) = unsettled.iter().find(used) {
            used_unsettled.set(Some(*parameter));
        }
        if parameters.is_empty() {
            Cow::Borrowed(ty)
        } else {
            Cow::Owned(ty.substitute_type_params(parameters, resolved))
        }
    }

    pub(super) fn bind_default_types(&self, types: &[ResolvedTy]) -> Vec<ResolvedTy> {
        types
            .iter()
            .map(|ty| self.bind_default_type(ty).into_owned())
            .collect()
    }

    /// The checker's rewrite for a method call, its embedded types bound for
    /// the active trait default.
    pub(super) fn checked_method_rewrite(&self, key: &SpanKey) -> Option<MethodCallRewrite> {
        let mut rewrite = self.method_call_rewrites.get(key)?.clone();
        let bind = |ty: &mut ResolvedTy| *ty = self.bind_default_type(ty).into_owned();
        match &mut rewrite {
            MethodCallRewrite::RcIntrinsic { payload_ty: ty, .. }
            | MethodCallRewrite::GeneratorNext { yield_ty: ty }
            | MethodCallRewrite::RecordFnFieldCall { field_ty: ty }
            | MethodCallRewrite::Codec { value_ty: ty, .. } => bind(ty),
            MethodCallRewrite::BuiltinVecHigherOrder {
                elem_ty, out_ty, ..
            } => {
                bind(elem_ty);
                bind(out_ty);
            }
            MethodCallRewrite::RewriteToFunction { .. }
            | MethodCallRewrite::RewriteModuleQualifiedToFunction { .. }
            | MethodCallRewrite::GenericMathIntrinsic { .. }
            | MethodCallRewrite::VecFrom
            | MethodCallRewrite::RecordCloneInplace { .. }
            | MethodCallRewrite::CopyCloneNoop
            | MethodCallRewrite::BinderStaticCall(_)
            | MethodCallRewrite::StaticTraitDispatch { .. } => {}
        }
        Some(rewrite)
    }

    /// Convert a type from a checker side table that a body reads at a use
    /// site, binding the active trait default's binders.
    pub(super) fn checked_fact_type(
        &self,
        ty: &Ty,
    ) -> Result<ResolvedTy, hew_types::BoundaryError> {
        let ty = ResolvedTy::from_ty(ty)?;
        Ok(self.restore_type_declaration_facts(self.bind_default_type(&ty).into_owned()))
    }

    /// Read the checker's move-only ownership facts for a user resource argument.
    /// Rc-bearing records can have resource storage while remaining copyable.
    /// Builtin handles have separate borrowing contracts at foreign boundaries.
    pub(super) fn checked_span_user_resource_type(&self, span: &Span) -> Option<String> {
        let ty = self.checked_ty(span)?;
        let ResolvedTy::Named {
            head: head @ (hew_types::TypeHead::Nominal(_) | hew_types::TypeHead::Param(_)),
            ..
        } = ty.as_ref()
        else {
            return None;
        };
        let name = head.registry_key();
        self.type_facts
            .get(&hew_types::TypeInstanceKey(ty.into_owned()))
            .filter(|facts| {
                facts.class == hew_types::ValueClass::AffineResource
                    && facts.clone == hew_types::CloneKind::None
            })
            .map(|_| name.to_string())
    }

    pub(super) fn checked_span_is_user_resource(&self, span: &Span) -> bool {
        self.checked_span_user_resource_type(span).is_some()
    }

    /// Project the checker's terminal-receiver disposition without
    /// reclassifying the selected method in HIR.
    pub(super) fn method_receiver_intent(
        &self,
        key: &SpanKey,
        consumes_receiver: bool,
    ) -> IntentKind {
        if self.method_call_discharges_receiver.contains(key) {
            IntentKind::Discharge
        } else if consumes_receiver {
            IntentKind::Consume
        } else {
            IntentKind::Read
        }
    }

    /// Intent for an ordinary (non-receiver) call argument at `span`: `Consume`
    /// when the argument is a by-value user-`#[resource]` move (see
    /// `checked_span_is_user_resource`), otherwise the borrowing `Read`
    /// default that every non-owning argument keeps.
    pub(super) fn arg_move_intent(&self, span: &Span) -> IntentKind {
        if self.checked_span_is_user_resource(span) {
            IntentKind::Consume
        } else {
            IntentKind::Read
        }
    }

    /// Intent for an argument crossing a direct, source-declared C-ABI call.
    ///
    /// A plain resource parameter would normally be an ownership move. The
    /// only exception is an exact generated ownership row proving that THIS
    /// declared extern borrows THIS parameter. Missing, short, consume and
    /// retain rows deliberately fall back to the ordinary consuming intent.
    pub(super) fn call_arg_move_intent(
        &self,
        symbol: Option<&str>,
        index: usize,
        span: &Span,
    ) -> IntentKind {
        let borrows_resource = symbol.is_some_and(|symbol| {
            self.checked_span_user_resource_type(span)
                .is_some_and(|resource_type| {
                    hew_types::ffi_contracts::extern_resource_param_is_audited_borrow(
                        symbol,
                        index,
                        self.current_module_name.as_deref(),
                        &resource_type,
                    )
                })
        });
        if borrows_resource && self.checked_span_is_user_resource(span) {
            IntentKind::Read
        } else {
            self.arg_move_intent(span)
        }
    }

    /// Construct a `SpanKey` for `span` in the current module context.
    ///
    /// The checker records types with `SpanKey::in_module(span, current_module_idx)`
    /// so that two stdlib files with expressions at the same byte offset do not
    /// collide in the flat `expr_types` map (L23 defect root cause). Every HIR
    /// lookup into `expr_types` / `resolved_expr_types` / `method_call_rewrites`
    /// / etc. must use this instead of a key without its module.
    #[inline]
    pub(super) fn mk_key(&self, span: &Span) -> SpanKey {
        SpanKey::in_module(span, self.current_module_idx)
    }

    pub(super) fn source_site(&mut self, span: &Span) -> SiteId {
        let site = self.ids.site();
        self.checked_sites.insert(site, self.mk_key(span));
        self.record_call_type_args(span, site);
        site
    }

    /// Fail-closed guard for the refutable enum-struct consumers (`if let` /
    /// `while let` / `let ... else`). These consume the AST-derived
    /// `ArmResolution` for their binding/skipped descriptors, but the checker's
    /// `PatternPlan` is the authoritative field-list source for every
    /// record-shaped pattern — including an enum struct-variant like
    /// `Packet::Data { a, .. }` (the checker builds a plan for every
    /// `Struct`/`RecordShorthand` pattern). Its absence for a plan-covered shape
    /// is a checker-boundary violation and must fail closed uniform with the
    /// record-let path, never silently fall back to the AST resolution. Returns
    /// `true` (and pushes the boundary-violation diagnostic) when the pattern is
    /// record-shaped and the plan is missing; the caller then bails on its own
    /// fail-closed path.
    pub(super) fn record_shape_missing_plan(&mut self, pattern: &Spanned<Pattern>) -> bool {
        let record_shaped = matches!(
            &pattern.0,
            Pattern::RecordShorthand { .. }
                | Pattern::NominalPath {
                    payload: Some(hew_parser::ast::NominalPatternPayload::Record { .. }),
                    ..
                }
                | Pattern::ContextVariant(hew_parser::ast::ContextVariantPattern {
                    payload: Some(hew_parser::ast::NominalPatternPayload::Record { .. }),
                    ..
                })
        );
        if !record_shaped {
            return false;
        }
        let key = self.mk_key(&pattern.1);
        if self.pattern_plans.contains_key(&key) {
            return false;
        }
        self.diagnostics.push(HirDiagnostic::new(
            HirDiagnosticKind::CheckerBoundaryViolation {
                name: "record-shaped pattern".into(),
                reason: "missing checker PatternPlan".into(),
            },
            pattern.1.clone(),
            "checker did not provide a canonical plan for this record-shaped enum/record pattern",
        ));
        true
    }

    pub(super) fn tag_diagnostics_since(&mut self, start: usize, source_module: &str) {
        debug_assert!(start <= self.diagnostics.len());
        for diagnostic in self.diagnostics.iter_mut().skip(start) {
            if diagnostic.source_module.is_none() {
                diagnostic.source_module = Some(source_module.to_string());
            }
        }
    }

    /// Allocate (or look up an existing) regex literal in the module table.
    ///
    /// Deduplicates by raw pattern string equality. Returns the stable
    /// `literal_id` (0-based index into `HirModule::regex_literals`) for
    /// use in `HirMatchArmPredicate::Regex` and `HirExprKind::RegexLiteralRef`.
    pub(super) fn alloc_regex_literal(&mut self, pattern: &str) -> u32 {
        if let Some(&id) = self.regex_literal_index.get(pattern) {
            return id;
        }
        let id = u32::try_from(self.regex_literals.len())
            .expect("regex literal count exceeds u32::MAX — impossible in practice");
        self.regex_literal_index.insert(pattern.to_string(), id);
        self.regex_literals.push(HirRegexLiteral {
            literal_id: id,
            pattern: pattern.to_string(),
        });
        id
    }

    /// Read a source callable through its exact checker declaration. Ordinary
    /// functions retain an `ItemId` seal against same-spelled registration;
    /// externs retain their own entry even when the C symbol is shared.
    pub(super) fn registered_source_function_symbol(
        &self,
        declaration: hew_types::DefId,
    ) -> Option<String> {
        let (symbol, entry) = self.source_fn_entries.get(&declaration)?;
        if self.defs.kind(declaration) == hew_types::DeclarationKind::ExternFunction {
            return Some(symbol.clone());
        }
        self.fn_registry
            .get(symbol)
            .filter(|registered| registered.id == entry.id)
            .map(|_| symbol.clone())
    }

    pub(super) fn checked_member_definition(
        &mut self,
        declaration: hew_types::DefId,
        span: &Span,
    ) -> Option<hew_types::check::TypeDef> {
        if let Some(definition) = self
            .checked_type_defs
            .get(&hew_types::NominalId::of_declaration(declaration))
        {
            return Some(definition.clone());
        }
        self.diagnostics.push(HirDiagnostic::new(
            HirDiagnosticKind::CheckerBoundaryViolation {
                name: self.defs.path(declaration).to_string(),
                reason: "missing resolved declaration members".to_string(),
            },
            span.clone(),
            "declaration reached HIR without checker member facts",
        ));
        None
    }

    pub(super) fn source_type_parameters(
        &mut self,
        span: &Span,
        count: usize,
    ) -> Vec<hew_types::ParamHead> {
        if count == 0 {
            return Vec::new();
        }
        let module = self
            .declaration_module_by_file_index
            .get(&self.current_module_idx)
            .copied()
            .or_else(|| self.defs.root_module());
        if let Some((_, _, parameters)) = self
            .declaration_type_parameters
            .values()
            .flat_map(|(file, regions, parameters)| {
                regions.iter().map(move |region| (file, region, parameters))
            })
            .filter(|(file, region, parameters)| {
                Some(**file) == module
                    && region.start <= span.start
                    && span.end <= region.end
                    && parameters.len() == count
            })
            .min_by_key(|(_, region, _)| region.end - region.start)
        {
            return parameters.clone();
        }
        self.diagnostics.push(HirDiagnostic::new(
            HirDiagnosticKind::CheckerBoundaryViolation {
                name: "source generic parameters".to_string(),
                reason: "missing checker declaration binder facts".to_string(),
            },
            span.clone(),
            format!("generic declaration at {span:?} in {module:?} requires {count} checker-owned binder identities"),
        ));
        Vec::new()
    }

    pub(super) fn checked_member_ty(
        &mut self,
        ty: &Ty,
        _parameters: &[hew_types::ParamHead],
        span: &Span,
    ) -> ResolvedTy {
        match ResolvedTy::from_ty(ty) {
            Ok(resolved) => self.restore_type_declaration_facts(resolved),
            Err(error) => {
                self.diagnostics.push(HirDiagnostic::new(
                    HirDiagnosticKind::CheckerBoundaryViolation {
                        name: "declaration member".to_string(),
                        reason: format!("unresolved checker member type: {error:?}"),
                    },
                    span.clone(),
                    "declaration member has no resolved checker type",
                ));
                ResolvedTy::Unit
            }
        }
    }

    pub(super) fn checked_field_ty(
        &mut self,
        definition: &hew_types::check::TypeDef,
        name: &str,
        span: &Span,
    ) -> ResolvedTy {
        if let Some(ty) = definition.fields.get(name) {
            return self.checked_member_ty(ty, &definition.type_params, span);
        }
        self.diagnostics.push(HirDiagnostic::new(
            HirDiagnosticKind::CheckerBoundaryViolation {
                name: format!("{}.{name}", definition.name),
                reason: "missing resolved field type".to_string(),
            },
            span.clone(),
            "field reached HIR without checker member facts",
        ));
        ResolvedTy::Unit
    }

    pub(super) fn checked_record_fields(
        &mut self,
        definition: &hew_types::check::TypeDef,
        span: &Span,
    ) -> Vec<(String, ResolvedTy)> {
        definition
            .field_order
            .iter()
            .map(|name| (name.clone(), self.checked_field_ty(definition, name, span)))
            .collect()
    }

    pub(super) fn checked_variant_kind(
        &mut self,
        definition: &hew_types::check::TypeDef,
        name: &str,
        span: &Span,
    ) -> Option<HirVariantKind> {
        match definition.variants.get(name) {
            Some(hew_types::VariantDef::Unit) => Some(HirVariantKind::Unit),
            Some(hew_types::VariantDef::Tuple(fields)) => Some(HirVariantKind::Tuple(
                fields
                    .iter()
                    .map(|ty| self.checked_member_ty(ty, &definition.type_params, span))
                    .collect(),
            )),
            Some(hew_types::VariantDef::Struct(fields)) => Some(HirVariantKind::Struct(
                fields
                    .iter()
                    .map(|(name, ty)| {
                        (
                            name.clone(),
                            self.checked_member_ty(ty, &definition.type_params, span),
                        )
                    })
                    .collect(),
            )),
            None => {
                self.diagnostics.push(HirDiagnostic::new(
                    HirDiagnosticKind::CheckerBoundaryViolation {
                        name: format!("{}::{name}", definition.name),
                        reason: "missing resolved variant members".to_string(),
                    },
                    span.clone(),
                    "variant reached HIR without checker member facts",
                ));
                None
            }
        }
    }

    pub(super) fn missing_checked_fact(
        &mut self,
        span: std::ops::Range<usize>,
        reason: impl Into<String>,
        name: impl Into<String>,
    ) {
        self.diagnostics.push(HirDiagnostic::new(
            HirDiagnosticKind::CheckerBoundaryViolation {
                name: name.into(),
                reason: reason.into(),
            },
            span,
            "checked semantic facts must be complete before HIR lowering",
        ));
    }

    pub(super) fn unsupported_expr(
        &mut self,
        span: std::ops::Range<usize>,
        note: impl Into<String>,
    ) -> HirExpr {
        HirExpr {
            node: self.ids.node(),
            site: self.ids.site(),
            ty: ResolvedTy::Unit,
            intent: IntentKind::Unknown,
            kind: HirExprKind::Unsupported(note.into()),
            span,
        }
    }
}
