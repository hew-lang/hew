//! Function, impl-block and imported item lowering.

use super::*;

impl LowerCtx<'_> {
    pub(super) fn lower_fn(
        &mut self,
        func: &FnDecl,
        span: std::ops::Range<usize>,
    ) -> Option<HirFn> {
        let declaration =
            self.source_declaration(&span, hew_types::DeclarationKind::Function, 0)?;
        let name = self.source_fn_entries.get(&declaration)?.0.clone();
        self.lower_fn_with_name(func, &name, span)
    }

    /// Lower checked impl methods and their dispatch metadata.
    /// Compile-time conditions belong to the checker; HIR records the
    /// trait/receiver identity, associated types and emitted method bodies.
    /// Unsupported target shapes keep an explicit lowering diagnostic.
    #[allow(
        clippy::too_many_lines,
        reason = "single linear lowering path with a sequence of fail-closed \
                  shape guards (non-nominal / blanket / builtin \
                  inherent) followed by the per-method emission loop; splitting \
                  would scatter the guards from the emission they protect"
    )]
    pub(super) fn lower_impl_block(
        &mut self,
        decl: &hew_parser::ast::ImplDecl,
        span: std::ops::Range<usize>,
        items: &mut Vec<HirItem>,
        pub_only: bool,
        imported: Option<&ImportedImplLowering<'_>>,
    ) {
        if !decl.target_type.0.is_impl_target() {
            self.diagnostics.push(HirDiagnostic::new(
                HirDiagnosticKind::ImplBlockShapeNotLowered {
                    shape: "impl on unsupported target".to_string(),
                },
                span,
                "unsupported impl block: impl target must be a named type, a \
                 tuple or a fixed array; function, unit and trait-object \
                 targets are unsupported",
            ));
            return;
        }
        let (target_path, target_type_args) = match &decl.target_type.0 {
            TypeExpr::Named { path, type_args } => (Some(path), type_args.as_deref()),
            _ => (None, None),
        };
        let Some(self_type_name) = self.impl_target_symbol_owner(&decl.target_type) else {
            let _ = self.lower_type(&decl.target_type);
            return;
        };
        let self_type_name = self_type_name.as_str();
        // Record the FFI-backed nominal surface of this impl BEFORE any
        // metadata-only skip below drops the block: a record named in the
        // signature of an `#[extern_symbol]` method is constructed/consumed
        // behind the C ABI, which is the signal
        // `finalize_user_record_value_classes` needs to admit a zero-field
        // record as a pointer-width handle stand-in.
        for method in &decl.methods {
            if !method
                .attributes
                .iter()
                .any(|attribute| attribute.name == "extern_symbol")
            {
                continue;
            }
            for annotation in method
                .params
                .iter()
                .map(|param| &param.ty)
                .chain(method.return_type.as_ref())
            {
                let ty = self.lower_type(annotation);
                self.extern_backed_record_names
                    .extend(crate::value_class::named_type_names(&ty));
            }
        }
        // Outer type-parameter names (e.g. `T` in `impl<T> Iterator for VecIter<T>`).
        let Some(impl_declaration) =
            self.source_declaration(&span, hew_types::DeclarationKind::ImplBlock, 0)
        else {
            return;
        };
        let type_params = self
            .declaration_type_parameters
            .get(&impl_declaration)
            .map(|(_, _, parameters)| parameters.clone())
            .unwrap_or_default();
        // A concrete specialized impl (`impl Describe for Wrapper<i64>`) gets a
        // mangled self-type name so it does not collide with
        // `impl Describe for Wrapper<string>` on `Wrapper::describe`. Generic
        // impls keep the bare name; monomorphization suffixes them.
        let self_type_args: Vec<hew_types::ResolvedTy> = target_type_args
            .unwrap_or(&[])
            .iter()
            .map(|a| self.lower_type(a))
            .collect();
        let self_type_concrete_args: &[hew_types::ResolvedTy] = if type_params.is_empty() {
            &self_type_args
        } else {
            &[]
        };
        // Symbol name for this impl's methods: mangled when the impl is a concrete
        // specialization of a generic type, bare otherwise.
        let base_symbol_self_name = imported
            .and_then(|context| context.symbol_self_name)
            .unwrap_or_else(|| {
                if self.lowering_injected_items {
                    injected_builtin_impl_symbol_owner(self_type_name)
                } else {
                    self_type_name
                }
            });
        let symbol_self_name: std::borrow::Cow<str> = if imported
            .and_then(|context| context.symbol_self_name)
            .is_some()
            || self_type_concrete_args.is_empty()
        {
            std::borrow::Cow::Borrowed(base_symbol_self_name)
        } else {
            std::borrow::Cow::Owned(crate::monomorph::mangle(
                base_symbol_self_name,
                self_type_concrete_args,
            ))
        };
        // The checker-resolved target type is the authority for every
        // compiler-reserved inherent-impl exception below. Source spellings
        // such as `Vec`, `Option`, and `Result` are ordinary user nominals
        // unless they carry the corresponding builtin discriminator.
        let target_name = target_path.and_then(|path| path.segments.last());
        let target_is_alias = target_name.is_some_and(|(_, span)| {
            matches!(self.resolutions.get(&self.mk_key(span)),
                Some(Resolution::Nominal(id))
                    if self.defs.kind(id.declaration()) == hew_types::DeclarationKind::TypeAlias)
        });
        let previous_type_params = std::mem::replace(
            &mut self.current_fn_type_params,
            type_params.iter().copied().collect(),
        );
        let mut resolved_impl_self_ty = self.lower_type(&decl.target_type);
        self.current_fn_type_params = previous_type_params;
        // Injected `std/builtins.hew` impls are compiler-owned declarations.
        // A root user declaration with the same source leaf must not retag
        // their `Self` type or their static-dispatch metadata. Recover the
        // exact builtin discriminator only at this provenance-bearing injected
        // boundary; ordinary source impls continue to trust checker resolution.
        if self.lowering_injected_items {
            let injected_builtin = hew_types::lookup_builtin_type(
                self_type_name
                    .strip_prefix("std.builtins.")
                    .unwrap_or(self_type_name),
            );
            if let (Some(builtin), ResolvedTy::Named { args, .. }) =
                (injected_builtin, &resolved_impl_self_ty)
            {
                resolved_impl_self_ty = ResolvedTy::named_builtin(builtin, args.clone());
            }
        }
        let builtin_impl_kind = match &resolved_impl_self_ty {
            ResolvedTy::Named { head, .. } => head.builtin(),
            ResolvedTy::Duration => Some(BuiltinType::Duration),
            ResolvedTy::Instant => Some(BuiltinType::Instant),
            _ => None,
        };
        // Reject user inherent impls on builtin nominals (`impl Vec<T> { ... }`):
        // the stdlib already supplies those surfaces, and a second one would
        // surface later as a confusing duplicate definition. Trait impls are
        // not covered here.
        //
        // Exceptions: receiver FFI blocks whose methods are all
        // `#[extern_symbol]` are metadata-only and skipped, and the `duration`
        // constructor block (`from_nanos` …) has real arithmetic bodies that
        // must lower normally.
        let duration_ctors = ["from_nanos", "from_micros", "from_millis", "from_secs"];
        let is_duration_ctor_block = builtin_impl_kind == Some(BuiltinType::Duration)
            && decl.methods.len() == duration_ctors.len()
            && decl.methods.iter().all(|m| {
                duration_ctors.contains(&m.name.name.as_str())
                    && m.params.first().is_none_or(|param| {
                        !matches!(
                            &param.ty.0,
                            TypeExpr::Named { path, .. }
                                if path.as_single().is_some_and(|name| matches!(name.name.as_str(), "Self" | "duration"))
                        )
                    })
            });
        // The standard-library module that owns a builtin type's method
        // surface (`std.option` for `Option`, `std.result` for `Result`,
        // `std.iter` for the `VecIter` cursor) lowers its inherent impl
        // through the normal impl-body pipeline. User-source inherent impls on
        // builtin nominals still take the guard below.
        let is_std_method_surface = matches!(
            (builtin_impl_kind, self.current_module_name.as_deref()),
            (Some(BuiltinType::Option), Some("std.option"))
                | (Some(BuiltinType::Result), Some("std.result"))
                | (Some(BuiltinType::VecIter), Some("std.iter"))
                | (
                    Some(BuiltinType::Stream | BuiltinType::Sink),
                    Some("std.stream")
                )
        );
        // Encoding values retain a compiler representation, but their methods
        // are ordinary source bodies in the checked declaration's own module.
        let is_declaring_encoding_impl = builtin_impl_kind
            .is_some_and(BuiltinType::is_encoding_value)
            && matches!(&resolved_impl_self_ty, ResolvedTy::Named { head, .. } if {
                head.declaration(&self.defs)
                    .and_then(|id| self.defs.site(id.declaration()))
                    .and_then(hew_types::DeclarationOccurrence::module)
                    .is_some_and(|module| {
                        Some(self.defs.module_path(module))
                            == self.current_module_name.as_deref()
                                .or_else(|| self.defs.root_module_path())
                    })
            });
        // The checked embedded program owns executable builtin methods,
        // including generic receivers. Ordinary user impls never enter this
        // injection path and retain the standard-library reservation below.
        let is_injected_builtin_impl = self.lowering_injected_items
            && decl.methods.iter().any(|method| {
                self.source_declaration(&method.fn_span, hew_types::DeclarationKind::ImplMethod, 0)
                    .is_some_and(|declaration| {
                        self.impl_body_plan.compiler_selected.contains(&declaration)
                    })
            });
        if !target_is_alias
            && !is_duration_ctor_block
            && !is_injected_builtin_impl
            && !is_std_method_surface
            && !is_declaring_encoding_impl
            && decl.trait_bound.is_none()
            && builtin_impl_kind.is_some()
        {
            // Identify a source-declared `#[resource]` close impl on a builtin
            // nominal (such as `MonitorRef` in `std/link_monitor.hew`) strictly
            // by checker-validated `resource_close` identity rather than method
            // name spelling.
            let declared_resource_close_impl = matches!(
                &resolved_impl_self_ty,
                ResolvedTy::Named { head, .. }
                    if head
                        .declaration(&self.defs)
                        .and_then(|nominal| self.resource_close.get(&nominal).copied())
                        .is_some_and(|close_def| {
                            decl.methods.iter().any(|method| {
                                self.source_declaration(
                                    &method.fn_span,
                                    hew_types::DeclarationKind::ImplMethod,
                                    0,
                                ) == Some(close_def)
                            })
                        })
            );
            if declared_resource_close_impl {
                // `std/link_monitor.hew` declares `MonitorRef` and the
                // `#[resource]` close that drop elaboration calls; it lowers
                // normally.
            } else {
                let all_methods_are_extern_symbol_ffi = !decl.methods.is_empty()
                    && decl
                        .methods
                        .iter()
                        .all(|m| m.attributes.iter().any(|a| a.name == "extern_symbol"));
                if all_methods_are_extern_symbol_ffi {
                    return;
                }
                self.diagnostics.push(HirDiagnostic::new(
                    HirDiagnosticKind::ImplBlockShapeNotLowered {
                        shape: format!("inherent impl on builtin nominal `{self_type_name}`"),
                    },
                    span,
                    "unsupported impl block: inherent impls on builtin \
                 nominal types (`Vec`, `HashMap`, `Option`, `Result`, etc.) are \
                 reserved for the standard library — user code may add trait \
                 impls (`impl MyTrait for Vec<T>`) but not bare \
                 `impl Vec<T> { ... }`",
                ));
                return;
            }
        }
        // Each method becomes an ordinary `HirItem::Function` named
        // `<SelfType>::<method>`; trait default methods not overridden here
        // are synthesized from the trait body afterwards. With `pub_only`
        // (an imported module) private methods are not lowered.
        let mut method_names: Vec<String> = Vec::with_capacity(decl.methods.len());
        let mut method_declaring_traits: Vec<String> = Vec::with_capacity(decl.methods.len());
        let mut method_ids: Vec<Option<hew_types::DefId>> = Vec::with_capacity(decl.methods.len());
        let mut method_item_ids: Vec<ItemId> = Vec::with_capacity(decl.methods.len());
        // `HirImplBlock::self_type_name` is receiver identity, not a symbol
        // prefix: MIR compares it with parameter zero to tell a real receiver
        // from an associated function's first argument.
        let hir_impl_self_type_name = match &resolved_impl_self_ty {
            ResolvedTy::Named {
                head: hew_types::TypeHead::Builtin(BuiltinType::VecIter),
                ..
            } => "std.builtins.VecIter".to_string(),
            ResolvedTy::Named {
                head: hew_types::TypeHead::Builtin(BuiltinType::HashMapIter),
                ..
            } => "std.builtins.HashMapIter".to_string(),
            ResolvedTy::Named { head, .. } => self.current_module_name.as_deref().map_or_else(
                || head.registry_key().to_string(),
                |module| {
                    // The runtime carrier may collapse a source-owned builtin
                    // to its catalog name (`MonitorRef`), but impl metadata
                    // must keep the exact source owner, or a same-named user
                    // type could inherit the standard-library lifecycle.
                    if self_type_name.contains('.') {
                        if self.source_type_identities.contains(self_type_name) {
                            return self_type_name.to_string();
                        }
                    } else {
                        let declared = format!("{module}.{self_type_name}");
                        if self.source_type_identities.contains(&declared) {
                            return declared;
                        }
                    }
                    let module_short = hew_types::short_name(module);
                    let name = head.registry_key();
                    name.strip_prefix(&format!("{module_short}."))
                        .map_or_else(|| name.to_string(), |local| format!("{module}.{local}"))
                },
            ),
            _ => resolved_impl_self_ty.impl_receiver_instance().map_or_else(
                || base_symbol_self_name.to_string(),
                |instance| instance.head.receiver_path(&self.defs).to_string(),
            ),
        };
        let impl_self_nominal = resolved_impl_self_ty
            .impl_receiver_instance()
            .map(|instance| instance.head);
        let prior_self_ty = self.current_impl_self_ty.take();
        self.current_impl_self_ty = Some(resolved_impl_self_ty);
        for method in &decl.methods {
            if pub_only && !method.visibility.is_pub() {
                continue;
            }
            let declaration =
                self.source_declaration(&method.fn_span, hew_types::DeclarationKind::ImplMethod, 0);
            let Some(declaration) = declaration else {
                continue;
            };
            if imported.is_some_and(|imp| imp.skip_methods.contains(&declaration)) {
                continue;
            }
            let symbol = self.emitted_impl_method_symbol(
                declaration,
                &symbol_self_name,
                method.name.name.as_str(),
            );
            if let Some(selected) = self.impl_body_plan.symbols.get(&declaration) {
                if impl_body_symbols_alias_one_declaration(
                    &self.defs,
                    declaration,
                    selected,
                    &symbol,
                ) {
                    // This AST body is a second import-path view of the exact
                    // declaration already selected by the plan. Only the
                    // selected spelling may materialize a HIR function.
                    continue;
                }
            }
            // Methods of `impl<U> Trait for Wrapper<U>` carry `U` in their own
            // type parameters so they can be monomorphized.
            let Some(hir_method) = self.lower_fn_with_name_and_impl_params(
                method,
                &symbol,
                method.fn_span.clone(),
                &type_params,
                Some(declaration),
            ) else {
                continue;
            };
            // Injected builtin impls are lowered at index 0 but their bodies
            // index `std/builtins.hew`, so they are not root items.
            if self.current_module_idx == 0 && !self.lowering_injected_items {
                self.root_item_ids.insert(hir_method.id);
            }
            // Publish the body only once emitted, and only as the symbol the
            // declaration plan promised, so a checker compatibility alias is
            // never promoted to a callable body.
            if self.lowering_injected_items
                || self.validate_impl_body_plan(declaration, &symbol, &span)
            {
                self.impl_method_body_symbols
                    .entry(declaration)
                    .or_insert_with(|| symbol.clone());
            }
            self.note_item_receiver(hir_method.id);
            method_item_ids.push(hir_method.id);
            items.push(HirItem::Function(hir_method));
            method_names.push(method.name.to_string());
            let ids = self
                .fn_sigs
                .get(&declaration)
                .and_then(|signature| signature.impl_method.as_ref())
                .and_then(|origin| origin.trait_method);
            let declaring_trait = ids.as_ref().map_or_else(String::new, |(trait_id, _)| {
                self.defs.path(*trait_id).to_string()
            });
            method_declaring_traits.push(declaring_trait);
            method_ids.push(Some(declaration));
        }

        // Trait default methods not overridden here, named like explicit
        // methods.
        let implementation =
            self.source_declaration(&span, hew_types::DeclarationKind::ImplBlock, 0);
        if let Some(tb) = &decl.trait_bound {
            let overridden: HashSet<&str> =
                decl.methods.iter().map(|m| m.name.name.as_str()).collect();
            if let Some(default_owner_key) = self.trait_declaration(&tb.path) {
                if let Some(defaults) = self.trait_defaults.get(&default_owner_key).cloned() {
                    let saved_module_idx = self.current_module_idx;
                    let saved_module = self.current_module_name.clone();
                    for default_method in &defaults {
                        if overridden.contains(default_method.method.name.name.as_str()) {
                            continue;
                        }
                        self.current_module_idx = default_method.file_index;
                        self.current_module_name
                            .clone_from(&default_method.source_module);
                        let fn_decl = trait_method_to_fn_decl(&default_method.method);
                        let Some(body) = implementation.and_then(|implementation| {
                            self.defs
                                .default_impl_body(implementation, default_method.method_id)
                        }) else {
                            self.diagnostics.push(HirDiagnostic::new(
                                HirDiagnosticKind::CheckerBoundaryViolation {
                                    name: self.defs.path(default_method.method_id).to_string(),
                                    reason: "trait default has no materialized declaration"
                                        .to_string(),
                                },
                                span.clone(),
                                "cannot lower a trait default the checker did not materialize",
                            ));
                            continue;
                        };
                        if self.unavailable_default_bodies.contains(&body) {
                            continue;
                        }
                        let symbol = self.emitted_impl_method_symbol(
                            body,
                            &symbol_self_name,
                            fn_decl.name.name.as_str(),
                        );
                        if let Some(existing) =
                            self.impl_body_plan.symbols.insert(body, symbol.clone())
                        {
                            if existing != symbol {
                                self.impl_body_plan.symbols.remove(&body);
                                self.diagnostics.push(HirDiagnostic::new(
                                    HirDiagnosticKind::CheckerBoundaryViolation {
                                        name: format!("impl body `{}`", self.defs.path(body)),
                                        reason: format!(
                                            "conflicting pre-lowering symbols `{existing}` and `{symbol}`"
                                        ),
                                    },
                                    span.clone(),
                                    "one materialized trait default selected two distinct emitted-body symbols",
                                ));
                            }
                        }
                        let previous_default = self.current_default_body.replace(body);
                        let hir_method = self.with_default_bindings(default_method, body, |ctx| {
                            ctx.lower_fn_with_name_and_impl_params(
                                &fn_decl,
                                &symbol,
                                default_method.method.span.clone(),
                                &type_params,
                                Some(body),
                            )
                        });
                        self.current_default_body = previous_default;
                        let Some(hir_method) = hir_method else {
                            continue;
                        };
                        if self.validate_impl_body_plan(body, &symbol, &span) {
                            self.impl_method_body_symbols
                                .entry(body)
                                .or_insert_with(|| symbol.clone());
                        }
                        // The body and its spans index the trait's file, not
                        // the impl's.
                        match &default_method.source_module {
                            Some(module) => {
                                self.default_body_modules
                                    .insert(hir_method.id, module.clone());
                            }
                            None if default_method.file_index == 0
                                && !self.lowering_injected_items =>
                            {
                                self.root_item_ids.insert(hir_method.id);
                            }
                            None => {}
                        }
                        self.note_item_receiver(hir_method.id);
                        method_item_ids.push(hir_method.id);
                        items.push(HirItem::Function(hir_method));
                        method_names.push(fn_decl.name.to_string());
                        method_ids.push(Some(body));
                        method_declaring_traits
                            .push(self.defs.path(default_method.trait_id).to_string());
                    }
                    self.current_module_idx = saved_module_idx;
                    self.current_module_name = saved_module;
                }
            }
        }

        self.current_impl_self_ty = prior_self_ty;

        // Lower associated-type bindings to `ResolvedTy`s. Recorded as
        // metadata only — no runtime artefact (the type-erasure model in
        // use treats `type Item = T;` as a checker-only projection).
        let type_aliases: Vec<(String, ResolvedTy)> = decl
            .type_aliases
            .iter()
            .map(|alias| (alias.name.to_string(), self.lower_type(&alias.ty)))
            .collect();
        let trait_id = decl
            .trait_bound
            .as_ref()
            .and_then(|bound| self.trait_declaration(&bound.path));
        items.push(HirItem::Impl(crate::node::HirImplBlock {
            id: self.ids.item(),
            node: self.ids.node(),
            trait_id,
            is_inherent: decl.trait_bound.is_none(),
            trait_name: trait_id.map(|id| self.defs.display(id).to_string()),
            self_type_name: hir_impl_self_type_name,
            self_type: impl_self_nominal,
            type_params,
            type_aliases,
            method_names,
            method_declaring_traits,
            method_ids,
            method_item_ids,
            span,
        }));
    }

    pub(super) fn lower_fn_with_name(
        &mut self,
        func: &FnDecl,
        name: &str,
        span: std::ops::Range<usize>,
    ) -> Option<HirFn> {
        self.lower_fn_with_name_and_impl_params(func, name, span, &[], None)
    }

    /// Whether a dispatched handler is a lambda actor's `call` protocol.
    pub(super) fn is_lambda_actor_method(&self, method: hew_types::DefId) -> bool {
        self.defs.kind(method) == hew_types::DeclarationKind::RequestProtocol
    }

    /// Lower ordinary imported bodies and validate intrinsic declaration stubs.
    /// Runtime operations have no source body, but their signatures are still
    /// verified before they are skipped so a checker/HIR disagreement cannot
    /// silently drop an ordinary function.
    pub(super) fn lower_imported_fn_floor_aware(
        &mut self,
        func: &FnDecl,
        qualified: &str,
        source_module: &str,
        span: std::ops::Range<usize>,
    ) -> Option<HirFn> {
        let source_key = format!("{source_module}.{}", func.name);
        let Some(intrinsic_key) = self.intrinsic_declarations.get(&source_key).cloned() else {
            return self.lower_fn(func, span);
        };
        let Some(_entry) = crate::stdlib_catalog::entries()
            .iter()
            .find(|e| e.name == intrinsic_key)
        else {
            self.diagnostics.push(HirDiagnostic::new(
                HirDiagnosticKind::UnknownIntrinsic {
                    fn_name: func.name.to_string(),
                    intrinsic_key,
                },
                span,
                "intrinsic key not found in stdlib catalogue; \
                 check the #[intrinsic(\"..\")] argument matches a catalogue entry name",
            ));
            return None;
        };
        if let Some(family) =
            hew_types::runtime_call::RuntimeCallFamily::from_catalog_endpoint(&intrinsic_key)
        {
            if let Some(contract) = family.semantic_contract() {
                let matches = self.fn_registry.get(qualified).is_some_and(|signature| {
                    signature
                        .type_params
                        .iter()
                        .map(|parameter| parameter.spelling.as_str())
                        .eq(family.source_intrinsic_type_params().iter().copied())
                        && !func.is_generator
                        // A parameter is consumed exactly when the contract moves it.
                        && func.params.len() == contract.arguments.len()
                        && func.params.iter().zip(contract.arguments).all(|(param, argument)| {
                            !param.is_mutable
                                && param.is_consume
                                    == (argument.effect
                                        == hew_types::runtime_call::RuntimeArgumentEffect::Move)
                        })
                        && family
                            .source_intrinsic_declaration()
                            .is_none_or(|expected| expected == source_key)
                        && contract.matches_signature(
                            &self.defs,
                            &signature.params.iter().map(|parameter| parameter.ty.clone()).collect::<Vec<_>>(),
                            &signature.return_ty,
                        )
                });
                if !matches {
                    self.diagnostics.push(HirDiagnostic::new(
                        HirDiagnosticKind::CheckerBoundaryViolation {
                            name: source_key,
                            reason: format!("intrinsic `{intrinsic_key}` signature differs from its semantic runtime contract"),
                        },
                        span,
                        "cannot suppress an imported floor body with inconsistent signature facts",
                    ));
                }
                return None;
            }
        }
        // Catalogue declarations supply signatures, never executable empty
        // bodies. Demanded operations must have an explicit lowering contract.
        None
    }

    /// `lower_fn_with_name` with the impl's type parameters prepended, so
    /// `Wrapper<U>::show` lowers as `fn show<U>(w: Wrapper<U>)`.
    pub(super) fn lower_fn_with_name_and_impl_params(
        &mut self,
        func: &FnDecl,
        name: &str,
        span: std::ops::Range<usize>,
        impl_type_params: &[hew_types::ParamHead],
        known_declaration: Option<hew_types::DefId>,
    ) -> Option<HirFn> {
        // Use the stable ItemId pre-allocated during the first pass.
        let id = self
            .fn_registry
            .get(name)
            .map_or_else(|| self.ids.item(), |entry| entry.id);
        // The declaration identity never comes from parsing `name`, which may
        // be a mangled linker symbol. A materialized trait default has no
        // source `fn`, so its identity is minted by the caller and passed in.
        let declaration = if let Some(declaration) = known_declaration {
            declaration
        } else {
            self.source_declaration(&span, hew_types::DeclarationKind::Function, 0)?
        };
        if matches!(
            self.defs.std_body(declaration),
            Some(hew_types::def_table::StdBody::Deferred { .. })
        ) {
            return None;
        }
        // Trait selections in this body see its signature's bounds.
        let facts = self.display_facts.context();
        let enclosing = facts.enter_selection_body(Some(declaration));
        let lowered = self.lower_fn_body_item(func, name, id, span, impl_type_params, declaration);
        let _ = facts.enter_selection_body(enclosing);
        lowered
    }

    #[expect(
        clippy::too_many_lines,
        reason = "constructs ordinary and generator functions with shared checked declaration and ABI facts"
    )]
    fn lower_fn_body_item(
        &mut self,
        func: &FnDecl,
        name: &str,
        id: ItemId,
        span: std::ops::Range<usize>,
        impl_type_params: &[hew_types::ParamHead],
        declaration: hew_types::DefId,
    ) -> Option<HirFn> {
        let mut type_parameters = if matches!(
            self.defs.kind(declaration),
            hew_types::DeclarationKind::ImplMethod | hew_types::DeclarationKind::DefaultImplMethod
        ) {
            let Some(parameters) = self
                .display_facts
                .context()
                .impl_method_type_parameters(declaration)
            else {
                self.diagnostics.push(HirDiagnostic::new(
                    HirDiagnosticKind::CheckerBoundaryViolation {
                        name: self.defs.path(declaration).to_string(),
                        reason: "implementation body has no checked binder schema".to_string(),
                    },
                    span,
                    "cannot lower an implementation body without its checked type parameters",
                ));
                return None;
            };
            parameters
        } else {
            let mut parameters = impl_type_params.to_vec();
            parameters.extend(
                self.declaration_type_parameters
                    .get(&declaration)
                    .into_iter()
                    .flat_map(|(_, _, parameters)| parameters.iter())
                    .copied(),
            );
            parameters
        };
        self.push_scope();
        // In scope for the body so abstract-`T` operands are recognized;
        // restored on every return path.
        type_parameters = self.associated_type_schemas.binders(&type_parameters);
        let prior_fn_type_params = std::mem::replace(
            &mut self.current_fn_type_params,
            type_parameters.clone().into_iter().collect(),
        );
        let mut params = Vec::new();
        for (index, param) in func.params.iter().enumerate() {
            let mut binding = self.bind_param(param);
            binding.is_consume |= index == 0 && func.consumes_self;
            params.push(binding);
        }

        let source_return_ty = func
            .return_type
            .as_ref()
            .map_or(ResolvedTy::Unit, |ty| self.lower_type(ty));
        // A `gen fn`'s `-> T` is the yield type; see `lower_generator_fn_body`.
        if func.is_generator {
            let (body, generator_ty) =
                self.lower_generator_fn_body(func, declaration, source_return_ty, &span);
            self.pop_scope();
            self.current_fn_type_params = prior_fn_type_params;
            self.note_item_file(id);
            return Some(HirFn {
                failure_domain: hew_types::CallableFailureDomain::HewFault,
                id,
                node: self.ids.node(),
                declaration,
                name: name.to_string(),
                type_params: type_parameters.clone(),
                params,
                var_self_receiver: None,
                terminal_receiver: None,
                return_ty: generator_ty,
                body,
                span,
                is_generator: true,
                intrinsic_id: None,
            });
        }
        // Must agree with `register_impl_method_fn_entry`, which already gave
        // call sites the `(ret, Self)` return; the wrapped body below makes
        // the emitted return type match it.
        let var_self_receiver = if Self::is_var_self_method(func) {
            params.first().cloned()
        } else {
            None
        };
        let mut body = self.with_current_return_type(source_return_ty.clone(), |ctx| {
            let mut body = ctx.lower_block_with_close(
                &func.body,
                &source_return_ty,
                ctx.closing_brace_span(&span),
            );
            if let Some(annotation) = func.return_type.as_ref().filter(|annotation| {
                ctx.result_return_coercions
                    .contains_key(&ctx.mk_key(&annotation.1))
            }) {
                let value = ctx.make_unit_expr(annotation.1.clone());
                body.tail = Some(Box::new(ctx.wrap_tail_ok(value, &annotation.1)));
            }
            body
        });
        let return_ty = if let Some(receiver) = &var_self_receiver {
            let abi_return_ty =
                Self::var_self_dual_return_ty(source_return_ty.clone(), receiver.ty.clone());
            self.wrap_var_self_function_returns(&mut body, receiver, &abi_return_ty);
            abi_return_ty
        } else {
            source_return_ty
        };
        self.pop_scope();
        self.current_fn_type_params = prior_fn_type_params;

        let terminal_receiver = params
            .first()
            .filter(|_| self.consuming_methods.contains(&declaration))
            .map(|parameter| parameter.id);
        self.note_item_file(id);
        Some(HirFn {
            failure_domain: hew_types::CallableFailureDomain::HewFault,
            id,
            node: self.ids.node(),
            declaration,
            name: name.to_string(),
            type_params: type_parameters.clone(),
            params,
            var_self_receiver: var_self_receiver.map(|receiver| receiver.id),
            terminal_receiver,
            return_ty,
            body,
            span,
            is_generator: false,
            intrinsic_id: None,
        })
    }

    /// Lower a `gen fn` body to a block whose tail is a `GenBlock`. The
    /// declared `-> T` is the yield type; the function value is
    /// `Generator<T, ()>`, as the checker registered it. The caller owns the
    /// surrounding scope.
    pub(super) fn lower_generator_fn_body(
        &mut self,
        func: &FnDecl,
        declaration: hew_types::DefId,
        source_return_ty: ResolvedTy,
        span: &std::ops::Range<usize>,
    ) -> (HirBlock, ResolvedTy) {
        check_gen_target_gate(self, span);
        let yield_ty = source_return_ty;
        let gen_return_ty = ResolvedTy::Unit;
        // Taken before the body is lowered so its own bindings are not
        // capture candidates.
        let outer_bindings = self.visible_outer_bindings();
        self.generator_yield_tys.push(yield_ty.clone());
        let failing = self
            .failing_generators
            .contains(&self.mk_key(&func.fn_span))
            .then(|| super::recovery::FailingGenerator::Local(yield_ty.clone()));
        let enclosing_failing = std::mem::replace(&mut self.failing_generator_item, failing);
        let gen_body = self.with_current_return_type(gen_return_ty.clone(), |ctx| {
            let close = ctx.closing_brace_span(span);
            ctx.lower_block_with_close(&func.body, &gen_return_ty, close)
        });
        self.failing_generator_item = enclosing_failing;
        self.generator_yield_tys.pop();
        let captures = self.collect_gen_captures(
            &hew_types::ty::EffectBody::Generator(declaration),
            &outer_bindings,
            span,
        );

        let generator_ty = self
            .fn_sigs
            .get(&declaration)
            .and_then(|signature| ResolvedTy::from_ty(&signature.return_type).ok())
            .map_or_else(
                || ResolvedTy::Named {
                    args: vec![yield_ty.clone(), gen_return_ty.clone()],
                    head: hew_types::TypeHead::Builtin(hew_types::BuiltinType::Generator),
                    is_opaque: false,
                },
                |ty| self.restore_type_declaration_facts(ty),
            );
        let gen_block_expr = HirExpr {
            node: self.ids.node(),
            site: self.ids.site(),
            ty: generator_ty.clone(),
            intent: IntentKind::Read,
            kind: HirExprKind::GenBlock {
                body: gen_body,
                yield_ty,
                return_ty: gen_return_ty,
                captures,
            },
            span: span.clone(),
        };
        let body = HirBlock {
            node: self.ids.node(),
            scope: self.ids.scope(),
            statements: Vec::new(),
            tail: Some(Box::new(gen_block_expr)),
            ty: generator_ty.clone(),
            span: span.clone(),
            exit: None,
            continues: false,
        };
        (body, generator_ty)
    }

    /// The HIR symbol that emits a checker implementation declaration's body.
    /// Keyed by declaration, never by a spelling such as `Foo::apply`: the
    /// checker keeps aliases for methods HIR may skip, and the same spelling
    /// may belong to another module.
    pub(super) fn registered_impl_method_symbol(
        &self,
        declaration: hew_types::DefId,
    ) -> Option<String> {
        self.impl_method_body_symbols
            .get(&declaration)
            .cloned()
            .or_else(|| self.impl_body_plan.symbols.get(&declaration).cloned())
    }

    /// Verify emission against the declaration-keyed body plan. A diagnostic
    /// rather than a debug assertion, so release builds fail closed too.
    pub(super) fn validate_impl_body_plan(
        &mut self,
        declaration: hew_types::DefId,
        symbol: &str,
        span: &Span,
    ) -> bool {
        let expected = self.impl_body_plan.symbols.get(&declaration).cloned();
        if expected.as_deref() == Some(symbol) {
            return true;
        }
        self.diagnostics.push(HirDiagnostic::new(
            HirDiagnosticKind::CheckerBoundaryViolation {
                name: format!("impl body `{}`", self.defs.path(declaration)),
                reason: expected.map_or_else(
                    || "no pre-lowering emitted-body plan".to_string(),
                    |expected| format!("expected symbol `{expected}`, found `{symbol}`"),
                ),
            },
            span.clone(),
            "implementation body emission diverged from the declaration-keyed body plan",
        ));
        false
    }

    /// The pre-lowering plan and emitter consume the same checker-owned method
    /// facts. Physical availability is checked against exact nominal IDs.
    pub(super) fn imported_impl_skip_methods(
        &mut self,
        impl_decl: &hew_parser::ast::ImplDecl,
    ) -> HashSet<hew_types::DefId> {
        let mut skip_methods = HashSet::new();
        let mut method_ids = Vec::with_capacity(impl_decl.methods.len());
        for method in &impl_decl.methods {
            let Some(declaration) =
                self.source_declaration(&method.fn_span, hew_types::DeclarationKind::ImplMethod, 0)
            else {
                continue;
            };
            if matches!(
                self.defs.std_body(declaration),
                Some(hew_types::def_table::StdBody::Deferred { .. })
            ) {
                skip_methods.insert(declaration);
                continue;
            }
            method_ids.push(declaration);
            let available = self
                .imported_impl_body_facts
                .get(&declaration)
                .is_some_and(|fact| {
                    fact.params
                        .iter()
                        .all(|ty| self.imported_signature_type_available(ty, fact.receiver))
                        && self.imported_signature_type_available(&fact.return_type, fact.receiver)
                });
            if !available {
                skip_methods.insert(declaration);
            }
        }
        loop {
            let mut grew = false;
            for declaration in &method_ids {
                if skip_methods.contains(declaration) {
                    continue;
                }
                if self
                    .imported_impl_body_facts
                    .get(declaration)
                    .is_some_and(|fact| {
                        fact.callees
                            .iter()
                            .any(|callee| skip_methods.contains(callee))
                    })
                {
                    skip_methods.insert(*declaration);
                    grew = true;
                }
            }
            if !grew {
                break;
            }
        }
        skip_methods
    }

    fn imported_signature_type_available(
        &self,
        ty: &ResolvedTy,
        receiver: Option<hew_types::NominalId>,
    ) -> bool {
        use hew_types::TypeHead;
        match ty {
            ResolvedTy::Named { head, args, .. } => {
                let known = match head {
                    TypeHead::Nominal(nominal) | TypeHead::Actor(nominal) => {
                        Some(nominal.id) == receiver
                            || self
                                .source_type_identities
                                .contains(self.defs.path(nominal.id.declaration()))
                    }
                    TypeHead::Builtin(_) | TypeHead::Param(_) => true,
                };
                known
                    && args
                        .iter()
                        .all(|arg| self.imported_signature_type_available(arg, receiver))
            }
            ResolvedTy::Tuple(parts) => parts
                .iter()
                .all(|part| self.imported_signature_type_available(part, receiver)),
            ResolvedTy::Array(inner, _)
            | ResolvedTy::Slice(inner)
            | ResolvedTy::Task(inner)
            | ResolvedTy::Pointer { pointee: inner, .. }
            | ResolvedTy::Borrow { pointee: inner } => {
                self.imported_signature_type_available(inner, receiver)
            }
            ResolvedTy::Function { params, ret, .. } | ResolvedTy::Closure { params, ret, .. } => {
                params
                    .iter()
                    .all(|part| self.imported_signature_type_available(&part.ty, receiver))
                    && self.imported_signature_type_available(ret, receiver)
            }
            // A trait object names its traits by checked identity; its
            // arguments and bindings must be available like any other type.
            ResolvedTy::TraitObject { traits } => traits.iter().all(|bound| {
                bound.trait_id.is_some()
                    && bound
                        .args
                        .iter()
                        .chain(bound.assoc_bindings.iter().map(|(_, ty)| ty))
                        .all(|ty| self.imported_signature_type_available(ty, receiver))
            }),
            _ => true,
        }
    }
}
