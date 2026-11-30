//! Call-argument, call-target and ordinary call lowering.

use super::*;

impl LowerCtx<'_> {
    /// Lower a call's ordinary (non-receiver) arguments, choosing each
    /// argument's move-vs-borrow intent through `arg_move_intent`. A by-value
    /// user-`#[resource]` argument is lowered `Consume` (an ownership move into
    /// the callee); every other argument — builtin handles passed to borrowing
    /// intrinsics included — keeps the borrowing `Read` default. This is the
    /// single funnel every free-call and method-call argument list flows
    /// through so the value-move consume decision lives in exactly one place.
    pub(super) fn lower_call_args(&mut self, args: &[CallArg], span: &Span) -> LoweredCallArgs {
        self.lower_call_args_for_callee(args, span, None)
    }

    /// Lower call arguments after the caller has identified an optional direct
    /// C-ABI symbol. All other call shapes use the normal by-value ownership
    /// intent; only a declared extern can consult the FFI contract table.
    pub(super) fn lower_call_args_for_callee(
        &mut self,
        args: &[CallArg],
        span: &Span,
        symbol: Option<&str>,
    ) -> LoweredCallArgs {
        self.lower_call_args_by_slot(args, span, |this, slot, arg| {
            this.call_arg_move_intent(symbol, slot, &arg.1)
        })
    }

    /// Lower arguments in source order and place each in the parameter slot
    /// the checker bound it to.
    pub(super) fn lower_call_args_by_slot(
        &mut self,
        args: &[CallArg],
        span: &Span,
        mut intent: impl FnMut(&mut Self, usize, &Spanned<Expr>) -> IntentKind,
    ) -> LoweredCallArgs {
        let slots = self
            .call_argument_slots
            .get(&self.mk_key(span))
            .cloned()
            .unwrap_or_default();
        let defaults = self
            .call_default_arguments
            .get(&self.mk_key(span))
            .cloned()
            .unwrap_or_default();
        let count = args.len() + defaults.len();
        let mut placed: Vec<Option<HirExpr>> = (0..count).map(|_| None).collect();
        for (index, arg) in args.iter().enumerate() {
            let slot = slots.get(index).copied().unwrap_or(index);
            let arg = arg.expr();
            let intent = intent(self, slot, arg);
            placed[slot] = Some(self.lower_expr(arg, intent));
        }
        let mut evaluation_order: Vec<_> = (0..args.len())
            .map(|index| slots.get(index).copied().unwrap_or(index))
            .collect();
        for default in defaults {
            let value = self.lower_default_argument(&default);
            placed[default.slot] = Some(value);
            evaluation_order.push(default.slot);
        }
        if evaluation_order
            .iter()
            .enumerate()
            .all(|(index, slot)| index == *slot)
        {
            evaluation_order.clear();
        }
        LoweredCallArgs {
            args: placed
                .into_iter()
                .map(|arg| arg.expect("checker argument slots are a permutation"))
                .collect(),
            evaluation_order,
        }
    }

    pub(super) fn lower_default_argument(
        &mut self,
        default: &hew_types::check::CheckedDefaultArgument,
    ) -> HirExpr {
        let site = self.source_site(&default.span);
        let symbol = self.call_target_presentation_name(&default.target);
        let (kind, ty) = self.lower_module_qualified_direct_call_lowered(
            default.target.clone(),
            &symbol,
            LoweredCallArgs {
                args: Vec::new(),
                evaluation_order: Vec::new(),
            },
            &default.span,
            site,
        );
        HirExpr {
            node: self.ids.node(),
            site,
            ty,
            intent: IntentKind::Consume,
            kind,
            span: default.span.clone(),
        }
    }

    /// Lower the arguments of a callee that takes positional arguments only;
    /// the checker refused names for it, so no slot fact can exist.
    pub(super) fn lower_positional_call_args(
        &mut self,
        args: &[CallArg],
        span: &Span,
    ) -> Vec<HirExpr> {
        let lowered = self.lower_call_args(args, span);
        if !lowered.evaluation_order.is_empty() {
            self.diagnostics.push(HirDiagnostic::new(
                HirDiagnosticKind::CheckerBoundaryViolation {
                    name: "named call arguments".to_string(),
                    reason: "callee takes positional arguments only".to_string(),
                },
                span.clone(),
                "checker bound named arguments for a positional callee",
            ));
        }
        lowered.args
    }

    /// True when the checker typed the expression at `span` as a pipe
    /// half (`Sink<T>` / `Stream<T>`). Resolves through
    /// `ResolvedTy::from_ty` so the decision rides the typed builtin
    /// discriminant, never the (possibly module-qualified) name string.
    /// Absent or unconvertible entries answer `false` — the conservative
    /// no-ownership-transfer default.
    pub(super) fn checked_span_is_pipe_handle(&self, span: &Span) -> bool {
        self.checked_expr_type(&self.mk_key(span))
            .and_then(|ty| ResolvedTy::from_ty(&ty).ok())
            .is_some_and(|resolved| {
                matches!(
                    resolved,
                    ResolvedTy::Named {
                        head: hew_types::TypeHead::Builtin(
                            hew_types::BuiltinType::Sink | hew_types::BuiltinType::Stream
                        ),
                        ..
                    }
                )
            })
    }

    /// Whether `ty` transitively carries a value whose SOLE ownership crosses
    /// an actor message boundary: a substrate handle (the builtin list owned by
    /// [`BuiltinType::transfers_ownership_across_actor_boundary`], shared with
    /// the env checker), or a user `#[resource]` / `#[linear]` declaration.
    ///
    /// The nominal arm reads `type_classes`, which the item passes populate
    /// before any function body is lowered, so a `Resource` / `Linear` marker
    /// is always available here.
    ///
    /// Actor references (`ActorHandle`, `BoxedActor`, `ActorFn`, `MonitorRef`)
    /// carry the `Resource` MARKER for drop elaboration but are shareable
    /// addresses, so they are excluded on both sides — sending a pid must not
    /// consume the sender's own handle.
    pub(super) fn resolved_ty_transfers_ownership_to_mailbox(&self, ty: &ResolvedTy) -> bool {
        resolved_ty_transfers_ownership_to_mailbox(ty, &self.type_classes, &self.type_member_tys)
    }

    /// The [`IntentKind`] an actor message argument at `span` must carry.
    ///
    /// `Consume` when the mailbox hand-off takes sole ownership (see
    /// [`Self::resolved_ty_transfers_ownership_to_mailbox`]), `Read` otherwise.
    /// MIR lowers EVERY message argument through `lower_value_for_move`, so
    /// this intent is what lets the MIR dataflow checker see the consume and
    /// refuse a second transfer — the ask/tell/select-arm paths all route
    /// through here so no argument position is left unowned.
    pub(super) fn actor_message_arg_intent(&self, span: &Span) -> IntentKind {
        let transfers = self
            .checked_expr_type(&self.mk_key(span))
            .and_then(|ty| ResolvedTy::from_ty(&ty).ok())
            .is_some_and(|resolved| self.resolved_ty_transfers_ownership_to_mailbox(&resolved));
        if transfers {
            IntentKind::Consume
        } else {
            IntentKind::Read
        }
    }

    pub(super) fn lower_stdlib_callee(&mut self, name: &str, span: Span) -> HirExpr {
        let (id, param_tys, return_ty) = {
            let registry_entry = self
                .fn_registry
                .get(name)
                .expect("catalog entries are seeded before expression lowering");
            (
                registry_entry.id,
                registry_entry.params.clone(),
                registry_entry.return_ty.clone(),
            )
        };
        let fn_ty = ResolvedTy::Function {
            capabilities: hew_types::CallableCapabilities::FUNCTION_ITEM,
            params: param_tys,
            ret: Box::new(return_ty),
        };
        HirExpr {
            node: self.ids.node(),
            site: self.ids.site(),
            ty: fn_ty,
            intent: IntentKind::Read,
            kind: HirExprKind::BindingRef {
                name: name.to_string(),
                resolved: ResolvedRef::Item(id),
            },
            span,
        }
    }

    pub(super) fn unresolved_builtin_callee(&mut self, name: &str, span: Span) -> HirExpr {
        HirExpr {
            node: self.ids.node(),
            site: self.ids.site(),
            ty: ResolvedTy::Unit,
            intent: IntentKind::Read,
            kind: HirExprKind::BindingRef {
                name: name.to_string(),
                resolved: ResolvedRef::Unresolved,
            },
            span,
        }
    }

    pub(super) fn unresolved_module_object(&mut self, name: &str, span: Span) -> HirExpr {
        HirExpr {
            node: self.ids.node(),
            site: self.ids.site(),
            ty: ResolvedTy::Unit,
            intent: IntentKind::Read,
            kind: HirExprKind::BindingRef {
                name: name.to_string(),
                resolved: ResolvedRef::Unresolved,
            },
            span,
        }
    }

    /// Build a HIR `String` literal expression for the given content.  Used by
    /// the f-string interpolation lowering to materialise the static segments
    /// between `{ … }` placeholders.
    pub(super) fn build_string_literal_expr(&mut self, value: String, span: Span) -> HirExpr {
        HirExpr {
            node: self.ids.node(),
            site: self.ids.site(),
            ty: ResolvedTy::String,
            intent: IntentKind::Read,
            kind: HirExprKind::Literal(HirLiteral::String(value)),
            span,
        }
    }

    /// Emit a call to a stdlib catalog entry resolved by name.  Returns a
    /// fully-typed HIR `Call` expression with the catalog entry's return
    /// type. Used by f-string lowering to invoke `string_concat` and the
    /// primitive `to_string_*` overloads that back the built-in `Display`
    /// impls in stdlib.
    pub(super) fn build_catalog_call(
        &mut self,
        builtin_name: &str,
        args: Vec<HirExpr>,
        span: Span,
    ) -> HirExpr {
        let entry = crate::stdlib_catalog::CATALOG
            .iter()
            .find(|e| e.name == builtin_name)
            .expect("catalog entry exists for f-string lowering");
        let callee = self.lower_stdlib_callee(entry.name, span.clone());
        let return_ty = self
            .fn_registry
            .get(builtin_name)
            .map_or(ResolvedTy::String, |e| e.return_ty.clone());
        HirExpr {
            node: self.ids.node(),
            site: self.ids.site(),
            ty: return_ty,
            intent: IntentKind::Read,
            kind: HirExprKind::Call {
                target: self.registered_symbol_target(builtin_name),
                callee: Box::new(callee),
                args,
                evaluation_order: Vec::new(),
            },
            span,
        }
    }

    /// Emit a call to a user-defined function or impl-method registered in
    /// `fn_registry` under the given symbol.  Used by f-string interpolation
    /// to invoke `<Type>::fmt` for user `impl Display for Type` blocks.
    pub(super) fn build_user_fn_call(
        &mut self,
        fn_name: &str,
        args: Vec<HirExpr>,
        span: Span,
    ) -> Option<HirExpr> {
        let (id, param_tys, return_ty) = {
            let entry = self.fn_registry.get(fn_name)?;
            (entry.id, entry.params.clone(), entry.return_ty.clone())
        };
        let fn_ty = ResolvedTy::Function {
            capabilities: hew_types::CallableCapabilities::FUNCTION_ITEM,
            params: param_tys,
            ret: Box::new(return_ty.clone()),
        };
        let callee = HirExpr {
            node: self.ids.node(),
            site: self.ids.site(),
            ty: fn_ty,
            intent: IntentKind::Read,
            kind: HirExprKind::BindingRef {
                name: fn_name.to_string(),
                resolved: ResolvedRef::Item(id),
            },
            span: span.clone(),
        };
        Some(HirExpr {
            node: self.ids.node(),
            site: self.ids.site(),
            ty: return_ty,
            intent: IntentKind::Read,
            kind: HirExprKind::Call {
                target: self.registered_symbol_target(fn_name),
                callee: Box::new(callee),
                args,
                evaluation_order: Vec::new(),
            },
            span,
        })
    }

    /// Wrap `operand` (already-lowered, `bool`-typed) in a boolean `!`.
    pub(super) fn build_bool_not(&mut self, operand: HirExpr, span: Span) -> HirExpr {
        HirExpr {
            node: self.ids.node(),
            site: self.ids.site(),
            ty: ResolvedTy::Bool,
            intent: IntentKind::Read,
            kind: HirExprKind::Unary {
                op: UnaryOp::Not,
                operand: Box::new(operand),
                operand_ty: ResolvedTy::Bool,
            },
            span,
        }
    }

    /// Lower a module-qualified direct call (`module.fn(args)` /
    /// `module::fn(args)`) given already-lowered arguments.
    ///
    /// Both the dot-form method-call surface and the namespaced `Call` surface
    /// record the same `RewriteModuleQualifiedToFunction` on the call span and
    /// route here. The `c_symbol` from the checker uses dotted notation for
    /// user-module calls (`module.fn`) and `hew_*` for stdlib calls. A checked
    /// source function uses its declaration's registered emission symbol;
    /// runtime and builtin targets use their checker-selected ABI symbol.
    /// The resulting `BindingRef.name` is shared by HIR verification, MIR and
    /// code generation.
    ///
    /// Imported generic calls retain their checker-selected declaration and
    /// call-site type arguments, like bare-identifier calls.
    pub(super) fn lower_module_qualified_direct_call_lowered(
        &mut self,
        target: CallTarget,
        c_symbol: &str,
        lowered_args: LoweredCallArgs,
        span: &Span,
        site: SiteId,
    ) -> (HirExprKind, ResolvedTy) {
        if let CallTarget::RecordConstructor(declaration) = &target {
            return self.lower_positional_record_constructor(*declaration, lowered_args.args, span);
        }
        if let CallTarget::Builtin { endpoint } = &target {
            if stdlib_catalog::is_overloaded_builtin(endpoint) {
                return self.lower_builtin_overload(endpoint, endpoint, lowered_args.args, span);
            }
        }

        if !matches!(
            target,
            CallTarget::User(_)
                | CallTarget::ImplMethod(_)
                | CallTarget::Runtime(_)
                | CallTarget::Builtin { .. }
        ) {
            self.diagnostics.push(HirDiagnostic::new(
                HirDiagnosticKind::CheckerBoundaryViolation {
                    name: c_symbol.to_string(),
                    reason: "module-qualified call target is not direct".to_string(),
                },
                span.clone(),
                "checker must publish a direct declaration or runtime target for module calls",
            ));
            return (
                HirExprKind::Unsupported(
                    "module-qualified call has unsupported target".to_string(),
                ),
                ResolvedTy::Unit,
            );
        }
        let symbol = match self.checked_module_direct_symbol(&target, c_symbol, span) {
            Ok(symbol) => symbol,
            Err(reason) => {
                return (
                    HirExprKind::Unsupported(reason.to_string()),
                    ResolvedTy::Unit,
                );
            }
        };
        let selected_declaration = match &target {
            CallTarget::User(declaration) | CallTarget::ImplMethod(declaration) => {
                Some(declaration)
            }
            CallTarget::Runtime(_) | CallTarget::Builtin { .. } => None,
            _ => unreachable!("direct-call target shape was validated above"),
        };
        self.record_free_fn_call_type_args(&symbol, selected_declaration, span, site);
        let key = self.mk_key(span);
        let ret_ty = self
            .checked_expr_type(&key)
            .map(Cow::into_owned)
            .and_then(|ty| ResolvedTy::from_ty(&ty).ok())
            .map_or(ResolvedTy::Unit, |ty| {
                self.restore_type_declaration_facts(ty)
            });
        let resolved_ref = match &target {
            // The checker has already selected this closed executable family.
            // Do not require a synthetic fn-registry spelling (or recover one
            // from `symbol`) merely to mark the binding as directly callable.
            CallTarget::Runtime(family) => ResolvedRef::Builtin(*family),
            _ => self
                .fn_registry
                .get(&symbol)
                .map_or(ResolvedRef::Unresolved, |entry| {
                    entry
                        .builtin_family
                        .map_or(ResolvedRef::Item(entry.id), ResolvedRef::Builtin)
                }),
        };
        let callee_ty = ResolvedTy::Function {
            capabilities: hew_types::CallableCapabilities::FUNCTION_ITEM,
            params: Vec::new(),
            ret: Box::new(ret_ty.clone()),
        };
        let callee = HirExpr {
            node: self.ids.node(),
            site: self.ids.site(),
            ty: callee_ty,
            intent: IntentKind::Read,
            kind: HirExprKind::BindingRef {
                name: symbol,
                resolved: resolved_ref,
            },
            span: span.clone(),
        };
        (
            HirExprKind::Call {
                target,
                callee: Box::new(callee),
                args: lowered_args.args,
                evaluation_order: lowered_args.evaluation_order,
            },
            ret_ty,
        )
    }

    fn checked_module_direct_symbol(
        &mut self,
        target: &CallTarget,
        c_symbol: &str,
        span: &Span,
    ) -> Result<String, &'static str> {
        if let CallTarget::User(declaration) = target {
            let Some(symbol) = self.registered_source_function_symbol(*declaration) else {
                self.diagnostics.push(HirDiagnostic::new(
                    HirDiagnosticKind::CheckerBoundaryViolation {
                        name: self.defs.path(*declaration).to_string(),
                        reason: "selected source function has no exact registered body".into(),
                    },
                    span.clone(),
                    "module call cannot recover its callee from an ABI spelling",
                ));
                return Err("unregistered checked module function");
            };
            Ok(symbol)
        } else if let CallTarget::ImplMethod(declaration) = target {
            let Some(symbol) = self.registered_impl_method_symbol(*declaration) else {
                self.diagnostics.push(HirDiagnostic::new(
                    HirDiagnosticKind::CallableUnsupportedInMir {
                        name: self.defs.path(*declaration).to_string(),
                    },
                    span.clone(),
                    "checker selected an associated implementation declaration whose HIR body was not registered",
                ));
                return Err("associated implementation call has no registered HIR body");
            };
            Ok(symbol)
        } else if let CallTarget::Builtin { endpoint } = target {
            Ok(crate::mangle_dotted_name(endpoint))
        } else {
            Ok(crate::mangle_dotted_name(c_symbol))
        }
    }

    pub(super) fn lower_positional_record_constructor(
        &mut self,
        declaration: hew_types::DefId,
        args: Vec<HirExpr>,
        span: &Span,
    ) -> (HirExprKind, ResolvedTy) {
        let path = self.defs.path(declaration).to_string();
        let ty = self
            .checker_expr_ty(span, &path)
            .unwrap_or(ResolvedTy::Unit);
        let type_args = match &ty {
            ResolvedTy::Named { args, .. } => args.clone(),
            _ => vec![],
        };
        (
            HirExprKind::StructInit {
                name: self.defs.path(declaration).to_string(),
                type_args,
                fields: args
                    .into_iter()
                    .enumerate()
                    .map(|(index, arg)| (index.to_string(), arg))
                    .collect(),
                base: None,
            },
            ty,
        )
    }

    #[expect(
        clippy::too_many_lines,
        reason = "regular call lowering reconciles checker targets and module identities atomically"
    )]
    pub(super) fn lower_regular_call(
        &mut self,
        function: &Spanned<Expr>,
        args: LoweredCallArgs,
        span: &Span,
        site: SiteId,
    ) -> (HirExprKind, ResolvedTy) {
        if let Some(CallTarget::RecordConstructor(declaration)) = self.ordinary_call_target(span) {
            return self.lower_positional_record_constructor(declaration, args.args, span);
        }

        // Module-qualified call `module.fn(args)`: the callee is a
        // `FieldAccess` on a module identifier, not a value. The checker
        // recorded a `RewriteModuleQualifiedToFunction` on this call span (the
        // same rewrite the dot form `module.fn(args)` records via the
        // method-call path). Route through the identical direct-call lowering so
        // the callee resolves to the qualified registry symbol and retains its
        // checked type arguments — without this rewrite the
        // `FieldAccess` callee lowers to an unresolved binding.
        let rewrite_key = self.mk_key(span);
        if let Some(MethodCallRewrite::RewriteModuleQualifiedToFunction {
            target, c_symbol, ..
        }) = self.method_call_rewrites.get(&rewrite_key).cloned()
        {
            return self
                .lower_module_qualified_direct_call_lowered(target, &c_symbol, args, span, site);
        }
        // A direct target on `module.fn(args)` is insufficient on its own:
        // the checker must also publish the module-qualified rewrite carrying
        // the exact callee symbol. Without that fact, lowering the field access
        // as an ordinary value call would leave an admitted HIR `Call` whose
        // consumer would have to re-infer a target from strings. Builtin static
        // constructors (`Vec.new<T>()`, `HashMap.new<K, V>()`, `HashSet.new<T>()`)
        // carry a runtime constructor family without a module binding and lower
        // straight through `CallTarget::Runtime` below.
        if let Expr::FieldAccess { object, .. } = &function.0 {
            if matches!(object.0, Expr::Ident(_)) {
                let target = self.ordinary_call_target(span);
                let is_builtin_ctor = !matches!(
                    self.resolutions.get(&self.mk_key(&object.1)),
                    Some(Resolution::Module(_))
                ) && matches!(
                    target,
                    Some(CallTarget::Runtime(
                        hew_types::RuntimeCallFamily::VecNew
                            | hew_types::RuntimeCallFamily::HashMapNew
                            | hew_types::RuntimeCallFamily::HashSetNew
                    ))
                );
                if !is_builtin_ctor
                    && matches!(target, Some(CallTarget::User(_) | CallTarget::Runtime(_)))
                {
                    self.diagnostics.push(HirDiagnostic::new(
                        HirDiagnosticKind::CheckerBoundaryViolation {
                            name: "module-qualified call".to_string(),
                            reason: "missing module-qualified call rewrite".to_string(),
                        },
                        span.clone(),
                        "checker admitted a module-qualified call without its executable target fact",
                    ));
                    return (
                        HirExprKind::Unsupported(
                            "module-qualified call has no checker rewrite".to_string(),
                        ),
                        ResolvedTy::Unit,
                    );
                }
            }
        }
        if self.ordinary_call_target(span).is_none()
            && self.diagnose_poisoned_direct_call_type_args(function, span)
        {
            return (
                HirExprKind::Unsupported(
                    "ordinary call has poisoned monomorphisation arguments".to_string(),
                ),
                ResolvedTy::Unit,
            );
        }
        let Some(target) = self.ordinary_call_target(span) else {
            // Preserve source-resolution diagnostics when the checker rejected
            // the callee before it could publish an executable target.  This is
            // deliberately presentation-only: lowering the callee lets an
            // unresolved identifier (including a non-callable layout descriptor)
            // report `UnresolvedSymbol`, but its spelling is never retried as a
            // direct-call target.
            let _ = self.lower_expr(function, IntentKind::Read);
            self.diagnostics.push(HirDiagnostic::new(
                HirDiagnosticKind::CheckerBoundaryViolation {
                    // This is presentation context only.  In particular, do
                    // not turn it into a declaration lookup: a missing
                    // checker target remains a hard HIR boundary failure.
                    name: Self::ordinary_call_presentation_name(function),
                    reason: "missing direct_call_targets entry".to_string(),
                },
                span.clone(),
                "checker admitted an ordinary call without its canonical target",
            ));
            return (
                HirExprKind::Unsupported("ordinary call has no checker target".to_string()),
                ResolvedTy::Unit,
            );
        };
        if matches!(function.0, Expr::Ident(_)) {
            let selected = match &target {
                CallTarget::User(declaration)
                | CallTarget::Extern { declaration, .. }
                | CallTarget::DeclaredRuntime { declaration, .. } => Some(*declaration),
                _ => None,
            };
            if let Some(selected) = selected {
                let callee_key = self.mk_key(&function.1);
                if self.resolutions.get(&callee_key).copied() != Some(Resolution::Def(selected)) {
                    self.diagnostics.push(HirDiagnostic::new(
                        HirDiagnosticKind::CheckerBoundaryViolation {
                            name: self.defs.path(selected).to_string(),
                            reason: format!(
                                "direct call target and callee resolution disagree at {callee_key:?}"
                            ),
                        },
                        span.clone(),
                        "checker selected different declarations for a call and its callee",
                    ));
                    return (
                        HirExprKind::Unsupported("conflicting checked call identity".into()),
                        ResolvedTy::Unit,
                    );
                }
            }
        }
        let target_name = self.call_target_presentation_name(&target);
        if !self.ensure_executable_target(&target, &target_name, span) {
            return (
                HirExprKind::Unsupported(
                    "ordinary call has unsupported checker target".to_string(),
                ),
                ResolvedTy::Unit,
            );
        }
        // Named imports may bind a canonical runtime declaration under an
        // arbitrary alias. Its checked target is sufficient; resolving the
        // alias as a source body would invent an unnecessary callable stub.
        if let CallTarget::Runtime(family) = target {
            return self.lower_module_qualified_direct_call_lowered(
                target,
                family.c_symbol(),
                args,
                span,
                site,
            );
        }
        // A builtin's endpoint is its callee, whatever name an import gives it.
        let callee = match &target {
            CallTarget::Builtin { endpoint } if self.fn_registry.contains_key(endpoint) => {
                self.lower_stdlib_callee(endpoint, function.1.clone())
            }
            _ => self.lower_expr(function, IntentKind::Read),
        };
        // Record type arguments if the callee is a
        // generic top-level user fn. Direct-name callees only;
        // `record_direct_call_type_args` filters out non-generic callees, non-
        // `fn_registry` callees (builtins, runtime symbols, local bindings),
        // and callsites the checker did not record. Fail-closed on poisoned
        // entries.
        self.record_direct_call_type_args(function, span, site);
        // Checker authority takes precedence: consult expr_types at the full
        // call-expression span. The checker records the call result type here
        // for checker-registered builtins that have no AST `fn` item and
        // therefore no `fn_registry` hit. (LESSONS: checker-authority P0)
        let checker_key = self.mk_key(span);
        let result_ty = if let Some(ty) = self.checked_expr_type(&checker_key).map(Cow::into_owned)
        {
            match ResolvedTy::from_ty(&ty) {
                Ok(resolved) => self.restore_type_declaration_facts(resolved),
                Err(err) => {
                    self.diagnostics.push(HirDiagnostic::new(
                        HirDiagnosticKind::CheckerBoundaryViolation {
                            // The target's checker-owned declaration identity
                            // is the diagnostic authority once one exists;
                            // do not reconstruct it from the lowered callee.
                            name: target_name,
                            reason: err.to_string(),
                        },
                        span.clone(),
                        "checker-authoritative call result type failed boundary conversion",
                    ));
                    ResolvedTy::Unit
                }
            }
        } else if let ResolvedTy::Function { ret, .. } = &callee.ty {
            *ret.clone()
        } else {
            if matches!(
                callee.kind,
                HirExprKind::BindingRef {
                    resolved: ResolvedRef::Unresolved,
                    ..
                }
            ) {
                self.diagnostics.push(HirDiagnostic::new(
                    HirDiagnosticKind::UnresolvedInferenceVar,
                    span.clone(),
                    "call result type cannot be determined: callee is unresolved",
                ));
            }
            ResolvedTy::Unit
        };
        (
            HirExprKind::Call {
                target,
                callee: Box::new(callee),
                args: args.args,
                evaluation_order: args.evaluation_order,
            },
            result_ty,
        )
    }

    pub(super) fn register_trait_default_fn_entry(
        &mut self,
        self_name: &str,
        default: &hew_types::ResolvedTraitDefault,
        impl_type_params: &[hew_types::ParamHead],
    ) {
        let previous_module =
            std::mem::replace(&mut self.current_module_name, default.source_module.clone());
        let previous_file = std::mem::replace(&mut self.current_module_idx, default.file_index);
        let function = trait_method_to_fn_decl(&default.method);
        self.register_impl_method_fn_entry(self_name, &function, impl_type_params);
        self.current_module_name = previous_module;
        self.current_module_idx = previous_file;
    }

    pub(super) fn trait_declaration(
        &self,
        path: &hew_parser::ast::Path,
    ) -> Option<hew_types::DefId> {
        let (_, span) = path.segments.last()?;
        match self.resolutions.get(&self.mk_key(span))? {
            Resolution::Def(id) if self.defs.kind(*id) == hew_types::DeclarationKind::Trait => {
                Some(*id)
            }
            _ => None,
        }
    }

    pub(super) fn ordinary_call_target(&self, span: &Span) -> Option<CallTarget> {
        self.direct_call_targets.get(&self.mk_key(span)).cloned()
    }

    /// Return the checker-owned declaration selected for a direct source call
    /// that can own a generic body monomorphisation. Runtime, FFI, and
    /// indirect targets deliberately have no source-body declaration.
    pub(super) fn direct_monomorph_declaration(&self, span: &Span) -> Option<hew_types::DefId> {
        match self.ordinary_call_target(span)? {
            CallTarget::User(declaration) | CallTarget::ImplMethod(declaration) => {
                Some(declaration)
            }
            _ => None,
        }
    }

    /// A call-site spelling is useful only when the checker did not publish a
    /// target at all.  It is deliberately diagnostic-only: dispatch continues
    /// to require a [`CallTarget`] fact and never retries this spelling.
    pub(super) fn ordinary_call_presentation_name(function: &Spanned<Expr>) -> String {
        match &function.0 {
            Expr::Ident(name) => name.to_string(),
            Expr::FieldAccess { object, field } => match &object.0 {
                Expr::Ident(owner) => format!("{owner}.{field}", field = field.0),
                _ => "<call expression>".to_string(),
            },
            _ => "<call expression>".to_string(),
        }
    }

    /// Render the checker-selected target without using the spelling carried
    /// by a lowered expression.  Declaration-bearing targets retain their
    /// full `DefId` path so diagnostics identify the same declaration that
    /// structured dispatch will carry to MIR.
    pub(super) fn call_target_presentation_name(&self, target: &CallTarget) -> String {
        match target {
            CallTarget::RangeAdapter(adapter) => format!("range::{adapter:?}"),
            CallTarget::User(declaration)
            | CallTarget::RecordConstructor(declaration)
            | CallTarget::ImplMethod(declaration)
            | CallTarget::Extern { declaration, .. }
            | CallTarget::DeclaredRuntime { declaration, .. } => {
                self.defs.path(*declaration).to_string()
            }
            CallTarget::Runtime(family) => format!("runtime::{family:?}"),
            CallTarget::Builtin { endpoint } => endpoint.clone(),
            CallTarget::RuntimeCollection(family) => format!("runtime collection::{family:?}"),
            CallTarget::DynamicVtable { method, .. }
            | CallTarget::StaticTraitMethod { method, .. } => self.defs.path(*method).to_string(),
            CallTarget::IndirectFunctionValue => "indirect function value".to_string(),
            CallTarget::Unsupported { reason } => format!("unsupported call ({reason})"),
        }
    }

    /// Reject a checker sentinel before it becomes executable HIR. Every typed
    /// call-family constructor routes through this gate.
    pub(super) fn ensure_executable_target(
        &mut self,
        target: &CallTarget,
        name: &str,
        span: &Span,
    ) -> bool {
        if !matches!(target, CallTarget::Unsupported { .. }) {
            return true;
        }
        self.diagnostics.push(HirDiagnostic::new(
            HirDiagnosticKind::CheckerBoundaryViolation {
                name: name.to_string(),
                reason: "checker target is unsupported".to_string(),
            },
            span.clone(),
            "checker admitted a call without an executable target",
        ));
        false
    }

    /// Return the checker-owned target for a compiler-synthesised call to an
    /// already registered symbol.  Synthetic lowering is not allowed to turn
    /// that presentation string back into a declaration ID: either the
    /// registry supplies a typed runtime/impl target or the call is explicit
    /// unsupported and stops at the HIR boundary.
    pub(super) fn registered_symbol_target(&self, symbol: &str) -> CallTarget {
        if let Some(entry) = self.fn_registry.get(symbol) {
            if let Some(family) = entry.builtin_family {
                return CallTarget::Runtime(family);
            }
            if entry.linkage.is_some() {
                return CallTarget::Builtin {
                    endpoint: symbol.to_string(),
                };
            }
        }
        if let Some(declaration) = self.impl_method_declaration_ids.get(symbol) {
            return CallTarget::ImplMethod(*declaration);
        }
        CallTarget::Unsupported {
            reason: format!("synthetic call `{symbol}` has no checker-owned target"),
        }
    }

    /// Resolve a checked overloaded builtin over already-lowered arguments.
    /// Direct calls and compiler-generated callable adapters share this path.
    pub(super) fn lower_builtin_overload(
        &mut self,
        endpoint: &str,
        name: &str,
        args: Vec<HirExpr>,
        span: &Span,
    ) -> (HirExprKind, ResolvedTy) {
        let arg_tys = args.iter().map(|arg| arg.ty.clone()).collect::<Vec<_>>();
        let explicit_display = stdlib_catalog::is_display_builtin(endpoint)
            && arg_tys.len() == 1
            && self.display_facts.has_explicit_display_impl(&arg_tys[0]);
        if explicit_display {
            self.try_lower_generic_display_builtin(endpoint, args, span)
                .expect("explicit Display implementation has one argument")
        } else if let Some(entry) = stdlib_catalog::resolve_overload(endpoint, &arg_tys) {
            let result_ty = entry.return_ty.to_resolved();
            let callee = self.lower_stdlib_callee(entry.name, span.clone());
            (
                HirExprKind::Call {
                    target: self.registered_symbol_target(entry.name),
                    callee: Box::new(callee),
                    args,
                    evaluation_order: Vec::new(),
                },
                result_ty,
            )
        } else {
            match self.try_lower_generic_display_builtin(endpoint, args, span) {
                Ok(lowered) => lowered,
                Err(args) => {
                    let arg_ty = arg_tys.first().cloned().unwrap_or(ResolvedTy::Unit);
                    self.diagnostics.push(HirDiagnostic::new(
                            HirDiagnosticKind::UnresolvedBuiltinOverload {
                                name: name.to_string(),
                                arg_ty,
                            },
                            span.clone(),
                            "builtin call has no registered monomorphic overload for this argument type",
                        ));
                    let callee = self.unresolved_builtin_callee(name, span.clone());
                    (
                        HirExprKind::Call {
                            target: CallTarget::Unsupported {
                                reason: format!(
                                    "builtin overload `{name}` was rejected by the checker"
                                ),
                            },
                            callee: Box::new(callee),
                            args,
                            evaluation_order: Vec::new(),
                        },
                        ResolvedTy::Unit,
                    )
                }
            }
        }
    }

    /// Lower the checker-selected generic math operation for either call syntax.
    pub(super) fn lower_generic_math_intrinsic(
        &mut self,
        op: hew_types::MathGenericOp,
        args: &[CallArg],
        span: &Span,
        name: &str,
    ) -> (HirExprKind, ResolvedTy) {
        let key = self.mk_key(span);
        let LoweredCallArgs {
            args: lowered_args,
            evaluation_order,
        } = self.lower_call_args(args, span);
        let checked_ret_ty = self
            .checked_expr_type(&key)
            .map(|ty| ty.materialize_literal_defaults())
            .and_then(|ty| ResolvedTy::from_ty(&ty).ok());
        let dispatch_ty = checked_ret_ty
            .as_ref()
            .filter(|ty| stdlib_catalog::generic_math_intrinsic_callee(op, ty).is_some())
            .cloned()
            .or_else(|| lowered_args.first().map(|arg| arg.ty.clone()));
        let Some(dispatch_ty) = dispatch_ty else {
            self.diagnostics.push(HirDiagnostic::new(
                HirDiagnosticKind::CheckerBoundaryViolation {
                    name: format!("math.{name}"),
                    reason: "generic math intrinsic had no lowered arguments".to_string(),
                },
                span.clone(),
                "generic math intrinsic dispatch requires at least one checked argument",
            ));
            return (
                HirExprKind::Unsupported(format!(
                    "generic math intrinsic `math.{name}` has no dispatch type"
                )),
                ResolvedTy::Unit,
            );
        };
        let Some((symbol, ret_ty)) =
            stdlib_catalog::generic_math_intrinsic_callee(op, &dispatch_ty)
        else {
            self.diagnostics.push(HirDiagnostic::new(
                HirDiagnosticKind::CheckerBoundaryViolation {
                    name: format!("math.{name}"),
                    reason: format!("no generic math intrinsic for operand type `{dispatch_ty}`"),
                },
                span.clone(),
                "current math intrinsic dispatch supports i64 and f64 operands",
            ));
            return (
                HirExprKind::Unsupported(format!(
                    "generic math intrinsic `math.{name}` unsupported for `{dispatch_ty}`"
                )),
                ResolvedTy::Unit,
            );
        };
        let resolved_ref = self
            .fn_registry
            .get(symbol)
            .map_or(ResolvedRef::Unresolved, |entry| {
                entry
                    .builtin_family
                    .map_or(ResolvedRef::Item(entry.id), ResolvedRef::Builtin)
            });
        let callee_ty = ResolvedTy::Function {
            capabilities: hew_types::CallableCapabilities::FUNCTION_ITEM,
            params: Vec::new(),
            ret: Box::new(ret_ty.clone()),
        };
        let callee = HirExpr {
            node: self.ids.node(),
            site: self.ids.site(),
            ty: callee_ty,
            intent: IntentKind::Read,
            kind: HirExprKind::BindingRef {
                name: symbol.to_string(),
                resolved: resolved_ref,
            },
            span: span.clone(),
        };
        (
            HirExprKind::Call {
                target: self.registered_symbol_target(symbol),
                callee: Box::new(callee),
                args: lowered_args,
                evaluation_order,
            },
            ret_ty,
        )
    }

    /// Lower a call the checker selected as `assert`. A comparison condition
    /// reports both operands.
    pub(super) fn lower_assert_call(
        &mut self,
        args: &[CallArg],
        span: &Span,
    ) -> Option<(HirExprKind, ResolvedTy)> {
        let CallTarget::Builtin { endpoint } = self.ordinary_call_target(span)? else {
            return None;
        };
        if endpoint != hew_types::stdlib_catalog_identity::ASSERT {
            return None;
        }
        let comparison = match args.first().map(|arg| &arg.expr().0) {
            Some(Expr::Binary { first, steps }) => steps.last().and_then(|last| {
                matches!(
                    last.op,
                    BinaryOp::Equal
                        | BinaryOp::NotEqual
                        | BinaryOp::Less
                        | BinaryOp::LessEqual
                        | BinaryOp::Greater
                        | BinaryOp::GreaterEqual
                )
                .then(|| {
                    (
                        [
                            BinaryOperand::last_left(first, steps),
                            BinaryOperand::Expr(&last.right),
                        ],
                        last.op,
                    )
                })
            }),
            _ => None,
        };
        Some(self.lower_assertion(args, comparison, span))
    }

    /// Lower a call expression. An early-complete call returns its finished
    /// expression; every other shape returns its kind and type for the
    /// caller to finish. Kept out of `lower_expr_inner` so its locals do not
    /// enlarge that recursive frame.
    #[inline(never)]
    #[allow(
        clippy::too_many_lines,
        reason = "call lowering selects one of many checked call shapes"
    )]
    pub(super) fn lower_call_expr(
        &mut self,
        function: &Spanned<Expr>,
        args: &[CallArg],
        span: Span,
        site: SiteId,
        intent: IntentKind,
    ) -> Result<(HirExprKind, ResolvedTy), Box<HirExpr>> {
        if let Expr::FieldAccess { object, field } = &function.0 {
            let key = self.mk_key(&span);
            if self.method_call_rewrites.get(&key).is_some_and(|rewrite| {
                matches!(rewrite, MethodCallRewrite::RewriteToFunction { .. })
            }) {
                return Ok(self.lower_method_call(object, field.0.name.as_str(), args, span, site));
            }
        }

        let lowered = {
            let rewrite_key = self.mk_key(&span);
            if let Some(MethodCallRewrite::GenericMathIntrinsic { op }) =
                self.method_call_rewrites.get(&rewrite_key).cloned()
            {
                return Ok(self.lower_generic_math_intrinsic(op, args, &span, "intrinsic"));
            }
            // `handle(msg)` on a lambda actor is a completion call, not a
            // callable-value invocation: the checker records it as an ask.
            if let Some(ActorMethodKind::Ask {
                method,
                reply_ty,
                policy,
            }) = self
                .actor_method_dispatch
                .get(&rewrite_key)
                .filter(|dispatch| {
                    matches!(dispatch, ActorMethodKind::Ask { method, .. }
                            if self.is_lambda_actor_method(*method))
                })
                .cloned()
            {
                let (kind, ty) =
                    self.lower_lambda_actor_call(function, args, method, &reply_ty, policy, &span);
                return Err(Box::new(HirExpr {
                    node: self.ids.node(),
                    site,
                    ty,
                    intent,
                    kind,
                    span,
                }));
            }
            // `mailbox(handle, ..)(msg)` submits one way: the checker
            // records the same lambda dispatch as a `Message`.
            if let Some(ActorMethodKind::Message { method, policy }) = self
                .actor_method_dispatch
                .get(&rewrite_key)
                .filter(|dispatch| {
                    matches!(dispatch, ActorMethodKind::Message { method, .. }
                            if self.is_lambda_actor_method(*method))
                })
                .cloned()
            {
                let (kind, ty) =
                    self.lower_lambda_actor_submission(function, args, method, policy, &span);
                return Err(Box::new(HirExpr {
                    node: self.ids.node(),
                    site,
                    ty,
                    intent,
                    kind,
                    span,
                }));
            }
            if let Some(MethodCallRewrite::Codec { codec, value_ty }) =
                self.method_call_rewrites.get(&rewrite_key).cloned()
            {
                let checked_ty = self
                    .checked_expr_type(&rewrite_key)
                    .and_then(|ty| ResolvedTy::from_ty(&ty).ok());
                let (kind, ty) = self.lower_codec(args, codec, value_ty, checked_ty, span.clone());
                return Err(Box::new(HirExpr {
                    node: self.ids.node(),
                    site,
                    ty,
                    intent,
                    kind,
                    span,
                }));
            }
            if let Some(MethodCallRewrite::RcIntrinsic {
                op: RcIntrinsicOp::New,
                payload_ty,
            }) = self.method_call_rewrites.get(&rewrite_key).cloned()
            {
                let result_ty = self.checked_resolved_type(&rewrite_key).map_or_else(
                    || ResolvedTy::Named {
                        args: vec![payload_ty.clone()],
                        head: hew_types::TypeHead::Builtin(BuiltinType::Rc),
                        is_opaque: false,
                    },
                    Cow::into_owned,
                );
                let value = args
                    .first()
                    .map(|arg| Box::new(self.lower_expr(arg.expr(), IntentKind::Consume)));
                return Err(Box::new(HirExpr {
                    node: self.ids.node(),
                    site,
                    ty: result_ty.clone(),
                    intent,
                    kind: HirExprKind::RcIntrinsic {
                        op: RcIntrinsicOp::New,
                        payload_ty,
                        receiver: None,
                        value,
                        result_ty,
                    },
                    span,
                }));
            }
            if let Some((kind, ty)) = self.lower_assert_call(args, &span) {
                return Err(Box::new(HirExpr {
                    node: self.ids.node(),
                    site,
                    ty,
                    intent,
                    kind,
                    span,
                }));
            }
            let direct_extern_symbol = match &function.0 {
                Expr::Ident(name)
                    if self.extern_fn_names.contains(name.name.as_str())
                        && !matches!(
                            self.ordinary_call_target(&span),
                            Some(CallTarget::User(_))
                        ) =>
                {
                    Some(name.name.as_str())
                }
                _ => None,
            };
            let LoweredCallArgs {
                mut args,
                evaluation_order,
            } = self.lower_call_args_for_callee(args, &span, direct_extern_symbol);
            if matches!(
                self.method_call_rewrites.get(&rewrite_key),
                Some(MethodCallRewrite::VecFrom)
            ) {
                if args.len() == 1 {
                    return Err(Box::new(self.subsumed_value(
                        site,
                        &span,
                        intent,
                        args.remove(0),
                    )));
                }
                self.diagnostics.push(HirDiagnostic::new(
                    HirDiagnosticKind::CheckerBoundaryViolation {
                        name: "Vec.from".to_string(),
                        reason: format!(
                            "checker selected Vec.from rewrite with {} argument(s)",
                            args.len()
                        ),
                    },
                    span.clone(),
                    "Vec.from lowering requires exactly one checked source value",
                ));
                return Err(Box::new(
                    self.unsupported_expr(span, "Vec.from has invalid arity"),
                ));
            }
            // Hew array literals already lower to the owned `Vec<T>`
            // construction sequence. `Vec::from([..])` is therefore an
            // identity at HIR: preserve that one canonical construction
            // path rather than fabricating a second Vec-from-array ABI.
            // The checker accepts only the array/Vec source forms, so any
            // other source form is a clean checker diagnostic before this
            // lowering boundary.
            if let Expr::ContextVariant(context) = &function.0 {
                let checker_ctor_ty = self.checker_expr_ty_if_present(&span);
                let contextual_name = match &checker_ctor_ty {
                    Some(ResolvedTy::Named { head, .. }) => {
                        let name = head.registry_key();
                        format!("{name}::{}", context.name)
                    }
                    _ => context.name.to_string(),
                };
                let variant_kind_for_call = self
                    .lookup_variant_ctor(&contextual_name, checker_ctor_ty.as_ref())
                    .map(|(_, _, kind)| kind.clone());
                if let Some(HirVariantKind::Tuple(_)) = &variant_kind_for_call {
                    let taken = std::mem::take(&mut args);
                    self.lower_variant_ctor_tuple_call(&contextual_name, taken, &span)
                } else {
                    if let Some(kind) = &variant_kind_for_call {
                        self.report_variant_ctor_call_shape_mismatch(&contextual_name, kind, &span);
                    } else {
                        self.diagnostics.push(HirDiagnostic::new(
                                HirDiagnosticKind::CheckerBoundaryViolation {
                                    name: contextual_name.clone(),
                                    reason: "missing contextual variant constructor".to_string(),
                                },
                                span.clone(),
                                "checker admitted a contextual variant call without an exact constructor",
                            ));
                    }
                    (
                            HirExprKind::Unsupported(format!(
                                "contextual variant call `{contextual_name}` is not a tuple constructor"
                            )),
                            ResolvedTy::Unit,
                        )
                }
            } else {
                let overload_endpoint = if let Expr::Ident(_) = &function.0 {
                    self.ordinary_call_target(&span).and_then(|target| {
                        if let CallTarget::Builtin { endpoint } = target {
                            stdlib_catalog::is_overloaded_builtin(&endpoint).then_some(endpoint)
                        } else {
                            None
                        }
                    })
                } else {
                    None
                };
                // Variant constructor calls appear either as `Shape::Line(5)` /
                // bare `Line(5)` (`Expr::Ident`) or as a generic-suffixed
                // static constructor `Option.Some<i64>(5)` (`Expr::FieldAccess`
                // on a non-value, non-module owner without an ordinary call target).
                let ctor_name: Option<std::borrow::Cow<'_, str>> = match &function.0 {
                    Expr::Ident(name) => Some(std::borrow::Cow::Borrowed(name.name.as_str())),
                    Expr::FieldAccess { object, field }
                        if matches!(object.0, Expr::Ident(_))
                            && self.ordinary_call_target(&span).is_none()
                            && !matches!(
                                self.resolutions.get(&self.mk_key(&object.1)),
                                Some(
                                    Resolution::Local(_)
                                        | Resolution::Field(_, _)
                                        | Resolution::Module(_)
                                )
                            )
                            && self.checked_ty(&object.1).is_none() =>
                    {
                        let owner = match self.resolutions.get(&self.mk_key(&object.1)) {
                            Some(Resolution::Builtin(builtin)) => {
                                std::borrow::Cow::Borrowed(builtin.canonical_name())
                            }
                            Some(Resolution::Nominal(id)) => self.defs.display(id.declaration()),
                            _ => std::borrow::Cow::Borrowed(match &object.0 {
                                Expr::Ident(ident) => ident.name.as_str(),
                                _ => unreachable!("guarded by Expr::Ident match"),
                            }),
                        };
                        Some(std::borrow::Cow::Owned(format!("{owner}::{}", field.0)))
                    }
                    _ => None,
                };
                if let Some(ctor_name) = ctor_name {
                    // Intercept payload-bearing variant constructors written
                    // as calls (`Shape::Line(5)`, bare `Line(5)`). The bare
                    // identifier path produces `MachineVariantCtor { payload:
                    // None }`; the call form must capture the args into
                    // `payload: Some(...)`. Mismatched ctor shape (calling a
                    // unit variant with args, or calling a struct variant
                    // positionally) emits a structured diagnostic and falls
                    // through to the regular-call path so checker-stream
                    // coverage is preserved.
                    let checker_ctor_ty = self.checker_expr_ty_if_present(&span);
                    let variant_kind_for_call = self
                        .lookup_variant_ctor(ctor_name.as_ref(), checker_ctor_ty.as_ref())
                        .map(|(_, _, kind)| kind.clone());
                    if let Some(HirVariantKind::Tuple(_)) = &variant_kind_for_call {
                        let taken = std::mem::take(&mut args);
                        self.lower_variant_ctor_tuple_call(ctor_name.as_ref(), taken, &span)
                    } else if let Some(kind) = &variant_kind_for_call {
                        self.report_variant_ctor_call_shape_mismatch(
                            ctor_name.as_ref(),
                            kind,
                            &span,
                        );
                        // Fall through to regular-call to keep checker-stream
                        // coverage for the malformed source.
                        self.lower_regular_call(
                            function,
                            LoweredCallArgs {
                                args,
                                evaluation_order,
                            },
                            &span,
                            site,
                        )
                    } else if let Some(endpoint) = overload_endpoint {
                        self.lower_builtin_overload(&endpoint, ctor_name.as_ref(), args, &span)
                    } else {
                        self.lower_regular_call(
                            function,
                            LoweredCallArgs {
                                args,
                                evaluation_order,
                            },
                            &span,
                            site,
                        )
                    }
                } else {
                    self.lower_regular_call(
                        function,
                        LoweredCallArgs {
                            args,
                            evaluation_order,
                        },
                        &span,
                        site,
                    )
                }
            }
        };
        Ok(lowered)
    }
}

/// Call arguments in parameter order, with the order the source evaluates
/// them: the index into `args` of each argument as written, empty when the
/// two orders agree.
pub(super) struct LoweredCallArgs {
    pub(super) args: Vec<HirExpr>,
    pub(super) evaluation_order: Vec<usize>,
}

impl LoweredCallArgs {
    /// The evaluation order once a receiver evaluated first is prepended to
    /// `args`.
    pub(super) fn order_after_receiver(&self) -> Vec<usize> {
        if self.evaluation_order.is_empty() {
            return Vec::new();
        }
        std::iter::once(0)
            .chain(self.evaluation_order.iter().map(|slot| slot + 1))
            .collect()
    }
}
