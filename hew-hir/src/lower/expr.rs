//! Expression lowering.

use super::*;

impl LowerCtx<'_> {
    pub(super) fn lower_expr(&mut self, expr: &Spanned<Expr>, intent: IntentKind) -> HirExpr {
        let lowered =
            hew_parser::stack::ensure_sufficient_stack(|| self.lower_expr_inner(expr, intent));
        self.finish_lowered_expr(lowered, &expr.1, intent)
    }

    /// Convert a value at its use before wrapping a failing return's success payload.
    pub(super) fn finish_lowered_expr(
        &mut self,
        lowered: HirExpr,
        span: &Span,
        intent: IntentKind,
    ) -> HirExpr {
        let lowered = self.stop_at_divergence(lowered);
        if lowered.ty == ResolvedTy::Never {
            return lowered;
        }
        let value = self.coerce_expr_value(lowered, span, intent);
        if self.tail_ok_coercions.contains(&self.mk_key(span)) {
            self.wrap_tail_ok(value, span)
        } else {
            value
        }
    }

    /// Explicit reads and compound targets use the same checked slot loan.
    pub(super) fn index_read_kind(
        &self,
        container: HirExpr,
        index: HirExpr,
        span: &Span,
    ) -> HirExprKind {
        let container = Box::new(container);
        let index = Box::new(index);
        if self
            .borrowed_element_index_reads
            .contains(&self.mk_key(span))
        {
            HirExprKind::BorrowedIndex { container, index }
        } else {
            HirExprKind::Index { container, index }
        }
    }

    fn coerce_expr_value(
        &mut self,
        mut lowered: HirExpr,
        span: &Span,
        intent: IntentKind,
    ) -> HirExpr {
        let normalized_ty = self.restore_type_declaration_facts(lowered.ty.clone());
        lowered.ty = normalized_ty;

        if matches!(lowered.ty, ResolvedTy::GenericCallable { .. }) {
            if let Some(arguments) = self
                .callable_value_specializations
                .get(&self.mk_key(span))
                .map(|arguments| self.bind_default_types(arguments))
            {
                if let Some(ty) = lowered.ty.instantiate_callable(&arguments) {
                    return HirExpr {
                        node: self.ids.node(),
                        site: self.ids.site(),
                        ty,
                        intent,
                        span: span.clone(),
                        kind: HirExprKind::CallableSpecialize {
                            source: Box::new(lowered),
                            type_args: arguments,
                        },
                    };
                }
            }
        }

        if let Some(target) = self.numeric_operand_coercions.get(&self.mk_key(span)) {
            if let Ok(to_ty) = ResolvedTy::from_ty(target) {
                if lowered.ty != to_ty {
                    // A numeric conversion reads its operand.
                    lowered.intent = IntentKind::Read;
                    return HirExpr {
                        node: self.ids.node(),
                        site: self.ids.site(),
                        ty: to_ty.clone(),
                        intent,
                        span: span.clone(),
                        kind: HirExprKind::NumericCast {
                            from_ty: lowered.ty.clone(),
                            to_ty,
                            value: Box::new(lowered),
                        },
                    };
                }
            }
        }
        lowered
    }

    /// The method call a checked `Trait.method(value, ...)` makes.
    fn trait_qualified_method_call(&self, expr: &Spanned<Expr>) -> Option<Spanned<Expr>> {
        if !self.trait_qualified_calls.contains(&self.mk_key(&expr.1)) {
            return None;
        }
        let call = hew_types::trait_qualified_method_call(&expr.0)?;
        Some((call, expr.1.clone()))
    }

    pub(super) fn subsumed_value(
        &mut self,
        site: SiteId,
        span: &Span,
        intent: IntentKind,
        source: HirExpr,
    ) -> HirExpr {
        let ty = source.ty.clone();
        HirExpr {
            node: self.ids.node(),
            site,
            ty,
            intent,
            kind: HirExprKind::SubsumedValue {
                source: Box::new(source),
            },
            span: span.clone(),
        }
    }

    #[allow(
        clippy::too_many_lines,
        clippy::single_match_else,
        reason = "single large match on expr variants; splitting would hurt readability"
    )]
    pub(super) fn lower_expr_inner(&mut self, expr: &Spanned<Expr>, intent: IntentKind) -> HirExpr {
        let span = expr.1.clone();
        let method_call = self.trait_qualified_method_call(expr);
        let expr = method_call.as_ref().unwrap_or(expr);
        if let Some(input) = self.fork_input(&span, intent) {
            return input;
        }
        if let Some(operand) = self.hoisted_place_operand(&span) {
            return operand;
        }
        if let Some(plan) = self
            .variant_constructor_plans
            .get(&self.mk_key(&span))
            .cloned()
        {
            return self.lower_planned_variant_constructor(expr, intent, plan);
        }
        // `self.count` inside an actor body names the state binding `count`.
        // The checker resolved the projection to that binding and published the
        // span, so rewrite the receiver spelling to the bare name and lower it
        // through the identifier shell: both spellings then produce one binding
        // reference, and MIR sees one place.
        if let Expr::FieldAccess { field, .. } = &expr.0 {
            if self.actor_self_state_fields.contains(&self.mk_key(&span)) {
                let bare = Expr::Ident(field.0);
                return self.lower_expr_inner(&(bare, span), intent);
            }
        }
        if let Expr::FieldAccess { object, field } = &expr.0 {
            // `Shape<i64>.Empty`: the checked type already carries the written
            // arguments, so the member lowers as it does for a bare type name.
            if let Expr::GenericApplySuffix { target, .. } = &object.0 {
                let bare = Expr::FieldAccess {
                    object: target.clone(),
                    field: field.clone(),
                };
                return self.lower_expr_inner(&(bare, span), intent);
            }
            if let Expr::Ident(owner) = &object.0 {
                let qualified = format!("{owner}::{field}", field = field.0);
                if let Some(ty) = self.checker_expr_ty_if_present(&span) {
                    if let Some((machine_name, state_idx, HirVariantKind::Unit)) =
                        self.lookup_variant_ctor(&qualified, Some(&ty))
                    {
                        let site = self.source_site(&span);
                        let result_ty = self.restore_type_declaration_facts(ty);
                        let kind = HirExprKind::MachineVariantCtor {
                            machine_name,
                            state_idx,
                            payload: None,
                        };
                        return self.finish_inner_expr(kind, result_ty, site, intent, span);
                    }
                }
            }
        }
        if let Expr::MethodCall {
            receiver,
            method,
            args,
        } = &expr.0
        {
            if matches!(
                self.method_call_rewrites.get(&self.mk_key(&span)),
                Some(MethodCallRewrite::VecFrom)
            ) {
                if let [arg] = args.as_slice() {
                    let site = self.source_site(&span);
                    let lowered = self.lower_expr(arg.expr(), IntentKind::Consume);
                    return self.subsumed_value(site, &span, intent, lowered);
                }
            }
            if let Expr::Ident(owner) = &receiver.0 {
                let qualified = format!("{owner}::{method}", method = method.0);
                let checker_ty = self.checker_expr_ty_if_present(&span);
                if !self
                    .method_call_receiver_kinds
                    .contains_key(&self.mk_key(&span))
                    && matches!(
                        self.lookup_variant_ctor(&qualified, checker_ty.as_ref()),
                        Some((_, _, HirVariantKind::Tuple(_)))
                    )
                {
                    let site = self.source_site(&span);
                    let LoweredCallArgs { args, .. } =
                        self.lower_call_args_for_callee(args, &span, None);
                    let (kind, ty) = self.lower_variant_ctor_tuple_call(&qualified, args, &span);
                    return self.finish_inner_expr(kind, ty, site, intent, span);
                }
            }
        }
        if let Expr::ContextVariant(context) = &expr.0 {
            if context.record.is_none() {
                let site = self.source_site(&span);
                let checker_ty = self
                    .checker_expr_ty_if_present(&span)
                    .map(|ty| self.restore_type_declaration_facts(ty));
                let owner = checker_ty.as_ref().and_then(|ty| match ty {
                    ResolvedTy::Named { head, .. } => Some(head.registry_key()),
                    _ => None,
                });
                let contextual_name = owner.map_or_else(
                    || context.name.to_string(),
                    |owner| format!("{owner}::{}", context.name),
                );
                if let Some((machine_name, state_idx, HirVariantKind::Unit)) =
                    self.lookup_variant_ctor(&contextual_name, checker_ty.as_ref())
                {
                    if let Some(result_ty) = checker_ty {
                        let kind = HirExprKind::MachineVariantCtor {
                            machine_name,
                            state_idx,
                            payload: None,
                        };
                        return self.finish_inner_expr(kind, result_ty, site, intent, span);
                    }
                }
                let (kind, ty) = self.lower_identifier(&contextual_name, span.clone(), site);
                return self.finish_inner_expr(kind, ty, site, intent, span);
            }
        }
        if let Expr::GenericApplySuffix { target, .. } = &expr.0 {
            if let Expr::Ident(name) = &target.0 {
                if let Some(Resolution::Def(declaration)) =
                    self.resolutions.get(&self.mk_key(&target.1)).copied()
                {
                    if matches!(
                        self.defs.kind(declaration),
                        hew_types::DeclarationKind::Function
                            | hew_types::DeclarationKind::ExternFunction
                    ) {
                        let site = self.source_site(&span);
                        let (kind, ty) = if let Some(value) =
                            self.lower_source_function_value(declaration, &span, site)
                        {
                            // The selected declaration belongs to the inner
                            // identifier, while instantiation facts belong to
                            // the full `id<T>` expression.
                            value
                        } else {
                            self.diagnostics.push(HirDiagnostic::new(
                                HirDiagnosticKind::CheckerBoundaryViolation {
                                    name: name.to_string(),
                                    reason: format!(
                                        "generic function declaration {declaration:?} has no exact HIR entry"
                                    ),
                                },
                                span.clone(),
                                "checker-selected generic function has no lowered item",
                            ));
                            (
                                HirExprKind::Unsupported("unbound checked generic function".into()),
                                ResolvedTy::Unit,
                            )
                        };
                        return HirExpr {
                            node: self.ids.node(),
                            site,
                            ty,
                            intent,
                            kind,
                            span,
                        };
                    }
                }
            }
            return self.lower_expr(&(target.0.clone(), span), intent);
        }
        // Allocated first so side tables can key on it before the node exists.
        let site = self.source_site(&span);
        if let Some(operations) = self
            .checked_indexed_place_operations
            .get(&self.mk_key(&span))
        {
            self.indexed_place_operations.insert(site, *operations);
        }
        if matches!(
            expr.0,
            Expr::Ident(_) | Expr::FieldAccess { .. } | Expr::GenericApplySuffix { .. }
        ) && self.actor_delivery_calls.contains_key(&self.mk_key(&span))
        {
            if let Some((kind, ty)) = self.lower_intrinsic_function_value(&span) {
                return HirExpr {
                    node: self.ids.node(),
                    site,
                    ty,
                    intent,
                    kind,
                    span,
                };
            }
        }
        if let Some(operation) = self.actor_delivery_calls.get(&self.mk_key(&span)).cloned() {
            use hew_types::actor_delivery::ActorDeliveryCall;
            let (receiver, args) = match (&operation, &expr.0) {
                (
                    ActorDeliveryCall::Intercept(operation),
                    Expr::MethodCall { receiver, args, .. },
                ) => (
                    self.lower_expr(
                        receiver,
                        if operation.consumes() {
                            IntentKind::Consume
                        } else {
                            IntentKind::Read
                        },
                    ),
                    if matches!(
                        operation,
                        hew_types::actor_delivery::InterceptorOperation::Meta(_)
                    ) {
                        Vec::new()
                    } else {
                        args.iter()
                            .map(|arg| self.lower_expr(arg.expr(), IntentKind::Read))
                            .collect()
                    },
                ),
                (ActorDeliveryCall::MailboxLimits, Expr::Call { args, .. }) if args.len() == 3 => (
                    self.lower_expr(args[0].expr(), IntentKind::Read),
                    args[1..]
                        .iter()
                        .map(|arg| self.lower_expr(arg.expr(), IntentKind::Read))
                        .collect(),
                ),
                (
                    ActorDeliveryCall::Stop
                    | ActorDeliveryCall::Terminate
                    | ActorDeliveryCall::AwaitStopped
                    | ActorDeliveryCall::AwaitRestarted,
                    Expr::Call { args, .. },
                ) if args.len() == 1 => (
                    self.lower_expr(args[0].expr(), IntentKind::Read),
                    Vec::new(),
                ),
                (ActorDeliveryCall::TimerView { after, overdue, .. }, Expr::Call { args, .. }) => {
                    // Preserve the written timing order; the operation carries
                    // the positions that determine the view's canonical fields.
                    let timing = args
                        .iter()
                        .enumerate()
                        .filter(|(index, _)| *index == *after || Some(*index) == *overdue)
                        .map(|(_, arg)| self.lower_expr(arg.expr(), IntentKind::Read))
                        .collect();
                    (self.lower_expr(args[0].expr(), IntentKind::Read), timing)
                }
                // `view(actor)` derives its admission from the destination's
                // declaration; `view(actor, on_full: ..)` overrides it. The
                // checker resolved both to one policy, so only the target
                // survives into HIR.
                (ActorDeliveryCall::Policy { .. }, Expr::Call { args, .. })
                    if matches!(args.len(), 1 | 2) =>
                {
                    (
                        self.lower_expr(args[0].expr(), IntentKind::Read),
                        Vec::new(),
                    )
                }
                (
                    ActorDeliveryCall::Readdress { .. } | ActorDeliveryCall::Resume { .. },
                    Expr::MethodCall { receiver, args, .. },
                ) => (
                    self.lower_expr(receiver, IntentKind::Consume),
                    args.iter()
                        .map(|arg| self.lower_expr(arg.expr(), IntentKind::Read))
                        .collect(),
                ),
                (ActorDeliveryCall::Submit { .. }, Expr::MethodCall { receiver, args, .. })
                    if args.is_empty() =>
                {
                    (self.lower_expr(receiver, IntentKind::Consume), Vec::new())
                }
                _ => {
                    return self.unsupported_expr(
                        span,
                        "actor delivery operation disagrees with its checked source",
                    )
                }
            };
            let Some(ty) = self.checker_expr_ty_if_present(&span) else {
                return self.unsupported_expr(span, "actor delivery operation has no checked type");
            };

            // `.to(actor)` readdresses AND resubmits in one call: the
            // readdressed description is an internal temporary that never
            // reaches a binding, so it is built and submitted here.
            if let ActorDeliveryCall::Readdress {
                policy, admission, ..
            } = operation
            {
                let Some(message_ty) = Self::submitted_message_ty(&ty) else {
                    return self.unsupported_expr(
                        span,
                        "readdressed submission has no checked message type",
                    );
                };
                let readdressed = HirExpr {
                    node: self.ids.node(),
                    site,
                    ty: message_ty,
                    intent: IntentKind::Consume,
                    kind: HirExprKind::ActorDelivery {
                        receiver: Box::new(receiver),
                        args,
                        operation,
                    },
                    span: span.clone(),
                };
                return HirExpr {
                    node: self.ids.node(),
                    site: self.ids.site(),
                    ty,
                    intent,
                    kind: HirExprKind::ActorDelivery {
                        receiver: Box::new(readdressed),
                        args: Vec::new(),
                        operation: ActorDeliveryCall::Submit { policy, admission },
                    },
                    span,
                };
            }
            return HirExpr {
                node: self.ids.node(),
                site,
                ty,
                intent,
                kind: HirExprKind::ActorDelivery {
                    receiver: Box::new(receiver),
                    args,
                    operation,
                },
                span,
            };
        }
        let (kind, ty) = match &expr.0 {
            Expr::MacroCall(_) | Expr::MacroInvocation { .. } => {
                match self.compile_time_values.get(&self.mk_key(&span)).cloned() {
                    Some(value) => {
                        if let Some(ty) = self.checker_expr_ty(&span, "compile-time input") {
                            return self.lower_constant_value(&value, &ty, &span, intent);
                        }
                        (
                            HirExprKind::Unsupported("untyped compile-time input".into()),
                            ResolvedTy::Unit,
                        )
                    }
                    None => {
                        self.missing_checked_fact(
                            span.clone(),
                            "macro invocation has no checked constant",
                            "checker-boundary",
                        );
                        (
                            HirExprKind::Unsupported("unchecked macro invocation".into()),
                            ResolvedTy::Unit,
                        )
                    }
                }
            }
            Expr::Literal(lit) => {
                let (kind, default_ty) = Self::lower_literal(lit);
                // The checker may have typed an integer literal narrower than
                // the `i64` default (`pid == 0` with an `i32` pid). A literal
                // it did not type keeps the default.
                let ty = {
                    let checker_key = self.mk_key(&span);
                    if let Some(checker_ty) = self.checked_expr_type(&checker_key) {
                        ResolvedTy::from_ty(&checker_ty).unwrap_or(default_ty)
                    } else {
                        default_ty
                    }
                };
                (kind, ty)
            }
            Expr::RegexLiteral(pattern) => {
                let Some(resolved_ty) = self.checker_expr_ty(&span, "regex literal") else {
                    return self.unsupported_expr(span, "unchecked regex literal");
                };
                // No named captures from a standalone literal — captures are
                // resolved per-arm in the match-arm context. Pass an empty
                // capture list; the table deduplicates by pattern only.
                let literal_id = self.alloc_regex_literal(pattern);
                (
                    HirExprKind::RegexLiteralRef {
                        literal_id,
                        pattern: pattern.clone(),
                        captures: Vec::new(),
                    },
                    resolved_ty,
                )
            }
            Expr::Ident(name)
                if name.name.as_str() == "self"
                    && !matches!(
                        self.resolutions.get(&self.mk_key(&span)),
                        Some(Resolution::Local(_))
                    ) =>
            {
                // Bare `self` in an actor: the actor's own handle, typed only
                // by the checker. A method's `self` is a real binding and is
                // resolved by `lookup` before this.
                let checker_key = self.mk_key(&span);
                match self.checked_expr_type(&checker_key).map(Cow::into_owned) {
                    Some(ty) => match ResolvedTy::from_ty(&ty) {
                        Ok(
                            resolved @ ResolvedTy::Named {
                                head: hew_types::TypeHead::Actor(_),
                                ..
                            },
                        ) => (HirExprKind::ActorSelf, resolved),
                        // Never fabricate a self-handle.
                        Ok(other) => {
                            self.diagnostics.push(HirDiagnostic::new(
                                HirDiagnosticKind::CheckerBoundaryViolation {
                                    name: "self".to_string(),
                                    reason: format!(
                                        "expected the actor's own handle type recorded by \
                                         the checker, got `{}`",
                                        other.user_facing()
                                    ),
                                },
                                span.clone(),
                                "`self` is the actor self-handle; its checker type must be \
                                 `Self`, the actor's own type",
                            ));
                            return self
                                .unsupported_expr(span, "`self` with a non-actor-handle type");
                        }
                        Err(err) => {
                            self.diagnostics.push(HirDiagnostic::new(
                                HirDiagnosticKind::CheckerBoundaryViolation {
                                    name: "self".to_string(),
                                    reason: err.to_string(),
                                },
                                span.clone(),
                                "`self` self-handle type failed the checker boundary conversion",
                            ));
                            return self.unsupported_expr(span, "`self` type boundary conversion");
                        }
                    },
                    // No recorded type means the checker did not synthesize a
                    // handle here; its diagnostic already fired. Fail closed
                    // without papering over it.
                    None => {
                        return self
                            .unsupported_expr(span, "`self` outside an actor receive handler");
                    }
                }
            }
            Expr::Ident(name) => self.lower_identifier(name.name.as_str(), span.clone(), site),
            Expr::ContextVariant(context) if context.record.is_none() => {
                unreachable!("unit context variants are lowered before site allocation")
            }
            Expr::GenericApplySuffix { .. } => {
                unreachable!("compatibility suffix expressions are lowered before site allocation")
            }
            Expr::QualifiedAssoc(path) => {
                let _ = render_type_expr(&path.base.0);
                self.missing_checked_fact(
                    span.clone(),
                    "qualified associated value has no selected declaration",
                    "qualified associated value",
                );
                (
                    HirExprKind::Unsupported("unsupported qualified associated value".into()),
                    ResolvedTy::Unit,
                )
            }
            Expr::Binary { first, steps } => {
                match self.lower_binary_chain(first, steps, site, intent, &span) {
                    Ok(lowered) => lowered,
                    Err(done) => return *done,
                }
            }
            Expr::Unary { op, operand } => self.lower_unary_expr(*op, operand, &span),
            Expr::Call { function, args, .. } => {
                match self.lower_call_expr(function, args, span.clone(), site, intent) {
                    Ok(lowered) => lowered,
                    Err(done) => return *done,
                }
            }
            Expr::Block(block) if block.stmts.is_empty() && block.trailing_expr.is_none() => {
                if self
                    .checker_expr_ty_if_present(&span)
                    .is_some_and(|ty| Self::is_hashmap_ty(&ty))
                {
                    self.lower_map_literal(&[], &span)
                } else {
                    let close = self.closing_brace_span(&span);
                    let block = self.lower_block_with_close(block, &ResolvedTy::Unit, close);
                    let ty = block.ty.clone();
                    (HirExprKind::Block(block), ty)
                }
            }
            Expr::Block(block) => {
                let close = self.block_close_span(&span, block);
                let block = self.lower_block_with_close(block, &ResolvedTy::Unit, close);
                let ty = block.ty.clone();
                (HirExprKind::Block(block), ty)
            }
            Expr::If {
                condition,
                then_block,
                else_block,
            } => {
                let condition = self.lower_expr(condition, IntentKind::Read);
                let then_expr = self.lower_expr(then_block, IntentKind::Read);
                let else_expr = else_block
                    .as_ref()
                    .map(|expr| Box::new(self.lower_expr(expr, IntentKind::Read)));
                let ty = if_branch_result_ty(&then_expr.ty, else_expr.as_ref().map(|e| &e.ty));
                let ty = self.callable_join_type(&span, ty);
                (
                    HirExprKind::If {
                        condition: Box::new(condition),
                        then_expr: Box::new(then_expr),
                        else_expr,
                    },
                    ty,
                )
            }
            Expr::StructInit { .. } | Expr::RecordInitSuffix { .. } | Expr::ContextVariant(_) => {
                let (fields, base) = match &expr.0 {
                    Expr::StructInit { fields, base, .. }
                    | Expr::RecordInitSuffix { fields, base, .. } => (fields, base),
                    Expr::ContextVariant(context) => {
                        let record = context
                            .record
                            .as_ref()
                            .expect("unit context variants are lowered before site allocation");
                        (&record.fields, &record.base)
                    }
                    _ => unreachable!("record initializer match arm"),
                };
                let constructor_name = match &expr.0 {
                    Expr::StructInit { path, .. } => path.to_string(),
                    Expr::RecordInitSuffix { .. } => self
                        .checker_expr_ty_if_present(&span)
                        .and_then(|ty| ty.head().map(|head| head.registry_key().to_string()))
                        .unwrap_or_default(),
                    Expr::ContextVariant(context) => self
                        .checker_expr_ty_if_present(&span)
                        .and_then(|ty| {
                            ty.head()
                                .map(|head| format!("{}::{}", head.registry_key(), context.name))
                        })
                        .unwrap_or_else(|| context.name.to_string()),
                    _ => unreachable!("record initializer match arm"),
                };
                let name = &constructor_name;
                // A coercion changes the published expression type, while the
                // initializer still constructs the checked concrete value.
                let checked_constructor = self
                    .dyn_trait_coercions
                    .get(&self.mk_key(&span))
                    .map(|coercion| {
                        let ty = &coercion.concrete_type;
                        if self.default_bindings.parameters.is_empty() {
                            Cow::Borrowed(ty)
                        } else {
                            Cow::Owned(
                                ty.substitute_type_params_parallel(&self.default_bindings.checker),
                            )
                        }
                    })
                    .or_else(|| self.checked_expr_type(&self.mk_key(&span)));
                let checker_ctor_ty = match checked_constructor.map(|ty| ResolvedTy::from_ty(&ty)) {
                    Some(Ok(ty)) => Some(ty),
                    missing_or_poisoned => {
                        self.diagnostics.push(HirDiagnostic::new(
                            HirDiagnosticKind::CheckerBoundaryViolation {
                                name: format!("initializer `{name}`"),
                                reason: format!("missing or poisoned checked constructor type: {missing_or_poisoned:?}"),
                            },
                            span.clone(),
                            "record or variant initializer has no valid checker type",
                        ));
                        None
                    }
                };
                let enum_struct_variant = if let Some((type_name, variant_idx, kind)) =
                    self.lookup_variant_ctor(name, checker_ctor_ty.as_ref())
                {
                    match kind {
                        HirVariantKind::Struct(_) => Some((type_name, variant_idx, kind.clone())),
                        // Unit / tuple variants written with struct-literal
                        // syntax are a shape mismatch; report and let the
                        // regular-record path handle the fallthrough so
                        // downstream diagnostics still surface.
                        HirVariantKind::Unit | HirVariantKind::Tuple(_) => {
                            self.diagnostics.push(HirDiagnostic::new(
                                HirDiagnosticKind::EnumVariantConstructorShapeMismatch {
                                    variant: name.clone(),
                                },
                                span.clone(),
                                "this variant has no named fields; use the matching call or identifier form",
                            ));
                            None
                        }
                    }
                } else {
                    None
                };
                if let Some((type_name, variant_idx, HirVariantKind::Struct(field_decls))) =
                    enum_struct_variant
                {
                    if base.is_some() {
                        self.diagnostics.push(HirDiagnostic::new(
                            HirDiagnosticKind::CheckerBoundaryViolation {
                                name: "enum variant constructor".to_string(),
                                reason: "record-only base update crossed the checker boundary"
                                    .to_string(),
                            },
                            span.clone(),
                            "enum variant constructors do not support `..base` syntax",
                        ));
                    }
                    // Validate the written field names and reorder them into
                    // declaration order.
                    let mut hir_payload: Vec<(String, HirExpr)> =
                        Vec::with_capacity(field_decls.len());
                    for (field_name, _field_ty) in &field_decls {
                        if let Some((_, src_expr)) =
                            fields.iter().find(|(n, _)| n.name.as_str() == field_name)
                        {
                            hir_payload.push((
                                field_name.clone(),
                                self.lower_expr(src_expr, IntentKind::Read),
                            ));
                        } else {
                            self.diagnostics.push(HirDiagnostic::new(
                                HirDiagnosticKind::EnumVariantConstructorMissingField {
                                    variant: name.clone(),
                                    field: field_name.clone(),
                                },
                                span.clone(),
                                "enum struct-variant constructor must initialize every declared field",
                            ));
                        }
                    }
                    // Flag unknown field names for checker-stream coverage;
                    // the canonical struct-init expr's checker entry covers
                    // most cases but the variant-ctor branch is HIR-side.
                    for (fname, src_expr) in fields {
                        if !field_decls.iter().any(|(n, _)| n == fname.name.as_str()) {
                            // Lower the expression for coverage even though
                            // we discard it.
                            let _ = self.lower_expr(src_expr, IntentKind::Read);
                            self.diagnostics.push(HirDiagnostic::new(
                                HirDiagnosticKind::EnumVariantConstructorUnknownField {
                                    variant: name.clone(),
                                    field: fname.to_string(),
                                },
                                span.clone(),
                                "extra field in enum struct-variant constructor",
                            ));
                        }
                    }
                    let result_ty = self.restore_type_declaration_facts(
                        checker_ctor_ty.expect("variant selection requires a checked owner"),
                    );
                    (
                        HirExprKind::MachineVariantCtor {
                            machine_name: type_name,
                            state_idx: variant_idx,
                            payload: Some(hir_payload),
                        },
                        result_ty,
                    )
                } else {
                    let Some(result_ty) = checker_ctor_ty else {
                        return self.unsupported_expr(
                            span,
                            "record initializer has no resolved checked type",
                        );
                    };
                    let result_ty = self.restore_type_declaration_facts(result_ty);
                    let ResolvedTy::Named { head, args, .. } = &result_ty else {
                        return self
                            .unsupported_expr(span, "record initializer type is not nominal");
                    };
                    let Some(declaration) = head.declaration(&self.defs) else {
                        return self
                            .unsupported_expr(span, "record initializer has no declaration");
                    };
                    let record_identity = self.defs.path(declaration.declaration()).to_string();
                    let resolved_type_args = args.clone();

                    let hir_fields = fields
                        .iter()
                        .map(|(fname, expr)| {
                            (fname.to_string(), self.lower_expr(expr, IntentKind::Read))
                        })
                        .collect();
                    let hir_base =
                        base.as_deref().map(|(base_expr, base_span)| {
                            Box::new(self.lower_expr(
                                &(base_expr.clone(), base_span.clone()),
                                IntentKind::Read,
                            ))
                        });
                    (
                        HirExprKind::StructInit {
                            name: record_identity,
                            type_args: resolved_type_args,
                            fields: hir_fields,
                            base: hir_base,
                        },
                        result_ty,
                    )
                }
            }
            Expr::With { bindings, body, .. } => {
                let Some(result_ty) = self
                    .checked_expr_type(&self.mk_key(&span))
                    .and_then(|ty| ResolvedTy::from_ty(&ty).ok())
                else {
                    return self
                        .unsupported_expr(span, "metadata block lacks a checked result type");
                };
                let mut checked = Vec::with_capacity(bindings.len());
                for binding in bindings {
                    let occurrence = match &binding.key.0 {
                        Expr::FieldAccess { field, .. } => &field.1,
                        _ => &binding.key.1,
                    };
                    let Some(Resolution::Def(declaration)) =
                        self.resolutions.get(&self.mk_key(occurrence))
                    else {
                        return self
                            .unsupported_expr(span, "metadata binding lacks a key declaration");
                    };
                    let Some(&key) = self.metadata_keys.get(declaration) else {
                        return self.unsupported_expr(span, "metadata binding lacks a wire schema");
                    };
                    checked.push((key, self.lower_expr(&binding.value, IntentKind::Read)));
                }
                let snapshot = crate::HirBinding {
                    id: self.ids.binding(),
                    name: "$metadata".into(),
                    ty: ResolvedTy::Bytes,
                    mutable: false,
                    span: span.clone(),
                    is_consume: false,
                    origin: crate::BindingOrigin::Synthetic,
                };
                let previous = self.metadata_snapshot.replace(snapshot.id);
                let close = self.block_close_span(&span, body);
                let body = self.lower_block_with_close(body, &result_ty, close);
                self.metadata_snapshot = previous;
                (
                    HirExprKind::With {
                        snapshot,
                        bindings: checked,
                        body,
                    },
                    result_ty,
                )
            }
            Expr::Scope { body } => {
                check_scope_target_gate(self, &span);
                if !self.task_scope_results.contains(&self.mk_key(&span)) {
                    return self.unsupported_expr(span, "scope lacks its checked result lifetime");
                }
                let Some(checked_ty) = self.checked_expr_type(&self.mk_key(&span)) else {
                    return self.unsupported_expr(span, "scope has no checked result type");
                };
                let Ok(result_ty) = ResolvedTy::from_ty(&checked_ty) else {
                    return self.unsupported_expr(span, "scope result type is unresolved");
                };
                self.scope_depth += 1;
                let close = self.closing_brace_span(&span);
                let hir_body = self.lower_block_with_close(body, &result_ty, close);
                self.scope_depth -= 1;
                (
                    HirExprKind::Scope {
                        body: hir_body,
                        result_lifetime: crate::HirTaskScopeResult::checked(),
                    },
                    result_ty,
                )
            }
            Expr::ForkChild { expr } => {
                if !self.task_result_lifetimes.contains(&self.mk_key(&span)) {
                    return self.unsupported_expr(span, "fork lacks its checked result lifetime");
                }
                let result_lifetime = crate::HirTaskScopeResult::checked();
                let array_branches: Option<Vec<Spanned<Expr>>> = match &expr.0 {
                    Expr::Array(elements) => Some(
                        elements
                            .iter()
                            .map(|element| element.expr().clone())
                            .collect(),
                    ),
                    _ => None,
                };
                if let Some(branches) = array_branches.as_deref().or(match &expr.0 {
                    Expr::Tuple(branches) => Some(branches.as_slice()),
                    _ => None,
                }) {
                    let Some(Ty::Task(output)) = self
                        .checked_expr_type(&self.mk_key(&span))
                        .map(Cow::into_owned)
                    else {
                        return self
                            .unsupported_expr(span, "fork batch has no checked task result");
                    };
                    let Ok(output_ty) = ResolvedTy::from_ty(&output) else {
                        return self.unsupported_expr(span, "fork batch result type is unresolved");
                    };
                    let batch =
                        self.lower_fork_batch(branches, output_ty, span.clone(), result_lifetime);
                    batch.into_parts()
                } else {
                    let child = self.lower_fork_invocation(expr, result_lifetime);
                    child.into_parts()
                }
            }

            Expr::ForkBlock { body } => {
                if !self.task_result_lifetimes.contains(&self.mk_key(&span)) {
                    return self.unsupported_expr(span, "fork lacks its checked result lifetime");
                }
                let checker_key = self.mk_key(&span);
                let Some(Ty::Task(output)) =
                    self.checked_expr_type(&checker_key).map(Cow::into_owned)
                else {
                    return self.unsupported_expr(span, "fork block has no checked task result");
                };
                let Ok(output_ty) = ResolvedTy::from_ty(&output) else {
                    return self.unsupported_expr(span, "fork block result type is unresolved");
                };
                let task_ty = ResolvedTy::Task(Box::new(output_ty.clone()));
                let Some(checker_facts) = self.closure_capture_facts.get(&checker_key).cloned()
                else {
                    return self.unsupported_expr(span, "fork block has no checked captures");
                };
                let captures = self.materialize_closure_captures(checker_facts, &span);
                let lowered_body = self.with_current_return_type(output_ty.clone(), |ctx| {
                    let close = ctx.closing_brace_span(&span);
                    ctx.lower_block_with_close(body, &output_ty, close)
                });
                (
                    HirExprKind::ForkBlock {
                        body: lowered_body,
                        task_ty: task_ty.clone(),
                        result_lifetime: crate::HirTaskScopeResult::checked(),
                        captures,
                    },
                    task_ty,
                )
            }
            Expr::ScopeDeadline { duration, body } => {
                check_scope_target_gate(self, &span);
                if !self.task_scope_results.contains(&self.mk_key(&span)) {
                    return self.unsupported_expr(span, "scope lacks its checked result lifetime");
                }
                let Some(checked_ty) = self.checked_expr_type(&self.mk_key(&span)) else {
                    return self.unsupported_expr(span, "scope has no checked result type");
                };
                let Ok(result_ty) = ResolvedTy::from_ty(&checked_ty) else {
                    return self.unsupported_expr(span, "scope result type is unresolved");
                };
                let duration = self.lower_expr(duration, IntentKind::Read);
                self.scope_depth += 1;
                let close = self.closing_brace_span(&span);
                let body = self.lower_block_with_close(body, &result_ty, close);
                self.scope_depth -= 1;
                (
                    HirExprKind::ScopeDeadline {
                        duration: Box::new(duration),
                        body,
                        result_lifetime: crate::HirTaskScopeResult::checked(),
                    },
                    result_ty,
                )
            }
            Expr::Await(inner) => {
                // `await stream.recv()` and `await sink.send(x)` lower as the
                // inner call; suspension belongs to that call.
                if self.is_stream_recv_await(&self.mk_key(&inner.1)) {
                    let source = self.lower_expr(inner, intent);
                    return self.subsumed_value(site, &span, intent, source);
                }
                if self.is_stream_send_await(&self.mk_key(&inner.1)) {
                    let source = self.lower_expr(inner, intent);
                    return self.subsumed_value(site, &span, intent, source);
                }
                let inner_hir = self.lower_expr(inner, IntentKind::Consume);
                match &inner_hir.ty {
                    ResolvedTy::Task(output_ty) => {
                        let output_ty = *output_ty.clone();
                        (
                            HirExprKind::AwaitTask {
                                operand: Box::new(inner_hir),
                                output_ty: output_ty.clone(),
                            },
                            output_ty,
                        )
                    }
                    ResolvedTy::Named {
                        head: head @ hew_types::TypeHead::Builtin(BuiltinType::Vec),
                        args,
                        ..
                    } if matches!(args.first(), Some(ResolvedTy::Task(_))) => {
                        let ResolvedTy::Task(output_ty) = args[0].clone() else {
                            unreachable!("matched a vector of task handles")
                        };
                        let results_ty =
                            ResolvedTy::named_builtin(BuiltinType::Vec, vec![(*output_ty).clone()]);
                        let block = self.lower_vector_await(
                            inner_hir,
                            &output_ty,
                            &results_ty,
                            span.clone(),
                        );
                        (HirExprKind::Block(block), results_ty)
                    }
                    _ if self
                        .checked_call_effects
                        .contains_key(&self.mk_key(&inner.1)) =>
                    {
                        return self.subsumed_value(site, &span, intent, inner_hir);
                    }
                    found_ty => {
                        // The operand is not a Task<T> — reject with AwaitNonTask.
                        let found_ty = found_ty.clone();
                        self.diagnostics.push(HirDiagnostic::new(
                            HirDiagnosticKind::AwaitNonTask {
                                found_ty: found_ty.clone(),
                            },
                            span.clone(),
                            "`await` requires a task handle (`Task<T>`). \
                             Hint: did you mean to bind a task with `let name = fork call(...)` first?",
                        ));
                        (
                            HirExprKind::Unsupported("`await` on non-task".to_string()),
                            ResolvedTy::Unit,
                        )
                    }
                }
            }
            Expr::Select { arms, timeout } => {
                check_select_target_gate(self, &span);
                self.lower_select(arms, timeout.as_deref(), span.clone())
            }
            Expr::Spawn { target, args, .. } => self.lower_spawn(target, args, span.clone()),
            Expr::SpawnLambdaActor { params, body, .. } => {
                check_lambda_actor_target_gate(self, &span);
                self.lower_spawn_lambda_actor(params, body, &span)
            }
            Expr::Lambda { params, body, .. } => self.lower_closure(params, body, span.clone()),
            Expr::GenBlock { body } => {
                check_gen_target_gate(self, &span);
                self.lower_gen_block(body, span.clone())
            }
            Expr::Yield(value) => {
                let value = value
                    .as_deref()
                    .map(|value| Box::new(self.lower_expr(value, IntentKind::Read)));
                let yield_ty = if let Some(yield_ty) = self.generator_yield_tys.last() {
                    yield_ty.clone()
                } else {
                    self.diagnostics.push(HirDiagnostic::new(
                        HirDiagnosticKind::CheckerBoundaryViolation {
                            name: "yield".to_string(),
                            reason: "yield expression lowered outside an enclosing gen block"
                                .to_string(),
                        },
                        span.clone(),
                        "yield expression has no enclosing generator yield type",
                    ));
                    ResolvedTy::Unit
                };
                let value = if matches!(
                    self.failing_generator_item,
                    Some(super::recovery::FailingGenerator::Actor(_))
                ) || self.yield_ok_coercions.contains(&self.mk_key(&span))
                {
                    let payload = value.map_or_else(|| self.make_unit_expr(span.clone()), |v| *v);
                    Some(Box::new(self.wrap_result_variant(
                        payload,
                        &yield_ty,
                        super::recovery::ResultVariant::Ok,
                        &span,
                    )))
                } else {
                    value
                };
                (HirExprKind::Yield { value, yield_ty }, ResolvedTy::Unit)
            }
            Expr::Return(value) => {
                let value = value
                    .as_deref()
                    .map(|value| Box::new(self.lower_expr(value, IntentKind::Consume)));
                let value = if self
                    .result_return_coercions
                    .contains_key(&self.mk_key(&span))
                {
                    let value =
                        value.map_or_else(|| self.make_unit_expr(span.clone()), |value| *value);
                    Some(Box::new(self.apply_result_return_coercion(value, &span)))
                } else {
                    value
                };
                // TI-5 escape check (defense-in-depth, mirrors the statement
                // form): a `Task<T>` handle must not escape via `return`.
                if let Some(expr) = &value {
                    if matches!(expr.ty, ResolvedTy::Task(_)) {
                        self.diagnostics.push(HirDiagnostic::new(
                            HirDiagnosticKind::TaskCannotEscape,
                            span.clone(),
                            "a `Task<T>` handle cannot escape via `return`; \
                             await it inside the `scope{}` body with `await name`",
                        ));
                    }
                }
                (
                    HirExprKind::Return {
                        value,
                        failure: false,
                    },
                    ResolvedTy::Never,
                )
            }
            Expr::ReturnError(value) => {
                if let Some(item_ty) = self.failing_generator_item.clone() {
                    let value = self.lower_expr(value, IntentKind::Consume);
                    let exit = self.failing_generator_exit(value, &item_ty, &span);
                    (exit.into_parts().0, ResolvedTy::Never)
                } else if self.result_return_coercions.get(&self.mk_key(&span))
                    == Some(&hew_types::ResultReturnKind::Error)
                {
                    let value = self.lower_expr(value, IntentKind::Consume);
                    let target = self
                        .current_return_type
                        .as_ref()
                        .and_then(Self::resolved_result_parts)
                        .map(|(_, error)| error.clone());
                    let value = match target {
                        Some(target) => self.apply_error_conversion(value, &target, &span),
                        None => value,
                    };
                    let value = self.apply_result_return_coercion(value, &span);
                    (
                        HirExprKind::Return {
                            value: Some(Box::new(value)),
                            failure: true,
                        },
                        ResolvedTy::Never,
                    )
                } else {
                    self.missing_recovery_fact(
                        &span,
                        "error return without checked failure selection",
                    )
                }
            }
            Expr::MethodCall {
                receiver,
                method,
                args,
            } => {
                if let Some(CallTarget::RangeAdapter(adapter)) = self.ordinary_call_target(&span) {
                    let range = self.lower_expr(receiver, IntentKind::Read);
                    let ty = range.ty.clone();
                    let adapter = match adapter {
                        hew_types::range_value::RangeAdapter::Reverse => HirRangeAdapter::Reverse,
                        hew_types::range_value::RangeAdapter::Step => {
                            let Some(step) = args.first() else {
                                return self
                                    .unsupported_expr(span, "checked range step has no operand");
                            };
                            HirRangeAdapter::Step(Box::new(
                                self.lower_expr(step.expr(), IntentKind::Read),
                            ))
                        }
                    };
                    (
                        HirExprKind::RangeAdapt {
                            range: Box::new(range),
                            adapter,
                        },
                        ty,
                    )
                } else {
                    self.lower_method_call(
                        receiver,
                        method.0.name.as_str(),
                        args,
                        span.clone(),
                        site,
                    )
                }
            }
            // `clone x` lowers exactly as `x.clone()`.
            Expr::Clone(operand) => {
                self.lower_method_call(operand, "clone", &[], span.clone(), site)
            }
            Expr::UnsafeBlock(block) => {
                // `unsafe` is checker-only; HIR sees a plain block.
                let close = self.closing_brace_span(&span);
                let hir_block = self.lower_block_with_close(block, &ResolvedTy::Unit, close);
                let ty = hir_block.ty.clone();
                (HirExprKind::Block(hir_block), ty)
            }
            Expr::Index { object, index } => {
                if self.method_call_rewrites.contains_key(&self.mk_key(&span)) {
                    let (kind, ty) = self.lower_method_call(
                        object,
                        "at",
                        &[hew_parser::ast::CallArg::Positional((**index).clone())],
                        span.clone(),
                        site,
                    );
                    return HirExpr {
                        node: self.ids.node(),
                        site,
                        ty,
                        intent,
                        kind,
                        span,
                    };
                }
                let checker_key = self.mk_key(&span);
                let result_ty = if let Some(ty) =
                    self.checked_expr_type(&checker_key).map(Cow::into_owned)
                {
                    match ResolvedTy::from_ty(&ty) {
                        Ok(resolved) => resolved,
                        Err(err) => {
                            self.diagnostics.push(HirDiagnostic::new(
                                HirDiagnosticKind::CheckerBoundaryViolation {
                                    name: "xs[..]".to_string(),
                                    reason: err.to_string(),
                                },
                                span.clone(),
                                "checker-authoritative index/slice result type failed boundary conversion",
                            ));
                            ResolvedTy::Unit
                        }
                    }
                } else {
                    // The checker reported an error here and recorded no type.
                    ResolvedTy::Unit
                };

                let container = self.lower_expr(object, IntentKind::Read);
                if let Expr::Range {
                    start,
                    end,
                    inclusive,
                } = &index.0
                {
                    if container.ty == ResolvedTy::String {
                        let kind = self.lower_string_range_call(
                            container,
                            (start.as_deref(), end.as_deref()),
                            *inclusive,
                            false,
                            &result_ty,
                            &span,
                        );
                        return self.make_expr(kind, result_ty, intent, span);
                    }
                    // C-3 range-slice: result type is Vec<T> (checker-authoritative).
                    let lowered_start = start
                        .as_ref()
                        .map(|s| Box::new(self.lower_expr(s, IntentKind::Read)));
                    let lowered_end = end.as_ref().map(|e| {
                        let bound = self.lower_expr(e, IntentKind::Read);
                        Box::new(if *inclusive {
                            self.exclusive_slice_bound(bound, &e.1)
                        } else {
                            bound
                        })
                    });
                    (
                        HirExprKind::Slice {
                            container: Box::new(container),
                            start: lowered_start,
                            end: lowered_end,
                        },
                        result_ty,
                    )
                } else {
                    let index_expr = self.lower_expr(index, IntentKind::Read);
                    if let Some(dyn_call) = self
                        .dyn_trait_method_calls
                        .get(&self.mk_key(&span))
                        .cloned()
                    {
                        if !self.ensure_executable_target(
                            &dyn_call.target,
                            "dynamic trait call",
                            &span,
                        ) {
                            return self.make_expr(
                                HirExprKind::Unsupported(
                                    "dynamic trait call has no checker target".to_string(),
                                ),
                                result_ty,
                                intent,
                                span,
                            );
                        }
                        return HirExpr {
                            node: self.ids.node(),
                            site,
                            ty: result_ty.clone(),
                            intent,
                            kind: HirExprKind::CallDynMethod {
                                receiver: Box::new(container),
                                target: dyn_call.target,
                                trait_name: dyn_call.trait_name,
                                method_name: dyn_call.method_name,
                                slot: dyn_call.slot,
                                args: vec![index_expr],
                                evaluation_order: Vec::new(),
                                ret_ty: result_ty,
                                signature: Box::new(dyn_call.signature),
                            },
                            span: span.clone(),
                        };
                    }

                    (
                        self.index_read_kind(container, index_expr, &span),
                        result_ty,
                    )
                }
            }
            Expr::Is { lhs, rhs } => {
                if self.is_type_patterns.contains_key(&self.mk_key(&rhs.1)) {
                    // The checker only records this side-table entry after
                    // proving the static lhs type matches the RHS type pattern.
                    // Do not lower the RHS identifier through the value namespace.
                    (
                        HirExprKind::Literal(HirLiteral::Bool(true)),
                        ResolvedTy::Bool,
                    )
                } else {
                    let left = self.lower_expr(lhs, IntentKind::Read);
                    let right = self.lower_expr(rhs, IntentKind::Read);
                    (
                        HirExprKind::IdentityCompare {
                            left: Box::new(left),
                            right: Box::new(right),
                        },
                        ResolvedTy::Bool,
                    )
                }
            }
            Expr::FieldAccess { object, field } => {
                // A machine event is a type member: `Tank.Event.Tick` (or
                // `m.Tank.Event.Tick`) names a constructor, not a sequence of
                // runtime field reads. The checker-selected result type fixes
                // the event declaration before the constructor registry is read.
                if let Some(path) = hew_parser::ast::Path::from_chain(object) {
                    if path
                        .segments
                        .last()
                        .is_some_and(|(name, _)| name.name == hew_parser::ast::sym::EVENT)
                        && path.segments.first().is_some_and(|(_, segment_span)| {
                            !matches!(
                                self.resolutions.get(&self.mk_key(segment_span)),
                                Some(Resolution::Local(_) | Resolution::Field(_, _))
                            )
                        })
                    {
                        let checker_ty = self.checker_expr_ty_if_present(&span);
                        if let Some(ResolvedTy::Named { head, .. }) = checker_ty.as_ref() {
                            if head.declaration(&self.defs).is_some_and(|id| {
                                self.defs.kind(id.declaration())
                                    == hew_types::DeclarationKind::MachineEventType
                            }) {
                                if let Some((type_name, variant_idx, HirVariantKind::Unit)) = self
                                    .lookup_variant_ctor(field.0.name.as_str(), checker_ty.as_ref())
                                {
                                    return HirExpr {
                                        node: self.ids.node(),
                                        site,
                                        ty: checker_ty.expect("checked event constructor type"),
                                        intent,
                                        kind: HirExprKind::MachineVariantCtor {
                                            machine_name: type_name,
                                            state_idx: variant_idx,
                                            payload: None,
                                        },
                                        span,
                                    };
                                }
                            }
                        }
                    }
                }
                // `module.Type.Variant` is a constructor path, not field reads.
                if let Expr::FieldAccess {
                    object: module,
                    field: type_name,
                } = &object.0
                {
                    if let Expr::Ident(module_short) = &module.0 {
                        let canonical_type = match self.resolutions.get(&self.mk_key(&module.1)) {
                            Some(Resolution::Module(id)) => {
                                format!("{}.{}", self.defs.module_path(*id), type_name.0)
                            }
                            _ => self.imported_module_member_key(
                                module_short.name.as_str(),
                                type_name.0.name.as_str(),
                            ),
                        };
                        let checker_ty = self.checker_expr_ty_if_present(&span);
                        let checker_selects_type = matches!(
                            &checker_ty,
                            Some(ResolvedTy::Named { head, .. }) if head.registry_key() == canonical_type
                        );
                        if checker_selects_type {
                            if let Some((type_name, variant_idx, HirVariantKind::Unit)) =
                                self.lookup_variant_ctor(field.0.name.as_str(), checker_ty.as_ref())
                            {
                                let result_ty = checker_ty
                                    .expect("module-qualified variant selection checked above");
                                return HirExpr {
                                    node: self.ids.node(),
                                    site,
                                    ty: result_ty,
                                    intent,
                                    kind: HirExprKind::MachineVariantCtor {
                                        machine_name: type_name,
                                        state_idx: variant_idx,
                                        payload: None,
                                    },
                                    span,
                                };
                            }
                        }
                    }
                }
                // A qualified constant is selected at its member token, whether
                // its module was imported by path or alias. Reuse the same
                // declaration lowering as a bare constant reference.
                if let Some(Resolution::Def(declaration)) =
                    self.resolutions.get(&self.mk_key(&field.1)).copied()
                {
                    if self.defs.kind(declaration) == hew_types::DeclarationKind::Const {
                        let (kind, ty) =
                            self.lower_identifier(field.0.name.as_str(), field.1.clone(), site);
                        return HirExpr {
                            node: self.ids.node(),
                            site,
                            ty,
                            intent,
                            kind,
                            span,
                        };
                    }
                }

                // A selected associated function carries its declaration on
                // the whole value expression. Its type head is a namespace.
                if let Some(CallTarget::ImplMethod(declaration)) = self.ordinary_call_target(&span)
                {
                    let Some(symbol) = self
                        .registered_impl_method_symbol(declaration)
                        .filter(|symbol| self.fn_registry.contains_key(symbol))
                    else {
                        self.missing_checked_fact(
                            span.clone(),
                            "selected associated function has no registered body",
                            self.defs.path(declaration).to_string(),
                        );
                        return self.unsupported_expr(span, "unbound associated function");
                    };
                    let (kind, ty) = self.lower_function_value(&symbol, &span, site);
                    return HirExpr {
                        node: self.ids.node(),
                        site,
                        ty,
                        intent,
                        kind,
                        span,
                    };
                }

                // Resolve a module function value through its lexical owner.
                // A local record with the same name remains a field access.
                if matches!(&object.0, Expr::Ident(_)) {
                    if let (Some(Resolution::Module(_)), Some(Resolution::Def(declaration))) = (
                        self.resolutions.get(&self.mk_key(&object.1)).copied(),
                        self.resolutions.get(&self.mk_key(&field.1)).copied(),
                    ) {
                        if matches!(
                            self.checker_expr_ty_if_present(&span),
                            Some(ResolvedTy::Function { .. })
                        ) {
                            let (kind, ty) = if let Some(value) =
                                self.lower_source_function_value(declaration, &span, site)
                            {
                                value
                            } else {
                                self.diagnostics.push(HirDiagnostic::new(
                                        HirDiagnosticKind::CheckerBoundaryViolation {
                                            name: field.0.to_string(),
                                            reason: format!("module function declaration {declaration:?} has no exact HIR entry"),
                                        },
                                        span.clone(),
                                        "checker-selected module function has no lowered item",
                                    ));
                                (
                                    HirExprKind::Unsupported(
                                        "unbound checked module function".into(),
                                    ),
                                    ResolvedTy::Unit,
                                )
                            };
                            return HirExpr {
                                node: self.ids.node(),
                                site,
                                ty,
                                intent,
                                kind,
                                span,
                            };
                        }
                    }
                }

                let missing_import = if let Expr::Ident(module_name) = &object.0 {
                    self.missing_stdlib_module_import(module_name.name.as_str(), &object.1)
                        .map(|module| (module_name, module))
                } else {
                    None
                };
                if let Some((module_name, module)) = missing_import {
                    let name = format!("{module_name}.{field}", field = field.0);
                    let source_module = module.replace("::", ".");
                    self.diagnostics.push(HirDiagnostic::new(
                        HirDiagnosticKind::ImportMissing {
                            module: source_module,
                            name,
                        },
                        span.clone(),
                        stdlib_catalog::missing_import_hint(module),
                    ));
                    (
                        HirExprKind::FieldAccess {
                            object: Box::new(self.unresolved_module_object(
                                module_name.name.as_str(),
                                object.1.clone(),
                            )),
                            field: field.0.to_string(),
                        },
                        ResolvedTy::Unit,
                    )
                } else {
                    let hir_object = self.lower_expr(object, IntentKind::Read);
                    let tuple_index =
                        match &hir_object.ty {
                            ResolvedTy::Tuple(elements) => {
                                field.0.name.as_str().parse::<usize>().ok().map(|index| {
                                    (index, elements.get(index).cloned(), elements.len())
                                })
                            }
                            _ => None,
                        };
                    if let Some((index, expected_ty, tuple_len)) = tuple_index {
                        if let Some(expected_ty) = expected_ty {
                            if let Some(field_ty) =
                                self.checker_expr_ty(&span, "tuple field access")
                            {
                                if field_ty == expected_ty {
                                    (
                                        HirExprKind::TupleIndex {
                                            tuple: Box::new(hir_object),
                                            index,
                                        },
                                        field_ty,
                                    )
                                } else {
                                    self.diagnostics.push(HirDiagnostic::new(
                                        HirDiagnosticKind::CheckerBoundaryViolation {
                                            name: format!("tuple index .{index}"),
                                            reason: format!(
                                                "checker result type {} does not match tuple element type {}",
                                                field_ty.user_facing(),
                                                expected_ty.user_facing()
                                            ),
                                        },
                                        span.clone(),
                                        "tuple field access result type must match the projected element",
                                    ));
                                    (
                                        HirExprKind::Unsupported(
                                            "tuple field access checker type mismatch".to_string(),
                                        ),
                                        ResolvedTy::Unit,
                                    )
                                }
                            } else {
                                (
                                    HirExprKind::Unsupported(
                                        "tuple field access missing checker result type"
                                            .to_string(),
                                    ),
                                    ResolvedTy::Unit,
                                )
                            }
                        } else {
                            self.diagnostics.push(HirDiagnostic::new(
                                HirDiagnosticKind::CheckerBoundaryViolation {
                                    name: format!("tuple index .{index}"),
                                    reason: format!(
                                        "tuple index out of range: tuple has {tuple_len} elements"
                                    ),
                                },
                                span.clone(),
                                "tuple field access must be in bounds",
                            ));
                            (
                                HirExprKind::Unsupported(
                                    "tuple field access index out of bounds".to_string(),
                                ),
                                ResolvedTy::Unit,
                            )
                        }
                    } else {
                        let checker_key = self.mk_key(&span);
                        let field_ty = if let Some(ty) =
                            self.checked_expr_type(&checker_key).map(Cow::into_owned)
                        {
                            match ResolvedTy::from_ty(&ty) {
                                // `Ty::Named` lacks HIR's opacity bit; restore
                                // it, so `regex.Pattern.handle` stays
                                // `regex.PatternHandle`.
                                Ok(resolved) => self.restore_type_declaration_facts(resolved),
                                Err(err) => {
                                    let diagnostic = HirDiagnostic::new(
                                        HirDiagnosticKind::CheckerBoundaryViolation {
                                            name: field.0.to_string(),
                                            reason: err.to_string(),
                                        },
                                        span.clone(),
                                        "field-access result type failed checker-boundary conversion",
                                    );
                                    self.diagnostics.push(diagnostic);
                                    ResolvedTy::Unit
                                }
                            }
                        } else {
                            // No checker entry: malformed checker output. Fail-closed.
                            self.diagnostics.push(HirDiagnostic::new(
                                HirDiagnosticKind::CheckerBoundaryViolation {
                                    name: field.0.to_string(),
                                    reason: "expr_types has no entry for field-access site".into(),
                                },
                                span.clone(),
                                "field-access result type missing from checker side-table",
                            ));
                            ResolvedTy::Unit
                        };
                        if let Some(slot) = self.supervisor_child_slots_checker.get(&checker_key) {
                            self.supervisor_child_slots.insert(site, slot.clone());
                        }
                        (
                            HirExprKind::FieldAccess {
                                object: Box::new(hir_object),
                                field: field.0.to_string(),
                            },
                            field_ty,
                        )
                    }
                }
            }
            // `emit` only appears inside a machine body, which the checker
            // normalizes into an ordinary push onto the step's output vector
            // before HIR. Reaching this arm means an un-normalized program.
            Expr::MachineEmit { event_name, .. } => {
                self.diagnostics.push(HirDiagnostic::new(
                    HirDiagnosticKind::UnresolvedSymbol {
                        name: event_name.to_string(),
                    },
                    span.clone(),
                    "`emit` outside a normalized machine body has no output vector",
                ));
                (
                    HirExprKind::Unsupported(format!("emit `{event_name}` outside a machine")),
                    ResolvedTy::Unit,
                )
            }
            Expr::Match { scrutinee, arms } => self.lower_match_expr(scrutinee, arms, &span),
            Expr::PostfixTry(inner) => self.lower_postfix_try(inner, &span),
            Expr::OptionalChain { receiver, body } => {
                self.lower_optional_chain(receiver, body, &span)
            }
            Expr::ChainValue => match self.chain_values.last() {
                Some(value) => (value.kind.clone(), value.ty.clone()),
                None => self.missing_recovery_fact(&span, "optional payload outside its chain"),
            },
            Expr::Coalesce { left, right } => self.lower_local_recovery(left, right, None, &span),
            Expr::Handle {
                operand,
                error,
                body,
            } => self.lower_local_recovery(operand, body, Some(error), &span),
            Expr::InterpolatedString(parts) => self.lower_interpolated_string(parts),
            Expr::Tuple(elems) => self.lower_tuple_literal(elems, &span),
            Expr::Array(elems) => self.lower_array_literal(elems, &span),
            Expr::ArrayRepeat { value, count } => self.lower_array_repeat(value, count, &span),
            Expr::MapLiteral { entries } => self.lower_map_literal(entries, &span),
            Expr::Cast { expr: value, ty } => self.lower_numeric_cast_expr(value, ty, &span),
            Expr::IfLet {
                conditions,
                body,
                else_body,
            } => {
                if let Some(result_ty) = self.checker_resolved_expr_ty(&span, "if let expression") {
                    let lowered = self.lower_condition_chain(
                        conditions,
                        body,
                        &span,
                        ConditionFallthrough::Else(else_body.as_deref()),
                        &result_ty,
                        &span,
                    );
                    lowered.into_parts()
                } else {
                    (
                        HirExprKind::Unsupported(
                            "if let expression has no checker result type".to_string(),
                        ),
                        ResolvedTy::Unit,
                    )
                }
            }
            // `b"AB"` — byte-string literal. The parser already decoded the
            // escape sequences; `inner` is the raw byte sequence.
            Expr::ByteStringLiteral(inner) => (
                HirExprKind::Literal(HirLiteral::Bytes(inner.clone())),
                ResolvedTy::Bytes,
            ),
            // `bytes[0x41, 0x42]` — byte-array literal. The parser validated
            // each element is in 0..=255 and stored them as `Vec<u8>`.
            Expr::ByteArrayLiteral(elems) => (
                HirExprKind::Literal(HirLiteral::Bytes(elems.clone())),
                ResolvedTy::Bytes,
            ),
            Expr::Range {
                start: Some(start),
                end: Some(end),
                inclusive,
            } => {
                let op = if *inclusive {
                    BinaryOp::RangeInclusive
                } else {
                    BinaryOp::Range
                };
                let bounded = (
                    Expr::binary((**start).clone(), op, (**end).clone(), span.clone()),
                    span,
                );
                return self.lower_expr(&bounded, intent);
            }
            Expr::Range { .. } => {
                self.missing_checked_fact(
                    span.clone(),
                    "open range reached value lowering outside an indexed receiver",
                    "range expression",
                );
                (
                    HirExprKind::Unsupported("unsupported expression".into()),
                    ResolvedTy::Unit,
                )
            }
        };
        self.finish_inner_expr(kind, ty, site, intent, span)
    }

    /// Build the expression lowered at `span` and apply the checker's
    /// `dyn` coercion facts for that span.
    pub(super) fn finish_inner_expr(
        &mut self,
        kind: HirExprKind,
        ty: ResolvedTy,
        site: SiteId,
        intent: IntentKind,
        span: Span,
    ) -> HirExpr {
        let kind = self.normalize_collection_call(kind, &ty, &span);
        let mut inner = HirExpr {
            node: self.ids.node(),
            site,
            ty,
            intent,
            kind,
            span: span.clone(),
        };
        inner = self.stop_at_divergence(inner);
        if inner.ty == ResolvedTy::Never {
            return inner;
        }
        self.supply_actor_method_fields(&mut inner);
        let coercion_key = self.mk_key(&span);
        if let Some(coercion) = self.dyn_trait_coercions.get(&coercion_key).cloned() {
            return self.wrap_dyn_coercion(inner, &coercion, intent, span);
        }
        inner
    }

    /// Wrap `inner` in the checker-selected `T -> dyn Trait` erasure.
    pub(super) fn wrap_dyn_coercion(
        &mut self,
        inner: HirExpr,
        coercion: &hew_types::DynCoercion,
        intent: IntentKind,
        span: Span,
    ) -> HirExpr {
        let dyn_ty = self.bind_default_type(&coercion.target).into_owned();
        if self
            .trait_object_layouts
            .get(&dyn_ty)
            .is_some_and(|layout| layout.shared != dyn_ty.is_shared_trait_object())
        {
            self.diagnostics.push(HirDiagnostic::new(
                HirDiagnosticKind::CheckerBoundaryViolation {
                    name: "dyn-trait coercion".into(),
                    reason: "trait-object layout disagrees with its Clone predicate".into(),
                },
                span.clone(),
                "inconsistent trait-object representation",
            ));
            return self.unsupported_expr(span, "inconsistent trait-object representation");
        }
        // The checker may record a coercion for a value that is already the
        // same `dyn Trait`; re-wrapping would box the fat pointer as if it
        // were the payload. A real trait-object upcast stays unsupported.
        if matches!(inner.ty, ResolvedTy::TraitObject { .. }) {
            if inner.ty == dyn_ty {
                return inner;
            }
            self.diagnostics.push(HirDiagnostic::new(
                HirDiagnosticKind::CheckerBoundaryViolation {
                    name: "dyn-trait coercion".to_string(),
                    reason: format!(
                        "unsupported dyn-to-dyn adaptation from `{:?}` to `{:?}`",
                        inner.ty, dyn_ty
                    ),
                },
                span.clone(),
                "dyn-to-dyn trait adaptation requires an explicit vtable upcast",
            ));
            return self.unsupported_expr(span, "dyn-to-dyn trait adaptation");
        }
        let concrete_resolved = match self.checked_fact_type(&coercion.concrete_type) {
            Ok(r) => r,
            Err(err) => {
                self.diagnostics.push(HirDiagnostic::new(
                    HirDiagnosticKind::CheckerBoundaryViolation {
                        name: "dyn-trait coercion".to_string(),
                        reason: err.to_string(),
                    },
                    span.clone(),
                    "concrete type from dyn_trait_coercions failed boundary conversion",
                ));
                return inner;
            }
        };

        HirExpr {
            node: self.ids.node(),
            site: self.ids.site(),
            ty: dyn_ty,
            intent,
            kind: HirExprKind::CoerceToDynTrait {
                value: Box::new(inner),
                concrete_type: concrete_resolved,
            },
            span,
        }
    }
}
