//! Comparison, display, assertion and interpolation dispatch.

use super::*;
use crate::HirInterpolationSegment;

impl LowerCtx<'_> {
    /// Lower a comparison the checker marked for user-impl dispatch (see
    /// [`UserComparisonDispatch`]) to a call of the impl method.
    ///
    /// `Eq`/`Ord`/`PartialOrd` are marker traits that declare no methods, so
    /// this is the one place the convention is fixed: `!=` negates
    /// `<type>::eq`, and ordering calls the exact selected predicate so
    /// partial-order incomparability is never turned into `<=` or `>=` by
    /// negation.
    pub(super) fn lower_user_comparison_dispatch(
        &mut self,
        dispatch: &UserComparisonDispatch,
        op: BinaryOp,
        left: HirExpr,
        right: HirExpr,
        span: Span,
    ) -> HirExpr {
        let (method, args, negate): (&hew_types::DefId, Vec<HirExpr>, bool) = match dispatch {
            UserComparisonDispatch::Eq { method } => {
                (method, vec![left, right], op == BinaryOp::NotEqual)
            }
            UserComparisonDispatch::Ordering { method } => (method, vec![left, right], false),
        };
        let Some(symbol) = self.registered_impl_method_symbol(*method) else {
            let name = self.defs.path(*method).to_string();
            self.diagnostics.push(HirDiagnostic::new(
                HirDiagnosticKind::CheckerBoundaryViolation {
                    name: name.clone(),
                    reason: "selected comparison impl has no emitted body symbol".to_string(),
                },
                span.clone(),
                "checker selected a comparison implementation but HIR did not emit its body",
            ));
            return self.unsupported_expr(span, format!("comparison dispatch: missing {name}"));
        };
        let Some(call) = self.build_impl_method_call(*method, &symbol, args, span.clone()) else {
            self.diagnostics.push(HirDiagnostic::new(
                HirDiagnosticKind::CheckerBoundaryViolation {
                    name: symbol.clone(),
                    reason: format!("no fn_registry entry for user comparison impl `{symbol}`"),
                },
                span.clone(),
                "checker recorded a user comparison dispatch but HIR has no corresponding \
                 impl symbol — checker-HIR contract violation",
            ));
            return self.unsupported_expr(span, format!("comparison dispatch: missing {symbol}"));
        };
        self.record_call_type_args(&span, call.site);
        if negate {
            self.build_bool_not(call, span)
        } else {
            call
        }
    }

    /// Build a [`HirExprKind::CallTraitMethodStatic`] for the
    /// `MethodCallRewrite::StaticTraitDispatch` arm of `lower_method_call` and
    /// the abstract-`T` arm of `lower_display_dispatch`. SIR selects the
    /// concrete callee from the target identities and the substituted
    /// receiver, and fails closed when no impl is registered.
    #[allow(
        clippy::too_many_arguments,
        reason = "one argument per field of the `CallTraitMethodStatic` node it builds"
    )]
    pub(super) fn make_static_trait_dispatch_call(
        &mut self,
        receiver: crate::StaticTraitSelf,
        trait_args: Vec<ResolvedTy>,
        target: hew_types::CallTarget,
        receiver_type_param: hew_types::ParamHead,
        args: LoweredCallArgs,
        ret_ty: ResolvedTy,
        span: &Span,
    ) -> HirExprKind {
        if !self.ensure_executable_target(&target, "static trait call", span) {
            return HirExprKind::Unsupported("static trait call has no checker target".to_string());
        }
        HirExprKind::CallTraitMethodStatic {
            receiver,
            trait_args,
            target,
            receiver_type_param,
            args: args.args,
            evaluation_order: args.evaluation_order,
            ret_ty,
        }
    }

    /// Preserve method-level instantiation facts until SIR selects the impl
    /// from the concrete receiver. Impl parameters are bound there separately;
    /// the checker recorded only the method's parameters at this call site.
    pub(super) fn record_call_type_args(&mut self, span: &Span, site: SiteId) {
        let Some(arguments) = self.call_type_args.get(&self.mk_key(span)).cloned() else {
            return;
        };
        let mut resolved = Vec::with_capacity(arguments.len());
        for argument in &arguments {
            match self.checked_fact_type(argument) {
                Ok(argument) => {
                    resolved.push(argument);
                }
                Err(error) => {
                    self.diagnostics.push(HirDiagnostic::new(
                        HirDiagnosticKind::CheckerBoundaryViolation {
                            name: "call type arguments".to_string(),
                            reason: error.to_string(),
                        },
                        span.clone(),
                        "call requires checker-resolved type arguments",
                    ));
                    return;
                }
            }
        }
        self.call_site_type_args.insert(site, resolved);
    }

    /// Build the receiver-less static call a binder's bound selects:
    /// `T.make(n)`, or `F.from(e)` at a failure edge. `Self` is the binder,
    /// or the impl's self type inside a trait default body lowered for it.
    pub(super) fn make_binder_trait_call(
        &mut self,
        call: &hew_types::BinderTraitCall,
        args: LoweredCallArgs,
        ret_ty: ResolvedTy,
        span: &Span,
    ) -> HirExprKind {
        let self_ty = self
            .bind_default_type(&ResolvedTy::param(call.self_param))
            .into_owned();
        let mut trait_args = Vec::with_capacity(call.trait_args.len());
        for arg in &call.trait_args {
            match self.checked_fact_type(arg) {
                Ok(arg) => trait_args.push(arg),
                Err(error) => {
                    self.diagnostics.push(HirDiagnostic::new(
                        HirDiagnosticKind::CheckerBoundaryViolation {
                            name: "binder trait call arguments".to_string(),
                            reason: error.to_string(),
                        },
                        span.clone(),
                        "the checker must publish resolved trait arguments for a binder call",
                    ));
                    return HirExprKind::Unsupported(
                        "binder trait call has unresolved trait arguments".to_string(),
                    );
                }
            }
        }
        self.make_static_trait_dispatch_call(
            crate::StaticTraitSelf::Type(self_ty),
            trait_args,
            call.target.clone(),
            call.self_param,
            args,
            ret_ty,
            span,
        )
    }

    /// `Display::fmt` on an abstract type parameter; the impl is selected per
    /// instance.
    pub(super) fn build_display_static_dispatch(
        &mut self,
        value: HirExpr,
        target: hew_types::CallTarget,
        type_param_name: hew_types::ParamHead,
        span: Span,
    ) -> HirExpr {
        let kind = self.make_static_trait_dispatch_call(
            crate::StaticTraitSelf::Receiver(Box::new(value)),
            Vec::new(),
            target,
            type_param_name,
            LoweredCallArgs {
                args: Vec::new(),
                evaluation_order: Vec::new(),
            },
            ResolvedTy::String,
            &span,
        );
        HirExpr {
            node: self.ids.node(),
            site: self.ids.site(),
            ty: ResolvedTy::String,
            intent: IntentKind::Read,
            kind,
            span,
        }
    }

    /// Lower a single interpolant of an f-string to a `string`-typed HIR
    /// expression by dispatching through `Display`.
    ///
    /// The method name comes from the `display_fmt` lang item. Strings pass
    /// through, primitives use their catalog conversion, and anything else
    /// without a checked implementation is a `CheckerBoundaryViolation`,
    /// never an empty-string substitute.
    pub(super) fn lower_display_dispatch(&mut self, value: HirExpr, span: Span) -> HirExpr {
        let dispatch_ty = value.ty.clone();
        self.lower_display_dispatch_for_type(value, dispatch_ty, span)
    }

    /// Render a trait object through the `Display::fmt` slot of its
    /// supertrait closure (R6), read from the checker's layout.
    fn lower_dyn_display(
        &mut self,
        value: HirExpr,
        ty: &ResolvedTy,
        display_method: hew_types::DefId,
        span: Span,
    ) -> HirExpr {
        let layout = std::sync::Arc::clone(&self.trait_object_layouts);
        let Some((slot, entry)) = layout.get(ty).and_then(|layout| {
            let slot = layout.slot_of(display_method)?;
            Some((slot, &layout.slots[slot as usize]))
        }) else {
            self.diagnostics.push(HirDiagnostic::new(
                HirDiagnosticKind::CheckerBoundaryViolation {
                    name: "Display::fmt".to_string(),
                    reason: format!("`{}` has no published `fmt` slot", ty.user_facing()),
                },
                span.clone(),
                "the checker admitted a trait object as Display without a layout slot",
            ));
            return self.unsupported_expr(span, "f-string display dispatch: no dyn fmt slot");
        };
        HirExpr {
            node: self.ids.node(),
            site: self.ids.site(),
            ty: ResolvedTy::String,
            intent: IntentKind::Read,
            kind: HirExprKind::CallDynMethod {
                receiver: Box::new(value),
                target: hew_types::CallTarget::DynamicVtable {
                    declaring_trait: entry.declaring_trait,
                    method: display_method,
                    slot,
                },
                trait_name: self.defs.display(entry.declaring_trait).to_string(),
                method_name: self.defs.display(display_method).to_string(),
                slot,
                args: Vec::new(),
                evaluation_order: Vec::new(),
                ret_ty: ResolvedTy::String,
                signature: Box::new(entry.signature.clone()),
            },
            span,
        }
    }

    /// Validate the one registered Display binding before either rendering
    /// normally or specializing an interpolation append operation.
    fn require_display_binding(
        &mut self,
        span: Span,
    ) -> Option<(String, hew_types::DefId, hew_types::DefId)> {
        // Resolve the Display method name through the lang-item registry.
        // Missing entry is fail-closed: f-string lowering cannot synthesize
        // dispatch without a method-name binding.
        let Some(display_binding) = self.lang_items.get(hew_types::LANG_ITEM_DISPLAY_FMT) else {
            self.diagnostics.push(HirDiagnostic::new(
                HirDiagnosticKind::CheckerBoundaryViolation {
                    name: "Display::fmt".to_string(),
                    reason: format!(
                        "no lang-item registered for key `{}`",
                        hew_types::LANG_ITEM_DISPLAY_FMT
                    ),
                },
                span.clone(),
                "f-string lowering requires a trait method tagged \
                 `#[lang_item(\"display_fmt\")]` in scope",
            ));
            return None;
        };
        let Some(method_name) = display_binding.method_name.clone() else {
            self.diagnostics.push(HirDiagnostic::new(
                HirDiagnosticKind::CheckerBoundaryViolation {
                    name: "Display::fmt".to_string(),
                    reason: "display lang-item is missing its method spelling".to_string(),
                },
                span.clone(),
                "f-string lowering requires a method-level display lang item",
            ));
            return None;
        };
        let Some((display_trait, display_method)) = self.lang_items.display_method_identity()
        else {
            self.diagnostics.push(HirDiagnostic::new(
                HirDiagnosticKind::CheckerBoundaryViolation {
                    name: "Display::fmt".to_string(),
                    reason: "display lang-item lacks canonical declaration identities".to_string(),
                },
                span.clone(),
                "f-string lowering requires checker-registered Display declaration identities",
            ));
            return None;
        };
        Some((method_name, display_trait, display_method))
    }

    pub(super) fn lower_display_dispatch_for_type(
        &mut self,
        value: HirExpr,
        dispatch_ty: ResolvedTy,
        span: Span,
    ) -> HirExpr {
        if value.ty == ResolvedTy::Never {
            return value;
        }
        let Some((method_name, display_trait, display_method)) =
            self.require_display_binding(span.clone())
        else {
            return self
                .unsupported_expr(span, "f-string display dispatch: invalid display lang-item");
        };
        let display_target = hew_types::CallTarget::static_trait(display_trait, display_method);
        let ty = dispatch_ty;
        if let Some(plan) = self.display_facts.builtin_display_plan(&ty) {
            return self.lower_builtin_display(value, plan, span);
        }
        if self.display_facts.has_explicit_display_impl(&ty) {
            return self.dispatch_display_to_named_impl(&ty, value, span);
        }
        // An impl can inherit a default that renders `Self` only `where Self:
        // Display`. The instance that calls the default selects the impl.
        let conditional = !self.default_bindings.parameters.is_empty()
            && !matches!(
                ty,
                ResolvedTy::TraitObject { .. }
                    | ResolvedTy::TypeParam { .. }
                    | ResolvedTy::Named {
                        head: hew_types::TypeHead::Param(_),
                        ..
                    }
            )
            && !matches!(
                self.display_facts
                    .display_method_for_checked_type(&value.ty, &ty),
                Ok(Some(_))
            );
        if conditional {
            let parameter = hew_types::ParamHead::receiver(display_trait);
            return self.build_display_static_dispatch(value, display_target, parameter, span);
        }
        match &ty {
            // `duration`'s `impl Display` is Hew source in `std/builtins.hew`.
            ResolvedTy::Duration => self.dispatch_display_to_named_impl(&ty, value, span),
            ResolvedTy::Named { head, .. } => {
                // A type parameter defers to per-instance dispatch; a concrete
                // type calls its `fmt` directly.
                if let hew_types::TypeHead::Param(parameter) = head {
                    return self.build_display_static_dispatch(
                        value,
                        display_target,
                        *parameter,
                        span,
                    );
                }
                self.dispatch_display_to_named_impl(&ty, value, span)
            }
            ResolvedTy::TypeParam { name } => {
                let type_param_name = *name;
                self.build_display_static_dispatch(value, display_target, type_param_name, span)
            }
            ResolvedTy::TraitObject { .. } => {
                self.lower_dyn_display(value, &ty, display_method, span)
            }
            _ => {
                // Same invariant as the named-type arm: the checker should
                // have rejected this interpolant via `require_display_impl`.
                self.diagnostics.push(HirDiagnostic::new(
                    HirDiagnosticKind::CheckerBoundaryViolation {
                        name: format!("Display::{method_name}"),
                        reason: format!("no Display dispatch shape for type `{ty:?}`"),
                    },
                    span.clone(),
                    "checker accepted a Display interpolant of an unsupported type \
                     shape — checker–HIR contract violation",
                ));
                self.unsupported_expr(span, "f-string display dispatch: unsupported type shape")
            }
        }
    }

    pub(super) fn build_structural_format_call(&mut self, value: HirExpr, span: Span) -> HirExpr {
        self.build_runtime_format_call(hew_types::RuntimeCallFamily::StructuralFormat, value, span)
    }

    fn build_runtime_format_call(
        &mut self,
        family: hew_types::RuntimeCallFamily,
        value: HirExpr,
        span: Span,
    ) -> HirExpr {
        let fn_ty = ResolvedTy::Function {
            capabilities: hew_types::CallableCapabilities::FUNCTION_ITEM,
            params: vec![hew_types::CallableParameter::borrowed(value.ty.clone())],
            ret: Box::new(ResolvedTy::String),
        };
        let callee = HirExpr {
            node: self.ids.node(),
            site: self.ids.site(),
            ty: fn_ty,
            intent: IntentKind::Read,
            kind: HirExprKind::Literal(HirLiteral::Unit),
            span: span.clone(),
        };
        HirExpr {
            node: self.ids.node(),
            site: self.ids.site(),
            ty: ResolvedTy::String,
            intent: IntentKind::Read,
            kind: HirExprKind::Call {
                target: hew_types::CallTarget::Runtime(family),
                callee: Box::new(callee),
                args: vec![value],
                evaluation_order: Vec::new(),
            },
            span,
        }
    }

    /// Emit the checked intrinsic conversion with its exact ABI argument type.
    fn lower_builtin_display(
        &mut self,
        value: HirExpr,
        plan: hew_types::type_facts::BuiltinDisplayPlan,
        span: Span,
    ) -> HirExpr {
        let hew_types::type_facts::BuiltinDisplayPlan::Runtime {
            family,
            argument_ty,
        } = plan
        else {
            return value;
        };
        let argument = self.numeric_argument(value, argument_ty, span.clone());
        self.build_runtime_format_call(family, argument, span)
    }

    /// Widen a scalar to the exact ABI argument type of its runtime renderer.
    fn numeric_argument(&mut self, value: HirExpr, argument_ty: ResolvedTy, span: Span) -> HirExpr {
        if value.ty == argument_ty {
            return value;
        }
        let from_ty = value.ty.clone();
        HirExpr {
            node: self.ids.node(),
            site: self.ids.site(),
            ty: argument_ty.clone(),
            intent: IntentKind::Read,
            kind: HirExprKind::NumericCast {
                value: Box::new(value),
                from_ty,
                to_ty: argument_ty,
            },
            span,
        }
    }

    pub(super) fn dispatch_display_to_named_impl(
        &mut self,
        ty: &ResolvedTy,
        value: HirExpr,
        span: Span,
    ) -> HirExpr {
        let selected = self
            .display_facts
            .display_method_for_checked_type(&value.ty, ty);
        if let Ok(Some((method, type_args))) = &selected {
            if let Some(symbol) = self.registered_impl_method_symbol(*method) {
                if let Some(call) =
                    self.build_impl_method_call(*method, &symbol, vec![value], span.clone())
                {
                    // The f-string spine synthesizes its own call site, so the
                    // checker recorded no type arguments for it. The selection
                    // carries the impl's.
                    if !type_args.is_empty() {
                        self.call_site_type_args
                            .insert(call.site, type_args.clone());
                    }
                    return call;
                }
            }
        }
        self.diagnostics.push(HirDiagnostic::new(
            HirDiagnosticKind::CheckerBoundaryViolation {
                name: format!("Display for {}", ty.user_facing()),
                reason: format!("selected Display has no emitted callable: {selected:?}"),
            },
            span.clone(),
            "checker accepted a Display interpolant but HIR has no corresponding impl body",
        ));
        self.unsupported_expr(span, "display dispatch: missing implementation")
    }

    /// `println`, `print` or `to_string` of a value with no concrete-ABI
    /// overload, rendered through `lower_display_dispatch`. Returns the
    /// arguments back when the call is not one of those over one argument.
    pub(super) fn try_lower_generic_display_builtin(
        &mut self,
        name: &str,
        args: Vec<HirExpr>,
        span: &Span,
    ) -> Result<(HirExprKind, ResolvedTy), Vec<HirExpr>> {
        let is_display_surface = stdlib_catalog::is_display_builtin(name);
        // These builtins are `T: Display`, so the checker has already rejected
        // a non-`Display` argument. Only the count needs testing:
        // `lower_display_dispatch` handles every `Display` shape, and
        // filtering shapes here would hide some behind
        // `UnresolvedBuiltinOverload`.
        let single_dispatchable = args.len() == 1;
        if !is_display_surface || !single_dispatchable || self.lang_items.display_method().is_none()
        {
            return Err(args);
        }
        let value = args
            .into_iter()
            .next()
            .expect("single argument checked above");
        let rendered = self.lower_display_dispatch(value, span.clone());
        let lowered = match name {
            // The rendering keeps its own site: the `to_string` call's site
            // carries that call's type arguments, not the rendering's.
            "to_string" => (
                HirExprKind::Block(HirBlock {
                    node: self.ids.node(),
                    scope: self.ids.scope(),
                    statements: Vec::new(),
                    tail: Some(Box::new(rendered)),
                    ty: ResolvedTy::String,
                    span: span.clone(),
                    exit: None,
                    continues: false,
                }),
                ResolvedTy::String,
            ),
            "print" => {
                let call = self.build_catalog_call("print_str", vec![rendered], span.clone());
                call.into_parts()
            }
            // `println`
            _ => {
                let call = self.build_catalog_call("println_str", vec![rendered], span.clone());
                call.into_parts()
            }
        };
        Ok(lowered)
    }

    /// Desugar `assert(condition)` and `assert(condition, message)` into
    /// ordinary HIR: a branch that panics with the failure report.
    ///
    /// ```text
    /// {
    ///     let __hew_assert_left_N  = <left>;     // comparisons only
    ///     let __hew_assert_right_N = <right>;
    ///     if !(__hew_assert_left_N <op> __hew_assert_right_N) {
    ///         panic("assertion failed: <text>[: <message>]\n  left: …\n right: …");
    ///     }
    /// }
    /// ```
    ///
    /// When the condition's top-level operator is a comparison, both operands
    /// are bound first, so each evaluates exactly once although the comparison
    /// and the report both read it; the comparison is rebuilt from the bindings
    /// through the same user-impl or structural path a written comparison
    /// takes. Every other condition, and every condition in a `defer` body
    /// (which may not call a rendering that can fault), is evaluated once as
    /// written and reported by its text alone. The message
    /// sits on the failure branch, so it is evaluated only when the assertion
    /// fails. `<text>` is the condition's canonical source text.
    pub(super) fn lower_assertion(
        &mut self,
        args: &[CallArg],
        comparison: Option<([BinaryOperand<'_>; 2], BinaryOp)>,
        span: &Span,
    ) -> (HirExprKind, ResolvedTy) {
        let (condition, message) = match args {
            [condition] => (condition.expr(), None),
            [condition, message] => (condition.expr(), Some(message.expr())),
            _ => {
                self.diagnostics.push(HirDiagnostic::new(
                    HirDiagnosticKind::CheckerBoundaryViolation {
                        name: "assert".to_string(),
                        reason: "assertion did not receive a condition and an optional message"
                            .to_string(),
                    },
                    span.clone(),
                    "checker must reject an assertion with the wrong arity",
                ));
                return (
                    HirExprKind::Unsupported(
                        "`assert` takes a condition and an optional message".into(),
                    ),
                    ResolvedTy::Unit,
                );
            }
        };
        let condition_span = &condition.1;
        let text = hew_parser::fmt::format_expression(condition);

        let block_scope = self.ids.scope();
        self.push_scope();
        let mut statements = Vec::new();
        let mut operands_rendered = None;
        let holds = match comparison {
            Some((operands, op)) if self.defer_body_depth == 0 => {
                let (comparison, rendered) = self.bind_compared_operands(
                    operands,
                    op,
                    condition_span,
                    span,
                    &mut statements,
                );
                operands_rendered = Some((rendered, op));
                comparison
            }
            _ => self.lower_expr(condition, IntentKind::Read),
        };

        let guard = self.assertion_guard(holds, &text, message, operands_rendered, span);
        statements.push(HirStmt {
            node: self.ids.node(),
            kind: HirStmtKind::Expr(guard),
            span: span.clone(),
        });
        self.pop_scope();

        (
            HirExprKind::Block(HirBlock {
                node: self.ids.node(),
                scope: block_scope,
                statements,
                tail: None,
                ty: ResolvedTy::Unit,
                span: span.clone(),
                exit: None,
                continues: false,
            }),
            ResolvedTy::Unit,
        )
    }

    /// Bind both compared operands once, left then right, and rebuild the
    /// comparison from the bindings through the same user-impl or structural
    /// path a written comparison takes. Returns the comparison and both
    /// operands rendered for the report.
    fn bind_compared_operands(
        &mut self,
        operands: [BinaryOperand<'_>; 2],
        op: BinaryOp,
        condition_span: &Span,
        span: &Span,
        statements: &mut Vec<HirStmt>,
    ) -> (HirExpr, [HirExpr; 2]) {
        let mut refs = Vec::with_capacity(2);
        for (role, operand) in ["left", "right"].into_iter().zip(operands) {
            let operand_span = operand.span();
            let operand_key = self.mk_key(operand_span);
            let rendering = self
                .unrendered_assertion_operands
                .contains(&operand_key)
                .then(|| self.checked_expr_type(&operand_key).map(Cow::into_owned))
                .flatten();
            let value = self.lower_binary_operand(operand, IntentKind::Read);
            let ty = value.ty.clone();
            let name = format!("__hew_assert_{role}_{}", self.ids.binding().0);
            let binding = self.bind(name.clone(), ty.clone(), false, operand_span.clone());
            let id = binding.id;
            statements.push(HirStmt {
                node: self.ids.node(),
                kind: HirStmtKind::Let(binding, Some(value)),
                span: operand_span.clone(),
            });
            refs.push((name, id, ty, operand_span.clone(), rendering));
        }
        let reference = |ctx: &mut Self, index: usize| {
            let (name, id, ty, operand_span, _) = &refs[index];
            ctx.make_binding_ref(
                name.clone(),
                *id,
                ty.clone(),
                IntentKind::Read,
                operand_span.clone(),
            )
        };
        let left_ref = reference(self, 0);
        let right_ref = reference(self, 1);
        let comparison_key = self.mk_key(condition_span);
        let comparison =
            if let Some(dispatch) = self.user_comparison_dispatch.get(&comparison_key).cloned() {
                self.lower_user_comparison_dispatch(
                    &dispatch,
                    op,
                    left_ref,
                    right_ref,
                    condition_span.clone(),
                )
            } else {
                self.make_expr(
                    HirExprKind::binary(left_ref, op, right_ref),
                    ResolvedTy::Bool,
                    IntentKind::Read,
                    condition_span.clone(),
                )
            };
        let rendered = [0, 1].map(|index| {
            let value = reference(self, index);
            let rendering = refs[index].4.clone();
            self.render_assertion_operand(value, rendering.as_ref(), span)
        });
        (comparison, rendered)
    }

    /// The failure report: the condition text, the message on the failure
    /// branch, and the rendered operands of a comparison.
    fn assertion_report(
        &mut self,
        text: &str,
        message: Option<&Spanned<Expr>>,
        operands: Option<[HirExpr; 2]>,
        span: &Span,
    ) -> HirExpr {
        let mut report =
            self.build_string_literal_expr(format!("assertion failed: {text}"), span.clone());
        if let Some(message) = message {
            let separator = self.build_string_literal_expr(": ".to_string(), span.clone());
            let message = self.lower_expr(message, IntentKind::Read);
            report =
                self.build_catalog_call("string_concat", vec![report, separator], span.clone());
            report = self.build_catalog_call("string_concat", vec![report, message], span.clone());
        }
        if let Some([left, right]) = operands {
            for (label, rendered) in [("\n  left: ", left), ("\n right: ", right)] {
                let label = self.build_string_literal_expr(label.to_string(), span.clone());
                report =
                    self.build_catalog_call("string_concat", vec![report, label], span.clone());
                report =
                    self.build_catalog_call("string_concat", vec![report, rendered], span.clone());
            }
        }
        report
    }

    /// `if !holds { panic(report) }`, retaining compared values separately in
    /// the typed fault so editors can show a diff without parsing report text.
    pub(super) fn assertion_guard(
        &mut self,
        holds: HirExpr,
        text: &str,
        message: Option<&Spanned<Expr>>,
        operands: Option<([HirExpr; 2], BinaryOp)>,
        span: &Span,
    ) -> HirExpr {
        let then_scope = self.ids.scope();
        self.push_scope();
        let mut statements = Vec::new();
        let panic_call = if let Some((rendered, operator)) = operands {
            let mut bindings = Vec::with_capacity(2);
            for (role, value) in ["left", "right"].into_iter().zip(rendered) {
                let name = format!("__hew_assert_rendered_{role}_{}", self.ids.binding().0);
                let binding = self.bind(name.clone(), ResolvedTy::String, false, span.clone());
                let id = binding.id;
                statements.push(HirStmt {
                    node: self.ids.node(),
                    kind: HirStmtKind::Let(binding, Some(value)),
                    span: span.clone(),
                });
                bindings.push((name, id));
            }
            let report_refs = [0, 1].map(|index| {
                let (name, id) = &bindings[index];
                self.make_binding_ref(
                    name.clone(),
                    *id,
                    ResolvedTy::String,
                    IntentKind::Read,
                    span.clone(),
                )
            });
            let report = self.assertion_report(text, message, Some(report_refs), span);
            let operator = self.build_string_literal_expr(operator.to_string(), span.clone());
            let payload_refs = [0, 1].map(|index| {
                let (name, id) = &bindings[index];
                self.make_binding_ref(
                    name.clone(),
                    *id,
                    ResolvedTy::String,
                    IntentKind::Read,
                    span.clone(),
                )
            });
            let [left, right] = payload_refs;
            self.build_catalog_call(
                "assertion_panic",
                vec![report, operator, left, right],
                span.clone(),
            )
        } else {
            let report = self.assertion_report(text, message, None, span);
            self.build_catalog_call("panic", vec![report], span.clone())
        };
        self.pop_scope();
        let then_block = HirExpr {
            node: self.ids.node(),
            site: self.ids.site(),
            ty: ResolvedTy::Never,
            intent: IntentKind::Read,
            kind: HirExprKind::Block(HirBlock {
                node: self.ids.node(),
                scope: then_scope,
                statements,
                tail: Some(Box::new(panic_call)),
                ty: ResolvedTy::Never,
                span: span.clone(),
                exit: None,
                continues: false,
            }),
            span: span.clone(),
        };
        let fails = self.make_expr(
            HirExprKind::Unary {
                op: hew_parser::ast::UnaryOp::Not,
                operand: Box::new(holds),
                operand_ty: ResolvedTy::Bool,
            },
            ResolvedTy::Bool,
            IntentKind::Read,
            span.clone(),
        );
        self.make_expr(
            HirExprKind::If {
                condition: Box::new(fails),
                then_expr: Box::new(then_block),
                else_expr: None,
            },
            ResolvedTy::Unit,
            IntentKind::Read,
            span.clone(),
        )
    }

    /// Render one compared operand for an assertion report: structurally,
    /// as `{:?}` renders a value, or by name for a type the checker found has
    /// no structural rendering.
    fn render_assertion_operand(
        &mut self,
        value: HirExpr,
        unrendered: Option<&hew_types::Ty>,
        span: &Span,
    ) -> HirExpr {
        match unrendered {
            Some(ty) => {
                self.build_string_literal_expr(format!("<{}>", ty.user_facing()), span.clone())
            }
            // A string already is its rendering, and a scalar renders
            // through its `to_string_*` builtin as it does everywhere.
            None => {
                if value.ty == ResolvedTy::String {
                    value
                } else if let Some(plan) =
                    hew_types::type_facts::BuiltinDisplayPlan::scalar(&value.ty)
                {
                    self.lower_builtin_display(value, plan, span.clone())
                } else {
                    self.build_structural_format_call(value, span.clone())
                }
            }
        }
    }

    /// Lower an `Expr::InterpolatedString` to its segments, appended left to
    /// right onto one accumulator. Builtin scalars render in place; other
    /// values append their `Display::fmt(…)` result. Empty interpolations
    /// collapse to the empty-string literal, and a lone literal or string
    /// segment stands for itself.
    pub(super) fn lower_interpolated_string(
        &mut self,
        parts: &[StringPart],
    ) -> (HirExprKind, ResolvedTy) {
        let mut segments = Vec::with_capacity(parts.len());
        for part in parts {
            match part {
                StringPart::Literal(text) => {
                    if !text.is_empty() {
                        segments.push(HirInterpolationSegment::Literal(text.clone()));
                    }
                }
                StringPart::Expr((expr, expr_span)) => {
                    let authored =
                        self.lower_expr(&(expr.clone(), expr_span.clone()), IntentKind::Read);

                    let anchor_site = self.ids.site();
                    let value =
                        self.subsumed_value(anchor_site, expr_span, IntentKind::Read, authored);
                    let segment = if segments.is_empty() {
                        HirInterpolationSegment::Append {
                            family: hew_types::RuntimeCallFamily::StringAppend,
                            value: Box::new(self.lower_display_dispatch(value, expr_span.clone())),
                        }
                    } else {
                        let dispatch_ty = value.ty.clone();
                        self.interpolation_segment(value, dispatch_ty, expr_span.clone())
                    };
                    segments.push(segment);
                }
                StringPart::StructuralExpr((expr, expr_span)) => {
                    let authored =
                        self.lower_expr(&(expr.clone(), expr_span.clone()), IntentKind::Read);

                    let anchor_site = self.ids.site();
                    let value =
                        self.subsumed_value(anchor_site, expr_span, IntentKind::Read, authored);
                    let dispatch_ty = match self
                        .interpolation_display_types
                        .get(&self.mk_key(expr_span))
                        .map(|ty| self.checked_fact_type(ty))
                        .transpose()
                    {
                        Ok(dispatch_ty) => dispatch_ty,
                        Err(error) => {
                            self.diagnostics.push(HirDiagnostic::new(
                                HirDiagnosticKind::CheckerBoundaryViolation {
                                    name: "interpolation".to_string(),
                                    reason: error.to_string(),
                                },
                                expr_span.clone(),
                                "the type this interpolation displays is not settled",
                            ));
                            None
                        }
                    };
                    let segment = if let Some(dispatch_ty) = dispatch_ty {
                        if segments.is_empty() {
                            HirInterpolationSegment::Append {
                                family: hew_types::RuntimeCallFamily::StringAppend,
                                value: Box::new(self.lower_display_dispatch_for_type(
                                    value,
                                    dispatch_ty,
                                    expr_span.clone(),
                                )),
                            }
                        } else {
                            self.interpolation_segment(value, dispatch_ty, expr_span.clone())
                        }
                    } else {
                        HirInterpolationSegment::Append {
                            family: hew_types::RuntimeCallFamily::StringAppend,
                            value: Box::new(
                                self.build_structural_format_call(value, expr_span.clone()),
                            ),
                        }
                    };
                    segments.push(segment);
                }
            }
        }
        if segments.len() > 1 {
            return (HirExprKind::Interpolation { segments }, ResolvedTy::String);
        }
        let kind = match segments.pop() {
            None => HirExprKind::Literal(HirLiteral::String(String::new())),
            Some(HirInterpolationSegment::Literal(text)) => {
                HirExprKind::Literal(HirLiteral::String(text))
            }
            // The caller re-wraps `(kind, ty)` with its own site, so returning
            // the segment's kind directly would drop that segment's site along
            // with every side table keyed on it (a generic `Display` impl
            // records its per-instantiation type arguments there). Keep the
            // segment whole inside a transparent subsumed value.
            Some(HirInterpolationSegment::Append {
                family: hew_types::RuntimeCallFamily::StringAppend,
                value,
            }) => HirExprKind::SubsumedValue { source: value },
            Some(segment) => HirExprKind::Interpolation {
                segments: vec![segment],
            },
        };
        (kind, ResolvedTy::String)
    }

    /// Append a builtin scalar in place; render any other value first.
    fn interpolation_segment(
        &mut self,
        value: HirExpr,
        dispatch_ty: ResolvedTy,
        span: Span,
    ) -> HirInterpolationSegment {
        let append = self
            .display_facts
            .builtin_display_plan(&dispatch_ty)
            .and_then(|plan| plan.append());
        if let Some((family, argument_ty)) = append {
            if self.require_display_binding(span.clone()).is_none() {
                return HirInterpolationSegment::Append {
                    family: hew_types::RuntimeCallFamily::StringAppend,
                    value: Box::new(self.unsupported_expr(
                        span,
                        "f-string display dispatch: invalid display lang-item",
                    )),
                };
            }
            return HirInterpolationSegment::Append {
                family,
                value: Box::new(self.numeric_argument(value, argument_ty, span)),
            };
        }
        HirInterpolationSegment::Append {
            family: hew_types::RuntimeCallFamily::StringAppend,
            value: Box::new(self.lower_display_dispatch_for_type(value, dispatch_ty, span)),
        }
    }
}
