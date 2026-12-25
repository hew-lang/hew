//! Postfix `?`, result coercion and scope recovery lowering.

use super::*;
use hew_parser::ast::Ident;

/// The checked item shape and its failure domain. A local generator
/// declaring `fails ActorError<E>` still owns the entire error payload.
#[derive(Debug, Clone)]
pub(super) enum FailingGenerator {
    Local(ResolvedTy),
    Actor(ResolvedTy),
}

/// Where a failing `?` takes its error.
pub(super) enum TryExit {
    /// `return Err(e)` from a body returning this `Result`.
    Return(ResolvedTy),
    /// Yield `Err(e)` as the last item of a failing generator with this item
    /// type, then complete it.
    GeneratorItem(FailingGenerator),
}

/// A variant of the prelude `Result`.
#[derive(Clone, Copy)]
pub(super) enum ResultVariant {
    Ok,
    Err,
}

impl LowerCtx<'_> {
    pub(super) fn missing_recovery_fact(
        &mut self,
        span: &std::ops::Range<usize>,
        construct: impl Into<String>,
    ) -> (HirExprKind, ResolvedTy) {
        self.missing_checked_fact(span.clone(), construct, "question-operator");
        (
            HirExprKind::Unsupported("unsupported `?` expression".into()),
            ResolvedTy::Unit,
        )
    }

    /// A `?` whose enclosing body cannot take its exit. The checker refuses
    /// every such `?` (`E_NO_FAILURE_EDGE`, or the absence rule), so reaching
    /// one here breaks its contract.
    fn postfix_try_boundary(
        &mut self,
        span: &std::ops::Range<usize>,
        reason: &str,
    ) -> (HirExprKind, ResolvedTy) {
        self.diagnostics.push(HirDiagnostic::new(
            HirDiagnosticKind::CheckerBoundaryViolation {
                name: "`?` expression".to_string(),
                reason: reason.to_string(),
            },
            span.clone(),
            "the checker admits `?` only where its enclosing body can take the exit",
        ));
        (
            HirExprKind::Unsupported("unsupported `?` expression".into()),
            ResolvedTy::Unit,
        )
    }

    /// Carry an error payload across the failure edge at `edge_span` by the
    /// checker-selected conversion into `target`, the enclosing error type.
    pub(super) fn apply_error_conversion(
        &mut self,
        value: HirExpr,
        target: &ResolvedTy,
        edge_span: &Span,
    ) -> HirExpr {
        if value.ty == ResolvedTy::Never {
            return value;
        }
        let conversion = self.error_conversions.get(&self.mk_key(edge_span)).cloned();
        match conversion {
            Some(hew_types::ErrorConversion::Same) => value,
            Some(hew_types::ErrorConversion::Erase(coercion)) => {
                self.wrap_dyn_coercion(value, &coercion, IntentKind::Consume, edge_span.clone())
            }
            Some(hew_types::ErrorConversion::From { method }) => {
                self.lower_from_conversion(method, value, target, edge_span)
            }
            Some(hew_types::ErrorConversion::Variant { index }) => {
                let ResolvedTy::Named { head, .. } = target else {
                    return self.error_conversion_boundary(value, edge_span, "variant target");
                };
                // The edge's error type is a declared enum: its constructor
                // owner is the declaration's rendered path.
                let Some(declaration) = head.declaration(&self.defs) else {
                    return self.error_conversion_boundary(value, edge_span, "variant target");
                };
                let owner = self.defs.path(declaration.declaration()).to_string();

                self.synthetic_variant_ctor(
                    &owner,
                    index as usize,
                    Some(vec![("0".to_string(), value)]),
                    target.clone(),
                    edge_span,
                )
            }
            Some(hew_types::ErrorConversion::Binder(call)) => {
                let args = LoweredCallArgs {
                    args: vec![value],
                    evaluation_order: Vec::new(),
                };
                let kind = self.make_binder_trait_call(&call, args, target.clone(), edge_span);
                HirExpr {
                    node: self.ids.node(),
                    site: self.ids.site(),
                    ty: target.clone(),
                    intent: IntentKind::Consume,
                    kind,
                    span: edge_span.clone(),
                }
            }
            None => self.error_conversion_boundary(value, edge_span, "no checked conversion"),
        }
    }

    fn error_conversion_boundary(
        &mut self,
        value: HirExpr,
        edge_span: &Span,
        reason: &str,
    ) -> HirExpr {
        self.diagnostics.push(HirDiagnostic::new(
            HirDiagnosticKind::CheckerBoundaryViolation {
                name: "failure edge".to_string(),
                reason: format!("{reason} at this edge"),
            },
            edge_span.clone(),
            "the checker must select the conversion at every failure edge",
        ));
        value
    }

    /// A static call to the selected `From.from` impl method.
    fn lower_from_conversion(
        &mut self,
        method: hew_types::DefId,
        value: HirExpr,
        target: &ResolvedTy,
        span: &Span,
    ) -> HirExpr {
        let entry = self
            .registered_impl_method_symbol(method)
            .and_then(|symbol| {
                let entry = self.fn_registry.get(&symbol)?;
                Some((symbol, entry.id, entry.params.clone()))
            });
        let Some((symbol, id, param_tys)) = entry else {
            self.diagnostics.push(HirDiagnostic::new(
                HirDiagnosticKind::CallableUnsupportedInMir {
                    name: self.defs.path(method).to_string(),
                },
                span.clone(),
                "the selected `From` conversion has no registered HIR body",
            ));
            return value;
        };
        let call_site = self.ids.site();
        self.record_free_fn_call_type_args(&symbol, Some(&method), span, call_site);
        let callee = HirExpr {
            node: self.ids.node(),
            site: self.ids.site(),
            ty: ResolvedTy::Function {
                capabilities: hew_types::CallableCapabilities::FUNCTION_ITEM,
                params: param_tys,
                ret: Box::new(target.clone()),
            },
            intent: IntentKind::Read,
            kind: HirExprKind::BindingRef {
                name: symbol,
                resolved: ResolvedRef::Item(id),
            },
            span: span.clone(),
        };
        HirExpr {
            node: self.ids.node(),
            site: call_site,
            ty: target.clone(),
            intent: IntentKind::Consume,
            kind: HirExprKind::Call {
                target: hew_types::CallTarget::ImplMethod(method),
                callee: Box::new(callee),
                args: vec![value],
                evaluation_order: Vec::new(),
            },
            span: span.clone(),
        }
    }

    /// Wrap a function-tail expression in `Ok(value)` for the checker-marked
    /// tail Ok-coercion (`TypeCheckOutput::tail_ok_coercions`). `value` is the
    /// lowered tail, typed as the `Ok` payload; the result is the enclosing
    /// function's declared `Result<Ok, Err>` return type, taken from
    /// `current_return_type` (the same authority the `?` desugar uses to build
    /// its `Err(..)` return). Fails closed if the `Result::Ok` variant is
    /// missing from the ctor registry or the return type is not a `Result`.
    pub(super) fn wrap_tail_ok(
        &mut self,
        value: HirExpr,
        span: &std::ops::Range<usize>,
    ) -> HirExpr {
        let Some(return_ty) = self.current_return_type.clone() else {
            self.missing_checked_fact(
                span.clone(),
                "tail Ok-coercion without an enclosing return type",
                "tail-ok-coercion",
            );
            return value;
        };
        if Self::resolved_result_parts(&return_ty).is_none() {
            self.missing_checked_fact(
                span.clone(),
                "tail Ok-coercion on a non-Result return type",
                "tail-ok-coercion",
            );
            return value;
        }
        let Some((_, ok_idx)) = self.builtin_variant_predicate(BuiltinType::Result, "Ok", span)
        else {
            // `builtin_variant_predicate` already recorded a diagnostic.
            return value;
        };

        self.synthetic_variant_ctor(
            "Result",
            ok_idx,
            Some(vec![("0".to_string(), value)]),
            return_ty,
            span,
        )
    }

    /// `value` as the `Ok` or `Err` of `result_ty`.
    pub(super) fn wrap_result_variant(
        &mut self,
        value: HirExpr,
        result_ty: &ResolvedTy,
        variant: ResultVariant,
        span: &Span,
    ) -> HirExpr {
        let name = match variant {
            ResultVariant::Ok => "Ok",
            ResultVariant::Err => "Err",
        };
        let Some((_, index)) = self.builtin_variant_predicate(BuiltinType::Result, name, span)
        else {
            return value;
        };

        self.synthetic_variant_ctor(
            "Result",
            index,
            Some(vec![("0".to_string(), value)]),
            result_ty.clone(),
            span,
        )
    }

    /// A failing generator's error exit: yield the error, converted across the
    /// edge at `span`, as the item `Err(e)`, then complete.
    pub(super) fn failing_generator_exit(
        &mut self,
        error: HirExpr,
        generator: &FailingGenerator,
        span: &Span,
    ) -> HirExpr {
        if error.ty == ResolvedTy::Never {
            return error;
        }
        let (FailingGenerator::Local(item_ty) | FailingGenerator::Actor(item_ty)) = generator;
        let Some((_, target)) = Self::resolved_result_parts(item_ty) else {
            return self.error_conversion_boundary(error, span, "failing generator item");
        };
        let error = if matches!(generator, FailingGenerator::Actor(_)) {
            let ResolvedTy::Named { args, .. } = target else {
                return self.error_conversion_boundary(error, span, "actor stream error");
            };
            let [declared, _] = args.as_slice() else {
                return self.error_conversion_boundary(error, span, "actor stream error arguments");
            };
            let Some((owner, index, _)) = self.lookup_variant_ctor("Failed", Some(target)) else {
                return self.error_conversion_boundary(error, span, "ActorError.Failed");
            };
            let converted = self.apply_error_conversion(error, declared, span);
            self.synthetic_variant_ctor(
                &owner,
                index,
                Some(vec![("0".to_string(), converted)]),
                target.clone(),
                span,
            )
        } else {
            self.apply_error_conversion(error, target, span)
        };
        let item = self.wrap_result_variant(error, item_ty, ResultVariant::Err, span);
        let yield_item = HirExpr {
            node: self.ids.node(),
            site: self.ids.site(),
            ty: ResolvedTy::Unit,
            intent: IntentKind::Read,
            kind: HirExprKind::Yield {
                value: Some(Box::new(item)),
                yield_ty: item_ty.clone(),
            },
            span: span.clone(),
        };
        let statements = vec![
            HirStmt {
                node: self.ids.node(),
                kind: HirStmtKind::Expr(yield_item),
                span: span.clone(),
            },
            HirStmt {
                node: self.ids.node(),
                kind: HirStmtKind::Expr(HirExpr {
                    node: self.ids.node(),
                    site: self.ids.site(),
                    ty: ResolvedTy::Never,
                    intent: IntentKind::Read,
                    kind: HirExprKind::Return {
                        value: None,
                        failure: true,
                    },
                    span: span.clone(),
                }),
                span: span.clone(),
            },
        ];
        let block = HirBlock {
            node: self.ids.node(),
            scope: self.ids.scope(),
            statements,
            tail: None,
            ty: ResolvedTy::Unit,
            span: span.clone(),
            exit: None,
            continues: false,
        };
        HirExpr {
            node: self.ids.node(),
            site: self.ids.site(),
            ty: ResolvedTy::Unit,
            intent: IntentKind::Read,
            kind: HirExprKind::Block(block),
            span: span.clone(),
        }
    }

    pub(super) fn apply_result_return_coercion(&mut self, value: HirExpr, span: &Span) -> HirExpr {
        if value.ty == ResolvedTy::Never {
            return value;
        }
        if matches!(value.ty, ResolvedTy::Task(_))
            && self
                .result_return_coercions
                .contains_key(&self.mk_key(span))
        {
            self.diagnostics.push(HirDiagnostic::new(HirDiagnosticKind::TaskCannotEscape, span.clone(),
                "a `Task<T>` handle cannot escape inside a Result return; await it inside its scope"));
        }
        match self.result_return_coercions.get(&self.mk_key(span)) {
            Some(hew_types::ResultReturnKind::Success) => self.wrap_tail_ok(value, span),
            Some(hew_types::ResultReturnKind::Error) => {
                let Some(return_ty) = self
                    .current_return_type
                    .clone()
                    .filter(|ty| Self::resolved_result_parts(ty).is_some())
                else {
                    self.missing_checked_fact(
                        span.clone(),
                        "error return without an enclosing Result type",
                        "result-return",
                    );
                    return value;
                };
                let Some((_, index)) =
                    self.builtin_variant_predicate(BuiltinType::Result, "Err", span)
                else {
                    return value;
                };

                self.synthetic_variant_ctor(
                    "Result",
                    index,
                    Some(vec![("0".to_string(), value)]),
                    return_ty,
                    span,
                )
            }
            None => value,
        }
    }

    /// Bind a handler's error payload. A named binder takes the checker's
    /// identity; the wildcard `_` is unreadable, so it gets none, but still
    /// owns the payload so cleanup matches a named binder.
    fn bind_handler_error(
        &mut self,
        name: Option<Ident>,
        ty: ResolvedTy,
        span: &Span,
    ) -> HirBinding {
        match name {
            Some(name) => self.bind_checked(name.to_string(), ty, false, span.clone()),
            None => self.bind("_".to_string(), ty, false, span.clone()),
        }
    }

    pub(super) fn lower_scope_recovery(
        &mut self,
        operand: &Spanned<Expr>,
        body: &Spanned<Expr>,
        name: Option<Ident>,
        binding_span: &Span,
        failure_ty: ResolvedTy,
        span: &Span,
    ) -> (HirExprKind, ResolvedTy) {
        let scope = self.lower_expr(operand, IntentKind::Read);
        if !matches!(
            scope.kind,
            HirExprKind::Scope { .. } | HirExprKind::ScopeDeadline { .. }
        ) {
            return self
                .missing_recovery_fact(span, "checked scope recovery lacks a scope operand");
        }
        let Some(result_ty) = self.checker_expr_resolved_ty(span, "scope recovery") else {
            return self.missing_recovery_fact(span, "missing checked scope recovery result");
        };

        self.push_scope();
        let error = self.bind_handler_error(name, failure_ty, binding_span);
        let handler = self.lower_expr(body, IntentKind::Read);
        self.pop_scope();
        (
            HirExprKind::ScopeRecovery {
                scope: Box::new(scope),
                error,
                handler: Box::new(handler),
            },
            result_ty,
        )
    }

    /// Normalize source-local recovery into the same typed variant branch as
    /// match. SIR decides payload transfers and cleanup; HIR supplies only
    /// the resolved types, variant identity, bindings and lexical bodies.
    pub(super) fn lower_optional_chain(
        &mut self,
        receiver: &Spanned<Expr>,
        body: &Spanned<Expr>,
        span: &Span,
    ) -> (HirExprKind, ResolvedTy) {
        let Some(hew_types::check::RecoveryKind::OptionalChain {
            flatten,
            consumes_receiver,
        }) = self.recovery_kinds.get(&self.mk_key(span)).cloned()
        else {
            return self.missing_recovery_fact(span, "missing checked optional chain semantics");
        };
        let scrutinee = self.lower_expr(
            receiver,
            if consumes_receiver {
                IntentKind::Consume
            } else {
                IntentKind::Borrow
            },
        );
        if scrutinee.ty == ResolvedTy::Never {
            return scrutinee.into_parts();
        }
        let Some(payload) = Self::resolved_option_inner(&scrutinee.ty).cloned() else {
            return self.missing_recovery_fact(span, "optional chain receiver without Option type");
        };
        let Some(result_ty) = self.checker_expr_resolved_ty(span, "optional chain") else {
            return self.missing_recovery_fact(span, "optional chain result type missing");
        };

        let Some((some_predicate, some_idx)) =
            self.builtin_variant_predicate(BuiltinType::Option, "Some", span)
        else {
            return self.missing_recovery_fact(span, "optional chain Some identity");
        };
        let Some((none_predicate, none_idx)) =
            self.builtin_variant_predicate(BuiltinType::Option, "None", span)
        else {
            return self.missing_recovery_fact(span, "optional chain None identity");
        };
        let binding = self.ids.binding();
        let value = self.synthetic_binding_ref("__hew_chain_value", binding, payload.clone(), span);
        self.chain_values.push(value);
        let mut some_body = self.lower_expr(body, IntentKind::Read);
        self.chain_values.pop();
        if !flatten {
            some_body = self.synthetic_variant_ctor(
                "Option",
                some_idx,
                Some(vec![("0".into(), some_body)]),
                result_ty.clone(),
                span,
            );
        }
        let none_body =
            self.synthetic_variant_ctor("Option", none_idx, None, result_ty.clone(), span);
        let arms = vec![
            HirMatchArm {
                scope: Some(self.ids.scope()),
                predicate: some_predicate,
                bindings: vec![HirMatchArmBinding {
                    span: span.clone(),
                    binding,
                    field_idx: 0,
                    name: "__hew_chain_value".into(),
                    ty: payload,
                    origin: crate::BindingOrigin::Synthetic,
                }],
                payload_predicates: Vec::new(),
                payload_variant_predicates: Vec::new(),
                pattern_bindings: Vec::new(),
                guard: None,
                body: some_body,
                takes_scrutinee: false,
                span: body.1.clone(),
            },
            HirMatchArm {
                scope: None,
                predicate: none_predicate,
                bindings: Vec::new(),
                payload_predicates: Vec::new(),
                payload_variant_predicates: Vec::new(),
                pattern_bindings: Vec::new(),
                guard: None,
                body: none_body,
                takes_scrutinee: false,
                span: span.clone(),
            },
        ];
        (
            HirExprKind::Match {
                scrutinee: Box::new(scrutinee),
                arms,
            },
            result_ty,
        )
    }

    /// Lower the body that replaces a failed operand, with the error its
    /// handler names bound inside it. A `??` default has no error.
    fn lower_recovery_body(
        &mut self,
        body: &Spanned<Expr>,
        error: Option<(&Spanned<Option<Ident>>, ResolvedTy)>,
    ) -> (Vec<HirMatchArmBinding>, HirExpr) {
        self.push_scope();
        let bindings = error
            .map(|((name, binding_span), ty)| {
                let binding = self.bind_handler_error(*name, ty.clone(), binding_span);
                HirMatchArmBinding {
                    span: binding.span.clone(),
                    binding: binding.id,
                    field_idx: 0,
                    name: binding.name.clone(),
                    ty,
                    origin: binding.origin,
                }
            })
            .into_iter()
            .collect();
        let value = self.lower_expr(body, IntentKind::Read);
        self.pop_scope();
        (bindings, value)
    }

    pub(super) fn lower_local_recovery(
        &mut self,
        operand: &Spanned<Expr>,
        body: &Spanned<Expr>,
        error: Option<&Spanned<Option<Ident>>>,
        span: &Span,
    ) -> (HirExprKind, ResolvedTy) {
        let Some(recovery) = self.recovery_kinds.get(&self.mk_key(span)).cloned() else {
            return self.missing_recovery_fact(span, "missing checked recovery semantics");
        };
        if let hew_types::check::RecoveryKind::Scope { failure_ty } = recovery {
            let Some((name, binding_span)) = error else {
                return self.missing_recovery_fact(span, "scope recovery requires an error binder");
            };
            return self.lower_scope_recovery(operand, body, *name, binding_span, failure_ty, span);
        }
        let scrutinee = self.lower_expr(operand, IntentKind::Read);
        if scrutinee.ty == ResolvedTy::Never {
            return scrutinee.into_parts();
        }

        let (builtin, success, failure, payload, error_ty) = if error.is_some() {
            let Some((ok, err)) = Self::resolved_result_parts(&scrutinee.ty) else {
                return self.missing_recovery_fact(span, "handle operand without a Result type");
            };
            (
                BuiltinType::Result,
                "Ok",
                "Err",
                ok.clone(),
                Some(err.clone()),
            )
        } else {
            let Some(some) = Self::resolved_option_inner(&scrutinee.ty) else {
                return self.missing_recovery_fact(span, "default operand without an Option type");
            };
            (BuiltinType::Option, "Some", "None", some.clone(), None)
        };
        let Some((success_predicate, _)) = self.builtin_variant_predicate(builtin, success, span)
        else {
            return self.missing_recovery_fact(span, "recovery success variant identity");
        };
        let Some((failure_predicate, _)) = self.builtin_variant_predicate(builtin, failure, span)
        else {
            return self.missing_recovery_fact(span, "recovery failure variant identity");
        };
        let success_binding = self.ids.binding();
        let success_body = self.synthetic_binding_ref(
            "__hew_recovery_value",
            success_binding,
            payload.clone(),
            span,
        );
        let (error_bindings, failure_body) = self.lower_recovery_body(body, error.zip(error_ty));
        let arms = vec![
            HirMatchArm {
                scope: Some(self.ids.scope()),
                predicate: success_predicate,
                bindings: vec![HirMatchArmBinding {
                    span: span.clone(),
                    binding: success_binding,
                    field_idx: 0,
                    name: "__hew_recovery_value".to_string(),
                    ty: payload.clone(),
                    origin: crate::BindingOrigin::Synthetic,
                }],
                payload_predicates: Vec::new(),
                payload_variant_predicates: Vec::new(),
                pattern_bindings: Vec::new(),
                guard: None,
                body: success_body,
                takes_scrutinee: false,
                span: span.clone(),
            },
            HirMatchArm {
                scope: Some(self.ids.scope()),
                predicate: failure_predicate,
                bindings: error_bindings,
                payload_predicates: Vec::new(),
                payload_variant_predicates: Vec::new(),
                pattern_bindings: Vec::new(),
                guard: None,
                body: failure_body,
                takes_scrutinee: false,
                span: body.1.clone(),
            },
        ];
        (
            HirExprKind::Match {
                scrutinee: Box::new(scrutinee),
                arms,
            },
            payload,
        )
    }

    pub(super) fn lower_postfix_try(
        &mut self,
        inner: &Spanned<Expr>,
        span: &std::ops::Range<usize>,
    ) -> (HirExprKind, ResolvedTy) {
        let scrutinee = self.lower_expr(inner, IntentKind::Read);
        if scrutinee.ty == ResolvedTy::Never {
            return scrutinee.into_parts();
        }
        let scrutinee_ty = scrutinee.ty.clone();

        let Some(return_ty) = self.current_return_type.clone() else {
            return self
                .postfix_try_boundary(span, "`?` without an enclosing Result/Option return type");
        };

        if let (Some((ok_ty, err_ty)), Some(item_ty)) = (
            Self::resolved_result_parts(&scrutinee_ty),
            self.failing_generator_item.clone(),
        ) {
            let Some(result_ty) = self.checker_expr_resolved_ty(span, "`?` expression") else {
                return self.missing_recovery_fact(span, "`?` checker payload type is missing");
            };
            if &result_ty != ok_ty {
                return self.missing_recovery_fact(
                    span,
                    "`?` checker payload type disagrees with Result::Ok payload type",
                );
            }
            let err_ty = err_ty.clone();
            self.lower_result_postfix_try(
                scrutinee,
                result_ty,
                err_ty,
                TryExit::GeneratorItem(item_ty),
                span,
            )
        } else if let Some((ok_ty, err_ty)) = Self::resolved_result_parts(&scrutinee_ty) {
            if Self::resolved_result_parts(&return_ty).is_none() {
                return self
                    .postfix_try_boundary(span, "`?` in a body whose return type is not Result");
            }

            let Some(result_ty) = self.checker_expr_resolved_ty(span, "`?` expression") else {
                return self.missing_recovery_fact(span, "`?` checker payload type is missing");
            };
            if &result_ty != ok_ty {
                return self.missing_recovery_fact(
                    span,
                    format!(
                        "`?` checker payload type `{result_ty}` disagrees with Result::Ok payload type `{ok_ty}`",
                    ),
                );
            }
            self.lower_result_postfix_try(
                scrutinee,
                result_ty,
                err_ty.clone(),
                TryExit::Return(return_ty),
                span,
            )
        } else if let Some(some_ty) = Self::resolved_option_inner(&scrutinee_ty) {
            if Self::resolved_option_inner(&return_ty).is_none() {
                return self
                    .postfix_try_boundary(span, "`?` in a body whose return type is not Option");
            }

            let Some(result_ty) = self.checker_expr_resolved_ty(span, "`?` expression") else {
                return self.missing_recovery_fact(span, "`?` checker payload type is missing");
            };
            if &result_ty != some_ty {
                return self.missing_recovery_fact(
                    span,
                    format!(
                        "`?` checker payload type `{result_ty}` disagrees with Option::Some payload type `{some_ty}`",
                    ),
                );
            }
            self.lower_option_postfix_try(scrutinee, result_ty, return_ty, span)
        } else {
            self.missing_recovery_fact(span, "`?` scrutinee that is not Result or Option")
        }
    }

    pub(super) fn lower_result_postfix_try(
        &mut self,
        scrutinee: HirExpr,
        ok_ty: ResolvedTy,
        err_ty: ResolvedTy,
        exit: TryExit,
        span: &std::ops::Range<usize>,
    ) -> (HirExprKind, ResolvedTy) {
        let Some((ok_predicate, _)) =
            self.builtin_variant_predicate(BuiltinType::Result, "Ok", span)
        else {
            return self.missing_recovery_fact(span, "`?` Result.Ok predicate");
        };
        let Some((err_predicate, err_idx)) =
            self.builtin_variant_predicate(BuiltinType::Result, "Err", span)
        else {
            return self.missing_recovery_fact(span, "`?` Result.Err predicate");
        };

        let ok_binding = self.ids.binding();
        let err_binding = self.ids.binding();
        let ok_name = "__hew_try_ok";
        let err_name = "__hew_try_err";

        let ok_body = self.synthetic_binding_ref(ok_name, ok_binding, ok_ty.clone(), span);
        let err_payload = self.synthetic_binding_ref(err_name, err_binding, err_ty.clone(), span);
        let err_body = match exit {
            TryExit::Return(return_ty) => {
                let Some((_, target_err_ty)) = Self::resolved_result_parts(&return_ty) else {
                    return self.postfix_try_boundary(
                        span,
                        "`?` in a body whose return type is not Result",
                    );
                };
                let target_err_ty = target_err_ty.clone();
                let err_payload = self.apply_error_conversion(err_payload, &target_err_ty, span);
                let err_ctor = self.synthetic_variant_ctor(
                    "Result",
                    err_idx,
                    Some(vec![("0".to_string(), err_payload)]),
                    return_ty,
                    span,
                );
                self.synthetic_return_block_expr(err_ctor, span, true)
            }
            TryExit::GeneratorItem(item_ty) => {
                self.failing_generator_exit(err_payload, &item_ty, span)
            }
        };

        let arms = vec![
            HirMatchArm {
                scope: Some(self.ids.scope()),
                predicate: ok_predicate,
                bindings: vec![HirMatchArmBinding {
                    span: span.clone(),
                    binding: ok_binding,
                    field_idx: 0,
                    name: ok_name.to_string(),
                    ty: ok_ty.clone(),
                    origin: crate::BindingOrigin::Synthetic,
                }],
                payload_predicates: Vec::new(),
                payload_variant_predicates: Vec::new(),
                pattern_bindings: Vec::new(),
                guard: None,
                body: ok_body,
                takes_scrutinee: false,
                span: span.clone(),
            },
            HirMatchArm {
                scope: Some(self.ids.scope()),
                predicate: err_predicate,
                bindings: vec![HirMatchArmBinding {
                    span: span.clone(),
                    binding: err_binding,
                    field_idx: 0,
                    name: err_name.to_string(),
                    ty: err_ty,
                    origin: crate::BindingOrigin::Synthetic,
                }],
                payload_predicates: Vec::new(),
                payload_variant_predicates: Vec::new(),
                pattern_bindings: Vec::new(),
                guard: None,
                body: err_body,
                takes_scrutinee: false,
                span: span.clone(),
            },
        ];

        (
            HirExprKind::Match {
                scrutinee: Box::new(scrutinee),
                arms,
            },
            ok_ty,
        )
    }

    pub(super) fn lower_option_postfix_try(
        &mut self,
        scrutinee: HirExpr,
        some_ty: ResolvedTy,
        return_ty: ResolvedTy,
        span: &std::ops::Range<usize>,
    ) -> (HirExprKind, ResolvedTy) {
        let Some((some_predicate, _)) =
            self.builtin_variant_predicate(BuiltinType::Option, "Some", span)
        else {
            return self.missing_recovery_fact(span, "`?` Option.Some predicate");
        };
        let Some((none_predicate, none_idx)) =
            self.builtin_variant_predicate(BuiltinType::Option, "None", span)
        else {
            return self.missing_recovery_fact(span, "`?` Option.None predicate");
        };

        let some_binding = self.ids.binding();
        let some_name = "__hew_try_some";
        let some_body = self.synthetic_binding_ref(some_name, some_binding, some_ty.clone(), span);
        let none_ctor = self.synthetic_variant_ctor("Option", none_idx, None, return_ty, span);
        let none_body = self.synthetic_return_block_expr(none_ctor, span, false);

        let arms = vec![
            HirMatchArm {
                scope: Some(self.ids.scope()),
                predicate: some_predicate,
                bindings: vec![HirMatchArmBinding {
                    span: span.clone(),
                    binding: some_binding,
                    field_idx: 0,
                    name: some_name.to_string(),
                    ty: some_ty.clone(),
                    origin: crate::BindingOrigin::Synthetic,
                }],
                payload_predicates: Vec::new(),
                payload_variant_predicates: Vec::new(),
                pattern_bindings: Vec::new(),
                guard: None,
                body: some_body,
                takes_scrutinee: false,
                span: span.clone(),
            },
            HirMatchArm {
                scope: None,
                predicate: none_predicate,
                bindings: Vec::new(),
                payload_predicates: Vec::new(),
                payload_variant_predicates: Vec::new(),
                pattern_bindings: Vec::new(),
                guard: None,
                body: none_body,
                takes_scrutinee: false,
                span: span.clone(),
            },
        ];

        (
            HirExprKind::Match {
                scrutinee: Box::new(scrutinee),
                arms,
            },
            some_ty,
        )
    }
}
