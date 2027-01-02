//! Closure and generator-block lowering.

use super::*;

impl LowerCtx<'_> {
    pub(super) fn capture_metadata(&self, captures: &mut Vec<HirClosureCapture>, span: &Span) {
        if let Some(binding) = self.metadata_snapshot {
            captures.push(HirClosureCapture {
                binding,
                name: "$metadata".into(),
                use_span: span.clone(),
                ty: ResolvedTy::Bytes,
                acquisition: hew_types::ClosureCaptureAcquisition::Snapshot,
                access: hew_types::ClosureCaptureAccess::Read,
                consumption: hew_types::ClosureCaptureConsumption::Retained,
                is_send: true,
                is_sync: true,
            });
        }
    }

    pub(super) fn checked_actor_lambda_handle_ty(&mut self, span: &Span) -> ResolvedTy {
        if let Some(ty) = self.checker_expr_ty_if_present(span) {
            if ty.is_builtin(hew_types::BuiltinType::ActorFn)
                && matches!(&ty, ResolvedTy::Named { args, .. } if args.len() == 2)
            {
                return ty;
            }
        }
        self.diagnostics.push(HirDiagnostic::new(
            HirDiagnosticKind::CheckerBoundaryViolation {
                name: "actor lambda".into(),
                reason: "missing checked actor message and reply types".into(),
            },
            span.clone(),
            "actor lambda lowering requires its checked handle type",
        ));
        ResolvedTy::Unit
    }

    pub(super) fn closure_signature_from_ty(
        ty: &ResolvedTy,
    ) -> Option<(Vec<hew_types::CallableParameter<ResolvedTy>>, ResolvedTy)> {
        match ty.callable_body() {
            ResolvedTy::Function { params, ret, .. } | ResolvedTy::Closure { params, ret, .. } => {
                Some((params.clone(), ret.as_ref().clone()))
            }
            _ => None,
        }
    }

    pub(super) fn visible_outer_bindings(&self) -> HashMap<BindingId, OuterClosureBinding> {
        self.binding_scopes
            .iter()
            .flat_map(|scope| scope.iter())
            .map(|(id, binding)| (*id, binding.clone()))
            .collect()
    }

    /// Materialize the checker's exact generator capture set through checked
    /// binding identities. Send and construction consume the same facts.
    pub(super) fn collect_gen_captures(
        &mut self,
        producer: &hew_types::ty::EffectBody,
        outer_bindings: &HashMap<BindingId, OuterClosureBinding>,
        span: &Span,
    ) -> Vec<HirGenCapture> {
        let Some(facts) = self.generator_capture_facts.get(producer).cloned() else {
            self.diagnostics.push(HirDiagnostic::new(
                HirDiagnosticKind::CheckerBoundaryViolation {
                    name: "generator".into(),
                    reason: "missing checked capture set".into(),
                },
                span.clone(),
                "generator construction requires checked captures",
            ));
            return Vec::new();
        };
        let mut captures = Vec::with_capacity(facts.len());
        for fact in facts {
            let binding = self
                .lookup_captured(fact.binding_id)
                .and_then(|(id, ty)| outer_bindings.contains_key(&id).then_some((id, ty)));
            if let Some((binding, ty)) = binding {
                captures.push(HirGenCapture {
                    binding,
                    name: fact.name,
                    use_span: fact.use_span,
                    ty,
                    acquisition: fact.acquisition,
                    access: fact.access,
                    consumption: fact.consumption,
                    is_send: fact.is_send,
                    is_sync: fact.is_sync,
                });
            } else {
                self.diagnostics.push(HirDiagnostic::new(
                    HirDiagnosticKind::CheckerBoundaryViolation {
                        name: fact.name,
                        reason: "checked capture has no enclosing HIR binding".into(),
                    },
                    span.clone(),
                    "generator capture lost its checked binding identity",
                ));
            }
        }
        self.capture_metadata(&mut captures, span);
        captures
    }

    pub(super) fn lower_gen_block(
        &mut self,
        body: &Block,
        span: std::ops::Range<usize>,
    ) -> (HirExprKind, ResolvedTy) {
        let checker_key = self.mk_key(&span);
        let gen_ty = if let Some(ty) = self.checked_expr_type(&checker_key).map(Cow::into_owned) {
            match ResolvedTy::from_ty(&ty) {
                Ok(resolved) => self.restore_type_declaration_facts(resolved),
                Err(err) => {
                    self.diagnostics.push(HirDiagnostic::new(
                        HirDiagnosticKind::CheckerBoundaryViolation {
                            name: "gen block".to_string(),
                            reason: err.to_string(),
                        },
                        span.clone(),
                        "gen block type failed checker-boundary conversion",
                    ));
                    ResolvedTy::Named {
                        args: vec![ResolvedTy::Unit, ResolvedTy::Unit],
                        head: hew_types::TypeHead::Builtin(hew_types::BuiltinType::Generator),
                        is_opaque: false,
                    }
                }
            }
        } else {
            self.diagnostics.push(HirDiagnostic::new(
                HirDiagnosticKind::CheckerBoundaryViolation {
                    name: "gen block".to_string(),
                    reason: "expr_types has no entry for gen block site".to_string(),
                },
                span.clone(),
                "checker did not provide a Generator<Yield, Return> type for this gen block",
            ));
            ResolvedTy::Named {
                args: vec![ResolvedTy::Unit, ResolvedTy::Unit],
                head: hew_types::TypeHead::Builtin(hew_types::BuiltinType::Generator),
                is_opaque: false,
            }
        };

        let (yield_ty, return_ty) =
            Self::generator_yield_return_parts(&gen_ty).unwrap_or_else(|| {
                self.diagnostics.push(HirDiagnostic::new(
                    HirDiagnosticKind::CheckerBoundaryViolation {
                        name: "gen block".to_string(),
                        reason: format!("expected Generator<Yield, Return>, got {gen_ty:?}"),
                    },
                    span.clone(),
                    "gen block checker type did not have Generator<Yield, Return> shape",
                ));
                (ResolvedTy::Unit, ResolvedTy::Unit)
            });

        // Snapshot the enclosing scope BEFORE lowering the body so the
        // gen-block's own `let`/`var` bindings are excluded and only captured
        // outer locals are candidates. See `collect_gen_captures`.
        let outer_bindings = self.visible_outer_bindings();
        self.generator_yield_tys.push(yield_ty.clone());
        let enclosing_failing = self.failing_generator_item.take();
        let lowered_body = self.with_current_return_type(return_ty.clone(), |ctx| {
            let close = ctx.closing_brace_span(&span);
            ctx.lower_block_with_close(body, &return_ty, close)
        });
        self.failing_generator_item = enclosing_failing;
        self.generator_yield_tys.pop();
        let captures = self.collect_gen_captures(
            &hew_types::ty::EffectBody::GeneratorBlock(checker_key),
            &outer_bindings,
            &span,
        );

        (
            HirExprKind::GenBlock {
                body: lowered_body,
                yield_ty,
                return_ty,
                captures,
            },
            gen_ty,
        )
    }

    pub(super) fn generator_yield_return_parts(
        ty: &ResolvedTy,
    ) -> Option<(ResolvedTy, ResolvedTy)> {
        ty.generator_parts()
            .map(|(yields, returns)| (yields.clone(), returns.clone()))
    }

    pub(super) fn reject_closure_boundary(
        &mut self,
        span: std::ops::Range<usize>,
        reason: impl Into<String>,
    ) -> (HirExprKind, ResolvedTy) {
        self.diagnostics.push(HirDiagnostic::new(
            HirDiagnosticKind::CheckerBoundaryViolation {
                name: "closure literal".to_string(),
                reason: reason.into(),
            },
            span,
            "closure literal reached HIR without valid checker-owned facts",
        ));
        (HirExprKind::Literal(HirLiteral::Unit), ResolvedTy::Unit)
    }

    pub(super) fn lower_closure(
        &mut self,
        params: &[LambdaParam],
        body: &Spanned<Expr>,
        span: std::ops::Range<usize>,
    ) -> (HirExprKind, ResolvedTy) {
        let checker_key = self.mk_key(&span);
        let Some(ty) = self.checked_expr_type(&checker_key) else {
            return self.reject_closure_boundary(
                span,
                "expr_types has no callable type for closure literal span",
            );
        };
        let mut closure_ty = match ResolvedTy::from_ty(&ty) {
            Ok(ty) => self.restore_type_declaration_facts(ty),
            Err(error) => return self.reject_closure_boundary(span, error.to_string()),
        };
        let Some((signature_params, ret_ty)) = Self::closure_signature_from_ty(&closure_ty) else {
            return self.reject_closure_boundary(
                span,
                format!("expected Function/Closure type, got {closure_ty:?}"),
            );
        };
        if signature_params.len() != params.len() {
            return self.reject_closure_boundary(
                span,
                "checker callable signature does not match closure parameter count",
            );
        }
        let Some(checker_facts) = self.closure_capture_facts.get(&checker_key).cloned() else {
            return self.reject_closure_boundary(
                span,
                "closure_capture_facts has no record for closure literal span",
            );
        };
        let Some(escape_kind) = self
            .closure_escape_facts
            .get(&checker_key)
            .map(|fact| fact.kind)
        else {
            return self.reject_closure_boundary(
                span,
                "closure_escape_facts has no record for closure literal span",
            );
        };
        let captures = self.materialize_closure_captures(checker_facts, &span);
        // The descriptor and the acquisition must use the same storage types.
        let mut callable = &mut closure_ty;
        while let ResolvedTy::GenericCallable {
            callable: inner, ..
        } = callable
        {
            callable = inner;
        }
        if let ResolvedTy::Closure {
            captures: fields, ..
        } = callable
        {
            *fields = captures.iter().map(|capture| capture.ty.clone()).collect();
        }
        self.push_scope();
        let hir_params = params
            .iter()
            .zip(signature_params)
            .map(|(param, signature)| {
                let mut binding = self.bind_checked(
                    param.name.to_string(),
                    signature.ty,
                    false,
                    param.name_span.clone(),
                );
                binding.is_consume = signature.ownership == hew_types::ParameterOwnership::Consume;
                binding
            })
            .collect();
        let enclosing_failing = self.failing_generator_item.take();
        let lowered_body = self
            .with_current_return_type(ret_ty.clone(), |ctx| ctx.lower_expr(body, IntentKind::Read));
        self.failing_generator_item = enclosing_failing;
        self.pop_scope();
        (
            HirExprKind::Closure {
                params: hir_params,
                ret_ty,
                body: Box::new(lowered_body),
                captures,
                escape_kind,
            },
            closure_ty,
        )
    }

    pub(super) fn match_payload_binding_span(
        &mut self,
        payload: &hew_types::PayloadBinding,
        pattern_span: &Span,
    ) -> Option<Span> {
        if let Some(span) = &payload.def_span {
            return Some(span.clone());
        }
        self.diagnostics.push(HirDiagnostic::new(
            HirDiagnosticKind::CheckerBoundaryViolation {
                name: payload.binding_name.clone(),
                reason: "match payload binding has no checker definition occurrence".into(),
            },
            pattern_span.clone(),
            "checker did not retain the match payload binding's definition occurrence",
        ));
        None
    }

    /// The closure descriptor and its environment use the same checked field order.
    pub(super) fn materialize_closure_captures(
        &mut self,
        facts: Vec<ClosureCaptureFact>,
        span: &Span,
    ) -> Vec<HirClosureCapture> {
        let mut captures = Vec::with_capacity(facts.len());
        for fact in facts {
            // Capture the binding's lowered representation. In particular,
            // an extern function value now has a capture-free adapter body.
            let Some((binding, ty)) = self.lookup_captured(fact.binding_id) else {
                self.diagnostics.push(HirDiagnostic::new(
                    HirDiagnosticKind::CheckerBoundaryViolation {
                        name: fact.name,
                        reason: "checked capture has no enclosing HIR binding".into(),
                    },
                    span.clone(),
                    "closure capture lost its checked binding identity",
                ));
                continue;
            };
            captures.push(HirClosureCapture {
                binding,
                name: fact.name,
                use_span: fact.use_span,
                ty,
                acquisition: fact.acquisition,
                access: fact.access,
                consumption: fact.consumption,
                is_send: fact.is_send,
                is_sync: fact.is_sync,
            });
        }

        self.capture_metadata(&mut captures, span);
        captures
    }
}
