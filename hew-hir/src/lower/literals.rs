//! Literal and unary-expression lowering.

use super::*;

impl LowerCtx<'_> {
    pub(super) fn lower_literal(lit: &Literal) -> (HirExprKind, ResolvedTy) {
        match lit {
            Literal::Integer { value, .. } => (
                HirExprKind::Literal(HirLiteral::Integer(*value)),
                ResolvedTy::I64,
            ),
            Literal::Float(value) => (
                HirExprKind::Literal(HirLiteral::Float(*value)),
                ResolvedTy::F64,
            ),
            Literal::String(value) => (
                HirExprKind::Literal(HirLiteral::String(value.clone())),
                ResolvedTy::String,
            ),
            Literal::Bool(value) => (
                HirExprKind::Literal(HirLiteral::Bool(*value)),
                ResolvedTy::Bool,
            ),
            Literal::Char(value) => (
                HirExprKind::Literal(HirLiteral::Char(*value)),
                ResolvedTy::Char,
            ),
            Literal::Duration(value) => (
                HirExprKind::Literal(HirLiteral::Duration(*value)),
                ResolvedTy::Duration,
            ),
        }
    }

    /// Fold `-<int-literal>` into one signed literal, typed as a literal is,
    /// so `-2147483648` fits `i32` instead of negating an out-of-range
    /// `2147483648`. `value` is a non-negative magnitude that fits `i128`, so
    /// negating it cannot overflow.
    pub(super) fn lower_negated_int_literal(
        &mut self,
        value: i128,
        span: &Span,
    ) -> (HirExprKind, ResolvedTy) {
        let negated = -value;
        let default_ty = ResolvedTy::I64;
        let ty = {
            let checker_key = self.mk_key(span);
            if let Some(checker_ty) = self.checked_expr_type(&checker_key) {
                ResolvedTy::from_ty(&checker_ty).unwrap_or(default_ty)
            } else {
                default_ty
            }
        };
        (HirExprKind::Literal(HirLiteral::Integer(negated)), ty)
    }

    pub(super) fn lower_unary_expr(
        &mut self,
        op: UnaryOp,
        operand: &Spanned<Expr>,
        span: &Span,
    ) -> (HirExprKind, ResolvedTy) {
        if op == UnaryOp::Negate {
            if let Expr::Literal(Literal::Integer { value, .. }) = &operand.0 {
                return self.lower_negated_int_literal(*value, span);
            }
        }

        let operand_expr = self.lower_expr(operand, IntentKind::Read);

        if op == UnaryOp::RawDeref {
            self.missing_checked_fact(
                span.clone(),
                "raw pointer dereference reached HIR after checker refusal",
                "raw pointer source exclusion",
            );
            return (
                HirExprKind::Unsupported("unsupported raw pointer unary dereference".into()),
                ResolvedTy::Unit,
            );
        }

        let Some(result_ty) = self.checker_expr_ty(span, "unary expression") else {
            return (
                HirExprKind::Unsupported("unary expression missing checker result type".into()),
                ResolvedTy::Unit,
            );
        };
        let Some(operand_ty) = self.checker_expr_ty(&operand.1, "unary operand") else {
            return (
                HirExprKind::Unsupported("unary expression missing checker operand type".into()),
                ResolvedTy::Unit,
            );
        };

        if let Some(&dispatch) = self.arithmetic_dispatch.get(&self.mk_key(span)) {
            let kind = self.make_static_trait_dispatch_call(
                crate::StaticTraitSelf::Receiver(Box::new(operand_expr)),
                Vec::new(),
                hew_types::CallTarget::static_trait(dispatch.declaring_trait, dispatch.method),
                hew_types::ParamHead::receiver(dispatch.declaring_trait),
                LoweredCallArgs {
                    args: Vec::new(),
                    evaluation_order: Vec::new(),
                },
                result_ty.clone(),
                span,
            );
            return (kind, result_ty);
        }
        if !Self::unary_shape_supported(op, &operand_ty, &result_ty) {
            self.diagnostics.push(HirDiagnostic::new(
                HirDiagnosticKind::UnaryOperatorUnsupportedInMir {
                    op: Self::unary_op_label(op).to_string(),
                    operand_ty: operand_ty.to_string(),
                    result_ty: result_ty.to_string(),
                },
                span.clone(),
                "checker-approved unary expression has no MIR/codegen lowering for this typed shape",
            ));
            return (
                HirExprKind::Unsupported(format!(
                    "unsupported unary `{}` for operand `{operand_ty}` -> `{result_ty}`",
                    Self::unary_op_label(op)
                )),
                result_ty,
            );
        }

        (
            HirExprKind::Unary {
                op,
                operand: Box::new(operand_expr),
                operand_ty,
            },
            result_ty,
        )
    }

    /// Callable joins carry the guarantee intersection selected by the checker.
    /// Arm order cannot select the ownership contract of the resulting value.
    pub(super) fn callable_join_type(&mut self, span: &Span, inferred: ResolvedTy) -> ResolvedTy {
        if !inferred.to_ty().contains_callable() && !inferred.to_ty().contains_inferred_generator()
        {
            return inferred;
        }
        self.checker_expr_ty(span, "callable join")
            .unwrap_or(ResolvedTy::Unit)
    }

    pub(super) fn checker_expr_ty(&mut self, span: &Span, label: &str) -> Option<ResolvedTy> {
        let key = self.mk_key(span);
        let Some(ty) = self.checked_expr_type(&key).map(Cow::into_owned) else {
            self.diagnostics.push(HirDiagnostic::new(
                HirDiagnosticKind::CheckerBoundaryViolation {
                    name: label.to_string(),
                    reason: "missing expr_types entry".to_string(),
                },
                span.clone(),
                "checker-authoritative expression type is required for lowering",
            ));
            return None;
        };
        match ResolvedTy::from_ty(&ty) {
            Ok(resolved) => Some(self.restore_type_declaration_facts(resolved)),
            Err(err) => {
                self.diagnostics.push(HirDiagnostic::new(
                    HirDiagnosticKind::CheckerBoundaryViolation {
                        name: label.to_string(),
                        reason: err.to_string(),
                    },
                    span.clone(),
                    "checker-authoritative expression type failed boundary conversion",
                ));
                None
            }
        }
    }

    pub(super) fn checker_resolved_expr_ty(
        &mut self,
        span: &Span,
        label: &str,
    ) -> Option<ResolvedTy> {
        let key = self.mk_key(span);
        let Some(ty) = self.checked_resolved_type(&key).map(Cow::into_owned) else {
            self.diagnostics.push(HirDiagnostic::new(
                HirDiagnosticKind::CheckerBoundaryViolation {
                    name: label.to_string(),
                    reason: "missing resolved_expr_types entry".to_string(),
                },
                span.clone(),
                "checker-authoritative resolved expression type is required for lowering",
            ));
            return None;
        };
        Some(ty)
    }

    pub(super) fn unary_shape_supported(
        op: UnaryOp,
        operand_ty: &ResolvedTy,
        result_ty: &ResolvedTy,
    ) -> bool {
        match op {
            UnaryOp::Not => operand_ty == &ResolvedTy::Bool && result_ty == &ResolvedTy::Bool,
            UnaryOp::Negate => {
                operand_ty == result_ty
                    && (Self::resolved_is_integer(operand_ty)
                        || Self::resolved_is_float(operand_ty)
                        || *operand_ty == ResolvedTy::Duration)
            }
            UnaryOp::BitNot => operand_ty == result_ty && Self::resolved_is_integer(operand_ty),
            UnaryOp::RawDeref => false,
        }
    }

    pub(super) fn resolved_is_integer(ty: &ResolvedTy) -> bool {
        matches!(
            ty,
            ResolvedTy::I8
                | ResolvedTy::I16
                | ResolvedTy::I32
                | ResolvedTy::I64
                | ResolvedTy::U8
                | ResolvedTy::U16
                | ResolvedTy::U32
                | ResolvedTy::U64
                | ResolvedTy::Isize
                | ResolvedTy::Usize
        )
    }

    pub(super) fn resolved_is_float(ty: &ResolvedTy) -> bool {
        matches!(ty, ResolvedTy::F32 | ResolvedTy::F64)
    }
}
