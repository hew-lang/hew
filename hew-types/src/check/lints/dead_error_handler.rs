//! Warn when `handle` or `?` operates on an infallible `Result<T, Never>`.
//!
//! Because `Never` is uninhabited, a `Result<T, Never>` value can never be an
//! `Err` variant; any `handle` error body is unreachable dead code, and a `?`
//! propagation edge can never fire.

use hew_parser::ast::{Block, Expr, Span};

use crate::error::TypeError;

use super::{walk_body, LintCtx, LintId, LintLevels, NodeVisitor};

pub(super) fn check(ctx: &LintCtx, levels: &LintLevels, body: &Block, out: &mut Vec<TypeError>) {
    let mut visitor = DeadErrorHandler { ctx, levels, out };
    walk_body(body, &mut visitor);
}

struct DeadErrorHandler<'a> {
    ctx: &'a LintCtx<'a>,
    levels: &'a LintLevels,
    out: &'a mut Vec<TypeError>,
}

impl NodeVisitor for DeadErrorHandler<'_> {
    fn visit_expr(&mut self, expr: &Expr, span: &Span) {
        match expr {
            Expr::Handle { operand, .. } => {
                // `scope ... handle failure` recovers `ScopeFailure`, not a `Result`.
                if matches!(operand.0, Expr::Scope { .. } | Expr::ScopeDeadline { .. }) {
                    return;
                }
                let Some(operand_ty) = self.ctx.resolved_type_at(&operand.1) else {
                    return;
                };
                if let Some((_, err_ty)) = operand_ty.as_result() {
                    if self.ctx.checker.is_uninhabited(err_ty) {
                        self.ctx.emit(
                            self.levels,
                            LintId::DeadErrorHandler,
                            span,
                            "error handler is unreachable because the operand's error type is uninhabited"
                                .to_owned(),
                            "remove the `handle` clause or unwrap the infallible `Result` directly"
                                .to_owned(),
                            self.out,
                        );
                    }
                }
            }
            Expr::PostfixTry(inner) => {
                let Some(inner_ty) = self.ctx.resolved_type_at(&inner.1) else {
                    return;
                };
                if let Some((_, err_ty)) = inner_ty.as_result() {
                    if self.ctx.checker.is_uninhabited(err_ty) {
                        self.ctx.emit(
                            self.levels,
                            LintId::DeadErrorHandler,
                            span,
                            "`?` on an infallible `Result` can never propagate an error".to_owned(),
                            "unwrap the infallible `Result` directly instead of propagating with `?`"
                                .to_owned(),
                            self.out,
                        );
                    }
                }
            }
            _ => {}
        }
    }
}
