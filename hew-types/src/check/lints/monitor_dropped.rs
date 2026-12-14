//! The `monitor_dropped` lint.
//!
//! A monitor lasts as long as its `MonitorRef`: dropping the ref closes the
//! monitor, and no DOWN notification follows. Code that asks `monitor(x)` a
//! question and keeps nothing, such as `monitor(x).is_ok()`, therefore closes
//! the monitor on the same line it opened it, and the watcher waits for a
//! notification that never comes.
//!
//! ## What is flagged
//!
//! - A method call whose receiver is itself a call producing a value that
//!   holds a `MonitorRef` (`MonitorRef`, `Result<MonitorRef, _>`,
//!   `Option<MonitorRef>`, …) when the method's own result holds none:
//!   `monitor(x).is_ok()`, `monitor(x).is_err()`. `close()` is the explicit
//!   way to end a monitor and is never flagged.
//! - `let _ = <expr>` where the value holds a `MonitorRef`.
//! - A statement-position expression that holds a `MonitorRef` and is not a
//!   `Result` (a discarded `Result` is already `E_RESULT_DROPPED`), such as
//!   `monitor(x).unwrap();`.
//!
//! The last two apply only to a ref made by that expression: a chain rooted
//! in a call, such as `monitor(x).unwrap()`. A ref taken out of a binding or
//! a field, such as `watches.remove(peer);`, was kept until then, and dropping
//! it is how the program stops watching, just like `close()`.
//!
//! A named binding is never flagged: whether it lives long enough depends on
//! where the program awaits, which this lint does not track.

use hew_parser::ast::{Block, Expr, Pattern, Span, Stmt};

use crate::builtin_type::BuiltinType;
use crate::error::TypeError;
use crate::ty::Ty;
use crate::TypeHead;

use super::{LintCtx, LintId, LintLevels, NodeVisitor};

/// Entry point: walk `body` and flag every `MonitorRef` dropped at once.
pub(super) fn check(ctx: &LintCtx, levels: &LintLevels, body: &Block, out: &mut Vec<TypeError>) {
    let mut visitor = MonitorDropped {
        ctx,
        hits: Vec::new(),
    };
    super::walk_body(body, &mut visitor);
    for span in visitor.hits {
        // A call the checker already refused (for example `monitor` on a
        // supervisor) has its own error; a warning on top adds nothing.
        if refused_within(ctx, &span) {
            continue;
        }
        ctx.emit(
            levels,
            LintId::MonitorDropped,
            &span,
            "this monitor closes at once: its `MonitorRef` is dropped here, so no DOWN \
             notification will arrive"
                .to_string(),
            "keep the `MonitorRef` for as long as you want notifications, for example in a \
             `Vec<MonitorRef>` field of the watching actor"
                .to_string(),
            out,
        );
    }
}

/// Whether `expr` makes its value rather than taking it out of storage: a
/// call, or a method chain rooted in one.
fn made_here(expr: &Expr) -> bool {
    match expr {
        Expr::Call { .. } => true,
        Expr::MethodCall { receiver, .. } => made_here(&receiver.0),
        _ => false,
    }
}

fn refused_within(ctx: &LintCtx, span: &Span) -> bool {
    ctx.checker.errors.iter().any(|error| {
        error.source_module.as_deref() == ctx.source_module
            && error.span.start < span.end
            && span.start < error.span.end
    })
}

struct MonitorDropped<'a> {
    ctx: &'a LintCtx<'a>,
    hits: Vec<Span>,
}

impl MonitorDropped<'_> {
    fn holds_monitor_at(&self, span: &Span) -> bool {
        self.ctx
            .resolved_type_at(span)
            .is_some_and(|ty| holds_monitor_ref(&ty))
    }
}

impl NodeVisitor for MonitorDropped<'_> {
    fn visit_stmt(&mut self, stmt: &Stmt, _span: &Span) {
        match stmt {
            Stmt::Let {
                pattern: (Pattern::Wildcard, _),
                value: Some((value, value_span)),
                else_block: None,
                ..
            } if made_here(value) && self.holds_monitor_at(value_span) => {
                self.hits.push(value_span.clone());
            }
            Stmt::Expression((expr @ (Expr::MethodCall { .. } | Expr::Call { .. }), span))
                if made_here(expr) =>
            {
                if let Some(ty) = self.ctx.resolved_type_at(span) {
                    if ty.as_result().is_none() && holds_monitor_ref(&ty) {
                        self.hits.push(span.clone());
                    }
                }
            }
            _ => {}
        }
    }

    fn visit_expr(&mut self, expr: &Expr, span: &Span) {
        let Expr::MethodCall {
            receiver, method, ..
        } = expr
        else {
            return;
        };
        if method.0.name.as_str() == "close" {
            return;
        }
        if !matches!(receiver.0, Expr::Call { .. } | Expr::MethodCall { .. }) {
            return;
        }
        if self.holds_monitor_at(&receiver.1) && !self.holds_monitor_at(span) {
            self.hits.push(span.clone());
        }
    }
}

/// Whether a value of type `ty` carries a `MonitorRef`, directly or inside
/// a generic container such as `Result` or `Option`.
fn holds_monitor_ref(ty: &Ty) -> bool {
    match ty {
        Ty::Named {
            head: TypeHead::Builtin(BuiltinType::MonitorRef),
            ..
        } => true,
        Ty::Named { args, .. } => args.iter().any(holds_monitor_ref),
        Ty::Tuple(items) => items.iter().any(holds_monitor_ref),
        _ => false,
    }
}
