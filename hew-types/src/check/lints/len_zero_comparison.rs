//! The `len_zero_comparison` lint.
//!
//! Flags a comparison of `something.len()` against the integer literal `0` or
//! `1` whose intent is an emptiness test, and suggests `is_empty()` /
//! `!is_empty()`:
//!
//! | comparison (either operand order)        | meaning      | suggestion     |
//! | ---------------------------------------- | ------------ | -------------- |
//! | `len() == 0`                             | empty        | `is_empty()`   |
//! | `len() != 0`, `len() > 0`, `len() >= 1`  | not empty    | `!is_empty()`  |
//! | `len() <= 0`, `len() < 1`                | empty        | `is_empty()`   |
//!
//! This is the precise, type-checked, suppressible companion to the syntactic
//! `rules/hew/len-zero-is-empty.yml` ast-grep rule; the two intentionally
//! coexist (the ast-grep rule is fast and editor-local, this one is type-aware
//! and honours `// hew:allow`).
//!
//! ## Precision over recall
//!
//! - One operand must be literally `<recv>.len()` (a no-argument method call);
//!   a `len` *field* access never qualifies.
//! - The other operand must be the integer literal `0` or `1` (with the
//!   operator paired so the predicate is a genuine emptiness test — see the
//!   table; `len() > 1`, `len() == 1`, … are not flagged).
//! - The receiver must provide the equivalent built-in emptiness test.

use hew_parser::ast::{BinaryOp, Block, Expr, Literal, Span};
use hew_parser::diagnostic::{Applicability, DiagnosticFix, TextEdit};

use crate::builtin_type::BuiltinType;
use crate::error::TypeError;
use crate::ty::Ty;

use super::{LintCtx, LintId, LintLevels, NodeVisitor};

/// Entry point: walk `body` and flag every `len()`-versus-`0`/`1` comparison.
pub(super) fn check(ctx: &LintCtx, levels: &LintLevels, body: &Block, out: &mut Vec<TypeError>) {
    super::walk_body(body, &mut LenZero { ctx, levels, out });
}

struct LenZero<'a> {
    ctx: &'a LintCtx<'a>,
    levels: &'a LintLevels,
    out: &'a mut Vec<TypeError>,
}

impl NodeVisitor for LenZero<'_> {
    fn visit_expr(&mut self, expr: &Expr, span: &Span) {
        let Some((left, op, right)) = expr.as_binary_pair() else {
            return;
        };
        let (call, value, len_on_left) = match (int_literal(&left.0), int_literal(&right.0)) {
            (None, Some(value)) => (left, value, true),
            (Some(value), None) => (right, value, false),
            _ => return,
        };
        let Some(means_empty) = comparison_meaning(op, value, len_on_left) else {
            return;
        };
        let Expr::MethodCall {
            receiver,
            method,
            args,
        } = &call.0
        else {
            return;
        };
        if method.0.name.as_str() != "len"
            || !args.is_empty()
            || !self
                .ctx
                .resolved_type_at(&receiver.1)
                .is_some_and(|ty| type_has_is_empty(&ty))
        {
            return;
        }

        let negation = if means_empty { "" } else { "!" };
        let test = format!("{negation}is_empty()");
        let mut help = format!("use `{test}` instead of comparing `len()`");
        let fix = self.ctx.source.and_then(|source| {
            let prefix = source.get(call.1.start..method.1.start)?;
            if !prefix.contains('\n') && prefix.len() <= 80 {
                help = format!("replace with `{negation}{prefix}is_empty()`");
            }
            emptiness_fix(source, span, &call.1, &method.1, negation)
        });
        self.ctx.emit(
            self.levels,
            LintId::LenZeroComparison,
            span,
            format!("this `len()` comparison is exactly `{test}`"),
            help,
            fix,
            self.out,
        );
    }
}

/// Keep the entire written receiver, including grouping and any nested edits.
/// The comparison can surround the call, as in `0 < (xs.len())`. Only drop
/// the parts outside the call when doing so would lose no comments.
fn emptiness_fix(
    source: &str,
    comparison: &Span,
    call: &Span,
    method: &Span,
    negation: &str,
) -> Option<DiagnosticFix> {
    let before = comparison.start..call.start;
    let after = call.end..comparison.end;
    if method.start <= call.start || method.end > call.end || source.get(method.clone())? != "len" {
        return None;
    }
    for removed in [source.get(before.clone())?, source.get(after.clone())?] {
        if removed.contains("//") || removed.contains("/*") {
            return None;
        }
    }
    let mut fix = DiagnosticFix::replace(
        format!("Use `{negation}is_empty()`"),
        method.clone(),
        "is_empty",
        Applicability::MachineApplicable,
    );
    if !before.is_empty() || !negation.is_empty() {
        fix.edits.insert(
            0,
            TextEdit {
                span: before.into(),
                new_text: negation.into(),
            },
        );
    }
    if !after.is_empty() {
        fix.edits.push(TextEdit {
            span: after.into(),
            new_text: String::new(),
        });
    }
    Some(fix)
}

/// The value of a bare non-negative integer literal, or `None`.
fn int_literal(expr: &Expr) -> Option<i128> {
    match expr {
        Expr::Literal(Literal::Integer { value, .. }) => Some(*value),
        _ => None,
    }
}

/// Interpret a `len`-versus-literal comparison.
///
/// Canonicalizes to `len <op> value` (flipping the operator when `len` is the
/// right operand) and returns `Some(true)` when the predicate is an emptiness
/// test (`is_empty()`), `Some(false)` when it is a non-emptiness test
/// (`!is_empty()`), and `None` for any operator/literal pairing that is not a
/// clean emptiness test.
fn comparison_meaning(op: BinaryOp, value: i128, len_on_left: bool) -> Option<bool> {
    let canonical = if len_on_left { op } else { flip(op)? };
    match (canonical, value) {
        (BinaryOp::Equal | BinaryOp::LessEqual, 0) | (BinaryOp::Less, 1) => Some(true),
        (BinaryOp::NotEqual | BinaryOp::Greater, 0) | (BinaryOp::GreaterEqual, 1) => Some(false),
        _ => None,
    }
}

/// The operator equivalent after swapping operands (`a < b` ≡ `b > a`); `None`
/// for non-comparison operators.
fn flip(op: BinaryOp) -> Option<BinaryOp> {
    Some(match op {
        BinaryOp::Equal => BinaryOp::Equal,
        BinaryOp::NotEqual => BinaryOp::NotEqual,
        BinaryOp::Less => BinaryOp::Greater,
        BinaryOp::LessEqual => BinaryOp::GreaterEqual,
        BinaryOp::Greater => BinaryOp::Less,
        BinaryOp::GreaterEqual => BinaryOp::LessEqual,
        _ => return None,
    })
}

/// HIR lowers the three collection methods to the same length test.
fn type_has_is_empty(ty: &Ty) -> bool {
    matches!(
        ty,
        Ty::String
            | Ty::Bytes
            | Ty::Named {
                head: crate::TypeHead::Builtin(
                    BuiltinType::Vec | BuiltinType::HashSet | BuiltinType::HashMap
                ),
                ..
            }
    )
}
