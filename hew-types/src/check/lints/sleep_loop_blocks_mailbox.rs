//! The `sleep_loop_blocks_mailbox` lint.
//!
//! Flags actor receive handlers that loop around `sleep`/`sleep_until` without
//! an in-loop exit path. Actor message handlers run to completion, so another
//! message to the same actor cannot update the loop guard until the current
//! handler returns.
//!
//! ## Precision over recall
//!
//! The lint only considers loops whose continuation condition is obviously
//! mailbox-controlled: `loop`, `while true`, `while flag`, or `while !flag`.
//! Compound conditions and derived progress checks are not candidates. A
//! reachable `break` or an assignment to the bare guard name inside the loop is
//! treated as an in-handler exit path and suppresses the diagnostic.
//! Closure/lambda and generator bodies are traversal boundaries: closures do
//! not block the enclosing handler's mailbox when they are spawned or passed
//! elsewhere.

use hew_parser::ast::Ident;
use hew_parser::{
    ast::{
        condition_exprs, Block, CallArg, ElseBlock, Expr, Literal, MatchArm, SelectArm, Span,
        Spanned, Stmt, StringPart, UnaryOp,
    },
    loop_body_has_break,
};

use crate::check::{CallTarget, SpanKey};
use crate::error::TypeError;

use super::{LintCtx, LintId, LintLevels};

/// Entry point: discover candidate sleep loops inside one actor receive body.
pub(super) fn check(ctx: &LintCtx, levels: &LintLevels, body: &Block, out: &mut Vec<TypeError>) {
    find_in_block(ctx, levels, body, out);
}

fn find_in_block(ctx: &LintCtx, levels: &LintLevels, block: &Block, out: &mut Vec<TypeError>) {
    for (stmt, span) in &block.stmts {
        find_in_stmt(ctx, levels, stmt, span, out);
    }
    if let Some(trailing) = &block.trailing_expr {
        find_in_expr(ctx, levels, &trailing.0, out);
    }
}

#[allow(
    clippy::too_many_lines,
    reason = "statement visitor enumerates every block-bearing stmt shape"
)]
fn find_in_stmt(
    ctx: &LintCtx,
    levels: &LintLevels,
    stmt: &Stmt,
    span: &Span,
    out: &mut Vec<TypeError>,
) {
    match stmt {
        Stmt::Loop { label, body } => {
            try_flag(
                ctx,
                levels,
                &Candidate::Unconditional,
                label.as_ref(),
                body,
                span,
                out,
            );
            find_in_block(ctx, levels, body, out);
        }
        Stmt::While {
            label,
            condition,
            body,
            ..
        } => {
            if let Some(candidate) = candidate_from_condition(&condition.0) {
                try_flag(ctx, levels, &candidate, label.as_ref(), body, span, out);
            }
            find_in_expr(ctx, levels, &condition.0, out);
            find_in_block(ctx, levels, body, out);
        }
        Stmt::For { iterable, body, .. } => {
            find_in_expr(ctx, levels, &iterable.0, out);
            find_in_block(ctx, levels, body, out);
        }
        Stmt::WhileLet {
            conditions, body, ..
        } => {
            for expr in condition_exprs(conditions) {
                find_in_expr(ctx, levels, &expr.0, out);
            }
            find_in_block(ctx, levels, body, out);
        }
        Stmt::If {
            condition,
            then_block,
            else_block,
        } => {
            find_in_expr(ctx, levels, &condition.0, out);
            find_in_block(ctx, levels, then_block, out);
            if let Some(else_block) = else_block {
                find_in_else(ctx, levels, else_block, out);
            }
        }
        Stmt::IfLet {
            conditions,
            body,
            else_body,
        } => {
            for expr in condition_exprs(conditions) {
                find_in_expr(ctx, levels, &expr.0, out);
            }
            find_in_block(ctx, levels, body, out);
            if let Some(else_body) = else_body {
                find_in_expr(ctx, levels, &else_body.0, out);
            }
        }
        Stmt::Match { scrutinee, arms } => {
            find_in_expr(ctx, levels, &scrutinee.0, out);
            for arm in arms {
                find_in_arm(ctx, levels, arm, out);
            }
        }
        Stmt::Let {
            value, else_block, ..
        } => {
            if let Some(value) = value {
                find_in_expr(ctx, levels, &value.0, out);
            }
            if let Some(else_block) = else_block {
                find_in_block(ctx, levels, else_block, out);
            }
        }
        Stmt::Var { value, .. } | Stmt::Return(value) => {
            if let Some(value) = value {
                find_in_expr(ctx, levels, &value.0, out);
            }
        }
        Stmt::Assign { target, value, .. } => {
            find_in_expr(ctx, levels, &target.0, out);
            find_in_expr(ctx, levels, &value.0, out);
        }
        Stmt::Defer { body: expr, .. } => find_in_expr(ctx, levels, &expr.0, out),
        Stmt::Expression(expr) => find_in_expr(ctx, levels, &expr.0, out),
        Stmt::Break { .. } | Stmt::Continue { .. } => {}
    }
}

fn find_in_else(
    ctx: &LintCtx,
    levels: &LintLevels,
    else_block: &ElseBlock,
    out: &mut Vec<TypeError>,
) {
    if let Some(if_stmt) = &else_block.if_stmt {
        find_in_stmt(ctx, levels, &if_stmt.0, &if_stmt.1, out);
    }
    if let Some(block) = &else_block.block {
        find_in_block(ctx, levels, block, out);
    }
}

fn find_in_arm(ctx: &LintCtx, levels: &LintLevels, arm: &MatchArm, out: &mut Vec<TypeError>) {
    if let Some(guard) = &arm.guard {
        find_in_expr(ctx, levels, &guard.0, out);
    }
    find_in_expr(ctx, levels, &arm.body.0, out);
}

fn find_in_expr(ctx: &LintCtx, levels: &LintLevels, expr: &Expr, out: &mut Vec<TypeError>) {
    hew_parser::stack::ensure_sufficient_stack(|| find_in_expr_inner(ctx, levels, expr, out));
}

#[allow(
    clippy::too_many_lines,
    reason = "expression visitor enumerates every block-bearing expr shape"
)]
fn find_in_expr_inner(ctx: &LintCtx, levels: &LintLevels, expr: &Expr, out: &mut Vec<TypeError>) {
    match expr {
        Expr::Block(block) | Expr::Scope { body: block } | Expr::ForkBlock { body: block } => {
            find_in_block(ctx, levels, block, out);
        }
        Expr::UnsafeBlock(block) => find_in_block(ctx, levels, block, out),
        Expr::If {
            condition,
            then_block,
            else_block,
        } => {
            find_in_expr(ctx, levels, &condition.0, out);
            find_in_expr(ctx, levels, &then_block.0, out);
            if let Some(else_block) = else_block {
                find_in_expr(ctx, levels, &else_block.0, out);
            }
        }
        Expr::IfLet {
            conditions,
            body,
            else_body,
        } => {
            for expr in condition_exprs(conditions) {
                find_in_expr(ctx, levels, &expr.0, out);
            }
            find_in_block(ctx, levels, body, out);
            if let Some(else_body) = else_body {
                find_in_expr(ctx, levels, &else_body.0, out);
            }
        }
        Expr::Match { scrutinee, arms } => {
            find_in_expr(ctx, levels, &scrutinee.0, out);
            for arm in arms {
                find_in_arm(ctx, levels, arm, out);
            }
        }
        Expr::Spawn { target, args, .. } => {
            find_in_expr(ctx, levels, &target.0, out);
            for (_, value) in args {
                find_in_expr(ctx, levels, &value.0, out);
            }
        }
        Expr::With { bindings, body, .. } => {
            for binding in bindings {
                find_in_expr(ctx, levels, &binding.value.0, out);
            }
            find_in_block(ctx, levels, body, out);
        }
        Expr::ScopeDeadline { duration, body } => {
            find_in_expr(ctx, levels, &duration.0, out);
            find_in_block(ctx, levels, body, out);
        }
        Expr::Call { function, args, .. } => {
            find_in_expr(ctx, levels, &function.0, out);
            for arg in args {
                find_in_expr(ctx, levels, &arg.expr().0, out);
            }
        }
        Expr::MethodCall { receiver, args, .. } => {
            find_in_expr(ctx, levels, &receiver.0, out);
            for arg in args {
                find_in_expr(ctx, levels, &arg.expr().0, out);
            }
        }
        Expr::StructInit { fields, base, .. } => {
            for (_, value) in fields {
                find_in_expr(ctx, levels, &value.0, out);
            }
            if let Some(base) = base {
                find_in_expr(ctx, levels, &base.0, out);
            }
        }
        Expr::ContextVariant(context) => {
            if let Some(record) = &context.record {
                for (_, value) in &record.fields {
                    find_in_expr(ctx, levels, &value.0, out);
                }
                if let Some(base) = &record.base {
                    find_in_expr(ctx, levels, &base.0, out);
                }
            }
        }
        Expr::GenericApplySuffix { target, .. } => {
            find_in_expr(ctx, levels, &target.0, out);
        }
        Expr::RecordInitSuffix {
            target,
            fields,
            base,
        } => {
            find_in_expr(ctx, levels, &target.0, out);
            for (_, value) in fields {
                find_in_expr(ctx, levels, &value.0, out);
            }
            if let Some(base) = base {
                find_in_expr(ctx, levels, &base.0, out);
            }
        }
        Expr::Select { arms, timeout } => {
            for arm in arms {
                find_in_expr(ctx, levels, &arm.source.0, out);
                find_in_expr(ctx, levels, &arm.body.0, out);
            }
            if let Some(timeout) = timeout {
                find_in_expr(ctx, levels, &timeout.duration.0, out);
                find_in_expr(ctx, levels, &timeout.body.0, out);
            }
        }
        Expr::InterpolatedString(parts) => {
            for part in parts {
                if let StringPart::Expr(expr) | StringPart::StructuralExpr(expr) = part {
                    find_in_expr(ctx, levels, &expr.0, out);
                }
            }
        }
        Expr::Tuple(items) | Expr::Race(items) => {
            for item in items {
                find_in_expr(ctx, levels, &item.0, out);
            }
        }
        Expr::Array(elements) => {
            for element in elements {
                find_in_expr(ctx, levels, &element.expr().0, out);
            }
        }
        Expr::ArrayRepeat { value, count } => {
            find_in_expr(ctx, levels, &value.0, out);
            find_in_expr(ctx, levels, &count.0, out);
        }
        Expr::MapLiteral { entries } => {
            for (key, value) in entries {
                find_in_expr(ctx, levels, &key.0, out);
                find_in_expr(ctx, levels, &value.0, out);
            }
        }
        Expr::Binary { first, steps } => {
            for operand in Expr::binary_operands(first, steps) {
                find_in_expr(ctx, levels, &operand.0, out);
            }
        }
        Expr::Coalesce { left, right }
        | Expr::OptionalChain {
            receiver: left,
            body: right,
        } => {
            find_in_expr(ctx, levels, &left.0, out);
            find_in_expr(ctx, levels, &right.0, out);
        }
        Expr::Handle {
            operand: left,
            body: right,
            ..
        } => {
            find_in_expr(ctx, levels, &left.0, out);
            find_in_expr(ctx, levels, &right.0, out);
        }
        Expr::Unary { operand, .. }
        | Expr::ReturnError(operand)
        | Expr::Clone(operand)
        | Expr::Await(operand)
        | Expr::ForkChild { expr: operand, .. } => {
            find_in_expr(ctx, levels, &operand.0, out);
        }
        Expr::Cast { expr, .. }
        | Expr::FieldAccess { object: expr, .. }
        | Expr::PostfixTry(expr) => {
            find_in_expr(ctx, levels, &expr.0, out);
        }
        Expr::Index { object, index } => {
            find_in_expr(ctx, levels, &object.0, out);
            find_in_expr(ctx, levels, &index.0, out);
        }
        Expr::Range { start, end, .. } => {
            if let Some(start) = start {
                find_in_expr(ctx, levels, &start.0, out);
            }
            if let Some(end) = end {
                find_in_expr(ctx, levels, &end.0, out);
            }
        }
        Expr::Is { lhs, rhs } => {
            find_in_expr(ctx, levels, &lhs.0, out);
            find_in_expr(ctx, levels, &rhs.0, out);
        }
        Expr::MachineEmit { fields, .. } => {
            for (_, value) in fields {
                find_in_expr(ctx, levels, &value.0, out);
            }
        }
        Expr::Yield(value) | Expr::Return(value) => {
            if let Some(value) = value {
                find_in_expr(ctx, levels, &value.0, out);
            }
        }
        Expr::Lambda { .. }
        | Expr::SpawnLambdaActor { .. }
        | Expr::GenBlock { .. }
        | Expr::Literal(_)
        | Expr::Ident(_)
        | Expr::QualifiedAssoc(_)
        | Expr::ChainValue
        | Expr::RegexLiteral(_)
        | Expr::ByteStringLiteral(_)
        | Expr::MacroCall(_)
        | Expr::MacroInvocation { .. }
        | Expr::ByteArrayLiteral(_) => {}
    }
}

#[derive(Debug, Clone)]
enum Candidate {
    Unconditional,
    Guard(String),
}

#[expect(
    clippy::too_many_lines,
    reason = "the exhaustive condition classifier keeps every expression shape visible"
)]
fn candidate_from_condition(condition: &Expr) -> Option<Candidate> {
    match condition {
        Expr::Literal(Literal::Bool(true)) => Some(Candidate::Unconditional),
        Expr::Ident(name) => Some(Candidate::Guard(name.to_string())),
        Expr::Unary {
            op: UnaryOp::Not,
            operand,
        } => match &operand.0 {
            Expr::Ident(name) => Some(Candidate::Guard(name.to_string())),
            Expr::Binary { .. }
            | Expr::Coalesce { .. }
            | Expr::Handle { .. }
            | Expr::ContextVariant(_)
            | Expr::GenericApplySuffix { .. }
            | Expr::RecordInitSuffix { .. }
            | Expr::QualifiedAssoc(_)
            | Expr::ChainValue
            | Expr::OptionalChain { .. }
            | Expr::Unary { .. }
            | Expr::Clone(_)
            | Expr::Literal(_)
            | Expr::Tuple(_)
            | Expr::Array(_)
            | Expr::ArrayRepeat { .. }
            | Expr::MapLiteral { .. }
            | Expr::Block(_)
            | Expr::If { .. }
            | Expr::IfLet { .. }
            | Expr::Match { .. }
            | Expr::Lambda { .. }
            | Expr::Spawn { .. }
            | Expr::SpawnLambdaActor { .. }
            | Expr::With { .. }
            | Expr::Scope { .. }
            | Expr::ForkChild { .. }
            | Expr::ForkBlock { .. }
            | Expr::ScopeDeadline { .. }
            | Expr::InterpolatedString(_)
            | Expr::Call { .. }
            | Expr::MethodCall { .. }
            | Expr::StructInit { .. }
            | Expr::Select { .. }
            | Expr::Race(_)
            | Expr::UnsafeBlock(_)
            | Expr::Yield(_)
            | Expr::Return(_)
            | Expr::ReturnError(_)
            | Expr::FieldAccess { .. }
            | Expr::Index { .. }
            | Expr::Cast { .. }
            | Expr::PostfixTry(_)
            | Expr::Range { .. }
            | Expr::Await(_)
            | Expr::RegexLiteral(_)
            | Expr::ByteStringLiteral(_)
            | Expr::MacroCall(_)
            | Expr::MacroInvocation { .. }
            | Expr::ByteArrayLiteral(_)
            | Expr::Is { .. }
            | Expr::MachineEmit { .. }
            | Expr::GenBlock { .. } => None,
        },
        Expr::Binary { .. }
        | Expr::Coalesce { .. }
        | Expr::Handle { .. }
        | Expr::ContextVariant(_)
        | Expr::GenericApplySuffix { .. }
        | Expr::RecordInitSuffix { .. }
        | Expr::QualifiedAssoc(_)
        | Expr::ChainValue
        | Expr::OptionalChain { .. }
        | Expr::Unary { .. }
        | Expr::Clone(_)
        | Expr::Literal(_)
        | Expr::Tuple(_)
        | Expr::Array(_)
        | Expr::ArrayRepeat { .. }
        | Expr::MapLiteral { .. }
        | Expr::Block(_)
        | Expr::If { .. }
        | Expr::IfLet { .. }
        | Expr::Match { .. }
        | Expr::Lambda { .. }
        | Expr::Spawn { .. }
        | Expr::SpawnLambdaActor { .. }
        | Expr::With { .. }
        | Expr::Scope { .. }
        | Expr::ForkChild { .. }
        | Expr::ForkBlock { .. }
        | Expr::ScopeDeadline { .. }
        | Expr::InterpolatedString(_)
        | Expr::Call { .. }
        | Expr::MethodCall { .. }
        | Expr::StructInit { .. }
        | Expr::Select { .. }
        | Expr::Race(_)
        | Expr::UnsafeBlock(_)
        | Expr::Yield(_)
        | Expr::Return(_)
        | Expr::ReturnError(_)
        | Expr::FieldAccess { .. }
        | Expr::Index { .. }
        | Expr::Cast { .. }
        | Expr::PostfixTry(_)
        | Expr::Range { .. }
        | Expr::Await(_)
        | Expr::RegexLiteral(_)
        | Expr::ByteStringLiteral(_)
        | Expr::MacroCall(_)
        | Expr::MacroInvocation { .. }
        | Expr::ByteArrayLiteral(_)
        | Expr::Is { .. }
        | Expr::MachineEmit { .. }
        | Expr::GenBlock { .. } => None,
    }
}

fn try_flag(
    ctx: &LintCtx,
    levels: &LintLevels,
    candidate: &Candidate,
    label: Option<&Ident>,
    body: &Block,
    span: &Span,
    out: &mut Vec<TypeError>,
) {
    if !bounded_contains_sleep(ctx, body) || loop_body_has_break(body, label.copied()) {
        return;
    }
    if let Candidate::Guard(name) = candidate {
        if assigns_identifier(body, name) {
            return;
        }
    }

    ctx.emit(
        levels,
        LintId::SleepLoopBlocksMailbox,
        span,
        "this loop suspends on `sleep`/`sleep_until` but the actor's mailbox is never observed until it exits — a sibling message (e.g. a stop handler) cannot be dispatched until this loop returns".to_string(),
        "use a `#[every(duration)]` periodic receive handler with a boolean flag checked each tick instead — each firing is a separate dispatched message, so a stop-style handler can interleave between ticks".to_string(),
        out,
    );
}

fn bounded_contains_sleep(ctx: &LintCtx, block: &Block) -> bool {
    block
        .stmts
        .iter()
        .any(|(stmt, _)| bounded_stmt_has_sleep(ctx, stmt))
        || block
            .trailing_expr
            .as_ref()
            .is_some_and(|expr| bounded_expr_has_sleep(ctx, expr))
}

#[allow(
    clippy::too_many_lines,
    reason = "statement visitor enumerates every Stmt shape to preserve boundary decisions"
)]
fn bounded_stmt_has_sleep(ctx: &LintCtx, stmt: &Stmt) -> bool {
    match stmt {
        Stmt::Loop { .. }
        | Stmt::For { .. }
        | Stmt::While { .. }
        | Stmt::WhileLet { .. }
        | Stmt::Break { .. }
        | Stmt::Continue { .. } => false,
        Stmt::If {
            condition,
            then_block,
            else_block,
        } => {
            bounded_expr_has_sleep(ctx, condition)
                || bounded_contains_sleep(ctx, then_block)
                || else_block
                    .as_ref()
                    .is_some_and(|block| bounded_else_has_sleep(ctx, block))
        }
        Stmt::IfLet {
            conditions,
            body,
            else_body,
        } => {
            condition_exprs(conditions).any(|expr| bounded_expr_has_sleep(ctx, expr))
                || bounded_contains_sleep(ctx, body)
                || else_body
                    .as_ref()
                    .is_some_and(|else_body| bounded_expr_has_sleep(ctx, else_body))
        }
        Stmt::Match { scrutinee, arms } => {
            bounded_expr_has_sleep(ctx, scrutinee)
                || arms.iter().any(|arm| bounded_arm_has_sleep(ctx, arm))
        }
        Stmt::Let {
            value, else_block, ..
        } => {
            value
                .as_ref()
                .is_some_and(|value| bounded_expr_has_sleep(ctx, value))
                || else_block
                    .as_ref()
                    .is_some_and(|block| bounded_contains_sleep(ctx, block))
        }
        Stmt::Var { value, .. } | Stmt::Return(value) => value
            .as_ref()
            .is_some_and(|value| bounded_expr_has_sleep(ctx, value)),
        Stmt::Assign { target, value, .. } => {
            bounded_expr_has_sleep(ctx, target) || bounded_expr_has_sleep(ctx, value)
        }
        Stmt::Defer { body: expr, .. } => bounded_expr_has_sleep(ctx, expr),
        Stmt::Expression(expr) => bounded_expr_has_sleep(ctx, expr),
    }
}

fn bounded_else_has_sleep(ctx: &LintCtx, else_block: &ElseBlock) -> bool {
    else_block
        .if_stmt
        .as_ref()
        .is_some_and(|stmt| bounded_stmt_has_sleep(ctx, &stmt.0))
        || else_block
            .block
            .as_ref()
            .is_some_and(|block| bounded_contains_sleep(ctx, block))
}

fn bounded_arm_has_sleep(ctx: &LintCtx, arm: &MatchArm) -> bool {
    arm.guard
        .as_ref()
        .is_some_and(|guard| bounded_expr_has_sleep(ctx, guard))
        || bounded_expr_has_sleep(ctx, &arm.body)
}

/// Whether the call at `span` is the runtime timer wait, however it is spelled.
fn calls_sleep(ctx: &LintCtx, span: &Span) -> bool {
    let key = SpanKey::in_module(span, ctx.module_idx);
    matches!(
        ctx.checker.direct_call_targets.get(&key),
        Some(CallTarget::Builtin { endpoint })
            if crate::stdlib_catalog_identity::is_timer_wait(endpoint)
    )
}

fn bounded_call_args_have_sleep(ctx: &LintCtx, args: &[CallArg]) -> bool {
    args.iter()
        .any(|arg| bounded_expr_has_sleep(ctx, arg.expr()))
}

fn bounded_expr_has_sleep(ctx: &LintCtx, expr: &Spanned<Expr>) -> bool {
    hew_parser::stack::ensure_sufficient_stack(|| bounded_expr_has_sleep_inner(ctx, expr))
}

#[allow(
    clippy::too_many_lines,
    reason = "expression visitor enumerates every Expr shape to preserve boundary decisions"
)]
fn bounded_expr_has_sleep_inner(ctx: &LintCtx, (expr, span): &Spanned<Expr>) -> bool {
    match expr {
        Expr::Call { function, args, .. } => {
            calls_sleep(ctx, span)
                || bounded_expr_has_sleep(ctx, function)
                || bounded_call_args_have_sleep(ctx, args)
        }
        Expr::Lambda { .. }
        | Expr::SpawnLambdaActor { .. }
        | Expr::GenBlock { .. }
        | Expr::Literal(_)
        | Expr::Ident(_)
        | Expr::QualifiedAssoc(_)
        | Expr::ChainValue
        | Expr::RegexLiteral(_)
        | Expr::ByteStringLiteral(_)
        | Expr::MacroCall(_)
        | Expr::MacroInvocation { .. }
        | Expr::ByteArrayLiteral(_) => false,
        Expr::ContextVariant(context) => context.record.as_ref().is_some_and(|record| {
            record
                .fields
                .iter()
                .any(|(_, value)| bounded_expr_has_sleep(ctx, value))
                || record
                    .base
                    .as_ref()
                    .is_some_and(|base| bounded_expr_has_sleep(ctx, base))
        }),
        Expr::GenericApplySuffix { target, .. } => bounded_expr_has_sleep(ctx, target),
        Expr::RecordInitSuffix {
            target,
            fields,
            base,
        } => {
            bounded_expr_has_sleep(ctx, target)
                || fields
                    .iter()
                    .any(|(_, value)| bounded_expr_has_sleep(ctx, value))
                || base
                    .as_ref()
                    .is_some_and(|base| bounded_expr_has_sleep(ctx, base))
        }
        Expr::Block(block) | Expr::Scope { body: block } | Expr::ForkBlock { body: block } => {
            bounded_contains_sleep(ctx, block)
        }
        Expr::UnsafeBlock(block) => bounded_contains_sleep(ctx, block),
        Expr::If {
            condition,
            then_block,
            else_block,
        } => {
            bounded_expr_has_sleep(ctx, condition)
                || bounded_expr_has_sleep(ctx, then_block)
                || else_block
                    .as_ref()
                    .is_some_and(|else_block| bounded_expr_has_sleep(ctx, else_block))
        }
        Expr::IfLet {
            conditions,
            body,
            else_body,
        } => {
            condition_exprs(conditions).any(|expr| bounded_expr_has_sleep(ctx, expr))
                || bounded_contains_sleep(ctx, body)
                || else_body
                    .as_ref()
                    .is_some_and(|else_body| bounded_expr_has_sleep(ctx, else_body))
        }
        Expr::Match { scrutinee, arms } => {
            bounded_expr_has_sleep(ctx, scrutinee)
                || arms.iter().any(|arm| bounded_arm_has_sleep(ctx, arm))
        }
        Expr::Spawn { target, args, .. } => {
            bounded_expr_has_sleep(ctx, target)
                || args
                    .iter()
                    .any(|(_, value)| bounded_expr_has_sleep(ctx, value))
        }
        Expr::With { bindings, body, .. } => {
            bindings
                .iter()
                .any(|binding| bounded_expr_has_sleep(ctx, &binding.value))
                || bounded_contains_sleep(ctx, body)
        }
        Expr::ScopeDeadline { duration, body } => {
            bounded_expr_has_sleep(ctx, duration) || bounded_contains_sleep(ctx, body)
        }
        Expr::MethodCall { receiver, args, .. } => {
            calls_sleep(ctx, span)
                || bounded_expr_has_sleep(ctx, receiver)
                || bounded_call_args_have_sleep(ctx, args)
        }
        Expr::StructInit { fields, base, .. } => {
            fields
                .iter()
                .any(|(_, value)| bounded_expr_has_sleep(ctx, value))
                || base
                    .as_ref()
                    .is_some_and(|base| bounded_expr_has_sleep(ctx, base))
        }
        Expr::Select { arms, timeout } => {
            arms.iter()
                .any(|arm| bounded_select_arm_has_sleep(ctx, arm))
                || timeout.as_ref().is_some_and(|timeout| {
                    bounded_expr_has_sleep(ctx, &timeout.duration)
                        || bounded_expr_has_sleep(ctx, &timeout.body)
                })
        }
        Expr::InterpolatedString(parts) => parts.iter().any(|part| match part {
            StringPart::Literal(_) => false,
            StringPart::Expr(expr) | StringPart::StructuralExpr(expr) => {
                bounded_expr_has_sleep(ctx, expr)
            }
        }),
        Expr::Tuple(items) | Expr::Race(items) => {
            items.iter().any(|item| bounded_expr_has_sleep(ctx, item))
        }
        Expr::Array(elements) => elements
            .iter()
            .any(|element| bounded_expr_has_sleep(ctx, element.expr())),
        Expr::ArrayRepeat { value, count } => {
            bounded_expr_has_sleep(ctx, value) || bounded_expr_has_sleep(ctx, count)
        }
        Expr::MapLiteral { entries } => entries.iter().any(|(key, value)| {
            bounded_expr_has_sleep(ctx, key) || bounded_expr_has_sleep(ctx, value)
        }),
        Expr::Binary { first, steps } => {
            Expr::binary_operands(first, steps).any(|operand| bounded_expr_has_sleep(ctx, operand))
        }
        Expr::Coalesce { left, right }
        | Expr::OptionalChain {
            receiver: left,
            body: right,
        } => bounded_expr_has_sleep(ctx, left) || bounded_expr_has_sleep(ctx, right),
        Expr::Handle {
            operand: left,
            body: right,
            ..
        } => bounded_expr_has_sleep(ctx, left) || bounded_expr_has_sleep(ctx, right),
        Expr::Unary { operand, .. }
        | Expr::ReturnError(operand)
        | Expr::Clone(operand)
        | Expr::Await(operand)
        | Expr::ForkChild { expr: operand, .. } => bounded_expr_has_sleep(ctx, operand),
        Expr::Cast { expr, .. }
        | Expr::FieldAccess { object: expr, .. }
        | Expr::PostfixTry(expr) => bounded_expr_has_sleep(ctx, expr),
        Expr::Index { object, index } => {
            bounded_expr_has_sleep(ctx, object) || bounded_expr_has_sleep(ctx, index)
        }
        Expr::Range { start, end, .. } => {
            start
                .as_ref()
                .is_some_and(|start| bounded_expr_has_sleep(ctx, start))
                || end
                    .as_ref()
                    .is_some_and(|end| bounded_expr_has_sleep(ctx, end))
        }
        Expr::Is { lhs, rhs } => {
            bounded_expr_has_sleep(ctx, lhs) || bounded_expr_has_sleep(ctx, rhs)
        }
        Expr::MachineEmit { fields, .. } => fields
            .iter()
            .any(|(_, value)| bounded_expr_has_sleep(ctx, value)),
        Expr::Yield(value) | Expr::Return(value) => value
            .as_ref()
            .is_some_and(|value| bounded_expr_has_sleep(ctx, value)),
    }
}

fn bounded_select_arm_has_sleep(ctx: &LintCtx, arm: &SelectArm) -> bool {
    bounded_expr_has_sleep(ctx, &arm.source) || bounded_expr_has_sleep(ctx, &arm.body)
}

fn assigns_identifier(block: &Block, name: &str) -> bool {
    block
        .stmts
        .iter()
        .any(|(stmt, _)| stmt_assigns_identifier(stmt, name))
        || block
            .trailing_expr
            .as_ref()
            .is_some_and(|expr| expr_assigns_identifier(&expr.0, name))
}

#[allow(
    clippy::too_many_lines,
    reason = "statement visitor enumerates every Stmt shape so assignment sites are not missed"
)]
fn stmt_assigns_identifier(stmt: &Stmt, name: &str) -> bool {
    match stmt {
        Stmt::Assign { target, value, .. } => {
            matches!(&target.0, Expr::Ident(target_name) if target_name.name.as_str() == name)
                || expr_assigns_identifier(&target.0, name)
                || expr_assigns_identifier(&value.0, name)
        }
        Stmt::Loop { body, .. } => assigns_identifier(body, name),
        Stmt::For { iterable, body, .. } => {
            expr_assigns_identifier(&iterable.0, name) || assigns_identifier(body, name)
        }
        Stmt::While {
            condition, body, ..
        } => expr_assigns_identifier(&condition.0, name) || assigns_identifier(body, name),
        Stmt::WhileLet {
            conditions, body, ..
        } => {
            condition_exprs(conditions).any(|expr| expr_assigns_identifier(&expr.0, name))
                || assigns_identifier(body, name)
        }
        Stmt::If {
            condition,
            then_block,
            else_block,
        } => {
            expr_assigns_identifier(&condition.0, name)
                || assigns_identifier(then_block, name)
                || else_block
                    .as_ref()
                    .is_some_and(|else_block| else_assigns_identifier(else_block, name))
        }
        Stmt::IfLet {
            conditions,
            body,
            else_body,
        } => {
            condition_exprs(conditions).any(|expr| expr_assigns_identifier(&expr.0, name))
                || assigns_identifier(body, name)
                || else_body
                    .as_ref()
                    .is_some_and(|else_body| expr_assigns_identifier(&else_body.0, name))
        }
        Stmt::Match { scrutinee, arms } => {
            expr_assigns_identifier(&scrutinee.0, name)
                || arms.iter().any(|arm| arm_assigns_identifier(arm, name))
        }
        Stmt::Let {
            value, else_block, ..
        } => {
            value
                .as_ref()
                .is_some_and(|value| expr_assigns_identifier(&value.0, name))
                || else_block
                    .as_ref()
                    .is_some_and(|else_block| assigns_identifier(else_block, name))
        }
        Stmt::Var { value, .. } | Stmt::Return(value) => value
            .as_ref()
            .is_some_and(|value| expr_assigns_identifier(&value.0, name)),
        Stmt::Defer { body: expr, .. } => expr_assigns_identifier(&expr.0, name),
        Stmt::Expression(expr) => expr_assigns_identifier(&expr.0, name),
        Stmt::Break { .. } | Stmt::Continue { .. } => false,
    }
}

fn else_assigns_identifier(else_block: &ElseBlock, name: &str) -> bool {
    else_block
        .if_stmt
        .as_ref()
        .is_some_and(|stmt| stmt_assigns_identifier(&stmt.0, name))
        || else_block
            .block
            .as_ref()
            .is_some_and(|block| assigns_identifier(block, name))
}

fn arm_assigns_identifier(arm: &MatchArm, name: &str) -> bool {
    arm.guard
        .as_ref()
        .is_some_and(|guard| expr_assigns_identifier(&guard.0, name))
        || expr_assigns_identifier(&arm.body.0, name)
}

fn call_args_assign_identifier(args: &[CallArg], name: &str) -> bool {
    args.iter()
        .any(|arg| expr_assigns_identifier(&arg.expr().0, name))
}

fn expr_assigns_identifier(expr: &Expr, name: &str) -> bool {
    hew_parser::stack::ensure_sufficient_stack(|| expr_assigns_identifier_inner(expr, name))
}

#[allow(
    clippy::too_many_lines,
    reason = "expression visitor enumerates every Expr shape so assignment sites are not missed"
)]
fn expr_assigns_identifier_inner(expr: &Expr, name: &str) -> bool {
    match expr {
        Expr::Block(block)
        | Expr::Scope { body: block }
        | Expr::ForkBlock { body: block }
        | Expr::GenBlock { body: block } => assigns_identifier(block, name),
        Expr::UnsafeBlock(block) => assigns_identifier(block, name),
        Expr::If {
            condition,
            then_block,
            else_block,
        } => {
            expr_assigns_identifier(&condition.0, name)
                || expr_assigns_identifier(&then_block.0, name)
                || else_block
                    .as_ref()
                    .is_some_and(|else_block| expr_assigns_identifier(&else_block.0, name))
        }
        Expr::IfLet {
            conditions,
            body,
            else_body,
        } => {
            condition_exprs(conditions).any(|expr| expr_assigns_identifier(&expr.0, name))
                || assigns_identifier(body, name)
                || else_body
                    .as_ref()
                    .is_some_and(|else_body| expr_assigns_identifier(&else_body.0, name))
        }
        Expr::Match { scrutinee, arms } => {
            expr_assigns_identifier(&scrutinee.0, name)
                || arms.iter().any(|arm| arm_assigns_identifier(arm, name))
        }
        Expr::Lambda { body, .. } | Expr::SpawnLambdaActor { body, .. } => {
            expr_assigns_identifier(&body.0, name)
        }
        Expr::Spawn { target, args, .. } => {
            expr_assigns_identifier(&target.0, name)
                || args
                    .iter()
                    .any(|(_, value)| expr_assigns_identifier(&value.0, name))
        }
        Expr::With { bindings, body, .. } => {
            bindings
                .iter()
                .any(|binding| expr_assigns_identifier(&binding.value.0, name))
                || assigns_identifier(body, name)
        }
        Expr::ScopeDeadline { duration, body } => {
            expr_assigns_identifier(&duration.0, name) || assigns_identifier(body, name)
        }
        Expr::Call { function, args, .. } => {
            expr_assigns_identifier(&function.0, name) || call_args_assign_identifier(args, name)
        }
        Expr::MethodCall { receiver, args, .. } => {
            expr_assigns_identifier(&receiver.0, name) || call_args_assign_identifier(args, name)
        }
        Expr::StructInit { fields, base, .. } => {
            fields
                .iter()
                .any(|(_, value)| expr_assigns_identifier(&value.0, name))
                || base
                    .as_ref()
                    .is_some_and(|base| expr_assigns_identifier(&base.0, name))
        }
        Expr::ContextVariant(context) => context.record.as_ref().is_some_and(|record| {
            record
                .fields
                .iter()
                .any(|(_, value)| expr_assigns_identifier(&value.0, name))
                || record
                    .base
                    .as_ref()
                    .is_some_and(|base| expr_assigns_identifier(&base.0, name))
        }),
        Expr::GenericApplySuffix { target, .. } => expr_assigns_identifier(&target.0, name),
        Expr::RecordInitSuffix {
            target,
            fields,
            base,
        } => {
            expr_assigns_identifier(&target.0, name)
                || fields
                    .iter()
                    .any(|(_, value)| expr_assigns_identifier(&value.0, name))
                || base
                    .as_ref()
                    .is_some_and(|base| expr_assigns_identifier(&base.0, name))
        }
        Expr::Select { arms, timeout } => {
            arms.iter().any(|arm| {
                expr_assigns_identifier(&arm.source.0, name)
                    || expr_assigns_identifier(&arm.body.0, name)
            }) || timeout.as_ref().is_some_and(|timeout| {
                expr_assigns_identifier(&timeout.duration.0, name)
                    || expr_assigns_identifier(&timeout.body.0, name)
            })
        }
        Expr::InterpolatedString(parts) => parts.iter().any(|part| match part {
            StringPart::Literal(_) => false,
            StringPart::Expr(expr) | StringPart::StructuralExpr(expr) => {
                expr_assigns_identifier(&expr.0, name)
            }
        }),
        Expr::Tuple(items) | Expr::Race(items) => items
            .iter()
            .any(|item| expr_assigns_identifier(&item.0, name)),
        Expr::Array(elements) => elements
            .iter()
            .any(|element| expr_assigns_identifier(&element.expr().0, name)),
        Expr::ArrayRepeat { value, count } => {
            expr_assigns_identifier(&value.0, name) || expr_assigns_identifier(&count.0, name)
        }
        Expr::MapLiteral { entries } => entries.iter().any(|(key, value)| {
            expr_assigns_identifier(&key.0, name) || expr_assigns_identifier(&value.0, name)
        }),
        Expr::Binary { first, steps } => Expr::binary_operands(first, steps)
            .any(|operand| expr_assigns_identifier(&operand.0, name)),
        Expr::Coalesce { left, right }
        | Expr::OptionalChain {
            receiver: left,
            body: right,
        } => expr_assigns_identifier(&left.0, name) || expr_assigns_identifier(&right.0, name),
        Expr::Handle {
            operand: left,
            body: right,
            ..
        } => expr_assigns_identifier(&left.0, name) || expr_assigns_identifier(&right.0, name),
        Expr::Unary { operand, .. }
        | Expr::ReturnError(operand)
        | Expr::Clone(operand)
        | Expr::Await(operand)
        | Expr::ForkChild { expr: operand, .. } => expr_assigns_identifier(&operand.0, name),
        Expr::Cast { expr, .. }
        | Expr::FieldAccess { object: expr, .. }
        | Expr::PostfixTry(expr) => expr_assigns_identifier(&expr.0, name),
        Expr::Index { object, index } => {
            expr_assigns_identifier(&object.0, name) || expr_assigns_identifier(&index.0, name)
        }
        Expr::Range { start, end, .. } => {
            start
                .as_ref()
                .is_some_and(|start| expr_assigns_identifier(&start.0, name))
                || end
                    .as_ref()
                    .is_some_and(|end| expr_assigns_identifier(&end.0, name))
        }
        Expr::Is { lhs, rhs } => {
            expr_assigns_identifier(&lhs.0, name) || expr_assigns_identifier(&rhs.0, name)
        }
        Expr::MachineEmit { fields, .. } => fields
            .iter()
            .any(|(_, value)| expr_assigns_identifier(&value.0, name)),
        Expr::Yield(value) | Expr::Return(value) => value
            .as_ref()
            .is_some_and(|value| expr_assigns_identifier(&value.0, name)),
        Expr::Literal(_)
        | Expr::Ident(_)
        | Expr::QualifiedAssoc(_)
        | Expr::ChainValue
        | Expr::RegexLiteral(_)
        | Expr::ByteStringLiteral(_)
        | Expr::MacroCall(_)
        | Expr::MacroInvocation { .. }
        | Expr::ByteArrayLiteral(_) => false,
    }
}
