//! The `needless_range_loop` lint.
//!
//! Flags `for i in 0 .. xs.len() { ... }` loops where the index `i` is used
//! for nothing but indexing `xs` (`xs[i]` or `xs.get(i)`), so the loop is
//! exactly equivalent to iterating the collection directly
//! (`for x in xs { ... }`).
//!
//! A clone-free element iterates by borrow, which is what `xs[i]` reads
//! anyway, so the suggestion holds for plain trait objects as well.
//!
//! This is the compiler-side analogue of Clippy's `needless_range_loop`: a
//! *use* check, not a global dataflow analysis. It runs on the typed AST in
//! the checker because `for` loops are lowered away (into counter loops) by the
//! time MIR exists, and because the checker already knows that the `.len()`
//! receiver is an indexable collection.
//!
//! ## Precision over recall
//!
//! The lint only fires when the rewrite is unambiguously valid, so the body
//! scan ([`BodyScan`]) is deliberately conservative — *any* shape it cannot
//! prove safe disqualifies the loop:
//!
//! - every occurrence of the index `i` must be the index of `xs[i]` or the sole
//!   positional argument of `xs.get(i)`;
//! - the collection `xs` must appear *only* inside those two access shapes (so
//!   a `xs.push(..)` / `xs.len()` / bare `xs` use, or a write through `xs[i] =`,
//!   all disqualify — this subsumes "length-mutated in the loop");
//! - neither `i` nor `xs` may be reassigned or shadowed inside the body;
//! - at least one real `xs[i]` / `xs.get(i)` access must be present.

use hew_parser::ast::Ident;
use hew_parser::ast::{
    condition_exprs, BinaryOp, Block, CallArg, ConditionItem, ElseBlock, Expr, Literal, MatchArm,
    Pattern, SelectArm, Spanned, Stmt, StringPart,
};

use crate::builtin_type::BuiltinType;
use crate::error::TypeError;
use crate::ty::Ty;
use hew_parser::diagnostic::{Applicability, DiagnosticFix, TextEdit};

use super::{LintCtx, LintId, LintLevels};

/// Entry point: discover candidate range loops anywhere in `body` and emit a
/// diagnostic for each one that survives the precision checks.
pub(super) fn check(ctx: &LintCtx, levels: &LintLevels, body: &Block, out: &mut Vec<TypeError>) {
    find_in_block(ctx, levels, body, out);
}

// ── candidate discovery ──────────────────────────────────────────────

fn find_in_block(ctx: &LintCtx, levels: &LintLevels, block: &Block, out: &mut Vec<TypeError>) {
    for (stmt, _) in &block.stmts {
        find_in_stmt(ctx, levels, stmt, out);
    }
    if let Some(trailing) = &block.trailing_expr {
        find_in_expr(ctx, levels, &trailing.0, out);
    }
}

#[allow(
    clippy::too_many_lines,
    reason = "statement visitor enumerates every block-bearing stmt shape"
)]
fn find_in_stmt(ctx: &LintCtx, levels: &LintLevels, stmt: &Stmt, out: &mut Vec<TypeError>) {
    match stmt {
        Stmt::For {
            pattern,
            iterable,
            body,
            ..
        } => {
            // Test this loop, then descend so nested range loops are found too.
            try_flag(ctx, levels, pattern, iterable, body, out);
            find_in_expr(ctx, levels, &iterable.0, out);
            find_in_block(ctx, levels, body, out);
        }
        Stmt::Loop { body, .. } => find_in_block(ctx, levels, body, out),
        Stmt::While {
            condition, body, ..
        } => {
            find_in_expr(ctx, levels, &condition.0, out);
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
            if let Some(eb) = else_block {
                find_in_else(ctx, levels, eb, out);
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
            if let Some(eb) = else_body {
                find_in_expr(ctx, levels, &eb.0, out);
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
            if let Some(v) = value {
                find_in_expr(ctx, levels, &v.0, out);
            }
            if let Some(eb) = else_block {
                find_in_block(ctx, levels, eb, out);
            }
        }
        Stmt::Var { value, .. } | Stmt::Return(value) => {
            if let Some(v) = value {
                find_in_expr(ctx, levels, &v.0, out);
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
        find_in_stmt(ctx, levels, &if_stmt.0, out);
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

/// Descend into the block-bearing expression shapes so nested loops are
/// discovered. This walk only needs to reach *blocks* (where `for` statements
/// live); leaf and non-nesting expressions are ignored — that only affects
/// recall, never soundness, since each discovered loop is independently
/// verified by [`BodyScan`].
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
        Expr::GenBlock { body } => find_in_block(ctx, levels, body, out),
        Expr::If {
            condition,
            then_block,
            else_block,
        } => {
            find_in_expr(ctx, levels, &condition.0, out);
            find_in_expr(ctx, levels, &then_block.0, out);
            if let Some(eb) = else_block {
                find_in_expr(ctx, levels, &eb.0, out);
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
            if let Some(eb) = else_body {
                find_in_expr(ctx, levels, &eb.0, out);
            }
        }
        Expr::Match { scrutinee, arms } => {
            find_in_expr(ctx, levels, &scrutinee.0, out);
            for arm in arms {
                find_in_arm(ctx, levels, arm, out);
            }
        }
        Expr::Lambda { body, .. } | Expr::SpawnLambdaActor { body, .. } => {
            find_in_expr(ctx, levels, &body.0, out);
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
        Expr::Await(inner)
        | Expr::ReturnError(inner)
        | Expr::Clone(inner)
        | Expr::Unary { operand: inner, .. }
        | Expr::ForkChild { expr: inner, .. } => find_in_expr(ctx, levels, &inner.0, out),
        Expr::PostfixTry(inner) => find_in_expr(ctx, levels, &inner.0, out),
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
        // Remaining shapes do not introduce blocks that can hold a `for`
        // statement at the granularity this lint cares about; skipping them
        // only lowers recall.
        _ => {}
    }
}

// ── candidate matching ───────────────────────────────────────────────

/// If this `for` loop is `for i in 0 .. coll.len()` over a lintable collection
/// `coll`, run the precision scan and emit when the rewrite is valid.
fn try_flag(
    ctx: &LintCtx,
    levels: &LintLevels,
    pattern: &Spanned<Pattern>,
    iterable: &Spanned<Expr>,
    body: &Block,
    out: &mut Vec<TypeError>,
) {
    // pattern must be a plain `i` binding.
    let Pattern::Identifier(idx) = &pattern.0 else {
        return;
    };
    // iterable must be `0 .. <expr>` (exclusive range, literal-zero start).
    let Some((left, BinaryOp::Range, right)) = iterable.0.as_binary_pair() else {
        return;
    };
    if !matches!(&left.0, Expr::Literal(Literal::Integer { value: 0, .. })) {
        return;
    }
    // end must be `coll.len()` with `coll` a plain identifier.
    let Expr::MethodCall {
        receiver,
        method,
        args,
    } = &right.0
    else {
        return;
    };
    if method.0.name.as_str() != "len" || !args.is_empty() {
        return;
    }
    let Expr::Ident(coll) = &receiver.0 else {
        return;
    };
    // `coll` must be a collection where direct iteration is executable and
    // yields exactly the elements that `coll[i]` / `coll.get(i)` produce.
    // A clone-free element iterates by borrow, exactly as `coll[i]` reads it.
    let Some(coll_ty) = ctx.resolved_type_at(&receiver.1) else {
        return;
    };
    if !is_lintable_collection(&coll_ty)
        || vec_element_type(&coll_ty).is_none_or(|elem| matches!(elem, Ty::Error))
    {
        return;
    }

    let mut scan = BodyScan {
        idx: idx.name.as_str(),
        coll: coll.name.as_str(),
        ok: true,
        accesses: 0,
        indexed: Vec::new(),
    };
    scan.block(body);
    if !scan.ok || scan.accesses == 0 {
        return;
    }

    let elem = suggested_elem_name(coll.name.as_str());
    let fix = ctx.source.and_then(|source| {
        let ty = vec_element_type(&coll_ty)?;
        // Iterating a scalar cannot change its ownership. A get() call
        // yields an Option and must never be replaced with a bare element.
        if !(ty.is_numeric() || matches!(ty, Ty::Bool | Ty::Char)) {
            return None;
        }
        scan.fix(source, &iterable.1)
    });
    ctx.emit(
        levels,
        LintId::NeedlessRangeLoop,
        &(pattern.1.start..iterable.1.end),
        format!("the loop variable `{idx}` is only used to index `{coll}`"),
        format!("iterate the collection directly: `for {elem} in {coll} {{ … }}`"),
        fix,
        out,
    );
}

/// Collections for which `for x in coll` is exactly equivalent to indexing
/// `coll[0..coll.len()]`. Restricted to `Vec<_>` (precision over recall);
/// extend once another type's iteration/index parity is confirmed.
fn is_lintable_collection(ty: &Ty) -> bool {
    matches!(
        ty,
        Ty::Named {
            head: crate::TypeHead::Builtin(BuiltinType::Vec),
            ..
        }
    )
}

fn vec_element_type(ty: &Ty) -> Option<&Ty> {
    let Ty::Named {
        head: crate::TypeHead::Builtin(BuiltinType::Vec),
        args,
        ..
    } = ty
    else {
        return None;
    };
    args.first()
}

/// A crude singularisation for the suggested element name: `xs` → `x`,
/// `items` → `item`; anything that does not end in `s` falls back to `item`.
fn suggested_elem_name(coll: &str) -> String {
    if let Some(stripped) = coll.strip_suffix('s') {
        if !stripped.is_empty() {
            return stripped.to_string();
        }
    }
    "item".to_string()
}

// ── body scan (the precision check) ──────────────────────────────────

/// Conservative scanner over a candidate loop body.
///
/// Walks the whole body; sets `ok = false` the moment it sees anything that
/// makes the `for x in coll` rewrite unsafe, and counts the legitimate
/// `coll[i]` / `coll.get(i)` accesses so a loop that never indexes is not
/// flagged. The `Expr` / `Stmt` matches are exhaustive (no wildcard) so a new
/// AST node forces a deliberate decision here rather than silently slipping
/// through as a false positive.
struct BodyScan<'a> {
    idx: &'a str,
    coll: &'a str,
    ok: bool,
    accesses: usize,
    indexed: Vec<hew_parser::ast::Span>,
}

impl BodyScan<'_> {
    /// Reuse the existing binder so no new name can capture a body reference.
    fn fix(&self, source: &str, iterable: &hew_parser::ast::Span) -> Option<DiagnosticFix> {
        let range = source.get(iterable.clone())?;
        if self.indexed.len() != self.accesses || range.contains("//") || range.contains("/*") {
            return None;
        }
        let mut fix = DiagnosticFix::replace(
            "Iterate over the values",
            iterable.clone(),
            self.coll,
            Applicability::MachineApplicable,
        );
        for span in &self.indexed {
            let access = source.get(span.clone())?;
            let inside = access
                .strip_prefix(self.coll)?
                .trim_start()
                .strip_prefix('[')?
                .trim();
            if inside != self.idx || span.start < iterable.end {
                return None;
            }
            let tail = source.get(span.end..)?;
            let rest = tail.trim_start().strip_prefix(']')?;
            fix.edits.push(TextEdit {
                span: (span.start..source.len() - rest.len()).into(),
                new_text: self.idx.to_owned(),
            });
        }
        Some(fix)
    }

    fn block(&mut self, block: &Block) {
        for (stmt, _) in &block.stmts {
            self.stmt(stmt);
            if !self.ok {
                return;
            }
        }
        if let Some(trailing) = &block.trailing_expr {
            self.expr(&trailing.0);
        }
    }

    #[allow(
        clippy::too_many_lines,
        reason = "exhaustive statement visitor keeps the precision check sound"
    )]
    fn stmt(&mut self, stmt: &Stmt) {
        if !self.ok {
            return;
        }
        match stmt {
            Stmt::Let {
                pattern,
                value,
                else_block,
                ..
            } => {
                if self.pattern_shadows(&pattern.0) {
                    self.ok = false;
                    return;
                }
                if let Some(v) = value {
                    self.expr(&v.0);
                }
                if let Some(eb) = else_block {
                    self.block(eb);
                }
            }
            Stmt::Var { name, value, .. } => {
                if name.name.as_str() == self.idx || name.name.as_str() == self.coll {
                    self.ok = false;
                    return;
                }
                if let Some(v) = value {
                    self.expr(&v.0);
                }
            }
            Stmt::Assign { target, value, .. } => {
                // A write whose target mentions `i` or `coll` (reassigning the
                // index, reassigning the collection, or writing through
                // `coll[i]`) makes the element-iteration rewrite invalid.
                if expr_mentions(self.idx, self.coll, &target.0) {
                    self.ok = false;
                    return;
                }
                self.expr(&value.0);
            }
            Stmt::If {
                condition,
                then_block,
                else_block,
            } => {
                self.expr(&condition.0);
                self.block(then_block);
                if let Some(eb) = else_block {
                    self.else_block(eb);
                }
            }
            Stmt::IfLet {
                conditions,
                body,
                else_body,
            } => {
                if self.condition_shadows(conditions) {
                    self.ok = false;
                    return;
                }
                for expr in condition_exprs(conditions) {
                    self.expr(&expr.0);
                }
                self.block(body);
                if let Some(eb) = else_body {
                    self.expr(&eb.0);
                }
            }
            Stmt::Match { scrutinee, arms } => {
                self.expr(&scrutinee.0);
                for arm in arms {
                    self.arm(arm);
                    if !self.ok {
                        return;
                    }
                }
            }
            Stmt::Loop { body, .. } => self.block(body),
            Stmt::For {
                pattern,
                iterable,
                body,
                ..
            } => {
                if self.pattern_shadows(&pattern.0) {
                    self.ok = false;
                    return;
                }
                self.expr(&iterable.0);
                self.block(body);
            }
            Stmt::While {
                condition, body, ..
            } => {
                self.expr(&condition.0);
                self.block(body);
            }
            Stmt::WhileLet {
                conditions, body, ..
            } => {
                if self.condition_shadows(conditions) {
                    self.ok = false;
                    return;
                }
                for expr in condition_exprs(conditions) {
                    self.expr(&expr.0);
                }
                self.block(body);
            }
            Stmt::Return(value) => {
                if let Some(v) = value {
                    self.expr(&v.0);
                }
            }
            Stmt::Break { .. } | Stmt::Continue { .. } => {}
            Stmt::Defer { body: expr, .. } => self.expr(&expr.0),
            Stmt::Expression(expr) => self.expr(&expr.0),
        }
    }

    fn else_block(&mut self, else_block: &ElseBlock) {
        if let Some(if_stmt) = &else_block.if_stmt {
            self.stmt(&if_stmt.0);
        }
        if let Some(block) = &else_block.block {
            self.block(block);
        }
    }

    fn arm(&mut self, arm: &MatchArm) {
        if self.pattern_shadows(&arm.pattern.0) {
            self.ok = false;
            return;
        }
        if let Some(guard) = &arm.guard {
            self.expr(&guard.0);
        }
        self.expr(&arm.body.0);
    }

    fn expr(&mut self, expr: &Expr) {
        hew_parser::stack::ensure_sufficient_stack(|| self.expr_inner(expr));
    }

    #[allow(
        clippy::too_many_lines,
        reason = "exhaustive expression visitor keeps the precision check sound"
    )]
    fn expr_inner(&mut self, expr: &Expr) {
        if !self.ok {
            return;
        }
        // The two permitted shapes consume both `coll` and `i`; count the
        // access and stop descending so the inner identifiers are not flagged.
        if self.is_allowed_access(expr) {
            if let Expr::Index { object, index } = expr {
                self.indexed.push(object.1.start..index.1.end);
            }
            self.accesses += 1;
            return;
        }
        match expr {
            Expr::Ident(name) => {
                if name.name.as_str() == self.idx || name.name.as_str() == self.coll {
                    self.ok = false;
                }
            }
            Expr::QualifiedAssoc(_)
            | Expr::ChainValue
            | Expr::Literal(_)
            | Expr::RegexLiteral(_)
            | Expr::ByteStringLiteral(_)
            | Expr::MacroCall(_)
            | Expr::MacroInvocation { .. }
            | Expr::ByteArrayLiteral(_) => {}
            Expr::ContextVariant(context) => {
                if let Some(record) = &context.record {
                    for (_, value) in &record.fields {
                        self.expr(&value.0);
                    }
                    if let Some(base) = &record.base {
                        self.expr(&base.0);
                    }
                }
            }
            Expr::GenericApplySuffix { target, .. } => self.expr(&target.0),
            Expr::RecordInitSuffix {
                target,
                fields,
                base,
                ..
            } => {
                self.expr(&target.0);
                for (_, value) in fields {
                    self.expr(&value.0);
                }
                if let Some(base) = base {
                    self.expr(&base.0);
                }
            }
            Expr::Binary { first, steps } => {
                for operand in Expr::binary_operands(first, steps) {
                    self.expr(&operand.0);
                }
            }
            Expr::Coalesce { left, right }
            | Expr::OptionalChain {
                receiver: left,
                body: right,
            } => {
                self.expr(&left.0);
                self.expr(&right.0);
            }
            Expr::Handle {
                operand: left,
                body: right,
                ..
            } => {
                self.expr(&left.0);
                self.expr(&right.0);
            }
            Expr::Unary { operand, .. } => self.expr(&operand.0),
            Expr::ReturnError(inner) | Expr::Clone(inner) | Expr::Await(inner) => {
                self.expr(&inner.0);
            }
            Expr::PostfixTry(inner)
            | Expr::Cast { expr: inner, .. }
            | Expr::FieldAccess { object: inner, .. } => self.expr(&inner.0),
            Expr::Tuple(items) => {
                for item in items {
                    self.expr(&item.0);
                }
            }
            Expr::Array(elements) => {
                for element in elements {
                    self.expr(&element.expr().0);
                }
            }
            Expr::ArrayRepeat { value, count } => {
                self.expr(&value.0);
                self.expr(&count.0);
            }
            Expr::MapLiteral { entries } => {
                for (k, v) in entries {
                    self.expr(&k.0);
                    self.expr(&v.0);
                }
            }
            Expr::Block(block)
            | Expr::Scope { body: block }
            | Expr::ForkBlock { body: block }
            | Expr::GenBlock { body: block } => self.block(block),
            Expr::UnsafeBlock(block) => self.block(block),
            Expr::If {
                condition,
                then_block,
                else_block,
            } => {
                self.expr(&condition.0);
                self.expr(&then_block.0);
                if let Some(eb) = else_block {
                    self.expr(&eb.0);
                }
            }
            Expr::IfLet {
                conditions,
                body,
                else_body,
            } => {
                if self.condition_shadows(conditions) {
                    self.ok = false;
                    return;
                }
                for expr in condition_exprs(conditions) {
                    self.expr(&expr.0);
                }
                self.block(body);
                if let Some(eb) = else_body {
                    self.expr(&eb.0);
                }
            }
            Expr::Match { scrutinee, arms } => {
                self.expr(&scrutinee.0);
                for arm in arms {
                    self.arm(arm);
                    if !self.ok {
                        return;
                    }
                }
            }
            Expr::Lambda { params, body, .. } => {
                if params
                    .iter()
                    .any(|p| p.name == Ident::new(self.idx) || p.name == Ident::new(self.coll))
                {
                    self.ok = false;
                    return;
                }
                self.expr(&body.0);
            }
            Expr::SpawnLambdaActor { params, body, .. } => {
                if params
                    .iter()
                    .any(|p| p.name == Ident::new(self.idx) || p.name == Ident::new(self.coll))
                {
                    self.ok = false;
                    return;
                }
                self.expr(&body.0);
            }
            Expr::Spawn { target, args, .. } => {
                self.expr(&target.0);
                for (_, value) in args {
                    self.expr(&value.0);
                }
            }
            Expr::ForkChild { expr } => self.expr(&expr.0),
            Expr::With { bindings, body, .. } => {
                for binding in bindings {
                    self.expr(&binding.value.0);
                }
                self.block(body);
            }
            Expr::ScopeDeadline { duration, body } => {
                self.expr(&duration.0);
                self.block(body);
            }
            Expr::InterpolatedString(parts) => {
                for part in parts {
                    if let StringPart::Expr(inner) | StringPart::StructuralExpr(inner) = part {
                        self.expr(&inner.0);
                    }
                }
            }
            Expr::Call { function, args, .. } => {
                self.expr(&function.0);
                self.call_args(args);
            }
            Expr::MethodCall { receiver, args, .. } => {
                self.expr(&receiver.0);
                self.call_args(args);
            }
            Expr::StructInit { fields, base, .. } => {
                for (_, value) in fields {
                    self.expr(&value.0);
                }
                if let Some(base) = base {
                    self.expr(&base.0);
                }
            }
            Expr::Select { arms, timeout } => {
                for arm in arms {
                    self.select_arm(arm);
                    if !self.ok {
                        return;
                    }
                }
                if let Some(timeout) = timeout {
                    self.expr(&timeout.duration.0);
                    self.expr(&timeout.body.0);
                }
            }
            Expr::Yield(value) | Expr::Return(value) => {
                if let Some(v) = value {
                    self.expr(&v.0);
                }
            }
            Expr::Index { object, index } => {
                self.expr(&object.0);
                self.expr(&index.0);
            }
            Expr::Range { start, end, .. } => {
                if let Some(start) = start {
                    self.expr(&start.0);
                }
                if let Some(end) = end {
                    self.expr(&end.0);
                }
            }
            Expr::Is { lhs, rhs } => {
                self.expr(&lhs.0);
                self.expr(&rhs.0);
            }
            Expr::MachineEmit { fields, .. } => {
                for (_, value) in fields {
                    self.expr(&value.0);
                }
            }
        }
    }

    fn call_args(&mut self, args: &[CallArg]) {
        for arg in args {
            self.expr(&arg.expr().0);
            if !self.ok {
                return;
            }
        }
    }

    fn select_arm(&mut self, arm: &SelectArm) {
        if self.pattern_shadows(&arm.binding.0) {
            self.ok = false;
            return;
        }
        self.expr(&arm.source.0);
        self.expr(&arm.body.0);
    }

    /// Is `expr` one of the two permitted index accesses (`coll[i]` /
    /// `coll.get(i)`) on exactly this loop's collection and index?
    fn is_allowed_access(&self, expr: &Expr) -> bool {
        match expr {
            Expr::Index { object, index } => {
                is_ident(&object.0, self.coll) && is_ident(&index.0, self.idx)
            }
            Expr::MethodCall {
                receiver,
                method,
                args,
            } => {
                method.0.name.as_str() == "get"
                    && is_ident(&receiver.0, self.coll)
                    && args.len() == 1
                    && matches!(
                        &args[0],
                        CallArg::Positional((Expr::Ident(name), _)) if name.name.as_str() == self.idx
                    )
            }
            _ => false,
        }
    }

    /// Does `pattern` bind a name equal to the loop's index or collection?
    /// Such a binding shadows the loop variable, so the access analysis can no
    /// longer prove safety — disqualify conservatively.
    fn pattern_shadows(&self, pattern: &Pattern) -> bool {
        pattern_binds(pattern, self.idx) || pattern_binds(pattern, self.coll)
    }

    /// Whether any `let` operand of a pattern condition rebinds the loop's
    /// index or collection name.
    fn condition_shadows(&self, conditions: &[ConditionItem]) -> bool {
        conditions.iter().any(|item| match item {
            ConditionItem::Let { pattern, .. } => self.pattern_shadows(&pattern.0),
            ConditionItem::Expr(_) => false,
        })
    }
}

fn is_ident(expr: &Expr, name: &str) -> bool {
    matches!(expr, Expr::Ident(n) if n.name.as_str() == name)
}

/// Whether `pattern` introduces a binding named `name`.
fn pattern_binds(pattern: &Pattern, name: &str) -> bool {
    match pattern {
        Pattern::Identifier(n) => n.name.as_str() == name,
        Pattern::Tuple(patterns) => patterns.iter().any(|p| pattern_binds(&p.0, name)),
        Pattern::NominalPath { payload, .. } => payload
            .as_ref()
            .is_some_and(|payload| nominal_payload_binds(payload, name)),
        Pattern::ContextVariant(context) => context
            .payload
            .as_ref()
            .is_some_and(|payload| nominal_payload_binds(payload, name)),
        Pattern::RecordShorthand { fields, .. } => {
            fields.iter().any(|field| match &field.pattern {
                Some(sub) => pattern_binds(&sub.0, name),
                None => field.name == Ident::new(name),
            })
        }
        Pattern::Or(alternatives) => alternatives
            .iter()
            .any(|alternative| pattern_binds(&alternative.0, name)),
        Pattern::Wildcard | Pattern::Literal(_) | Pattern::Range { .. } | Pattern::Regex { .. } => {
            false
        }
    }
}

fn nominal_payload_binds(payload: &hew_parser::ast::NominalPatternPayload, name: &str) -> bool {
    match payload {
        hew_parser::ast::NominalPatternPayload::Tuple(patterns) => patterns
            .iter()
            .any(|pattern| pattern_binds(&pattern.0, name)),
        hew_parser::ast::NominalPatternPayload::Record { fields, .. } => {
            fields.iter().any(|field| {
                field
                    .pattern
                    .as_ref()
                    .map_or(field.name == Ident::new(name), |pattern| {
                        pattern_binds(&pattern.0, name)
                    })
            })
        }
    }
}

/// Strict reference check used on assignment *targets*: does `expr` mention the
/// index or the collection anywhere? Targets are l-values (identifiers, index,
/// field access), so unexpected shapes conservatively count as a mention.
fn expr_mentions(idx: &str, coll: &str, expr: &Expr) -> bool {
    hew_parser::stack::ensure_sufficient_stack(|| expr_mentions_inner(idx, coll, expr))
}

fn expr_mentions_inner(idx: &str, coll: &str, expr: &Expr) -> bool {
    match expr {
        Expr::Ident(name) => name.name.as_str() == idx || name.name.as_str() == coll,
        Expr::Index { object, index } => {
            expr_mentions(idx, coll, &object.0) || expr_mentions(idx, coll, &index.0)
        }
        Expr::FieldAccess { object, .. } => expr_mentions(idx, coll, &object.0),
        _ => true,
    }
}
