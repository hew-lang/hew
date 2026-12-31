//! Analysis module for inlay hints.
//!
//! Produces inlay hints (type annotations for unannotated `let`/`var` bindings
//! plus inferred lambda/function/method return types) using byte offsets rather
//! than LSP positions.

use rustc_hash::FxHashMap as HashMap;

use hew_parser::ast::{
    condition_exprs, Block, CallArg, Expr, Item, Span, Stmt, StringPart, Symbol, TraitItem,
    TypeExpr,
};
use hew_parser::ParseResult;
use hew_types::check::scope::Resolution;
use hew_types::check::{FnSig, SpanKey};
use hew_types::{DeclarationKind, DefId, Ty, TypeCheckOutput};

use crate::method_lookup::lookup_method_sig;
use crate::{InlayHint, InlayHintKind, OffsetSpan};

/// Pre-indexed root-module checker facts built once per `build_inlay_hints`
/// pass to avoid linearly scanning stdlib-inflated checker tables on every
/// declaration, call or method call.
struct InlayHintIndex<'tc> {
    decl_sigs: HashMap<(usize, usize, &'tc str), &'tc FnSig>,
    resolutions: Vec<(usize, usize, Resolution)>,
    resolutions_max_end: Vec<usize>,
    expr_types_by_end: HashMap<usize, (&'tc SpanKey, &'tc Ty)>,
    actors: Vec<(usize, usize, DefId)>,
}

impl<'tc> InlayHintIndex<'tc> {
    fn new(tc: &'tc TypeCheckOutput) -> Self {
        let viewed = tc.viewed_source();
        let mut decl_sigs = HashMap::default();
        for (id, sig) in &tc.fn_sigs {
            let Some(site) = tc.defs.site(*id) else {
                continue;
            };
            if site.module() == viewed {
                let span = site.span();
                decl_sigs
                    .entry((span.start, span.end, tc.defs.name(*id).as_str()))
                    .or_insert(sig);
            }
        }

        let mut resolutions: Vec<(usize, usize, Resolution)> = tc
            .resolutions
            .iter()
            .filter(|(key, _)| key.module_idx == 0 && key.start < key.end)
            .map(|(key, &resolution)| (key.start, key.end, resolution))
            .collect();
        resolutions.sort_unstable_by_key(|&(start, end, _)| (start, end));
        let mut resolutions_max_end = Vec::with_capacity(resolutions.len());
        let mut running_max = 0usize;
        for &(_, end, _) in &resolutions {
            running_max = running_max.max(end);
            resolutions_max_end.push(running_max);
        }

        let mut expr_types_by_end: HashMap<usize, (&'tc SpanKey, &'tc Ty)> = HashMap::default();
        for (span_key, ty) in &tc.expr_types {
            if span_key.module_idx != 0 {
                continue;
            }
            expr_types_by_end
                .entry(span_key.end)
                .and_modify(|existing| {
                    let new_len = span_key.end.saturating_sub(span_key.start);
                    let old_len = existing.0.end.saturating_sub(existing.0.start);
                    if new_len < old_len {
                        *existing = (span_key, ty);
                    }
                })
                .or_insert((span_key, ty));
        }

        let viewed = tc.viewed_source();
        let actors = tc
            .defs
            .ids()
            .filter(|&id| tc.defs.kind(id) == DeclarationKind::Actor)
            .filter_map(|id| {
                let site = tc.defs.site(id)?;
                (site.module() == viewed).then(|| {
                    let span = site.span();
                    (span.start, span.end, id)
                })
            })
            .collect();

        Self {
            decl_sigs,
            resolutions,
            resolutions_max_end,
            expr_types_by_end,
            actors,
        }
    }

    fn checked_decl_sig(&self, span: &Span, name: &str) -> Option<&'tc FnSig> {
        self.decl_sigs.get(&(span.start, span.end, name)).copied()
    }

    fn resolution_at(&self, offset: usize) -> Option<(OffsetSpan, Resolution)> {
        let mut i = self
            .resolutions
            .partition_point(|&(start, _, _)| start <= offset);
        let mut best: Option<(OffsetSpan, Resolution)> = None;
        while i > 0 {
            i -= 1;
            if self.resolutions_max_end[i] < offset {
                break;
            }
            let (start, end, resolution) = self.resolutions[i];
            if offset <= end {
                let span = OffsetSpan { start, end };
                let is_better = match best {
                    None => true,
                    Some((prev, _)) => {
                        (span.end - span.start, span.start, span.end)
                            < (prev.end - prev.start, prev.start, prev.end)
                    }
                };
                if is_better {
                    best = Some((span, resolution));
                }
            }
        }
        best
    }

    fn resolved_callee(&self, start: usize, end: usize) -> Option<Resolution> {
        let (span, resolution) = self.resolution_at(end.checked_sub(1)?)?;
        (start <= span.start && span.end <= end).then_some(resolution)
    }

    fn lexical_signature(
        &self,
        tc: &'tc TypeCheckOutput,
        resolved: Option<Resolution>,
        spelling: &str,
        offset: usize,
    ) -> Option<&'tc FnSig> {
        if let Some(Resolution::Local(_) | Resolution::Field(..) | Resolution::Param(_)) = resolved
        {
            return None;
        }
        let name = Symbol::intern(spelling);
        self.actors
            .iter()
            .find(|&&(start, end, _)| start <= offset && offset < end)
            .and_then(|&(_, _, actor)| {
                tc.defs
                    .member_of_kind(actor, name, DeclarationKind::ActorMethod)
            })
            .and_then(|method| tc.sigs().of(method))
            .or_else(|| tc.visible_callable_signature(spelling))
    }

    fn find_receiver_type(&self, end_offset: usize) -> Option<&'tc Ty> {
        self.expr_types_by_end
            .get(&end_offset)
            .or_else(|| {
                end_offset
                    .checked_sub(1)
                    .and_then(|prev| self.expr_types_by_end.get(&prev))
            })
            .map(|&(_, ty)| ty)
    }
}

/// Build inlay hints for the entire document.
#[must_use]
pub fn build_inlay_hints(
    source: &str,
    parse_result: &ParseResult,
    tc: &TypeCheckOutput,
) -> Vec<InlayHint> {
    let index = InlayHintIndex::new(tc);
    let mut hints = Vec::new();
    for (item, _span) in &parse_result.program.items {
        collect_inlay_hints_from_item(source, item, tc, &index, &mut hints);
    }
    hints
}

#[allow(
    clippy::too_many_lines,
    reason = "exhaustive item traversal keeps hint coverage explicit"
)]
fn collect_inlay_hints_from_item(
    source: &str,
    item: &Item,
    tc: &TypeCheckOutput,
    index: &InlayHintIndex<'_>,
    hints: &mut Vec<InlayHint>,
) {
    match item {
        Item::Const(c) => collect_inlay_hints_from_expr(source, &c.value.0, tc, index, hints),
        Item::Function(f) => {
            push_named_return_type_hint(
                source,
                &f.fn_span,
                f.return_type.is_none(),
                index
                    .checked_decl_sig(&f.fn_span, f.name.name.as_str())
                    .or_else(|| tc.visible_callable_signature(f.name.name.as_str())),
                hints,
            );
            collect_inlay_hints_from_block(source, &f.body, tc, index, hints);
        }
        Item::Actor(a) => {
            for expr in a.mailbox_expressions() {
                collect_inlay_hints_from_expr(source, &expr.0, tc, index, hints);
            }
            if let Some(init) = &a.init {
                collect_inlay_hints_from_block(source, &init.body, tc, index, hints);
            }
            for recv in &a.receive_fns {
                collect_inlay_hints_from_block(source, &recv.body, tc, index, hints);
            }
            for method in &a.methods {
                push_named_return_type_hint(
                    source,
                    &method.fn_span,
                    method.return_type.is_none(),
                    index
                        .checked_decl_sig(&method.fn_span, method.name.name.as_str())
                        .or_else(|| {
                            tc.visible_callable_signature(
                                format!("{}::{}", a.name, method.name).as_str(),
                            )
                        }),
                    hints,
                );
                collect_inlay_hints_from_block(source, &method.body, tc, index, hints);
            }
        }
        Item::Impl(i) => {
            for method in &i.methods {
                let fallback = match &i.target_type.0 {
                    TypeExpr::Named { path, .. } => {
                        tc.visible_callable_signature(format!("{path}::{}", method.name).as_str())
                    }
                    _ => None,
                };
                push_named_return_type_hint(
                    source,
                    &method.fn_span,
                    method.return_type.is_none(),
                    index
                        .checked_decl_sig(&method.fn_span, method.name.name.as_str())
                        .or(fallback),
                    hints,
                );
                collect_inlay_hints_from_block(source, &method.body, tc, index, hints);
            }
        }
        Item::Trait(t) => {
            for trait_item in &t.items {
                if let TraitItem::Method(method) = trait_item {
                    if let Some(body) = &method.body {
                        push_named_return_type_hint(
                            source,
                            &method.span,
                            method.return_type.is_none(),
                            index
                                .checked_decl_sig(&method.span, method.name.name.as_str())
                                .or_else(|| {
                                    tc.visible_callable_signature(
                                        format!("{}::{}", t.name, method.name).as_str(),
                                    )
                                }),
                            hints,
                        );
                        collect_inlay_hints_from_block(source, body, tc, index, hints);
                    }
                }
            }
        }
        Item::Supervisor(s) => {
            for expr in s.policy_expressions() {
                collect_inlay_hints_from_expr(source, &expr.0, tc, index, hints);
            }
            for child in &s.children {
                for arg in child.expressions() {
                    collect_inlay_hints_from_expr(source, &arg.0, tc, index, hints);
                }
            }
        }
        Item::Machine(m) => {
            for transition in m.authored_transitions() {
                if let Some(guard) = &transition.guard {
                    collect_inlay_hints_from_expr(source, &guard.0, tc, index, hints);
                }
                collect_inlay_hints_from_expr(source, &transition.body.0, tc, index, hints);
            }
            for (_, hook) in m.state_hooks() {
                collect_inlay_hints_from_block(source, hook, tc, index, hints);
            }
        }
        _ => {}
    }
}

fn push_named_return_type_hint(
    source: &str,
    fn_span: &Span,
    needs_hint: bool,
    sig: Option<&FnSig>,
    hints: &mut Vec<InlayHint>,
) {
    if !needs_hint {
        return;
    }
    let Some(offset) = find_named_return_hint_offset(source, fn_span) else {
        return;
    };
    let Some(sig) = sig else {
        return;
    };
    hints.push(InlayHint {
        offset,
        label: format!("-> {} ", sig.return_type.user_facing()),
        kind: InlayHintKind::Type,
        padding_left: true,
    });
}

fn find_named_return_hint_offset(source: &str, fn_span: &Span) -> Option<usize> {
    hew_parser::stack::ensure_sufficient_stack(|| {
        find_named_return_hint_offset_inner(source, fn_span)
    })
}

fn find_named_return_hint_offset_inner(source: &str, fn_span: &Span) -> Option<usize> {
    use hew_lexer::Token;

    let slice = source.get(fn_span.start..fn_span.end)?;
    let mut paren_depth = 0usize;
    let mut bracket_depth = 0usize;
    let mut brace_depth = 0usize;
    // Scan lexer tokens so `{` inside strings, comments, attributes or default
    // parameter expressions (e.g. struct literals) never steals the body brace.
    for (token, span) in hew_lexer::Lexer::new(slice) {
        match token {
            Token::LeftParen => paren_depth += 1,
            Token::RightParen => paren_depth = paren_depth.saturating_sub(1),
            Token::LeftBracket | Token::HashBracket => bracket_depth += 1,
            Token::RightBracket => bracket_depth = bracket_depth.saturating_sub(1),
            Token::Where if paren_depth == 0 && bracket_depth == 0 && brace_depth == 0 => {
                return Some(fn_span.start + span.start);
            }
            Token::LeftBrace => {
                if paren_depth == 0 && bracket_depth == 0 && brace_depth == 0 {
                    return Some(fn_span.start + span.start);
                }
                brace_depth += 1;
            }
            Token::RightBrace => brace_depth = brace_depth.saturating_sub(1),
            _ => {}
        }
    }
    None
}

fn collect_inlay_hints_from_block(
    source: &str,
    block: &Block,
    tc: &TypeCheckOutput,
    index: &InlayHintIndex<'_>,
    hints: &mut Vec<InlayHint>,
) {
    for (stmt, _span) in &block.stmts {
        collect_inlay_hints_from_stmt(source, stmt, tc, index, hints);
    }
    if let Some(trailing) = &block.trailing_expr {
        collect_inlay_hints_from_expr(source, &trailing.0, tc, index, hints);
    }
}

#[allow(
    clippy::too_many_lines,
    reason = "exhaustive AST match — splitting would obscure the traversal"
)]
fn collect_inlay_hints_from_stmt(
    source: &str,
    stmt: &Stmt,
    tc: &TypeCheckOutput,
    index: &InlayHintIndex<'_>,
    hints: &mut Vec<InlayHint>,
) {
    match stmt {
        Stmt::Let {
            pattern, ty, value, ..
        } => {
            if ty.is_none() {
                if let Some(value_expr) = value {
                    let span_key = SpanKey {
                        start: value_expr.1.start,
                        end: value_expr.1.end,
                        module_idx: 0,
                    };
                    if let Some(inferred_ty) = tc.expr_types.get(&span_key) {
                        hints.push(InlayHint {
                            offset: pattern.1.end,
                            label: format!(": {}", inferred_ty.user_facing()),
                            kind: InlayHintKind::Type,
                            padding_left: false,
                        });
                    }
                }
            }
            if let Some(value_expr) = value {
                collect_inlay_hints_from_expr(source, &value_expr.0, tc, index, hints);
            }
        }
        Stmt::Var {
            name_span,
            ty,
            value,
            name,
            ..
        } => {
            if ty.is_none() {
                if let Some(value_expr) = value {
                    let span_key = SpanKey {
                        start: value_expr.1.start,
                        end: value_expr.1.end,
                        module_idx: 0,
                    };
                    if let Some(inferred_ty) = tc.expr_types.get(&span_key) {
                        let name_end = if name_span.start < name_span.end
                            && name_span.end <= source.len()
                            && source.is_char_boundary(name_span.end)
                        {
                            name_span.end
                        } else {
                            find_var_name_end(source, &value_expr.1, name.name.as_str())
                        };
                        hints.push(InlayHint {
                            offset: name_end,
                            label: format!(": {}", inferred_ty.user_facing()),
                            kind: InlayHintKind::Type,
                            padding_left: false,
                        });
                    }
                }
            }
            if let Some(value_expr) = value {
                collect_inlay_hints_from_expr(source, &value_expr.0, tc, index, hints);
            }
        }
        Stmt::Loop { body, .. } => {
            collect_inlay_hints_from_block(source, body, tc, index, hints);
        }
        Stmt::While {
            condition, body, ..
        } => {
            collect_inlay_hints_from_expr(source, &condition.0, tc, index, hints);
            collect_inlay_hints_from_block(source, body, tc, index, hints);
        }
        Stmt::WhileLet {
            conditions, body, ..
        } => {
            for expr in condition_exprs(conditions) {
                collect_inlay_hints_from_expr(source, &expr.0, tc, index, hints);
            }
            collect_inlay_hints_from_block(source, body, tc, index, hints);
        }
        Stmt::For { iterable, body, .. } => {
            collect_inlay_hints_from_expr(source, &iterable.0, tc, index, hints);
            collect_inlay_hints_from_block(source, body, tc, index, hints);
        }
        Stmt::If {
            condition,
            then_block,
            else_block,
            ..
        } => {
            collect_inlay_hints_from_expr(source, &condition.0, tc, index, hints);
            collect_inlay_hints_from_block(source, then_block, tc, index, hints);
            if let Some(eb) = else_block {
                if let Some(if_stmt) = &eb.if_stmt {
                    collect_inlay_hints_from_stmt(source, &if_stmt.0, tc, index, hints);
                }
                if let Some(block) = &eb.block {
                    collect_inlay_hints_from_block(source, block, tc, index, hints);
                }
            }
        }
        Stmt::IfLet {
            conditions,
            body,
            else_body,
        } => {
            for expr in condition_exprs(conditions) {
                collect_inlay_hints_from_expr(source, &expr.0, tc, index, hints);
            }
            collect_inlay_hints_from_block(source, body, tc, index, hints);
            if let Some(else_expr) = else_body {
                collect_inlay_hints_from_expr(source, &else_expr.0, tc, index, hints);
            }
        }
        Stmt::Match { scrutinee, arms } => {
            collect_inlay_hints_from_expr(source, &scrutinee.0, tc, index, hints);
            for arm in arms {
                if let Some(guard) = &arm.guard {
                    collect_inlay_hints_from_expr(source, &guard.0, tc, index, hints);
                }
                collect_inlay_hints_from_expr(source, &arm.body.0, tc, index, hints);
            }
        }
        Stmt::Defer { body: expr, .. } => {
            collect_inlay_hints_from_expr(source, &expr.0, tc, index, hints);
        }
        Stmt::Assign { target, value, .. } => {
            collect_inlay_hints_from_expr(source, &target.0, tc, index, hints);
            collect_inlay_hints_from_expr(source, &value.0, tc, index, hints);
        }
        Stmt::Return(Some(val)) => {
            collect_inlay_hints_from_expr(source, &val.0, tc, index, hints);
        }
        Stmt::Expression(expr) => {
            collect_inlay_hints_from_expr(source, &expr.0, tc, index, hints);
        }
        _ => {}
    }
}

fn collect_inlay_hints_from_expr(
    source: &str,
    expr: &Expr,
    tc: &TypeCheckOutput,
    index: &InlayHintIndex<'_>,
    hints: &mut Vec<InlayHint>,
) {
    hew_parser::stack::ensure_sufficient_stack(|| {
        collect_inlay_hints_from_expr_inner(source, expr, tc, index, hints);
    });
}

#[expect(
    clippy::too_many_lines,
    reason = "explicit recursion over all expression variants keeps traversal correct"
)]
fn collect_inlay_hints_from_expr_inner(
    source: &str,
    expr: &Expr,
    tc: &TypeCheckOutput,
    index: &InlayHintIndex<'_>,
    hints: &mut Vec<InlayHint>,
) {
    match expr {
        Expr::ContextVariant(context) => {
            if let Some(record) = &context.record {
                for (_, value) in &record.fields {
                    collect_inlay_hints_from_expr(source, &value.0, tc, index, hints);
                }
                if let Some(base) = &record.base {
                    collect_inlay_hints_from_expr(source, &base.0, tc, index, hints);
                }
            }
        }
        Expr::GenericApplySuffix { target, .. } => {
            collect_inlay_hints_from_expr(source, &target.0, tc, index, hints);
        }
        Expr::RecordInitSuffix {
            target,
            fields,
            base,
            ..
        } => {
            collect_inlay_hints_from_expr(source, &target.0, tc, index, hints);
            for (_, value) in fields {
                collect_inlay_hints_from_expr(source, &value.0, tc, index, hints);
            }
            if let Some(base) = base {
                collect_inlay_hints_from_expr(source, &base.0, tc, index, hints);
            }
        }
        Expr::Binary { first, steps } => {
            for operand in Expr::binary_operands(first, steps) {
                collect_inlay_hints_from_expr(source, &operand.0, tc, index, hints);
            }
        }
        Expr::Coalesce { left, right }
        | Expr::OptionalChain {
            receiver: left,
            body: right,
        } => {
            collect_inlay_hints_from_expr(source, &left.0, tc, index, hints);
            collect_inlay_hints_from_expr(source, &right.0, tc, index, hints);
        }
        Expr::Handle {
            operand: left,
            body: right,
            ..
        } => {
            collect_inlay_hints_from_expr(source, &left.0, tc, index, hints);
            collect_inlay_hints_from_expr(source, &right.0, tc, index, hints);
        }
        Expr::Unary { operand, .. } | Expr::ReturnError(operand) | Expr::Clone(operand) => {
            collect_inlay_hints_from_expr(source, &operand.0, tc, index, hints);
        }
        Expr::Lambda {
            return_type, body, ..
        } => {
            if return_type.is_none() {
                let span_key = SpanKey {
                    start: body.1.start,
                    end: body.1.end,
                    module_idx: 0,
                };
                if let Some(body_ty) = tc.expr_types.get(&span_key) {
                    hints.push(InlayHint {
                        offset: body.1.start,
                        label: format!("-> {} ", body_ty.user_facing()),
                        kind: InlayHintKind::Type,
                        padding_left: true,
                    });
                }
            }
            collect_inlay_hints_from_expr(source, &body.0, tc, index, hints);
        }
        Expr::SpawnLambdaActor { body, .. } => {
            collect_inlay_hints_from_expr(source, &body.0, tc, index, hints);
        }
        Expr::Block(block) | Expr::Scope { body: block } | Expr::ForkBlock { body: block } => {
            collect_inlay_hints_from_block(source, block, tc, index, hints);
        }
        Expr::With { bindings, body, .. } => {
            for binding in bindings {
                collect_inlay_hints_from_expr(source, &binding.value.0, tc, index, hints);
            }
            collect_inlay_hints_from_block(source, body, tc, index, hints);
        }
        Expr::ScopeDeadline { duration, body } => {
            collect_inlay_hints_from_expr(source, &duration.0, tc, index, hints);
            collect_inlay_hints_from_block(source, body, tc, index, hints);
        }
        Expr::UnsafeBlock(block) => {
            collect_inlay_hints_from_block(source, block, tc, index, hints);
        }
        Expr::ForkChild { expr, .. } => {
            collect_inlay_hints_from_expr(source, &expr.0, tc, index, hints);
        }
        Expr::If {
            condition,
            then_block,
            else_block,
            ..
        } => {
            collect_inlay_hints_from_expr(source, &condition.0, tc, index, hints);
            collect_inlay_hints_from_expr(source, &then_block.0, tc, index, hints);
            if let Some(else_expr) = else_block {
                collect_inlay_hints_from_expr(source, &else_expr.0, tc, index, hints);
            }
        }
        Expr::IfLet {
            conditions,
            body,
            else_body,
        } => {
            for expr in condition_exprs(conditions) {
                collect_inlay_hints_from_expr(source, &expr.0, tc, index, hints);
            }
            collect_inlay_hints_from_block(source, body, tc, index, hints);
            if let Some(else_expr) = else_body {
                collect_inlay_hints_from_expr(source, &else_expr.0, tc, index, hints);
            }
        }
        Expr::Match { scrutinee, arms } => {
            collect_inlay_hints_from_expr(source, &scrutinee.0, tc, index, hints);
            for arm in arms {
                if let Some(guard) = &arm.guard {
                    collect_inlay_hints_from_expr(source, &guard.0, tc, index, hints);
                }
                collect_inlay_hints_from_expr(source, &arm.body.0, tc, index, hints);
            }
        }
        Expr::Call { function, args, .. } => {
            collect_inlay_hints_from_expr(source, &function.0, tc, index, hints);
            if let Some(sig) = find_call_signature(source, &function.0, &function.1, tc, index) {
                push_parameter_hints(source, args, &sig.param_names, hints);
            }
            for arg in args {
                let expr = arg.expr();
                collect_inlay_hints_from_expr(source, &expr.0, tc, index, hints);
            }
        }
        Expr::MethodCall {
            receiver,
            method,
            args,
        } => {
            collect_inlay_hints_from_expr(source, &receiver.0, tc, index, hints);
            if let Some(sig) = find_method_call_signature(
                tc,
                index,
                &receiver.1,
                &method.1,
                method.0.name.as_str(),
            ) {
                push_parameter_hints(source, args, &sig.param_names, hints);
            }
            for arg in args {
                let expr = arg.expr();
                collect_inlay_hints_from_expr(source, &expr.0, tc, index, hints);
            }
        }
        Expr::Tuple(exprs) => {
            for expr in exprs {
                collect_inlay_hints_from_expr(source, &expr.0, tc, index, hints);
            }
        }
        Expr::Array(elements) => {
            for element in elements {
                collect_inlay_hints_from_expr(source, &element.expr().0, tc, index, hints);
            }
        }
        Expr::ArrayRepeat { value, count } => {
            collect_inlay_hints_from_expr(source, &value.0, tc, index, hints);
            collect_inlay_hints_from_expr(source, &count.0, tc, index, hints);
        }
        Expr::MapLiteral { entries } => {
            for (key, value) in entries {
                collect_inlay_hints_from_expr(source, &key.0, tc, index, hints);
                collect_inlay_hints_from_expr(source, &value.0, tc, index, hints);
            }
        }
        Expr::StructInit { fields, .. } | Expr::MachineEmit { fields, .. } => {
            for (_, value) in fields {
                collect_inlay_hints_from_expr(source, &value.0, tc, index, hints);
            }
        }
        Expr::Spawn { target, args, .. } => {
            collect_inlay_hints_from_expr(source, &target.0, tc, index, hints);
            for (_, value) in args {
                collect_inlay_hints_from_expr(source, &value.0, tc, index, hints);
            }
        }
        Expr::Select { arms, timeout } => {
            for arm in arms {
                collect_inlay_hints_from_expr(source, &arm.source.0, tc, index, hints);
                collect_inlay_hints_from_expr(source, &arm.body.0, tc, index, hints);
            }
            if let Some(timeout_clause) = timeout {
                collect_inlay_hints_from_expr(source, &timeout_clause.duration.0, tc, index, hints);
                collect_inlay_hints_from_expr(source, &timeout_clause.body.0, tc, index, hints);
            }
        }
        Expr::FieldAccess { object, .. } => {
            collect_inlay_hints_from_expr(source, &object.0, tc, index, hints);
        }
        Expr::Index { object, index: idx } => {
            collect_inlay_hints_from_expr(source, &object.0, tc, index, hints);
            collect_inlay_hints_from_expr(source, &idx.0, tc, index, hints);
        }
        Expr::Cast { expr: inner, .. } | Expr::PostfixTry(inner) => {
            collect_inlay_hints_from_expr(source, &inner.0, tc, index, hints);
        }
        Expr::Await(inner) | Expr::Yield(Some(inner)) | Expr::Return(Some(inner)) => {
            collect_inlay_hints_from_expr(source, &inner.0, tc, index, hints);
        }
        Expr::Range { start, end, .. } => {
            if let Some(start) = start {
                collect_inlay_hints_from_expr(source, &start.0, tc, index, hints);
            }
            if let Some(end) = end {
                collect_inlay_hints_from_expr(source, &end.0, tc, index, hints);
            }
        }
        Expr::InterpolatedString(parts) => {
            for part in parts {
                if let StringPart::Expr(expr) | StringPart::StructuralExpr(expr) = part {
                    collect_inlay_hints_from_expr(source, &expr.0, tc, index, hints);
                }
            }
        }
        Expr::Is { lhs, rhs } => {
            collect_inlay_hints_from_expr(source, &lhs.0, tc, index, hints);
            collect_inlay_hints_from_expr(source, &rhs.0, tc, index, hints);
        }
        Expr::Literal(_)
        | Expr::Ident(_)
        | Expr::QualifiedAssoc(_)
        | Expr::ChainValue
        | Expr::RegexLiteral(_)
        | Expr::ByteStringLiteral(_)
        | Expr::MacroCall(_)
        | Expr::MacroInvocation { .. }
        | Expr::ByteArrayLiteral(_)
        | Expr::Yield(None)
        | Expr::Return(None) => {}
        Expr::GenBlock { body } => {
            collect_inlay_hints_from_block(source, body, tc, index, hints);
        }
    }
}

fn find_call_signature<'tc>(
    source: &str,
    function: &Expr,
    function_span: &Span,
    tc: &'tc TypeCheckOutput,
    index: &InlayHintIndex<'tc>,
) -> Option<&'tc FnSig> {
    let spelling = match function {
        Expr::Ident(name) => name.name.as_str(),
        _ => source.get(function_span.start..function_span.end)?.trim(),
    };
    let resolved = index.resolved_callee(function_span.start, function_span.end);
    resolved
        .and_then(|resolution| crate::identity::declaration_signature(tc, resolution))
        .or_else(|| index.lexical_signature(tc, resolved, spelling, function_span.start))
}

fn find_method_call_signature(
    tc: &TypeCheckOutput,
    index: &InlayHintIndex<'_>,
    receiver_span: &Span,
    method_span: &Span,
    method: &str,
) -> Option<FnSig> {
    // Checked resolutions cover module-qualified calls (`alias.sum(3, 4)`) and
    // associated calls where the receiver has no value entry in `expr_types`.
    if let Some(sig) = index
        .resolved_callee(method_span.start, method_span.end)
        .and_then(|resolution| crate::identity::declaration_signature(tc, resolution))
    {
        return Some(sig.clone());
    }
    let receiver_ty = tc
        .expr_types
        .get(&SpanKey {
            start: receiver_span.start,
            end: receiver_span.end,
            module_idx: 0,
        })
        .or_else(|| index.find_receiver_type(receiver_span.end))?;
    lookup_method_sig(tc, receiver_ty, method)
}

fn push_parameter_hints(
    source: &str,
    args: &[CallArg],
    param_names: &[String],
    hints: &mut Vec<InlayHint>,
) {
    if args.len() <= 1 {
        return;
    }
    for (arg, param_name) in args.iter().zip(param_names) {
        if arg.name().is_some() || param_name.starts_with('_') {
            continue;
        }
        let expr = arg.expr();
        let Some(arg_text) = source.get(expr.1.start..expr.1.end) else {
            continue;
        };
        let trimmed = arg_text.trim_start();
        let is_same_ident = trimmed.starts_with(param_name.as_str())
            && trimmed[param_name.len()..]
                .chars()
                .next()
                .is_none_or(|c| !c.is_alphanumeric() && c != '_');
        if is_same_ident {
            continue;
        }
        hints.push(InlayHint {
            offset: expr.1.start,
            label: format!("{param_name}:"),
            kind: InlayHintKind::Parameter,
            padding_left: true,
        });
    }
}

/// Find the end offset of the variable name in a `var name = ...` statement.
fn find_var_name_end(source: &str, value_span: &Span, name: &str) -> usize {
    let start = crate::util::clamp_char_boundary(source, value_span.start);
    let before_eq = &source[..start];
    if let Some(eq_pos) = before_eq.rfind('=') {
        let trimmed = source[..eq_pos].trim_end();
        if trimmed.ends_with(name) {
            return trimmed.len();
        }
    }
    crate::util::clamp_char_boundary(source, start.saturating_sub(3))
}

#[cfg(test)]
mod tests {
    use super::*;
    use rustc_hash::FxHashSet as HashSet;

    fn parse(source: &str) -> hew_parser::ParseResult {
        hew_parser::parse(source)
    }

    /// Build a `TypeCheckOutput` using the real type checker.
    fn type_check(pr: &hew_parser::ParseResult) -> TypeCheckOutput {
        let registry = hew_types::module_registry::ModuleRegistry::new(vec![]);
        let mut checker = hew_types::Checker::new(registry);
        checker.check_program(&pr.program)
    }

    /// Build a `TypeCheckOutput` with a single manually placed expression type.
    fn make_tc_with_expr_type(span_start: usize, span_end: usize, ty: Ty) -> TypeCheckOutput {
        let mut expr_types = HashMap::default();
        expr_types.insert(
            SpanKey {
                start: span_start,
                end: span_end,
                module_idx: 0,
            },
            ty,
        );
        TypeCheckOutput {
            expr_types,
            resolved_expr_types: hew_types::LayeredMap::new(),
            resolved_binding_types: hew_types::LayeredMap::new(),
            is_type_patterns: HashMap::default(),
            assign_target_kinds: HashMap::default(),
            assign_target_shapes: HashMap::default(),
            errors: vec![],
            warnings: vec![],
            type_defs: hew_types::LayeredMap::new(),
            fn_sigs: hew_types::LayeredMap::new(),
            root_value_bindings: HashSet::default(),
            handle_bearing_structs: rustc_hash::FxHashSet::default(),
            resource_close: HashMap::default(),
            linear_abandon: HashMap::default(),
            opaque_resource_candidates: hew_types::check::OpaqueResourceCandidateGraph::default(),
            cycle_capable_actors: HashSet::default(),
            user_modules: HashSet::default(),
            call_type_args: HashMap::default(),
            record_init_type_args: HashMap::default(),
            intrinsic_declarations: HashMap::default(),
            stack_hints: Vec::new(),
            actor_handler_state_guards: HashMap::default(),
            supervisor_child_slots: HashMap::default(),
            children_sites: HashMap::default(),
            dyn_trait_coercions: HashMap::default(),
            error_conversions: HashMap::default(),
            dyn_trait_method_calls: HashMap::default(),
            closure_capture_facts: rustc_hash::FxHashMap::default(),
            closure_escape_facts: rustc_hash::FxHashMap::default(),
            method_call_receiver_kinds: HashMap::default(),
            lowering_facts: HashMap::default(),
            method_call_rewrites: HashMap::default(),
            width_cast_lowerings: HashMap::default(),
            try_width_cast_lowerings: HashMap::default(),
            actor_method_dispatch: HashMap::default(),
            actor_protocol_descriptors: HashMap::default(),
            machine_method_dispatch: HashMap::default(),
            tail_ok_coercions: rustc_hash::FxHashSet::default(),
            pattern_resolutions: HashMap::default(),
            pattern_plans: HashMap::default(),
            lang_items: hew_types::LangItemRegistry::new(),
            resolved_calls: HashMap::default(),
            user_clone_record_seeds: vec![],
            import_type_name_aliases: HashMap::default(),
            ..TypeCheckOutput::default()
        }
    }

    fn return_hint_labels_at_offsets<'a>(
        hints: &'a [InlayHint],
        offsets: &[usize],
    ) -> Vec<&'a str> {
        hints
            .iter()
            .filter(|hint| {
                hint.kind == InlayHintKind::Type
                    && hint.label.starts_with("-> ")
                    && offsets.contains(&hint.offset)
            })
            .map(|hint| hint.label.as_str())
            .collect()
    }

    fn binding_type_hint_labels(hints: &[InlayHint]) -> Vec<&str> {
        hints
            .iter()
            .filter(|hint| hint.kind == InlayHintKind::Type && hint.label.starts_with(": "))
            .map(|hint| hint.label.as_str())
            .collect()
    }

    fn parameter_hint_labels(hints: &[InlayHint]) -> Vec<&str> {
        hints
            .iter()
            .filter(|hint| hint.kind == InlayHintKind::Parameter)
            .map(|hint| hint.label.as_str())
            .collect()
    }

    #[test]
    fn multi_arg_function_call_gets_parameter_hints() {
        let source = r"
fn add(left: i64, right: i64) -> i64 { left + right }
fn main() {
    add(1, 2);
}
";
        let pr = parse(source);
        let tc = type_check(&pr);
        let hints = build_inlay_hints(source, &pr, &tc);

        assert_eq!(parameter_hint_labels(&hints), vec!["left:", "right:"]);
    }

    #[test]
    fn method_call_gets_parameter_hints_without_receiver_name() {
        let source = r"type Point {
    x: i64;
    y: i64;
}

trait PointMethods {
    fn shift(self, dx: i64, dy: i64) -> Point;
}

impl PointMethods for Point {
    fn shift(self, dx: i64, dy: i64) -> Point {
        Point { x: self.x + dx, y: self.y + dy }
    }
}

fn main() {
    let p = Point { x: 1, y: 2 };
    p.shift(3, 4);
}
";
        let pr = parse(source);
        let tc = type_check(&pr);
        let hints = build_inlay_hints(source, &pr, &tc);

        assert_eq!(parameter_hint_labels(&hints), vec!["dx:", "dy:"]);
    }

    #[test]
    fn parameter_hints_skip_single_arg_calls_and_same_name_arguments() {
        let source = r#"
fn label(name: string, age: i64) {}
fn echo(value: string) {}
fn main() {
    let name = "Ada";
    label(name, 42);
    echo(name);
}
"#;
        let pr = parse(source);
        let tc = type_check(&pr);
        let hints = build_inlay_hints(source, &pr, &tc);

        assert_eq!(parameter_hint_labels(&hints), vec!["age:"]);
    }

    #[test]
    fn parameter_hints_do_not_skip_prefix_matches() {
        let source = r#"
fn limit(max: i64, key: string) {}
fn main() {
    let maximum_count = 10;
    let key_path = "/tmp";
    limit(maximum_count, key_path);
}
"#;
        let pr = parse(source);
        let tc = type_check(&pr);
        let hints = build_inlay_hints(source, &pr, &tc);

        assert_eq!(parameter_hint_labels(&hints), vec!["max:", "key:"]);
    }

    #[test]
    fn hint_for_unannotated_let_binding() {
        let source = "fn main() {\n    let x = 42;\n}";
        let pr = parse(source);
        let tc = type_check(&pr);
        let hints = build_inlay_hints(source, &pr, &tc);
        let type_hints = binding_type_hint_labels(&hints);
        let literal_start = source.find("42").expect("integer literal is in source");
        let literal_key = SpanKey {
            start: literal_start,
            end: literal_start + "42".len(),
            module_idx: 0,
        };
        assert!(
            tc.expr_types.get(&literal_key) == Some(&Ty::I64),
            "type checker should infer the root integer literal as i64; got {:?}",
            tc.expr_types.get(&literal_key)
        );
        assert!(
            !type_hints.is_empty(),
            "should produce type hint for unannotated let binding"
        );
        assert!(
            type_hints[0].starts_with(": "),
            "type hint should start with ': ', got: {}",
            type_hints[0]
        );
    }

    #[test]
    fn no_hint_when_type_is_annotated() {
        let source = "fn main() {\n    let x: i32 = 42;\n}";
        let pr = parse(source);
        let tc = type_check(&pr);
        let hints = build_inlay_hints(source, &pr, &tc);
        // Annotated bindings should not get type hints
        let type_hints = binding_type_hint_labels(&hints);
        assert!(
            type_hints.is_empty(),
            "annotated let binding should not get a type hint"
        );
    }

    #[test]
    fn hint_for_var_binding_with_manual_tc() {
        // Parse and extract the value expression span for manual TypeCheckOutput
        let source = "fn main() {\n    var count = 0;\n}";
        let pr = parse(source);
        // Navigate the AST to find the var statement's value span
        if let Some((Item::Function(f), _)) = pr.program.items.first() {
            if let Some((
                Stmt::Var {
                    value: Some(val), ..
                },
                _,
            )) = f.body.stmts.first()
            {
                let tc = make_tc_with_expr_type(val.1.start, val.1.end, Ty::I64);
                let hints = build_inlay_hints(source, &pr, &tc);
                let type_hints = binding_type_hint_labels(&hints);
                assert!(!type_hints.is_empty(), "var binding should get a type hint");
                assert_eq!(type_hints[0], ": i64");
            } else {
                panic!("expected var statement with value");
            }
        } else {
            panic!("expected function item");
        }
    }

    #[test]
    fn hint_for_let_binding_with_manual_tc() {
        let source = "fn main() {\n    let name = \"hello\";\n}";
        let pr = parse(source);
        if let Some((Item::Function(f), _)) = pr.program.items.first() {
            if let Some((
                Stmt::Let {
                    value: Some(val), ..
                },
                _,
            )) = f.body.stmts.first()
            {
                let tc = make_tc_with_expr_type(val.1.start, val.1.end, Ty::String);
                let hints = build_inlay_hints(source, &pr, &tc);
                let type_hints = binding_type_hint_labels(&hints);
                assert!(
                    !type_hints.is_empty(),
                    "unannotated let should get type hint"
                );
                assert!(type_hints[0].contains("string"));
            } else {
                panic!("expected let statement with value");
            }
        } else {
            panic!("expected function item");
        }
    }

    #[test]
    fn lambda_in_call_argument_gets_return_hint() {
        let source = "fn main() { foo(|x| x + 1); }";
        let pr = parse(source);

        let lambda_body = match &pr.program.items[0].0 {
            Item::Function(f) => match &f.body.stmts[0].0 {
                Stmt::Expression((Expr::Call { args, .. }, _)) => match args.first() {
                    Some(arg) => match &arg.expr().0 {
                        Expr::Lambda { body, .. } => body,
                        other => panic!("expected lambda argument, got {other:?}"),
                    },
                    None => panic!("expected call argument"),
                },
                other => panic!("expected call expression statement, got {other:?}"),
            },
            other => panic!("expected function item, got {other:?}"),
        };

        let tc = make_tc_with_expr_type(lambda_body.1.start, lambda_body.1.end, Ty::I32);
        let hints = build_inlay_hints(source, &pr, &tc);
        let lambda_hints = return_hint_labels_at_offsets(&hints, &[lambda_body.1.start]);

        assert_eq!(
            lambda_hints,
            vec!["-> i32 "],
            "lambda nested in a call argument should get a return-type hint"
        );
    }

    #[test]
    fn lambda_in_trait_default_body_gets_return_hint() {
        let source = "trait Mapper { fn map() { foo(|x| x + 1); } }";
        let pr = parse(source);

        let lambda_body = match &pr.program.items[0].0 {
            Item::Trait(trait_decl) => match &trait_decl.items[0] {
                TraitItem::Method(method) => match &method.body {
                    Some(body) => match &body.stmts[0].0 {
                        Stmt::Expression((Expr::Call { args, .. }, _)) => match args.first() {
                            Some(arg) => match &arg.expr().0 {
                                Expr::Lambda { body, .. } => body,
                                other => panic!("expected lambda argument, got {other:?}"),
                            },
                            None => panic!("expected call argument"),
                        },
                        other => panic!("expected call expression statement, got {other:?}"),
                    },
                    None => panic!("expected default method body"),
                },
                TraitItem::AssociatedType { .. } => {
                    panic!("expected trait method, got associated type")
                }
            },
            other => panic!("expected trait item, got {other:?}"),
        };

        let tc = make_tc_with_expr_type(lambda_body.1.start, lambda_body.1.end, Ty::I32);
        let hints = build_inlay_hints(source, &pr, &tc);
        let lambda_hints = return_hint_labels_at_offsets(&hints, &[lambda_body.1.start]);

        assert_eq!(
            lambda_hints,
            vec!["-> i32 "],
            "lambda inside a trait default method body should get a return-type hint"
        );
    }

    #[test]
    fn lambda_in_trailing_block_expression_gets_return_hint() {
        let source = "fn main() { { foo(|x| x + 1) } }";
        let pr = parse(source);

        let lambda_body = match &pr.program.items[0].0 {
            Item::Function(f) => match &f.body.trailing_expr {
                Some(expr) => match &expr.0 {
                    Expr::Block(block) => match &block.trailing_expr {
                        Some(expr) => match &expr.0 {
                            Expr::Call { args, .. } => match args.first() {
                                Some(arg) => match &arg.expr().0 {
                                    Expr::Lambda { body, .. } => body,
                                    other => panic!("expected lambda argument, got {other:?}"),
                                },
                                None => panic!("expected call argument"),
                            },
                            other => panic!("expected call trailing expression, got {other:?}"),
                        },
                        None => panic!("expected call trailing expression"),
                    },
                    other => panic!("expected block trailing expression, got {other:?}"),
                },
                None => panic!("expected function trailing expression"),
            },
            other => panic!("expected function item, got {other:?}"),
        };

        let tc = make_tc_with_expr_type(lambda_body.1.start, lambda_body.1.end, Ty::I32);
        let hints = build_inlay_hints(source, &pr, &tc);
        let lambda_hints = return_hint_labels_at_offsets(&hints, &[lambda_body.1.start]);

        assert_eq!(
            lambda_hints,
            vec!["-> i32 "],
            "lambda in a block trailing expression should get a return-type hint"
        );
    }

    #[test]
    fn function_without_return_annotation_gets_return_hint() {
        let source = "fn answer() { 42 }\nfn main() -> i64 { answer(); 0 }";
        let pr = parse(source);
        let tc = type_check(&pr);
        let answer_fn = match &pr.program.items[0].0 {
            Item::Function(function) => function,
            other => panic!("expected function item, got {other:?}"),
        };

        let hints = build_inlay_hints(source, &pr, &tc);
        let answer_hint_offset = find_named_return_hint_offset(source, &answer_fn.fn_span)
            .expect("answer function body should have an opening brace");
        let answer_hints = return_hint_labels_at_offsets(&hints, &[answer_hint_offset]);
        let expected = format!("-> {} ", tc.sigs()["answer"].return_type.user_facing());

        assert_eq!(
            answer_hints,
            vec![expected.as_str()],
            "function without an explicit return type should get a return hint"
        );
    }

    #[test]
    fn impl_method_without_return_annotation_gets_return_hint() {
        let source = r"type Counter {
    value: i64;
}

impl Counter {
    fn doubled(counter: Counter) {
        counter.value * 2
    }
}

fn main() -> i64 {
    0
}
";
        let pr = parse(source);
        let tc = type_check(&pr);
        let method = match &pr.program.items[1].0 {
            Item::Impl(imp) => &imp.methods[0],
            other => panic!("expected impl item, got {other:?}"),
        };

        let hints = build_inlay_hints(source, &pr, &tc);
        let method_hint_offset = find_named_return_hint_offset(source, &method.fn_span)
            .expect("impl method body should have an opening brace");
        let method_hints = return_hint_labels_at_offsets(&hints, &[method_hint_offset]);
        let expected = format!(
            "-> {} ",
            tc.sigs()["Counter::doubled"].return_type.user_facing()
        );

        assert_eq!(
            method_hints,
            vec![expected.as_str()],
            "impl method without an explicit return type should get a return hint"
        );
    }

    #[test]
    fn same_named_impl_methods_keep_their_own_return_hints() {
        let source = "type A {\n    value: i64;\n}\n\nimpl A {\n    fn get(self) {\n        self.value\n    }\n}\n\ntype B {\n    flag: bool;\n}\n\nimpl B {\n    fn get(self) {\n        self.flag\n    }\n}\n";
        let parsed = parse(source);
        let mut output = type_check(&parsed);
        let method = |index: usize| match &parsed.program.items[index].0 {
            Item::Impl(implementation) => &implementation.methods[0],
            other => panic!("expected impl item, got {other:?}"),
        };
        let mut selected = 0;
        for id in output.fn_sigs.keys().copied().collect::<Vec<_>>() {
            let signature = output.fn_sigs.get_mut(&id).unwrap();
            let Some(site) = output.defs.site(id) else {
                continue;
            };
            if site.span() == method(1).fn_span {
                signature.return_type = Ty::I64;
                selected += 1;
            } else if site.span() == method(3).fn_span {
                signature.return_type = Ty::Bool;
                selected += 1;
            }
        }
        assert_eq!(selected, 2, "both impl methods need declaration identities");
        let hints = build_inlay_hints(source, &parsed, &output);
        let a_offset = find_named_return_hint_offset(source, &method(1).fn_span).unwrap();
        let b_offset = find_named_return_hint_offset(source, &method(3).fn_span).unwrap();
        assert_eq!(
            return_hint_labels_at_offsets(&hints, &[a_offset]),
            vec!["-> i64 "]
        );
        assert_eq!(
            return_hint_labels_at_offsets(&hints, &[b_offset]),
            vec!["-> bool "]
        );
    }

    #[test]
    fn explicit_named_return_type_does_not_get_hint() {
        let source = "fn answer() -> i64 { 42 }";
        let pr = parse(source);
        let tc = type_check(&pr);
        let hints = build_inlay_hints(source, &pr, &tc);

        assert!(
            hints.iter().all(|hint| !hint.label.starts_with("-> ")),
            "explicitly annotated functions should not get return-type hints"
        );
    }

    #[test]
    fn return_hint_offset_skips_braces_in_default_params_and_comments() {
        let source = r#"type Opt {
    x: i64;
}

fn build(opt: Opt = Opt { x: 1 }, tag: string = "{}", /* { */ extra: i64 = 0) {
    opt.x + extra
}
"#;
        let pr = parse(source);
        assert!(pr.errors.is_empty(), "parse errors: {:?}", pr.errors);
        let tc = type_check(&pr);
        let func = match &pr.program.items[1].0 {
            Item::Function(f) => f,
            other => panic!("expected function item, got {other:?}"),
        };

        let expected_body_brace = source.find(") {").expect("body brace") + ") ".len();
        let computed = find_named_return_hint_offset(source, &func.fn_span)
            .expect("should locate body opening brace");
        assert_eq!(
            computed, expected_body_brace,
            "must place `-> T` before the function body `{{`, not a default param brace"
        );

        let hints = build_inlay_hints(source, &pr, &tc);
        let return_hints = return_hint_labels_at_offsets(&hints, &[expected_body_brace]);
        assert!(
            !return_hints.is_empty(),
            "function should receive a return-type hint at the body brace; hints: {hints:?}"
        );
    }

    #[test]
    fn find_var_name_end_handles_mid_utf8_and_out_of_range_spans() {
        let source = "fn main() { /* café — 🦀 */ var x = 1; }";
        for start in 0..=source.len() + 6 {
            let offset = find_var_name_end(source, &(start..start + 1), "x");
            assert!(
                source.is_char_boundary(offset),
                "offset {offset} for start {start} must be a valid UTF-8 char boundary"
            );
        }
        // Fallback path (no `=`) must also land on a valid UTF-8 char boundary.
        let no_eq = "café—🦀";
        for start in 0..=no_eq.len() + 4 {
            let offset = find_var_name_end(no_eq, &(start..start + 1), "x");
            assert!(
                no_eq.is_char_boundary(offset),
                "fallback offset {offset} for start {start} must be a valid UTF-8 char boundary"
            );
        }
    }

    #[test]
    fn indexed_inlay_hints_ignore_non_root_module_resolutions_and_expr_types() {
        let source = r"type Point {
    x: i64;
}

impl Point {
    fn add(self, dx: i64, dy: i64) -> i64 {
        self.x + dx + dy
    }
}

fn sum(left: i64, right: i64) -> i64 {
    left + right
}

fn main() {
    let p = Point { x: 1 };
    let _ = p.add(2, 3);
    let _ = sum(4, 5);
}
";
        let pr = parse(source);
        let mut tc = type_check(&pr);
        // Inject conflicting non-root module entries at the exact same offsets to
        // verify the root-module index excludes foreign modules.
        let root_expr_keys: Vec<_> = tc
            .expr_types
            .keys()
            .filter(|key| key.module_idx == 0)
            .cloned()
            .collect();
        for key in root_expr_keys {
            tc.expr_types.insert(
                SpanKey {
                    module_idx: 7,
                    ..key
                },
                Ty::Bool,
            );
        }
        let root_res_keys: Vec<_> = tc
            .resolutions
            .keys()
            .filter(|key| key.module_idx == 0)
            .cloned()
            .collect();
        for key in root_res_keys {
            tc.resolutions.insert(
                SpanKey {
                    module_idx: 7,
                    ..key
                },
                Resolution::Builtin(hew_types::BuiltinType::Option),
            );
        }

        let hints = build_inlay_hints(source, &pr, &tc);
        assert_eq!(
            parameter_hint_labels(&hints),
            vec!["dx:", "dy:", "left:", "right:"]
        );
    }

    #[test]
    fn var_hint_uses_name_span_even_with_unicode_comment_before_equals() {
        let source = "fn main() { var x /* 🦀 */=1; }";
        let pr = parse(source);
        let tc = type_check(&pr);
        let hints = build_inlay_hints(source, &pr, &tc);
        let var_hint = hints
            .iter()
            .find(|hint| hint.kind == InlayHintKind::Type && hint.label.starts_with(": "))
            .expect("expected var binding type hint");
        let expected_offset = source.find("var x").unwrap() + "var x".len();
        assert_eq!(
            var_hint.offset, expected_offset,
            "var type hint must sit immediately after the variable name, before the comment"
        );
    }

    #[test]
    fn return_hint_offset_is_placed_before_where_clause() {
        let source = r"trait Marker {}
type Boxed { value: i64; }
impl Marker for Boxed {}

fn keep<T>(value: T) where T: Marker {
    value
}
";
        let pr = parse(source);
        assert!(pr.errors.is_empty(), "parse errors: {:?}", pr.errors);
        let tc = type_check(&pr);
        let func = match &pr.program.items[3].0 {
            Item::Function(f) => f,
            other => panic!("expected function item, got {other:?}"),
        };

        let where_offset = source.find("where T: Marker").expect("where clause");
        assert_eq!(
            find_named_return_hint_offset(source, &func.fn_span),
            Some(where_offset),
            "inferred return type hint must be placed before `where`, matching Hew grammar"
        );
        let hints = build_inlay_hints(source, &pr, &tc);
        let return_hints = return_hint_labels_at_offsets(&hints, &[where_offset]);
        assert!(
            !return_hints.is_empty(),
            "function with where clause should get a return hint before `where`; hints: {hints:?}"
        );
    }

    #[test]
    fn module_qualified_call_gets_parameter_hints() {
        let source = "import math_lib as alias;\nfn main() {\n    let _ = alias.sum(3, 4);\n}\n";
        let mut pr = parse(source);
        assert!(pr.errors.is_empty(), "parse errors: {:?}", pr.errors);
        let Item::Import(import) = &mut pr.program.items[0].0 else {
            panic!("expected import item");
        };
        let library = parse("pub fn sum(left: i64, right: i64) -> i64 { left + right }");
        assert!(library.errors.is_empty(), "{:?}", library.errors);
        import.resolved_items = Some(library.program.items.into());

        let tc = type_check(&pr);
        assert!(tc.errors.is_empty(), "type errors: {:?}", tc.errors);
        let hints = build_inlay_hints(source, &pr, &tc);
        assert_eq!(parameter_hint_labels(&hints), vec!["left:", "right:"]);
    }

    #[test]
    fn inlay_hint_index_matches_linear_lookups_on_overlapping_spans_and_ties() {
        use hew_types::BuiltinType;

        let mut tc = TypeCheckOutput::default();
        // Root-module overlapping, nested, touching, degenerate and foreign-module resolutions.
        let resolution_entries = [
            ((0, 20, 0), Resolution::Builtin(BuiltinType::Option)),
            ((2, 10, 0), Resolution::Builtin(BuiltinType::Result)),
            ((2, 6, 0), Resolution::Builtin(BuiltinType::Vec)),
            ((6, 10, 0), Resolution::Builtin(BuiltinType::HashMap)),
            ((4, 8, 0), Resolution::Builtin(BuiltinType::Option)),
            ((8, 12, 0), Resolution::Builtin(BuiltinType::Result)),
            ((5, 5, 0), Resolution::Builtin(BuiltinType::Vec)), // degenerate zero-len
            ((3, 5, 1), Resolution::Builtin(BuiltinType::HashMap)), // foreign module
            ((6, 7, 2), Resolution::Builtin(BuiltinType::Option)), // foreign module
        ];
        for ((start, end, module_idx), resolution) in resolution_entries {
            tc.resolutions.insert(
                SpanKey {
                    start,
                    end,
                    module_idx,
                },
                resolution,
            );
        }

        // Root-module expr_types with shared ends, adjacent ends, and foreign-module collisions.
        let expr_entries = [
            ((0, 10, 0), Ty::I64),
            ((4, 10, 0), Ty::String), // narrower at end=10 -> must win for end_offset 10 & 11
            ((7, 9, 0), Ty::Bool),    // end=9 -> must win for 9, lose to end=10 for 10
            ((0, 9, 0), Ty::I32),
            ((8, 10, 1), Ty::F64), // foreign module -> must be ignored
            ((9, 11, 2), Ty::F32), // foreign module -> must be ignored
        ];
        for ((start, end, module_idx), ty) in expr_entries {
            tc.expr_types.insert(
                SpanKey {
                    start,
                    end,
                    module_idx,
                },
                ty,
            );
        }

        let index = InlayHintIndex::new(&tc);
        for offset in 0..=22 {
            assert_eq!(
                index.resolution_at(offset),
                crate::identity::resolution_at(&tc, 0, offset),
                "resolution_at mismatch at offset {offset}"
            );
            assert_eq!(
                index.find_receiver_type(offset),
                crate::method_lookup::find_receiver_type(&tc, offset),
                "find_receiver_type mismatch at offset {offset}"
            );
        }
    }
}
