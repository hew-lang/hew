//! AST traversal for call-site collection.
//!
//! Used by the LSP for call hierarchy (incoming/outgoing calls) and code lens.
//! Returns parser-level `Span` values so callers can convert to LSP ranges
//! without an extra allocation layer.

use crate::ast_visit::{self, AstVisitor};
use hew_parser::ast::{condition_exprs, Block, CallArg, Expr, Item, Span, Stmt, StringPart};
use hew_parser::ParseResult;
use hew_types::check::dispatch::CallTarget;
use hew_types::check::scope::Resolution;
use hew_types::check::{MethodCallRewrite, SpanKey};
use hew_types::{DefId, TypeCheckOutput};

/// A single call site found in the AST.
#[derive(Debug, Clone)]
pub struct CallSite {
    /// The callee name: function name, method name, or `"<actor>.send"` for sends.
    pub name: String,
    /// Byte-offset span of the call expression (not just the callee identifier).
    pub span: Span,
    /// The source expression naming the callee; identity rows select its leaf.
    pub callee_span: Span,
    /// The labels of the arguments written by name.
    pub labels: Vec<Span>,
}

fn label_spans(args: &[CallArg]) -> Vec<Span> {
    args.iter()
        .filter_map(CallArg::label)
        .map(|(_, span)| span.clone())
        .collect()
}

/// Checker-selected declaration for a call site, when its lowering target is
/// direct. `Some(None)` is a checked indirect or runtime edge and must not be
/// guessed from the call's rendered name. `None` means the checker has not yet
/// published a call fact for this source form.
#[must_use]
pub fn checked_call_target(
    call: &CallSite,
    output: &TypeCheckOutput,
    module_idx: u32,
) -> Option<Option<DefId>> {
    let key = SpanKey::in_module(&call.span, module_idx);
    if let Some(target) = output.direct_call_targets.get(&key) {
        let declaration = match target {
            CallTarget::User(id)
            | CallTarget::RecordConstructor(id)
            | CallTarget::ImplMethod(id) => Some(*id),
            CallTarget::Extern { declaration, .. }
            | CallTarget::DeclaredRuntime { declaration, .. } => Some(*declaration),
            CallTarget::DynamicVtable { method, .. }
            | CallTarget::StaticTraitMethod { method, .. } => Some(*method),
            CallTarget::Runtime(_)
            | CallTarget::RangeAdapter(_)
            | CallTarget::Builtin { .. }
            | CallTarget::RuntimeCollection(_)
            | CallTarget::NumericMath(_)
            | CallTarget::IndirectFunctionValue
            | CallTarget::Unsupported { .. } => None,
        };
        return Some(declaration);
    }
    let (_, resolution) =
        crate::identity::resolution_at(output, module_idx, call.callee_span.end.saturating_sub(1))?;
    Some(match resolution {
        Resolution::Def(id) | Resolution::Member(id) => Some(id),
        _ => None,
    })
}

/// Whether the checker gave a call to the runtime or the compiler, so that no
/// source declaration is its callee.
#[must_use]
pub fn is_runtime_call(call: &CallSite, output: &TypeCheckOutput) -> bool {
    let runtime = |target: &CallTarget| {
        matches!(
            target,
            CallTarget::Runtime(_)
                | CallTarget::RangeAdapter(_)
                | CallTarget::Builtin { .. }
                | CallTarget::RuntimeCollection(_)
                | CallTarget::NumericMath(_)
        )
    };
    let key = SpanKey::in_module(&call.span, 0);
    output.direct_call_targets.get(&key).is_some_and(runtime)
        || output
            .resolved_calls
            .get(&key)
            .is_some_and(|call| runtime(&call.target))
        || output
            .method_call_rewrites
            .get(&key)
            .is_some_and(|rewrite| match rewrite {
                MethodCallRewrite::RewriteToFunction { target, .. }
                | MethodCallRewrite::RewriteModuleQualifiedToFunction { target, .. } => {
                    runtime(target)
                }
                MethodCallRewrite::RcIntrinsic { .. }
                | MethodCallRewrite::GenericMathIntrinsic { .. }
                | MethodCallRewrite::GeneratorNext { .. }
                | MethodCallRewrite::BuiltinVecHigherOrder { .. }
                | MethodCallRewrite::VecFrom => true,
                _ => false,
            })
}

/// Collect all call sites across every item body in the parse result.
#[must_use]
pub fn collect_calls_in_parse_result(parse_result: &ParseResult) -> Vec<CallSite> {
    let mut visitor = CallCollector::default();
    ast_visit::walk_parse_result(None, parse_result, &mut visitor);
    visitor.calls
}

/// The keys that construct an actor or a supervisor, in `spawn` expressions
/// and in the children of supervisors.
#[must_use]
pub fn spawn_labels(parse_result: &ParseResult) -> Vec<Span> {
    let mut visitor = SpawnLabels::default();
    ast_visit::walk_parse_result(None, parse_result, &mut visitor);
    visitor.0
}

#[derive(Default)]
struct SpawnLabels(Vec<Span>);

impl<'ast> AstVisitor<'ast> for SpawnLabels {
    fn visit_item(&mut self, item: &'ast Item, _: &'ast Span, _: ast_visit::VisitContext<'ast>) {
        if let Item::Supervisor(supervisor) = item {
            for child in &supervisor.children {
                self.0
                    .extend(child.arg_labels.iter().map(|label| label.span.clone()));
            }
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr, _: &'ast Span, _: ast_visit::VisitContext<'ast>) {
        if let Expr::Spawn { arg_labels, .. } = expr {
            self.0
                .extend(arg_labels.iter().map(|label| label.span.clone()));
        }
    }
}

/// Collect all call sites reachable from a single top-level item.
pub fn collect_calls_in_item(item: &Item, calls: &mut Vec<CallSite>) {
    let mut visitor = CallCollector::default();
    let parse_result = ParseResult {
        program: hew_parser::ast::Program {
            expansions: hew_parser::macro_syntax::ExpansionMap::default(),
            items: vec![(item.clone(), 0..0)],
            module_doc: None,
            module_graph: None,
        },
        errors: Vec::new(),
        contextual_keyword_starts: Vec::new(),
        recovered_spans: Vec::new(),
    };
    ast_visit::walk_parse_result(None, &parse_result, &mut visitor);
    calls.extend(visitor.calls);
}

/// Collect call sites from the specific named body within an item.
///
/// For single-body items (`Function`, `Machine`, `Supervisor`, `Const`) the
/// `body_name` must match the item's own name; if it does the whole item body
/// is walked via [`collect_calls_in_item`].
///
/// For multi-body items (`Actor`, `Impl`, `TypeDecl`, `Trait`) **only** the
/// sub-body whose name equals `body_name` is walked.  This prevents sibling
/// methods or receive-fns from appearing as spurious outgoing calls when the
/// LSP call-hierarchy queries a single method.
///
/// Returns `true` if a matching body was found (regardless of whether it
/// produced any calls).
pub fn collect_calls_in_named_body(
    item: &Item,
    body_name: &str,
    calls: &mut Vec<CallSite>,
) -> bool {
    let mut visitor = CallCollector::default();
    let found = ast_visit::walk_named_body(None, item, body_name, &mut visitor);
    calls.extend(visitor.calls);
    found
}

#[derive(Default)]
struct CallCollector {
    calls: Vec<CallSite>,
}

impl<'ast> AstVisitor<'ast> for CallCollector {
    fn visit_expr(
        &mut self,
        expr: &'ast Expr,
        span: &'ast Span,
        _ctx: crate::ast_visit::VisitContext<'ast>,
    ) {
        match expr {
            Expr::Call { function, args, .. } => {
                if let Expr::Ident(name) = &function.0 {
                    self.calls.push(CallSite {
                        name: name.to_string(),
                        span: span.clone(),
                        callee_span: function.1.clone(),
                        labels: label_spans(args),
                    });
                }
            }
            Expr::MethodCall { method, args, .. } => {
                self.calls.push(CallSite {
                    name: method.0.to_string(),
                    span: span.clone(),
                    callee_span: method.1.clone(),
                    labels: label_spans(args),
                });
            }
            _ => {}
        }
    }
}

/// Collect all call sites reachable from `block`.
pub fn collect_calls_in_block(block: &Block, calls: &mut Vec<CallSite>) {
    for (stmt, _span) in &block.stmts {
        collect_calls_in_stmt(stmt, calls);
    }
    if let Some(trailing) = &block.trailing_expr {
        collect_calls_in_expr(trailing, calls);
    }
}

fn collect_calls_in_stmt(stmt: &Stmt, calls: &mut Vec<CallSite>) {
    match stmt {
        Stmt::Let { value, .. } | Stmt::Var { value, .. } => {
            if let Some(spanned) = value {
                collect_calls_in_expr(spanned, calls);
            }
        }
        Stmt::Expression(spanned) | Stmt::Return(Some(spanned)) => {
            collect_calls_in_expr(spanned, calls);
        }
        Stmt::Defer { body: d, .. } => {
            collect_calls_in_expr(d.as_ref(), calls);
        }
        Stmt::Assign { target, value, .. } => {
            collect_calls_in_expr(target, calls);
            collect_calls_in_expr(value, calls);
        }
        Stmt::For { iterable, body, .. } => {
            collect_calls_in_expr(iterable, calls);
            collect_calls_in_block(body, calls);
        }
        Stmt::While {
            condition, body, ..
        } => {
            collect_calls_in_expr(condition, calls);
            collect_calls_in_block(body, calls);
        }
        Stmt::WhileLet {
            conditions, body, ..
        } => {
            for expr in condition_exprs(conditions) {
                collect_calls_in_expr(expr, calls);
            }
            collect_calls_in_block(body, calls);
        }
        Stmt::If {
            condition,
            then_block,
            else_block,
            ..
        } => {
            collect_calls_in_expr(condition, calls);
            collect_calls_in_block(then_block, calls);
            if let Some(eb) = else_block {
                if let Some(if_box) = &eb.if_stmt {
                    let (if_stmt, _) = if_box.as_ref();
                    collect_calls_in_stmt(if_stmt, calls);
                }
                if let Some(b) = &eb.block {
                    collect_calls_in_block(b, calls);
                }
            }
        }
        Stmt::IfLet {
            conditions,
            body,
            else_body,
        } => {
            for expr in condition_exprs(conditions) {
                collect_calls_in_expr(expr, calls);
            }
            collect_calls_in_block(body, calls);
            if let Some(else_expr) = else_body {
                collect_calls_in_expr(else_expr, calls);
            }
        }
        Stmt::Match { scrutinee, arms } => {
            collect_calls_in_expr(scrutinee, calls);
            for arm in arms {
                if let Some(g) = &arm.guard {
                    collect_calls_in_expr(g, calls);
                }
                collect_calls_in_expr(&arm.body, calls);
            }
        }
        Stmt::Loop { body, .. } => collect_calls_in_block(body, calls),
        Stmt::Return(None) | Stmt::Break { .. } | Stmt::Continue { .. } => {}
    }
}

fn collect_calls_in_expr(spanned: &(Expr, Span), calls: &mut Vec<CallSite>) {
    hew_parser::stack::ensure_sufficient_stack(|| collect_calls_in_expr_inner(spanned, calls));
}

#[expect(
    clippy::too_many_lines,
    reason = "exhaustive match over all Expr variants is clearest as one function"
)]
fn collect_calls_in_expr_inner(spanned: &(Expr, Span), calls: &mut Vec<CallSite>) {
    let (expr, expr_span) = spanned;
    match expr {
        Expr::Call { function, args, .. } => {
            let (func, _) = function.as_ref();
            if let Expr::Ident(name) = func {
                calls.push(CallSite {
                    name: name.to_string(),
                    span: expr_span.clone(),
                    callee_span: function.1.clone(),
                    labels: label_spans(args),
                });
            }
            collect_calls_in_expr(function.as_ref(), calls);
            for arg in args {
                collect_calls_in_expr(arg.expr(), calls);
            }
        }
        Expr::ContextVariant(context) => {
            if let Some(record) = &context.record {
                for (_, value) in &record.fields {
                    collect_calls_in_expr(value, calls);
                }
                if let Some(base) = &record.base {
                    collect_calls_in_expr(base, calls);
                }
            }
        }
        Expr::GenericApplySuffix { target, .. } => collect_calls_in_expr(target, calls),
        Expr::RecordInitSuffix {
            target,
            fields,
            base,
            ..
        } => {
            collect_calls_in_expr(target, calls);
            for (_, value) in fields {
                collect_calls_in_expr(value, calls);
            }
            if let Some(base) = base {
                collect_calls_in_expr(base, calls);
            }
        }
        Expr::MethodCall {
            receiver,
            method,
            args,
            ..
        } => {
            calls.push(CallSite {
                name: method.0.to_string(),
                span: expr_span.clone(),
                callee_span: method.1.clone(),
                labels: label_spans(args),
            });
            collect_calls_in_expr(receiver.as_ref(), calls);
            for arg in args {
                collect_calls_in_expr(arg.expr(), calls);
            }
        }
        Expr::IfLet {
            conditions,
            body,
            else_body,
        } => {
            for expr in condition_exprs(conditions) {
                collect_calls_in_expr(expr, calls);
            }
            collect_calls_in_block(body, calls);
            if let Some(else_expr) = else_body {
                collect_calls_in_expr(else_expr, calls);
            }
        }
        Expr::Binary { first, steps } => {
            for operand in Expr::binary_operands(first, steps) {
                collect_calls_in_expr(operand, calls);
            }
        }
        Expr::Coalesce { left, right }
        | Expr::OptionalChain {
            receiver: left,
            body: right,
        } => {
            collect_calls_in_expr(left.as_ref(), calls);
            collect_calls_in_expr(right.as_ref(), calls);
        }
        Expr::Handle {
            operand: left,
            body: right,
            ..
        } => {
            collect_calls_in_expr(left.as_ref(), calls);
            collect_calls_in_expr(right.as_ref(), calls);
        }
        Expr::Unary { operand, .. } | Expr::ReturnError(operand) | Expr::Clone(operand) => {
            collect_calls_in_expr(operand.as_ref(), calls);
        }
        Expr::Await(a) => {
            collect_calls_in_expr(a.as_ref(), calls);
        }
        Expr::PostfixTry(p) => {
            collect_calls_in_expr(p.as_ref(), calls);
        }
        Expr::Cast { expr, .. } => {
            collect_calls_in_expr(expr.as_ref(), calls);
        }
        Expr::Yield(Some(y)) | Expr::Return(Some(y)) => {
            collect_calls_in_expr(y.as_ref(), calls);
        }
        Expr::If {
            condition,
            then_block,
            else_block,
            ..
        } => {
            collect_calls_in_expr(condition.as_ref(), calls);
            collect_calls_in_expr(then_block.as_ref(), calls);
            if let Some(eb) = else_block {
                collect_calls_in_expr(eb.as_ref(), calls);
            }
        }
        Expr::Match { scrutinee, arms } => {
            collect_calls_in_expr(scrutinee.as_ref(), calls);
            for arm in arms {
                if let Some(g) = &arm.guard {
                    collect_calls_in_expr(g, calls);
                }
                collect_calls_in_expr(&arm.body, calls);
            }
        }
        Expr::Block(b) => collect_calls_in_block(b, calls),
        Expr::UnsafeBlock(b) => collect_calls_in_block(b, calls),
        Expr::Index { object, index, .. } => {
            collect_calls_in_expr(object.as_ref(), calls);
            collect_calls_in_expr(index.as_ref(), calls);
        }
        Expr::FieldAccess { object, .. } => {
            collect_calls_in_expr(object.as_ref(), calls);
        }
        Expr::Lambda { body, .. } | Expr::SpawnLambdaActor { body, .. } => {
            collect_calls_in_expr(body.as_ref(), calls);
        }
        Expr::ArrayRepeat { value, count } => {
            collect_calls_in_expr(value.as_ref(), calls);
            collect_calls_in_expr(count.as_ref(), calls);
        }
        Expr::MapLiteral { entries } => {
            for (k, v) in entries {
                collect_calls_in_expr(k, calls);
                collect_calls_in_expr(v, calls);
            }
        }
        Expr::Tuple(exprs) => {
            for e in exprs {
                collect_calls_in_expr(e, calls);
            }
        }
        Expr::Array(elements) => {
            for element in elements {
                collect_calls_in_expr(element.expr(), calls);
            }
        }
        Expr::Range { start, end, .. } => {
            if let Some(s) = start {
                collect_calls_in_expr(s.as_ref(), calls);
            }
            if let Some(e) = end {
                collect_calls_in_expr(e.as_ref(), calls);
            }
        }
        Expr::InterpolatedString(parts) => {
            for part in parts {
                if let StringPart::Expr(e) | StringPart::StructuralExpr(e) = part {
                    collect_calls_in_expr(e, calls);
                }
            }
        }
        Expr::Scope { body } | Expr::ForkBlock { body } | Expr::GenBlock { body } => {
            collect_calls_in_block(body, calls);
        }
        Expr::With { bindings, body, .. } => {
            for binding in bindings {
                collect_calls_in_expr(&binding.value, calls);
            }
            collect_calls_in_block(body, calls);
        }
        Expr::ScopeDeadline { duration, body } => {
            collect_calls_in_expr(duration.as_ref(), calls);
            collect_calls_in_block(body, calls);
        }
        Expr::ForkChild { expr, .. } => collect_calls_in_expr(expr, calls),
        Expr::Select { arms, timeout, .. } => {
            for arm in arms {
                collect_calls_in_expr(&arm.body, calls);
            }
            if let Some(tc) = timeout {
                collect_calls_in_expr(tc.duration.as_ref(), calls);
                collect_calls_in_expr(tc.body.as_ref(), calls);
            }
        }
        Expr::StructInit { fields, .. } | Expr::MachineEmit { fields, .. } => {
            for (_, v) in fields {
                collect_calls_in_expr(v, calls);
            }
        }
        Expr::Spawn { target, args, .. } => {
            collect_calls_in_expr(target.as_ref(), calls);
            for (_, a) in args {
                collect_calls_in_expr(a, calls);
            }
        }
        Expr::Is { lhs, rhs } => {
            collect_calls_in_expr(lhs.as_ref(), calls);
            collect_calls_in_expr(rhs.as_ref(), calls);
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
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn parse(source: &str) -> hew_parser::ParseResult {
        hew_parser::parse(source)
    }

    fn names(calls: &[CallSite]) -> Vec<&str> {
        calls.iter().map(|c| c.name.as_str()).collect()
    }

    #[test]
    fn direct_function_call() {
        let source = "fn f() { foo(); }";
        let pr = parse(source);
        let calls = collect_calls_in_parse_result(&pr);
        assert!(names(&calls).contains(&"foo"), "should find call to foo");
    }

    #[test]
    fn method_call_found() {
        let source = "fn f() { x.bar(); }";
        let pr = parse(source);
        let calls = collect_calls_in_parse_result(&pr);
        assert!(
            names(&calls).contains(&"bar"),
            "should find method call bar"
        );
    }

    #[test]
    fn actor_receive_fn_calls_found() {
        let source = "actor A { receive fn on_msg() { helper(); } }";
        let pr = parse(source);
        let calls = collect_calls_in_parse_result(&pr);
        assert!(
            names(&calls).contains(&"helper"),
            "should find calls inside actor receive fn"
        );
    }

    #[test]
    fn impl_method_calls_found() {
        let source = "impl Foo { fn bar() { baz(); } }";
        let pr = parse(source);
        let calls = collect_calls_in_parse_result(&pr);
        assert!(
            names(&calls).contains(&"baz"),
            "should find calls inside impl method"
        );
    }

    #[test]
    fn nested_call_in_condition_found() {
        let source = "fn f() { if check() { work(); } }";
        let pr = parse(source);
        let calls = collect_calls_in_parse_result(&pr);
        let ns = names(&calls);
        assert!(ns.contains(&"check"), "should find call in if condition");
        assert!(ns.contains(&"work"), "should find call in if body");
    }

    #[test]
    fn select_source_calls_found() {
        let source = "fn f() { let value = select { msg from inbox.recv() => handle(msg), }; }";
        let pr = parse(source);
        let calls = collect_calls_in_parse_result(&pr);
        let ns = names(&calls);
        assert!(ns.contains(&"recv"), "should find call in select source");
        assert!(ns.contains(&"handle"), "should find call in select body");
    }

    #[test]
    fn no_false_positives_for_identifiers() {
        let source = "fn f() { let x = 1; let y = x; }";
        let pr = parse(source);
        let calls = collect_calls_in_parse_result(&pr);
        // Identifier references are not calls
        assert!(
            !names(&calls).contains(&"x"),
            "plain identifier usage must not appear as a call"
        );
    }

    #[test]
    fn collect_calls_in_item_function() {
        let source = "fn f() { a(); b(); }";
        let pr = parse(source);
        let mut calls = Vec::new();
        collect_calls_in_item(&pr.program.items[0].0, &mut calls);
        let ns = names(&calls);
        assert!(ns.contains(&"a") && ns.contains(&"b"));
    }

    #[test]
    fn span_covers_call_expression() {
        let source = "fn f() { foo(); }";
        let pr = parse(source);
        let calls = collect_calls_in_parse_result(&pr);
        let foo_call = calls.iter().find(|c| c.name == "foo").expect("foo call");
        // Span should be non-empty and within source bounds
        assert!(foo_call.span.start < foo_call.span.end);
        assert!(foo_call.span.end <= source.len());
    }

    // ── collect_calls_in_named_body regression tests ─────────────────────────

    #[test]
    fn named_body_function_match() {
        let source = "fn f() { a(); }";
        let pr = parse(source);
        let mut calls = Vec::new();
        let found = collect_calls_in_named_body(&pr.program.items[0].0, "f", &mut calls);
        assert!(found, "should report a match for function f");
        assert!(names(&calls).contains(&"a"));
    }

    #[test]
    fn named_body_function_no_match() {
        let source = "fn f() { a(); }";
        let pr = parse(source);
        let mut calls = Vec::new();
        let found = collect_calls_in_named_body(&pr.program.items[0].0, "other", &mut calls);
        assert!(!found, "should not match for a different name");
        assert!(calls.is_empty());
    }

    /// Actor `receive_fn` must not bleed into sibling `receive_fn` bodies.
    #[test]
    fn named_body_actor_receive_fn_no_sibling_bleed() {
        let source =
            "actor A { receive fn on_msg() { helper_a(); } receive fn on_other() { helper_b(); } }";
        let pr = parse(source);
        let mut calls = Vec::new();
        let found = collect_calls_in_named_body(&pr.program.items[0].0, "on_msg", &mut calls);
        assert!(found, "on_msg should be found");
        let ns = names(&calls);
        assert!(
            ns.contains(&"helper_a"),
            "on_msg body should contain helper_a"
        );
        assert!(
            !ns.contains(&"helper_b"),
            "sibling on_other's helper_b must NOT appear in on_msg outgoing calls"
        );
    }

    /// Actor method must not bleed into sibling method bodies.
    #[test]
    fn named_body_actor_method_no_sibling_bleed() {
        let source = "actor A { fn do_work() { work_fn(); } fn idle() { idle_fn(); } }";
        let pr = parse(source);
        let mut calls = Vec::new();
        let found = collect_calls_in_named_body(&pr.program.items[0].0, "do_work", &mut calls);
        assert!(found, "do_work should be found");
        let ns = names(&calls);
        assert!(ns.contains(&"work_fn"), "do_work should call work_fn");
        assert!(
            !ns.contains(&"idle_fn"),
            "sibling idle's idle_fn must NOT appear in do_work outgoing calls"
        );
    }

    /// Impl method must not bleed into sibling methods.
    #[test]
    fn named_body_impl_method_no_sibling_bleed() {
        let source = "impl Foo { fn alpha() { foo_a(); } fn beta() { foo_b(); } }";
        let pr = parse(source);
        let mut calls = Vec::new();
        let found = collect_calls_in_named_body(&pr.program.items[0].0, "alpha", &mut calls);
        assert!(found, "alpha should be found");
        let ns = names(&calls);
        assert!(ns.contains(&"foo_a"), "alpha should call foo_a");
        assert!(
            !ns.contains(&"foo_b"),
            "sibling beta's foo_b must NOT appear in alpha outgoing calls"
        );
    }
}
