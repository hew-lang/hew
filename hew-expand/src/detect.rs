use rustc_hash::FxHashSet as HashSet;

use hew_parser::ast::{
    condition_exprs, Block, Expr, FnDecl, Item, MatchArm, Param, Spanned, Stmt, StringPart,
    TraitItem,
};
use hew_parser::module::ModuleGraph;

/// Returns `true` if `text` may contain a `#[...]` attribute that is not a
/// built-in attribute.
///
/// The scan is intentionally conservative: comments, non-ASCII tokens, or
/// dotted attribute paths after `#[` return `true` so the parser decides.
/// It never returns `false` for a real non-builtin attribute.
#[must_use]
pub fn source_contains_non_builtin_attribute(text: &str) -> bool {
    let bytes = text.as_bytes();
    let mut cursor = 0;
    while let Some(rel) = text[cursor..].find("#[") {
        let mut i = cursor + rel + 2;
        while i < bytes.len() && bytes[i].is_ascii_whitespace() {
            i += 1;
        }
        let name_start = i;
        if i < bytes.len() && (bytes[i].is_ascii_alphabetic() || bytes[i] == b'_') {
            i += 1;
            while i < bytes.len() && (bytes[i].is_ascii_alphanumeric() || bytes[i] == b'_') {
                i += 1;
            }
        }
        let name = &text[name_start..i];
        if name.is_empty() {
            return true;
        }
        while i < bytes.len() && bytes[i].is_ascii_whitespace() {
            i += 1;
        }
        // Built-in attributes are single identifiers followed directly by `(` or `]`.
        // Anything else (dotted paths like `#[pkg.attr]`, comments, etc.) falls back to the parser.
        if !matches!(bytes.get(i), Some(b'(' | b']')) {
            return true;
        }
        if !hew_parser::parser::is_builtin_attribute(name) {
            return true;
        }
        cursor = i;
    }
    false
}

/// Returns `true` if any module in `graph` contains a macro definition
/// (`Item::Macro`) or a non-builtin macro invocation (`Item::MacroCall` or
/// `Expr::MacroCall`).
#[must_use]
pub fn graph_has_macro_syntax(graph: &ModuleGraph) -> bool {
    let mut seen_resolved = HashSet::default();
    graph.modules.values().any(|module| {
        module
            .items
            .iter()
            .any(|(item, _)| item_contains_macro_syntax_inner(item, &mut seen_resolved))
    })
}

/// Returns `true` if `item` contains a macro definition (`Item::Macro`) or a
/// non-builtin macro invocation (`Item::MacroCall` or `Expr::MacroCall`).
#[must_use]
pub fn item_contains_macro_syntax(item: &Item) -> bool {
    let mut seen_resolved = HashSet::default();
    item_contains_macro_syntax_inner(item, &mut seen_resolved)
}

fn item_contains_macro_syntax_inner(
    item: &Item,
    seen_resolved: &mut HashSet<*const [Spanned<Item>]>,
) -> bool {
    match item {
        Item::Macro(_) | Item::MacroCall(_) => true,
        Item::Import(import) => import.resolved_items.as_deref().is_some_and(|items| {
            seen_resolved.insert(std::ptr::from_ref(items))
                && items
                    .iter()
                    .any(|(child, _)| item_contains_macro_syntax_inner(child, seen_resolved))
        }),
        Item::Function(function) => fn_contains_macro_syntax(function),
        Item::Const(constant) => expr_contains_macro_syntax(&constant.value),
        Item::Impl(declaration) => declaration.methods.iter().any(fn_contains_macro_syntax),
        Item::Trait(declaration) => declaration.items.iter().any(|member| match member {
            TraitItem::Method(method) => {
                params_contain_macro_syntax(&method.params)
                    || method
                        .body
                        .as_ref()
                        .is_some_and(block_contains_macro_syntax)
            }
            TraitItem::AssociatedType { .. } => false,
        }),
        Item::Actor(actor) => {
            actor.mailbox_expressions().any(expr_contains_macro_syntax)
                || actor.init.as_ref().is_some_and(|init| {
                    params_contain_macro_syntax(&init.params)
                        || block_contains_macro_syntax(&init.body)
                })
                || actor.fields.iter().any(|field| {
                    field
                        .default
                        .as_ref()
                        .is_some_and(expr_contains_macro_syntax)
                })
                || actor.receive_fns.iter().any(|receiver| {
                    params_contain_macro_syntax(&receiver.params)
                        || block_contains_macro_syntax(&receiver.body)
                })
                || actor.methods.iter().any(fn_contains_macro_syntax)
        }
        Item::Supervisor(supervisor) => {
            params_contain_macro_syntax(&supervisor.params)
                || supervisor
                    .policy_expressions()
                    .any(expr_contains_macro_syntax)
                || supervisor
                    .children
                    .iter()
                    .any(|child| child.expressions().any(expr_contains_macro_syntax))
                || supervisor.methods.iter().any(fn_contains_macro_syntax)
        }
        Item::Machine(machine) => {
            machine
                .state_hooks()
                .any(|(_, hook)| block_contains_macro_syntax(hook))
                || machine.authored_transitions().any(|transition| {
                    transition
                        .guard
                        .as_ref()
                        .is_some_and(expr_contains_macro_syntax)
                        || expr_contains_macro_syntax(&transition.body)
                })
                || machine.composite_groups.iter().any(|group| {
                    group
                        .initial_value
                        .as_ref()
                        .is_some_and(expr_contains_macro_syntax)
                        || group.regions.iter().any(|region| {
                            region
                                .initial_value
                                .as_ref()
                                .is_some_and(expr_contains_macro_syntax)
                        })
                })
        }
        Item::ExternBlock(block) => block
            .functions
            .iter()
            .any(|function| params_contain_macro_syntax(&function.params)),
        Item::TypeDecl(_) | Item::TypeAlias(_) | Item::Record(_) => false,
    }
}

fn fn_contains_macro_syntax(function: &FnDecl) -> bool {
    params_contain_macro_syntax(&function.params) || block_contains_macro_syntax(&function.body)
}

fn params_contain_macro_syntax(params: &[Param]) -> bool {
    params.iter().any(|param| {
        param
            .default
            .as_ref()
            .is_some_and(expr_contains_macro_syntax)
    })
}

fn block_contains_macro_syntax(block: &Block) -> bool {
    block.stmts.iter().any(stmt_contains_macro_syntax)
        || block
            .trailing_expr
            .as_deref()
            .is_some_and(expr_contains_macro_syntax)
}

fn stmt_contains_macro_syntax((statement, _): &Spanned<Stmt>) -> bool {
    match statement {
        Stmt::Let {
            value, else_block, ..
        } => {
            value.as_ref().is_some_and(expr_contains_macro_syntax)
                || else_block.as_ref().is_some_and(block_contains_macro_syntax)
        }
        Stmt::Var { value, .. } | Stmt::Return(value) => {
            value.as_ref().is_some_and(expr_contains_macro_syntax)
        }
        Stmt::Assign { target, value, .. } => {
            expr_contains_macro_syntax(target) || expr_contains_macro_syntax(value)
        }
        Stmt::If {
            condition,
            then_block,
            else_block,
        } => {
            expr_contains_macro_syntax(condition)
                || block_contains_macro_syntax(then_block)
                || else_block.as_ref().is_some_and(|other| {
                    other
                        .if_stmt
                        .as_deref()
                        .is_some_and(stmt_contains_macro_syntax)
                        || other
                            .block
                            .as_ref()
                            .is_some_and(block_contains_macro_syntax)
                })
        }
        Stmt::IfLet {
            conditions,
            body,
            else_body,
        } => {
            condition_exprs(conditions).any(expr_contains_macro_syntax)
                || block_contains_macro_syntax(body)
                || else_body.as_deref().is_some_and(expr_contains_macro_syntax)
        }
        Stmt::Match { scrutinee, arms } => {
            expr_contains_macro_syntax(scrutinee) || arms_contain_macro_syntax(arms)
        }
        Stmt::Loop { body, .. } => block_contains_macro_syntax(body),
        Stmt::For { iterable, body, .. } => {
            expr_contains_macro_syntax(iterable) || block_contains_macro_syntax(body)
        }
        Stmt::While {
            condition, body, ..
        } => expr_contains_macro_syntax(condition) || block_contains_macro_syntax(body),
        Stmt::WhileLet {
            conditions, body, ..
        } => {
            condition_exprs(conditions).any(expr_contains_macro_syntax)
                || block_contains_macro_syntax(body)
        }
        Stmt::Break { .. } | Stmt::Continue { .. } => false,
        Stmt::Defer { body, .. } => expr_contains_macro_syntax(body),
        Stmt::Expression(expression) => expr_contains_macro_syntax(expression),
    }
}

fn arms_contain_macro_syntax(arms: &[MatchArm]) -> bool {
    arms.iter().any(|arm| {
        arm.guard.as_ref().is_some_and(expr_contains_macro_syntax)
            || expr_contains_macro_syntax(&arm.body)
    })
}

fn expr_contains_macro_syntax(expression: &Spanned<Expr>) -> bool {
    hew_parser::stack::ensure_sufficient_stack(|| expr_contains_macro_syntax_inner(&expression.0))
}

#[allow(
    clippy::too_many_lines,
    reason = "exhaustive expression traversal guarantees no MacroCall position is missed"
)]
fn expr_contains_macro_syntax_inner(expression: &Expr) -> bool {
    match expression {
        Expr::MacroCall(_) => true,
        Expr::PostfixTry(value)
        | Expr::FieldAccess { object: value, .. }
        | Expr::GenericApplySuffix { target: value, .. }
        | Expr::Cast { expr: value, .. } => expr_contains_macro_syntax(value),
        Expr::ReturnError(value)
        | Expr::Unary { operand: value, .. }
        | Expr::Clone(value)
        | Expr::Await(value)
        | Expr::ForkChild { expr: value }
        | Expr::Lambda { body: value, .. }
        | Expr::SpawnLambdaActor { body: value, .. } => expr_contains_macro_syntax(value),
        Expr::Return(value) | Expr::Yield(value) => {
            value.as_deref().is_some_and(expr_contains_macro_syntax)
        }
        Expr::GenBlock { body }
        | Expr::ForkBlock { body }
        | Expr::Block(body)
        | Expr::Scope { body } => block_contains_macro_syntax(body),
        Expr::With { bindings, body, .. } => {
            bindings
                .iter()
                .any(|binding| expr_contains_macro_syntax(&binding.value))
                || block_contains_macro_syntax(body)
        }
        Expr::UnsafeBlock(body) => block_contains_macro_syntax(body),
        Expr::Binary { first, steps } => {
            Expr::binary_operands(first, steps).any(expr_contains_macro_syntax)
        }
        Expr::Coalesce { left, right }
        | Expr::OptionalChain {
            receiver: left,
            body: right,
        } => expr_contains_macro_syntax(left) || expr_contains_macro_syntax(right),
        Expr::Index { object, index } => {
            expr_contains_macro_syntax(object) || expr_contains_macro_syntax(index)
        }
        Expr::Is {
            lhs: left,
            rhs: right,
        }
        | Expr::ArrayRepeat {
            value: left,
            count: right,
        }
        | Expr::Handle {
            operand: left,
            body: right,
            ..
        } => expr_contains_macro_syntax(left) || expr_contains_macro_syntax(right),
        Expr::Tuple(values) | Expr::MacroInvocation { args: values, .. } => {
            values.iter().any(expr_contains_macro_syntax)
        }
        Expr::Array(values) => values
            .iter()
            .any(|value| expr_contains_macro_syntax(value.expr())),
        Expr::MapLiteral { entries } => entries.iter().any(|(key, value)| {
            expr_contains_macro_syntax(key) || expr_contains_macro_syntax(value)
        }),
        Expr::If {
            condition,
            then_block,
            else_block,
        } => {
            expr_contains_macro_syntax(condition)
                || expr_contains_macro_syntax(then_block)
                || else_block
                    .as_deref()
                    .is_some_and(expr_contains_macro_syntax)
        }
        Expr::IfLet {
            conditions,
            body,
            else_body,
        } => {
            condition_exprs(conditions).any(expr_contains_macro_syntax)
                || block_contains_macro_syntax(body)
                || else_body.as_deref().is_some_and(expr_contains_macro_syntax)
        }
        Expr::Match { scrutinee, arms } => {
            expr_contains_macro_syntax(scrutinee) || arms_contain_macro_syntax(arms)
        }
        Expr::Spawn { target, args, .. } => {
            expr_contains_macro_syntax(target)
                || args
                    .iter()
                    .any(|(_, value)| expr_contains_macro_syntax(value))
        }
        Expr::ScopeDeadline { duration, body } => {
            expr_contains_macro_syntax(duration) || block_contains_macro_syntax(body)
        }
        Expr::InterpolatedString(parts) => parts.iter().any(|part| match part {
            StringPart::Expr(value) | StringPart::StructuralExpr(value) => {
                expr_contains_macro_syntax(value)
            }
            StringPart::Literal(_) => false,
        }),
        Expr::Call { function, args, .. } => {
            expr_contains_macro_syntax(function)
                || args
                    .iter()
                    .any(|arg| expr_contains_macro_syntax(arg.expr()))
        }
        Expr::MethodCall { receiver, args, .. } => {
            expr_contains_macro_syntax(receiver)
                || args
                    .iter()
                    .any(|arg| expr_contains_macro_syntax(arg.expr()))
        }
        Expr::StructInit { fields, base, .. } => {
            fields
                .iter()
                .any(|(_, value)| expr_contains_macro_syntax(value))
                || base.as_deref().is_some_and(expr_contains_macro_syntax)
        }
        Expr::RecordInitSuffix {
            target,
            fields,
            base,
            ..
        } => {
            expr_contains_macro_syntax(target)
                || fields
                    .iter()
                    .any(|(_, value)| expr_contains_macro_syntax(value))
                || base.as_deref().is_some_and(expr_contains_macro_syntax)
        }
        Expr::Select { arms, timeout } => {
            arms.iter().any(|arm| {
                expr_contains_macro_syntax(&arm.source) || expr_contains_macro_syntax(&arm.body)
            }) || timeout.as_ref().is_some_and(|timeout| {
                expr_contains_macro_syntax(&timeout.duration)
                    || expr_contains_macro_syntax(&timeout.body)
            })
        }
        Expr::Range { start, end, .. } => {
            start.as_deref().is_some_and(expr_contains_macro_syntax)
                || end.as_deref().is_some_and(expr_contains_macro_syntax)
        }
        Expr::MachineEmit { fields, .. } => fields
            .iter()
            .any(|(_, value)| expr_contains_macro_syntax(value)),
        Expr::ContextVariant(variant) => variant.record.as_ref().is_some_and(|record| {
            record
                .fields
                .iter()
                .any(|(_, value)| expr_contains_macro_syntax(value))
                || record
                    .base
                    .as_deref()
                    .is_some_and(expr_contains_macro_syntax)
        }),
        Expr::Ident(_)
        | Expr::Literal(_)
        | Expr::QualifiedAssoc(_)
        | Expr::ChainValue
        | Expr::RegexLiteral(_)
        | Expr::ByteStringLiteral(_)
        | Expr::ByteArrayLiteral(_) => false,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn non_builtin_attribute_scan_ignores_builtin_attributes() {
        for snippet in [
            "fn plain() { if a != b && !c {} }",
            r#"#[lang_item("add")] pub trait Add {}"#,
            r#"#[intrinsic("math.sqrt")] pub fn sqrt(x: f64) -> f64;"#,
            "#[test]\n#[ignore(\"later\")]\n#[timeout(5s)]\nfn t() {}",
            "#[wire(version = 1)]\n#[resource]\ntype Msg { #[serial(key = \"a\")] x: i64; }",
            "impl T { #[runtime(family = BytesLen)] fn len(self) -> i64 { 0 } }",
            "extern \"C\" { #[runtime_capability(\"metrics\")] fn reg(); }",
            "actor A { #[on(start)] fn boot() {} #[every(5s)] receive fn tick() {} }",
        ] {
            assert!(
                !source_contains_non_builtin_attribute(snippet),
                "built-in attributes should not trigger expansion: {snippet}"
            );
        }
    }

    #[test]
    fn non_builtin_attribute_scan_flags_custom_and_ambiguous_attributes() {
        for snippet in [
            "#[custom] fn f() {}",
            "#[custom(1, 2)] fn f() {}",
            "#[pkg.custom] fn f() {}",
            "#[test.sub] fn f() {}",
            "#[test] #[custom] fn f() {}",
            "#[/* comment */ test] fn f() {}",
            "#[test /* comment */ .sub] fn f() {}",
            "#[bogus] const X: i64 = 1;",
            "type T { #[bogus] x: i64; }",
        ] {
            assert!(
                source_contains_non_builtin_attribute(snippet),
                "non-builtin attribute must trigger expansion: {snippet}"
            );
        }
    }

    #[test]
    fn ast_macro_detection_distinguishes_operators_and_builtins_from_macro_calls() {
        for plain in [
            "fn f(a: i64, b: i64, flag: bool) -> bool { a != b && !flag }",
            "fn f() -> string { stringify!(1 + 2) }",
            "fn f() -> string { let x = \"hello!\"; x }",
        ] {
            let parsed = hew_parser::parse(plain);
            assert!(parsed.errors.is_empty(), "{plain}: {:?}", parsed.errors);
            assert!(
                !parsed
                    .program
                    .items
                    .iter()
                    .any(|(item, _)| item_contains_macro_syntax(item)),
                "ordinary item should not contain macro syntax: {plain}"
            );
        }

        for macro_source in [
            "macro m { () => expr { 1 } }",
            "emit_items!()",
            "fn f() -> i64 { m!(1) }",
            "fn f() -> i64 { with (KEY: m!(1)) { 2 } }",
            "fn f() -> i64 { with (KEY: 1) { m!(2) } }",
            "fn f() -> i64 { pkg.m!(1) }",
            "fn f() -> string { f\"val={m!(1)}\" }",
            "const X: i64 = m!(1);",
            "fn f(x: i64 = m!(1)) -> i64 { x }",
            "actor A { let x: i64 = m!(1); }",
            "actor A { mailbox { capacity: m!(1); } }",
            "actor A { mailbox { capacity: 1; waiters: m!(2); } }",
            "supervisor S { intensity: m!(1) within 1s; }",
            "supervisor S { intensity: 1 within m!(1s); }",
        ] {
            let parsed = hew_parser::parse(macro_source);
            assert!(
                parsed.errors.is_empty(),
                "{macro_source}: {:?}",
                parsed.errors
            );
            assert!(
                parsed
                    .program
                    .items
                    .iter()
                    .any(|(item, _)| item_contains_macro_syntax(item)),
                "macro syntax must be detected: {macro_source}"
            );
        }

        // Recovered extern function parameter defaults can retain `Expr::MacroCall`.
        let recovered_extern = hew_parser::parse("extern \"C\" { fn f(x: i64 = missing!()); }");
        assert!(
            recovered_extern
                .program
                .items
                .iter()
                .any(|(item, _)| item_contains_macro_syntax(item)),
            "extern parameter default macro call must be detected"
        );
    }
}
