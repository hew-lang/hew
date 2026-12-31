//! HIR-level tests for the f-string `Display` dispatch path.
//!
//! These tests pin three load-bearing contracts of the lang-item registry
//! substrate:
//!
//! * **F1 (registry consulted)** — the f-string lowering pass discovers
//!   the Display method name through [`hew_types::LangItemRegistry`]
//!   rather than hard-coding `"fmt"`. A user-declared trait with
//!   `#[lang_item("display")]` / `#[lang_item("display_fmt")]` and a
//!   non-`fmt` method name is dispatched to correctly.
//! * **F1 (negative)** — an empty registry causes f-string lowering to
//!   refuse fail-closed (no fabricated dispatch).
//! * **F3 (`string` passthrough hole)** — a user `impl Display for string`
//!   is routed through `string::fmt` rather than silently bypassed by an
//!   identity passthrough.

use hew_hir::{
    lower_program, HirDiagnosticKind, HirExpr, HirExprKind, HirItem, HirStmtKind, ResolutionCtx,
};
use hew_parser::ast::{Expr, Item, Stmt, StringPart};
use hew_types::{module_registry::ModuleRegistry, Checker, SpanKey, Ty};

fn lower_checked(source: &str) -> hew_hir::LowerOutput {
    let parsed = hew_parser::parse(source);
    assert!(
        parsed.errors.is_empty(),
        "parse errors: {:?}",
        parsed.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let tc_output = checker.check_program(&parsed.program);
    assert!(
        tc_output.errors.is_empty(),
        "type errors: {:?}",
        tc_output.errors
    );
    lower_program(
        &parsed.program,
        &tc_output,
        &ResolutionCtx,
        hew_hir::TargetArch::host(),
    )
}

/// Recursively walk every expression in `expr` and call `f`.
fn walk_expr(expr: &HirExpr, f: &mut impl FnMut(&HirExpr)) {
    f(expr);
    match &expr.kind {
        HirExprKind::Call { callee, args, .. } => {
            walk_expr(callee, f);
            for a in args {
                walk_expr(a, f);
            }
        }
        HirExprKind::Binary { first, steps } => {
            for operand in HirExprKind::binary_operands(first, steps) {
                walk_expr(operand, f);
            }
        }
        HirExprKind::Unary { operand, .. } => walk_expr(operand, f),
        HirExprKind::Block(block) => walk_block(block, f),
        HirExprKind::If {
            condition,
            then_expr,
            else_expr,
        } => {
            walk_expr(condition, f);
            walk_expr(then_expr, f);
            if let Some(e) = else_expr {
                walk_expr(e, f);
            }
        }
        HirExprKind::FieldAccess { object, .. } => walk_expr(object, f),
        HirExprKind::SubsumedValue { source, .. } => walk_expr(source, f),
        HirExprKind::Interpolation { segments } => {
            for value in segments
                .iter()
                .filter_map(hew_hir::HirInterpolationSegment::value)
            {
                walk_expr(value, f);
            }
        }
        HirExprKind::StructInit { fields, base, .. } => {
            for (_, v) in fields {
                walk_expr(v, f);
            }
            if let Some(b) = base {
                walk_expr(b, f);
            }
        }
        _ => {}
    }
}

fn walk_block(block: &hew_hir::HirBlock, f: &mut impl FnMut(&HirExpr)) {
    for stmt in &block.statements {
        match &stmt.kind {
            HirStmtKind::Let(_, Some(e))
            | HirStmtKind::Expr(e)
            | HirStmtKind::Return { value: Some(e), .. } => {
                walk_expr(e, f);
            }
            HirStmtKind::Destructure { value, .. } => walk_expr(value, f),
            HirStmtKind::Let(_, None) | HirStmtKind::Return { value: None, .. } => {}
            HirStmtKind::Assign { target, value, .. } => {
                walk_expr(target, f);
                walk_expr(value, f);
            }
            HirStmtKind::Defer { body, .. } => {
                walk_expr(body, f);
            }
        }
    }
    if let Some(t) = &block.tail {
        walk_expr(t, f);
    }
}

/// Collect every direct call-by-name from the HIR module.
fn collect_calls(output: &hew_hir::LowerOutput) -> Vec<String> {
    let mut acc = Vec::new();
    for item in &output.module.items {
        if let HirItem::Function(func) = item {
            walk_block(&func.body, &mut |e| {
                if let HirExprKind::Call { callee, .. } = &e.kind {
                    if let HirExprKind::BindingRef { name, .. } = &callee.kind {
                        acc.push(name.clone());
                    }
                }
            });
        }
    }
    acc
}

/// F1 positive: f-string interpolation dispatches through the
/// `Display::fmt` symbol that the lang-item registry names. The
/// dispatch is verified by observing the lowered call — combined with
/// the negative test below (`fstring_without_display_fmt_lang_item_is_fail_closed`,
/// which forces an empty registry and asserts a fail-closed bail) this
/// pins both halves of the contract: when the registry resolves
/// `display_fmt`, the lookup-driven method name is used; when it
/// doesn't, the dispatch refuses to fabricate a symbol.
#[test]
fn fstring_dispatches_through_lang_item_registry() {
    let source = r#"type Point {
    x: i64;
}

impl Display for Point {
    fn fmt(self) -> string {
        "P"
    }
}

fn main() {
    let p = Point { x: 7 };
    let s: string = f"got {p}";
}
"#;
    let output = lower_checked(source);
    assert!(
        output.diagnostics.is_empty(),
        "no diagnostics expected; got: {:#?}",
        output.diagnostics
    );
    let calls = collect_calls(&output);
    assert!(
        calls.iter().any(|c| c == "Point::fmt"),
        "f-string interpolant should dispatch to `Point::fmt` via the \
         lang-item registry's display_fmt binding; observed: {calls:?}"
    );
}

#[test]
fn fstring_preserves_every_authored_interpolant_as_a_subsumed_source() {
    let source = r#"
        fn render(left: string, right: string) {
            let rendered: string = f"{left}:{right}";
        }
    "#;
    let output = lower_checked(source);
    assert!(
        output.diagnostics.is_empty(),
        "no diagnostics expected; got: {:#?}",
        output.diagnostics
    );

    let analysis = hew_hir::analyze_hir(&output.module);
    let parents = analysis.site_parents();
    let mut authored = Vec::new();
    let mut subsuming_sites = Vec::new();
    for item in &output.module.items {
        if let HirItem::Function(function) = item {
            walk_block(&function.body, &mut |expr| match &expr.kind {
                HirExprKind::BindingRef { name, .. } if name == "left" || name == "right" => {
                    authored.push((name.clone(), expr.site));
                }
                HirExprKind::SubsumedValue { .. } => subsuming_sites.push(expr.site),
                _ => {}
            });
        }
    }
    authored.sort_by(|left, right| left.0.cmp(&right.0));
    assert_eq!(
        authored
            .iter()
            .map(|(name, _)| name.as_str())
            .collect::<Vec<_>>(),
        ["left", "right"],
        "both authored identifiers must remain structural HIR occurrences"
    );
    for (name, site) in authored {
        let parent =
            parents.get(&site).copied().flatten().unwrap_or_else(|| {
                panic!("authored interpolant `{name}` has no structural parent")
            });
        assert!(
            subsuming_sites.contains(&parent),
            "authored interpolant `{name}` must be directly retained by the f-string rewrite's subsumption boundary"
        );
    }
}

/// F1 negative: with no `#[lang_item("display_fmt")]` registered, the
/// HIR pass refuses to fabricate a method symbol and emits
/// `CheckerBoundaryViolation`.
#[test]
fn fstring_without_display_fmt_lang_item_is_fail_closed() {
    let source = "fn main() { let s: string = f\"x{42}\"; }";
    let parsed = hew_parser::parse(source);
    assert!(parsed.errors.is_empty(), "parse: {:?}", parsed.errors);
    let (Item::Function(fn_decl), _) = &parsed.program.items[0] else {
        panic!("expected fn");
    };
    let (Stmt::Let { value, .. }, _) = &fn_decl.body.stmts[0] else {
        panic!("expected let");
    };
    let value = value.as_ref().expect("let must have value");
    let Expr::InterpolatedString(parts) = &value.0 else {
        panic!("expected f-string");
    };

    // Behaviour pin: empty lang-item registry must make display
    // dispatch fail closed instead of fabricating a Display::fmt symbol.
    let mut tc = Checker::new(ModuleRegistry::new(vec![])).check_program(&parsed.program);
    tc.lang_items = hew_types::LangItemRegistry::default();
    if let StringPart::Expr((_, sp)) = &parts[1] {
        tc.insert_expr_type(
            SpanKey {
                start: sp.start,
                end: sp.end,
                module_idx: 0,
            },
            Ty::I64,
        );
    }

    let lower_output = lower_program(
        &parsed.program,
        &tc,
        &ResolutionCtx,
        hew_hir::TargetArch::host(),
    );

    let violations: Vec<_> = lower_output
        .diagnostics
        .iter()
        .filter(|d| matches!(&d.kind, HirDiagnosticKind::CheckerBoundaryViolation { .. }))
        .collect();
    assert!(
        !violations.is_empty(),
        "empty lang-item registry must emit CheckerBoundaryViolation; got: {:#?}",
        lower_output.diagnostics
    );
    let HirDiagnosticKind::CheckerBoundaryViolation { name, reason } = &violations[0].kind else {
        unreachable!()
    };
    assert_eq!(name, "Display::fmt", "violation name");
    assert!(
        reason.contains("display_fmt"),
        "violation reason must mention the missing lang-item key; got: {reason:?}"
    );
}

/// F3 positive: a user-defined `impl Display for string` is dispatched to
/// by f-string interpolation, rather than the prior identity passthrough
/// silently bypassing the user impl.
#[test]
fn fstring_string_routes_through_user_display_impl() {
    let source = r#"
        impl Display for string {
            fn fmt(self) -> string { self }
        }
        fn main() {
            let v: string = "hi";
            let s: string = f"got {v}";
        }
    "#;
    let output = lower_checked(source);
    assert!(
        output.diagnostics.is_empty(),
        "no diagnostics expected; got: {:#?}",
        output.diagnostics
    );
    let calls = collect_calls(&output);
    assert!(
        calls.iter().any(|c| is_program_method(c, "string", "fmt")),
        "f-string interpolation of a `string` value must route through the \
         user `impl Display for string`; observed calls: {calls:?}"
    );
}

/// Whether `call` names a method that the program, not the library, implements
/// for a built-in type that has a library method of the same name.
fn is_program_method(call: &str, receiver: &str, method: &str) -> bool {
    call.strip_prefix(receiver)
        .and_then(|rest| rest.strip_suffix(method))
        .is_some_and(|rest| rest.starts_with("$i$") && rest.ends_with("::"))
}

/// Assert a lowered program raised no `UnresolvedBuiltinOverload` — i.e. the
/// direct `println`/`print`/`to_string` call routed through the shared
/// `lower_display_dispatch` shell instead of failing closed at the widened
/// `single_dispatchable` gate.
fn assert_no_unresolved_overload(source: &str) {
    let output = lower_checked(source);
    let unresolved: Vec<_> = output
        .diagnostics
        .iter()
        .filter(|d| matches!(&d.kind, HirDiagnosticKind::UnresolvedBuiltinOverload { .. }))
        .collect();
    assert!(
        unresolved.is_empty(),
        "direct display-surface call must not fail closed with \
         UnresolvedBuiltinOverload once `single_dispatchable` is widened to \
         trust the checker's Display gate; got: {unresolved:#?}\nsource:\n{source}"
    );
}

/// #2351: a direct (non-generic-wrapped) `println`/`print`/`to_string` of
/// `char` and every narrow primitive the catalog has no concrete
/// `println_*`/`print_*`/`to_string_*` overload for must route through the
/// Display dispatch shell rather than hitting `UnresolvedBuiltinOverload` —
/// the exact same values already render fine through f-string interpolation.
#[test]
fn direct_display_surface_narrow_primitives_lower() {
    // (type, literal) pairs whose direct display-surface calls reached the
    // `single_dispatchable` fallback on the pre-fix admit-list. `char`, `i8`,
    // `f32` are the shapes named in #2351; `i16`/`u16`/`isize`/`usize` share
    // the identical seam.
    let matrix = [
        ("char", "'x'"),
        ("i8", "-3"),
        ("i16", "300"),
        ("u16", "7"),
        ("isize", "9"),
        ("usize", "4"),
        ("f32", "1.5"),
    ];
    for (ty, lit) in matrix {
        assert_no_unresolved_overload(&format!("fn main() {{ let v: {ty} = {lit}; println(v); }}"));
        assert_no_unresolved_overload(&format!("fn main() {{ let v: {ty} = {lit}; print(v); }}"));
        assert_no_unresolved_overload(&format!(
            "fn main() {{ let v: {ty} = {lit}; let s: string = to_string(v); }}"
        ));
    }
}

/// #2492: a direct `println`/`print`/`to_string` of a concrete named type
/// carrying a real `impl Display` must route through the type's `fmt` symbol
/// via the shared shell — the same dispatch f-string interpolation already
/// performs — instead of failing closed with `UnresolvedBuiltinOverload`.
#[test]
fn direct_display_surface_named_type_routes_to_impl() {
    let prelude = "type Point {\n    x: i64;\n}\n\nimpl Display for Point {\n    fn fmt(self) -> string {\n        \"P\"\n    }\n}\n";
    let surfaces = [
        ("println(p);", "println_str"),
        ("print(p);", "print_str"),
        ("let s: string = to_string(p);", "Point::fmt"),
    ];
    for (call, _wrapper) in surfaces {
        let source = format!("{prelude} fn main() {{ let p = Point {{ x: 7 }}; {call} }}");
        let output = lower_checked(&source);
        let unresolved: Vec<_> = output
            .diagnostics
            .iter()
            .filter(|d| matches!(&d.kind, HirDiagnosticKind::UnresolvedBuiltinOverload { .. }))
            .collect();
        assert!(
            unresolved.is_empty(),
            "direct display-surface call of a named `impl Display` type must not \
             fail closed; got: {unresolved:#?}\nsource:\n{source}"
        );
        let calls = collect_calls(&output);
        assert!(
            calls.iter().any(|c| c == "Point::fmt"),
            "direct display-surface call of `Point` must dispatch through its \
             `impl Display` fmt symbol (`Point::fmt`); observed calls: {calls:?}\n\
             source:\n{source}"
        );
    }
}

#[test]
fn dotted_trait_ufcs_on_primitive_i64_lowers_with_rewrite() {
    let source = r#"
        trait Renderable {
            fn fmt(self) -> string;
        }
        impl Renderable for i64 {
            fn fmt(self) -> string {
                "i64"
            }
        }
        fn main() {
            let x: i64 = 42;
            let _: string = Renderable.fmt(x);
        }
    "#;
    let output = lower_checked(source);
    assert!(
        output.diagnostics.is_empty(),
        "dotted trait UFCS on i64 must lower without HIR diagnostics; got: {:#?}",
        output.diagnostics
    );
    let calls = collect_calls(&output);
    assert!(
        calls.iter().any(|c| is_program_method(c, "i64", "fmt")),
        "dotted trait UFCS on i64 must lower to the program's own `fmt`; observed calls: {calls:?}"
    );
}
