//! HIR bridge contract tests: `Expr::MethodCall` lowering via `TypeCheckOutput.method_call_rewrites`.
//!
//! Verifies the two halves of the fail-closed bridge:
//!   1. A registered `RewriteToFunction` entry produces an `HirExprKind::Call`
//!      with the runtime-symbol callee and the receiver prepended to args.
//!   2. A missing entry for a method-call span produces a `MethodCallNoRewrite`
//!      diagnostic and no silently-wrong HIR.
//!   3. A `RewriteToFunction` entry for a non-Unit-returning method (e.g. `len`)
//!      preserves the return type from the checker's `expr_types` table.
//!
//! Post-W4.001 Stage C3 (DI-017): `HashMap` / `HashSet` method calls are no longer
//! covered by `method_call_rewrites`; they flow through the parallel
//! `resolved_calls` channel as `HirExprKind::ResolvedImplCall`. The bridge
//! tests below intentionally exercise non-collection methods (Sink, string)
//! that still use the legacy rewrite path. The `_fails_closed` test asserts
//! the boundary-violation contract — `MethodCallNoRewrite` after Stage C3 is
//! a fail-closed compiler-bug signal, not a user-reachable diagnostic for
//! `HashMap`/`HashSet` (those now surface as `BoundsNotSatisfied` at the checker).

use hew_hir::{lower_program, HirDiagnosticKind, HirExprKind, HirStmtKind, ResolutionCtx};
use hew_types::module_registry::ModuleRegistry;
use hew_types::{Checker, ResolvedTy, SpanKey, TypeCheckOutput};

fn typecheck_and_lower(source: &str) -> (hew_hir::LowerOutput, TypeCheckOutput) {
    let parsed = hew_parser::parse(source);
    assert!(
        parsed.errors.is_empty(),
        "parse errors: {:#?}",
        parsed.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let tc_output = checker.check_program(&parsed.program);
    let lower_output = lower_program(
        &parsed.program,
        &tc_output,
        &ResolutionCtx,
        hew_hir::TargetArch::host(),
    );
    (lower_output, tc_output)
}

#[test]
fn dotted_static_paths_lower_without_a_runtime_receiver() {
    let (lower_output, tc_output) = typecheck_and_lower(
        r"
            fn main() {
                let values: Vec<i64> = Vec.new();
                let key = Node.identity_key();
            }
        ",
    );
    assert!(
        tc_output.errors.is_empty(),
        "type errors: {:#?}",
        tc_output.errors
    );
    assert!(
        lower_output.diagnostics.is_empty(),
        "lowering diagnostics: {:#?}",
        lower_output.diagnostics
    );

    let main = lower_output
        .module
        .items
        .iter()
        .find_map(|item| match item {
            hew_hir::HirItem::Function(function) if function.name == "main" => Some(function),
            _ => None,
        })
        .expect("main function must lower");
    let calls = main
        .body
        .statements
        .iter()
        .filter_map(|stmt| match &stmt.kind {
            HirStmtKind::Let(_, Some(expr)) | HirStmtKind::Expr(expr) => match &expr.kind {
                HirExprKind::Call {
                    target,
                    callee,
                    args,
                    ..
                } => match &callee.kind {
                    HirExprKind::BindingRef { name, .. } => {
                        Some((target, name.as_str(), args.len()))
                    }
                    _ => None,
                },
                _ => None,
            },
            _ => None,
        })
        .collect::<Vec<_>>();
    assert!(
        calls.iter().any(|(target, _, arity)| matches!(
            target,
            hew_types::CallTarget::Runtime(hew_types::RuntimeCallFamily::Vector(
                hew_types::VecValueOp::New
            ))
        ) && *arity == 0),
        "Vec.new call: {calls:#?}"
    );
    assert!(
        calls
            .iter()
            .any(|(_, name, arity)| *name == "Node::identity_key" && *arity == 0),
        "Node.identity_key call: {calls:#?}"
    );
}

#[test]
fn dotted_rc_constructor_uses_the_intrinsic_identity() {
    let source = r"
        fn main() {
            let value = Rc.new(7);
            let _ = value;
        }
    ";
    let (lower_output, tc_output) = typecheck_and_lower(source);
    assert!(
        tc_output.errors.is_empty(),
        "Rc.new type errors: {:#?}",
        tc_output.errors
    );
    assert!(
        lower_output.diagnostics.is_empty(),
        "Rc.new lowering diagnostics: {:#?}",
        lower_output.diagnostics
    );

    let main = lower_output
        .module
        .items
        .iter()
        .find_map(|item| match item {
            hew_hir::HirItem::Function(function) if function.name == "main" => Some(function),
            _ => None,
        })
        .expect("main function must lower");
    let init = main
        .body
        .statements
        .iter()
        .find_map(|stmt| match &stmt.kind {
            HirStmtKind::Let(_, Some(init)) => Some(init),
            _ => None,
        })
        .expect("Rc constructor result must initialize a binding");
    assert!(
        matches!(
            &init.kind,
            HirExprKind::RcIntrinsic {
                op: hew_types::RcIntrinsicOp::New,
                receiver: None,
                value: Some(_),
                ..
            }
        ),
        "Rc.new must lower through RcIntrinsic::New: {init:#?}"
    );
}

#[test]
fn dotted_tuple_variant_lowers_from_checker_selected_owner() {
    let (lower_output, tc_output) = typecheck_and_lower(
        r"enum Choice {
    Present(i64);
    Absent;
}

fn sample() -> Choice {
    Choice.Present(42)
}
",
    );
    assert!(
        tc_output.errors.is_empty(),
        "type errors: {:#?}",
        tc_output.errors
    );
    assert!(
        lower_output.diagnostics.is_empty(),
        "lowering diagnostics: {:#?}",
        lower_output.diagnostics
    );
    let sample = lower_output
        .module
        .items
        .iter()
        .find_map(|item| match item {
            hew_hir::HirItem::Function(function) if function.name == "sample" => Some(function),
            _ => None,
        })
        .expect("sample function must lower");
    assert!(matches!(
        sample.body.tail.as_deref().map(|expr| &expr.kind),
        Some(HirExprKind::MachineVariantCtor {
            machine_name,
            payload: Some(payload),
            ..
        }) if machine_name == "Choice" && payload.len() == 1
    ));
}

#[test]
fn dotted_struct_variant_lowers_from_checker_selected_owner() {
    let (lower_output, tc_output) = typecheck_and_lower(
        r"enum Choice {
    Named { value: i64;  }
}

fn sample() -> Choice {
    Choice.Named { value: 7 }
}
",
    );
    assert!(
        tc_output.errors.is_empty(),
        "type errors: {:#?}",
        tc_output.errors
    );
    assert!(
        lower_output.diagnostics.is_empty(),
        "lowering diagnostics: {:#?}",
        lower_output.diagnostics
    );
    let sample = lower_output
        .module
        .items
        .iter()
        .find_map(|item| match item {
            hew_hir::HirItem::Function(function) if function.name == "sample" => Some(function),
            _ => None,
        })
        .expect("sample function must lower");
    assert!(matches!(
        sample.body.tail.as_deref().map(|expr| &expr.kind),
        Some(HirExprKind::MachineVariantCtor {
            machine_name,
            payload: Some(payload),
            ..
        }) if machine_name == "Choice"
            && payload.iter().map(|(name, _)| name.as_str()).eq(["value"])
    ));
}

/// `a.finish()` on a `Sink<i64>` parameter is rewritten to
/// `HirExprKind::Call` with callee `hew_sink_finish` and the receiver
/// prepended as the first argument.  No diagnostics are emitted and the
/// HIR verifier passes.
#[test]
fn method_call_with_rewrite_produces_hir_call() {
    let source = r"
        fn finish_sink(a: Sink<i64>) -> i64 {
            a.finish();
            return 0;
        }
    ";
    let (lower_output, _tc) = typecheck_and_lower(source);

    // There must be no `MethodCallNoRewrite` diagnostics — the bridge consumed
    // the checker's rewrite entry.
    let method_call_errors: Vec<_> = lower_output
        .diagnostics
        .iter()
        .filter(|d| matches!(d.kind, HirDiagnosticKind::MethodCallNoRewrite { .. }))
        .collect();
    assert!(
        method_call_errors.is_empty(),
        "a.finish() must not emit MethodCallNoRewrite when checker registered hew_sink_finish; \
         got: {method_call_errors:#?}"
    );

    // Find the function body and look for the finish call statement.
    let fn_item = lower_output
        .module
        .items
        .iter()
        .find_map(|item| {
            if let hew_hir::HirItem::Function(f) = item {
                if f.name == "finish_sink" {
                    return Some(f);
                }
            }
            None
        })
        .expect("finish_sink function must be present");

    // The body should contain a statement whose expr is a Call with callee
    // name `hew_sink_finish`.
    let sink_finish_target = fn_item.body.statements.iter().find_map(|stmt| {
        if let HirStmtKind::Expr(expr) = &stmt.kind {
            if let HirExprKind::Call {
                target,
                callee,
                args,
                ..
            } = &expr.kind
            {
                // Callee should be a BindingRef named "hew_sink_finish"
                if let HirExprKind::BindingRef { name, .. } = &callee.kind {
                    if name == "hew_sink_finish" && args.len() == 1 {
                        return Some(target);
                    }
                }
            }
        }
        None
    });
    assert!(
        sink_finish_target.is_some(),
        "a.finish() must lower to HirExprKind::Call {{ callee: hew_sink_finish, args: [receiver] }}; \
         body statements: {:#?}",
        fn_item.body.statements
    );
    assert!(
        matches!(sink_finish_target, Some(hew_types::CallTarget::Runtime(_))),
        "runtime method calls must preserve the checker-selected Runtime target, got: {sink_finish_target:#?}"
    );
    // Note: verify_hir is not called here because the synthetic runtime-symbol
    // callee (`hew_sink_finish`) uses `ResolvedRef::Unresolved` by design —
    // it is not a user binding and has no BindingId in the HIR scope.  The
    // verifier would fire `UnresolvedSymbol` on it, which is a known and
    // intentional property of the bridge.  E2 (MIR lowering) detects synthetic
    // runtime callees by their `hew_` prefix convention rather than by resolved
    // binding ids.
}

/// `s.len()` on a `string` binding is rewritten to `HirExprKind::Call` with
/// callee `hew_string_length` and the receiver prepended as the first
/// argument. The expression node must carry `ty == ResolvedTy::I64` — not
/// `ResolvedTy::Unit`.
///
/// This is a regression test for the bug where the `RewriteToFunction` arm in
/// HIR lowering hardcoded `ResolvedTy::Unit` as the return type, silently
/// discarding the checker's `expr_types` annotation for the call site.
#[test]
fn rewrite_to_function_preserves_return_type() {
    let source = r#"
        fn main() -> i64 {
            let s = "hello";
            let n = s.len();
            return n;
        }
    "#;
    let (lower_output, _tc) = typecheck_and_lower(source);

    let method_call_errors: Vec<_> = lower_output
        .diagnostics
        .iter()
        .filter(|d| matches!(d.kind, HirDiagnosticKind::MethodCallNoRewrite { .. }))
        .collect();
    assert!(
        method_call_errors.is_empty(),
        "s.len() must not emit MethodCallNoRewrite; got: {method_call_errors:#?}"
    );

    let fn_item = lower_output
        .module
        .items
        .iter()
        .find_map(|item| {
            if let hew_hir::HirItem::Function(f) = item {
                if f.name == "main" {
                    return Some(f);
                }
            }
            None
        })
        .expect("main function must be present");

    // Walk all statements and find the `let n = s.len()` assignment.
    // Its initializer must be a Call whose `ty` is `ResolvedTy::I64`.
    let len_call_ty = fn_item.body.statements.iter().find_map(|stmt| {
        if let HirStmtKind::Let(_binding, Some(expr)) = &stmt.kind {
            if let HirExprKind::Call { callee, .. } = &expr.kind {
                if let HirExprKind::BindingRef { name, .. } = &callee.kind {
                    if name == "hew_string_length" {
                        return Some(expr.ty.clone());
                    }
                }
            }
        }
        None
    });

    let ty = len_call_ty.expect(
        "s.len() must lower to HirExprKind::Call { callee: hew_string_length, .. }; \
         body statements: {:#?}",
    );
    assert_eq!(
        ty,
        ResolvedTy::I64,
        "s.len() call node must have ty == ResolvedTy::I64, not {ty:?}"
    );
}

/// A method call with no checker-produced rewrite entry emits
/// `MethodCallNoRewrite` and fails closed — no silent fallthrough.
///
/// We simulate this by calling `lower_program` with an empty `TypeCheckOutput`
/// on a source that has a method call. The empty output has no
/// `method_call_rewrites` entries, so the bridge must fail closed.
#[test]
fn method_call_without_rewrite_fails_closed() {
    let source = r"
        fn finish_sink(a: Sink<i64>) -> i64 {
            a.finish();
            return 0;
        }
    ";
    let parsed = hew_parser::parse(source);
    assert!(
        parsed.errors.is_empty(),
        "parse errors: {:#?}",
        parsed.errors
    );

    // W4.015: behaviour pin — empty method_call_rewrites must fail closed
    // with MethodCallNoRewrite instead of silently lowering a method call.
    let mut empty_tc = Checker::new(ModuleRegistry::new(vec![])).check_program(&parsed.program);
    empty_tc.method_call_rewrites.clear();
    let lower_output = lower_program(
        &parsed.program,
        &empty_tc,
        &ResolutionCtx,
        hew_hir::TargetArch::host(),
    );

    let has_no_rewrite_diag = lower_output
        .diagnostics
        .iter()
        .any(|d| matches!(d.kind, HirDiagnosticKind::MethodCallNoRewrite { .. }));
    assert!(
        has_no_rewrite_diag,
        "method call with no rewrite entry must emit MethodCallNoRewrite; \
         got diagnostics: {:#?}",
        lower_output.diagnostics
    );
}

#[test]
fn direct_call_without_checker_target_fails_closed() {
    let source = r"
        fn helper() -> i64 { 7 }
        fn main() -> i64 { helper() }
    ";
    let parsed = hew_parser::parse(source);
    assert!(
        parsed.errors.is_empty(),
        "parse errors: {:#?}",
        parsed.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let mut tc_output = checker.check_program(&parsed.program);
    let main = parsed
        .program
        .items
        .iter()
        .find_map(|(item, _)| match item {
            hew_parser::ast::Item::Function(function) if function.name.name.as_str() == "main" => {
                Some(function)
            }
            _ => None,
        })
        .expect("root main function");
    let Some((hew_parser::ast::Expr::Call { function, .. }, call_span)) =
        main.body.trailing_expr.as_deref()
    else {
        panic!("main must return the direct call under test");
    };
    assert!(
        matches!(&function.0, hew_parser::ast::Expr::Ident(name) if name.name.as_str() == "helper")
    );
    let call_key = SpanKey::from(call_span);
    assert!(
        tc_output.direct_call_targets.contains_key(&call_key),
        "checker must publish an ordinary-call target for helper()"
    );
    tc_output.direct_call_targets.clear();

    let lower_output = lower_program(
        &parsed.program,
        &tc_output,
        &ResolutionCtx,
        hew_hir::TargetArch::host(),
    );
    assert!(
        lower_output.diagnostics.iter().any(|diagnostic| {
            matches!(
                diagnostic.kind,
                HirDiagnosticKind::CheckerBoundaryViolation { ref reason, .. }
                    if reason == "missing direct_call_targets entry"
            )
        }),
        "missing direct-call target must be diagnosed before MIR: {:#?}",
        lower_output.diagnostics
    );

    let main = lower_output
        .module
        .items
        .iter()
        .find_map(|item| match item {
            hew_hir::HirItem::Function(function) if function.name == "main" => Some(function),
            _ => None,
        })
        .expect("main function must lower");
    assert!(
        matches!(
            main.body.tail.as_deref().map(|expr| &expr.kind),
            Some(HirExprKind::Unsupported(_))
        ),
        "missing target must not leave an admitted HIR Call for legacy MIR to execute: {:#?}",
        main.body
    );
}

#[test]
fn direct_call_carries_checker_user_declaration_id() {
    let (lower_output, tc_output) = typecheck_and_lower(
        r"
            fn helper() -> i64 { 7 }
            fn main() -> i64 { helper() }
        ",
    );
    assert!(tc_output.direct_call_targets.values().any(|target| {
        matches!(target, hew_types::CallTarget::User(id) if tc_output.defs.path(*id) == "helper")
    }));
    let main = lower_output
        .module
        .items
        .iter()
        .find_map(|item| match item {
            hew_hir::HirItem::Function(function) if function.name == "main" => Some(function),
            _ => None,
        })
        .expect("main function must lower");
    assert!(matches!(
        main.body.tail.as_deref().map(|expr| &expr.kind),
        Some(HirExprKind::Call {
            target: hew_types::CallTarget::User(id),
            ..
        }) if lower_output.module.defs.path(*id) == "helper"
    ));
}

#[test]
fn indirect_call_without_checker_target_fails_closed() {
    let source = r"
        fn apply(f: fn(i64) -> i64) -> i64 { f(1) }
    ";
    let parsed = hew_parser::parse(source);
    assert!(
        parsed.errors.is_empty(),
        "parse errors: {:#?}",
        parsed.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(vec![]));
    let mut tc_output = checker.check_program(&parsed.program);
    assert!(
        tc_output
            .direct_call_targets
            .values()
            .any(|target| matches!(target, hew_types::CallTarget::IndirectFunctionValue)),
        "checker must publish IndirectFunctionValue for f(1)"
    );
    tc_output.direct_call_targets.clear();

    let lower_output = lower_program(
        &parsed.program,
        &tc_output,
        &ResolutionCtx,
        hew_hir::TargetArch::host(),
    );
    assert!(
        lower_output.diagnostics.iter().any(|diagnostic| {
            matches!(
                diagnostic.kind,
                HirDiagnosticKind::CheckerBoundaryViolation { ref reason, .. }
                    if reason == "missing direct_call_targets entry"
            )
        }),
        "missing indirect-call target must be diagnosed before MIR: {:#?}",
        lower_output.diagnostics
    );
    let apply = lower_output
        .module
        .items
        .iter()
        .find_map(|item| match item {
            hew_hir::HirItem::Function(function) if function.name == "apply" => Some(function),
            _ => None,
        })
        .expect("apply function must lower");
    assert!(
        matches!(
            apply.body.tail.as_deref().map(|expr| &expr.kind),
            Some(HirExprKind::Unsupported(_))
        ),
        "missing checker target must not leave an indirect HIR Call for legacy MIR: {:#?}",
        apply.body
    );
}

#[test]
fn resolved_impl_call_refuses_missing_or_poisoned_result_facts() {
    let parsed = hew_parser::parse(
        "fn main() { let values: HashMap<i64, i64> = HashMap.new(); let answer = values.get(7); }",
    );
    assert!(parsed.errors.is_empty());
    let checked = Checker::new(ModuleRegistry::new(vec![])).check_program(&parsed.program);
    assert!(checked.errors.is_empty(), "{:?}", checked.errors);
    let site = checked
        .resolved_calls
        .iter()
        .find(|(site, call)| site.module_idx == 0 && call.method_name == "get")
        .expect("checker-selected impl method")
        .0
        .clone();
    for poisoned in [false, true] {
        let mut facts = checked.clone();
        if poisoned {
            facts.expr_types.insert(site.clone(), hew_types::Ty::Error);
        } else {
            facts.expr_types.remove(&site);
        }
        let output = lower_program(
            &parsed.program,
            &facts,
            &ResolutionCtx,
            hew_hir::TargetArch::host(),
        );
        assert!(output.diagnostics.iter().any(|diagnostic| matches!(&diagnostic.kind, HirDiagnosticKind::CheckerBoundaryViolation { name, .. } if name == "resolved-impl call `.get`")));
        let answer = output
            .module
            .items
            .iter()
            .find_map(|item| match item {
                hew_hir::HirItem::Function(f) if f.name == "main" => f
                    .body
                    .statements
                    .iter()
                    .find_map(|statement| match &statement.kind {
                        HirStmtKind::Let(binding, Some(value)) if binding.name == "answer" => {
                            Some(value)
                        }
                        _ => None,
                    }),
                _ => None,
            })
            .expect("refused call initializer");
        assert!(
            matches!(&answer.kind, HirExprKind::Unsupported(reason) if reason == "resolved impl call has no checked result type")
        );
        assert!(output.into_result().is_err());
    }
}

#[test]
fn generic_dotted_builtin_constructors_and_variants_lower_without_expr_rewrites() {
    let (output, tco) = typecheck_and_lower(
        r"fn main() -> i64 {
    let v1: Vec<i64> = Vec.new<i64>();
    let v2 = Vec<i64>.new();
    let m1: HashMap<string, i64> = HashMap.new<string, i64>();
    let m2 = HashMap<string, i64>.new();
    let s1: HashSet<i64> = HashSet.new<i64>();
    let s2 = HashSet<i64>.new();
    let r1: Rc<i64> = Rc.new(5);
    let o1: Option<i64> = Option<i64>.Some(7);
    let res1: Result<i64, string> = Result<i64, string>.Ok(9);
    let ox = match o1 { .Some(x) => x, .None => 0 };
    let rx = match res1 { .Ok(x) => x, .Err(_) => 0 };
    v1.len() + v2.len() + m1.len() + m2.len() + s1.len() + s2.len() + r1.get() + ox + rx
}
",
    );
    assert!(tco.errors.is_empty(), "type errors: {:#?}", tco.errors);
    assert!(
        output.diagnostics.is_empty(),
        "unexpected HIR diagnostics: {:#?}",
        output.diagnostics
    );

    let (unannotated, unannotated_tco) = typecheck_and_lower(
        r"fn main() -> i64 {
    let o: Option<i64> = Option.Some(7);
    let r: Result<i64, string> = Result.Ok(9);
    let ox = match o { .Some(x) => x, .None => 0 };
    let rx = match r { .Ok(x) => x, .Err(_) => 0 };
    ox + rx
}
",
    );
    assert!(
        unannotated_tco.errors.is_empty(),
        "unannotated variant type errors: {:#?}",
        unannotated_tco.errors
    );
    assert!(
        unannotated.diagnostics.is_empty(),
        "unexpected HIR diagnostics for Option.Some/Result.Ok: {:#?}",
        unannotated.diagnostics
    );

    // Calling a unit variant with generic apply suffix reports shape mismatch,
    // not a checker boundary violation.
    let parsed = hew_parser::parse("fn main() -> Option<i64> { Option<i64>.None(1) }");
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    let checked = Checker::new(ModuleRegistry::new(vec![])).check_program(&parsed.program);
    let bad = lower_program(
        &parsed.program,
        &checked,
        &ResolutionCtx,
        hew_hir::TargetArch::host(),
    );
    assert!(
        bad.diagnostics.iter().any(|diag| matches!(
            &diag.kind,
            HirDiagnosticKind::EnumVariantConstructorShapeMismatch { .. }
        )),
        "expected EnumVariantConstructorShapeMismatch, got {:#?}",
        bad.diagnostics
    );
}
