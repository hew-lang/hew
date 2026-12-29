//! Implicit loop calls have their own checker identity and ordinary HIR calls.
use crate::support;
use hew_hir::{HirExprKind, HirItem, HirStmtKind, HirVarSelfMethodTarget};
use hew_types::{
    CallTarget, CheckedForLoop, CheckedForLoopKind, ResolvedTy, SpanKey, Ty, TypeCheckOutput,
};

/// The loops of the test's own source, without the prelude's.
fn source_loops(checked: &TypeCheckOutput) -> Vec<(&SpanKey, &CheckedForLoop)> {
    checked
        .for_loop_plans
        .iter()
        .filter(|(key, _)| key.module_idx == 0)
        .collect()
}

#[test]
fn checker_publishes_a_plan_at_each_loop_node() {
    use hew_types::runtime_call::{ArrayValueOp, RuntimeCallFamily};
    use CheckedForLoopKind as Kind;

    let loops = [
        ("for n in 0..1 { println(n); }", Ty::I64),
        ("for c in \"a\" { println(c); }", Ty::Char),
        ("for n in raw { println(n); }", Ty::U8),
        ("for n in numbers { println(n); }", Ty::I64),
        ("for n in produce() { println(n); }", Ty::I64),
        ("for n in incoming { println(n); }", Ty::I64),
    ];
    let mut source = String::from(
        "gen fn produce() -> i64 { yield 1; }\n\
         fn walk(raw: bytes, numbers: [i64; 1], incoming: Stream<i64>) {\n",
    );
    for (statement, _) in &loops {
        source.push_str(statement);
        source.push('\n');
    }
    source.push('}');
    let (parsed, checked) = support::checker_pipeline::typecheck_source(&source);
    assert!(checked.errors.is_empty(), "{:?}", checked.errors);
    assert_eq!(source_loops(&checked).len(), loops.len());
    let plans: Vec<_> = loops
        .iter()
        .map(|(statement, item)| {
            let start = source.find(statement).unwrap();
            let key = hew_types::SpanKey::in_module(&(start..start + statement.len()), 0);
            let plan = &checked.for_loop_plans[&key];
            assert_eq!(&plan.item_type, item);
            &plan.kind
        })
        .collect();
    assert!(matches!(
        plans.as_slice(),
        [
            Kind::Range,
            Kind::Sequence {
                length: RuntimeCallFamily::StringByteLen,
                borrowed: false,
                iter_receiver: false
            },
            Kind::Sequence {
                length: RuntimeCallFamily::BytesLen,
                borrowed: false,
                iter_receiver: false
            },
            Kind::Sequence {
                length: RuntimeCallFamily::Array(ArrayValueOp::Len),
                borrowed: false,
                iter_receiver: false
            },
            Kind::Generator,
            Kind::Stream,
        ],
    ));
    let lowered =
        hew_hir::lower_program_host_target(&parsed.program, &checked, &hew_hir::ResolutionCtx);
    assert!(lowered.diagnostics.is_empty(), "{:?}", lowered.diagnostics);
}

#[test]
fn erased_iterator_publishes_its_checked_vtable_slot() {
    let source = "fn walk(consume it: dyn Iterator<Item = i64>) { for x in it { println(x); } }";
    let (parsed, checked) = support::checker_pipeline::typecheck_source(source);
    assert!(checked.errors.is_empty(), "{:?}", checked.errors);
    let plan = source_loops(&checked)[0].1;
    assert!(matches!(
        &plan.kind,
        CheckedForLoopKind::Iterator(iterator)
            if matches!(iterator.next.target, CallTarget::DynamicVtable { .. })
    ));
    let lowered =
        hew_hir::lower_program_host_target(&parsed.program, &checked, &hew_hir::ResolutionCtx);
    assert!(lowered.diagnostics.is_empty(), "{:?}", lowered.diagnostics);
}

#[test]
fn checked_for_loops_preserve_bound_calls_and_associated_cursor_identity() {
    let source = r"
fn total<I>(input: I) -> i64 where I: IntoIterator<Item = i64> {
    var total = 0;
    for value in input { total += value; }
    total
}
";
    let (parsed, checked) = support::checker_pipeline::typecheck_source(source);
    assert!(checked.errors.is_empty(), "{:?}", checked.errors);
    let plans = source_loops(&checked);
    let [(key, plan)] = plans.as_slice() else {
        panic!("one ordinary checked loop plan required");
    };
    assert!(!checked.method_call_rewrites.contains_key(key));
    assert_eq!(plan.item_type, Ty::I64);
    let CheckedForLoopKind::Iterator(plan) = &plan.kind else {
        panic!("ordinary iterator plan");
    };
    let into_iter = plan.into_iter.as_ref().expect("IntoIterator call");
    assert!(matches!(
        into_iter.target,
        CallTarget::StaticTraitMethod { .. }
    ));
    assert!(matches!(
        plan.next.target,
        CallTarget::StaticTraitMethod { .. }
    ));
    assert_ne!(into_iter.receiver_parameter, plan.next.receiver_parameter);
    assert_eq!(
        hew_types::ResolvedTy::from_ty(&plan.cursor_type).unwrap(),
        ResolvedTy::from_ty(&into_iter.return_type).unwrap()
    );
    let lowered =
        hew_hir::lower_program_host_target(&parsed.program, &checked, &hew_hir::ResolutionCtx);
    assert!(lowered.diagnostics.is_empty(), "{:?}", lowered.diagnostics);
    let function = lowered
        .module
        .items
        .iter()
        .find_map(|item| match item {
            HirItem::Function(function) if function.name == "total" => Some(function),
            _ => None,
        })
        .unwrap();
    let block = function
        .body
        .statements
        .iter()
        .find_map(|statement| match &statement.kind {
            HirStmtKind::Expr(expr) => match &expr.kind {
                HirExprKind::Block(block) => Some(block),
                _ => None,
            },
            _ => None,
        })
        .expect("loop block");
    let HirStmtKind::Let(_, Some(init)) = &block.statements[0].kind else {
        panic!("cursor binding");
    };
    assert!(matches!(
        init.kind,
        HirExprKind::CallTraitMethodStatic { .. }
    ));
    let HirStmtKind::Expr(loop_expr) = &block.statements[1].kind else {
        panic!("loop statement");
    };
    let HirExprKind::Loop { body, .. } = &loop_expr.kind else {
        panic!("loop body");
    };
    let HirStmtKind::Expr(match_expr) = &body.statements[0].kind else {
        panic!("next match");
    };
    let HirExprKind::Match { scrutinee, .. } = &match_expr.kind else {
        panic!("next result");
    };
    assert!(matches!(
        scrutinee.kind,
        HirExprKind::VarSelfMethodCall {
            target: HirVarSelfMethodTarget::StaticTrait { .. },
            ..
        }
    ));
}

#[test]
fn checked_for_loop_binds_selected_impl_to_the_literal_width() {
    // `Vec<T>`'s impl is selected while the element is still an open literal;
    // its argument must follow the width the loop body gives the literal.
    let (_, checked) = support::checker_pipeline::typecheck_source(
        "fn narrow(x: i32) -> i32 { x }\n\
         fn walk() { for item in [1, 2] { narrow(item); } }",
    );
    assert!(checked.errors.is_empty(), "{:?}", checked.errors);
    let plan = source_loops(&checked)[0].1;
    assert_eq!(plan.item_type, Ty::I32);
    let CheckedForLoopKind::Iterator(plan) = &plan.kind else {
        panic!("ordinary iterator plan");
    };
    let into_iter = plan.into_iter.as_ref().expect("IntoIterator call");
    assert!(matches!(into_iter.target, CallTarget::ImplMethod(_)));
    assert_eq!(into_iter.impl_args, [Ty::I32]);
}

#[test]
fn checked_for_loops_refuse_a_missing_bound_without_boundary_diagnostics() {
    let (_, checked) = support::checker_pipeline::typecheck_source(
        "fn invalid<I>(input: I) { for value in input { let _ = value; } }",
    );
    assert!(checked
        .errors
        .iter()
        .any(|error| error.message.contains("cannot go over a value")));
    assert!(source_loops(&checked).is_empty());
}

#[test]
fn checked_for_loops_diagnose_unresolved_plan_types() {
    for role in ["cursor", "item", "call result", "trait argument"] {
        let (parsed, mut checked) = support::checker_pipeline::typecheck_source(
            "fn total<I>(input: I) -> i64 where I: IntoIterator<Item = i64> { \
             var sum = 0; for value in input { sum += value; } sum }",
        );
        assert!(checked.errors.is_empty(), "{:?}", checked.errors);
        let key = source_loops(&checked)[0].0.clone();
        let plan = checked.for_loop_plans.get_mut(&key).unwrap();
        let unresolved = hew_types::Ty::Var(hew_types::ty::TypeVar::fresh());
        if role == "item" {
            plan.item_type = unresolved;
        } else {
            let CheckedForLoopKind::Iterator(plan) = &mut plan.kind else {
                panic!("ordinary iterator plan");
            };
            match role {
                "cursor" => plan.cursor_type = unresolved,
                "call result" => plan.into_iter.as_mut().unwrap().return_type = unresolved,
                "trait argument" => plan.into_iter.as_mut().unwrap().trait_args.push(unresolved),
                _ => unreachable!("all checked iterator boundary roles are listed"),
            }
        }
        let lowered =
            hew_hir::lower_program_host_target(&parsed.program, &checked, &hew_hir::ResolutionCtx);
        assert!(
            lowered.diagnostics.iter().any(|diagnostic| matches!(
                &diagnostic.kind,
                hew_hir::HirDiagnosticKind::CheckerBoundaryViolation { name, .. }
                    if name == &format!("for loop {role}")
            )),
            "{role}: {:?}",
            lowered.diagnostics,
        );
    }
}
