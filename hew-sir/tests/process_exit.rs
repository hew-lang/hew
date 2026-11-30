//! `exit(code)`, `shutdown(...)` and the catalogue builtins that lower
//! through runtime families.

use hew_hir::{lower_program_host_target, ResolutionCtx};
use hew_sir::{
    lower_module, verify_module, CallResult, CallUnwind, SemFunction, SemTerminator,
    SirDiagnosticKind, SirLoweringStatus,
};
use hew_types::{module_registry::ModuleRegistry, Checker, RuntimeCallFamily};

fn lower_source(source: &str) -> hew_sir::LoweredModule {
    let parsed = hew_parser::parse(source);
    assert!(
        parsed.errors.is_empty(),
        "parse errors: {:#?}",
        parsed.errors
    );
    let mut checker = Checker::new(ModuleRegistry::new(Vec::new()));
    let facts = checker.check_program(&parsed.program);
    assert!(facts.errors.is_empty(), "type errors: {:#?}", facts.errors);
    let hir = lower_program_host_target(&parsed.program, &facts, &ResolutionCtx);
    assert!(
        hir.diagnostics.is_empty(),
        "HIR errors: {:#?}",
        hir.diagnostics
    );
    lower_module(&hir.module, &facts)
}

fn lowered_main(lowered: &hew_sir::LoweredModule) -> &SemFunction {
    assert!(
        matches!(
            lowered.statuses.iter().find(|status| status.name == "main"),
            Some(status) if matches!(status.status, SirLoweringStatus::Lowered)
        ),
        "main must lower: {:#?}",
        lowered.statuses
    );
    assert!(
        verify_module(&lowered.module).is_empty(),
        "source must produce verified SIR: {:#?}",
        verify_module(&lowered.module)
    );
    lowered
        .module
        .functions
        .iter()
        .find(|function| lowered.module.defs.path(function.declaration) == "main")
        .expect("main has a body")
}

fn runtime_families(function: &SemFunction) -> Vec<RuntimeCallFamily> {
    function
        .blocks
        .iter()
        .filter_map(|block| match &block.terminator {
            SemTerminator::RtCall { family, .. } => Some(*family),
            _ => None,
        })
        .collect()
}

const EXIT_WITH_LIVE_OWNERS: &str = r#"
    fn finish(label: string, code: i64) {
        let owned = label + ":owned";
        println(owned);
        if code > 0 {
            exit(code);
        }
        println("kept running");
    }

    fn main() {
        let keep = "kept";
        finish("first", 7);
        println(keep);
    }
"#;

#[test]
fn exit_never_returns_and_leaves_its_live_owners_to_the_process() {
    let lowered = lower_source(EXIT_WITH_LIVE_OWNERS);
    lowered_main(&lowered);
    let finish = lowered
        .module
        .functions
        .iter()
        .find(|function| lowered.module.defs.path(function.declaration) == "finish")
        .expect("finish has a body");
    let exit = finish
        .blocks
        .iter()
        .find_map(|block| match &block.terminator {
            SemTerminator::RtCall {
                family: RuntimeCallFamily::ProcessExit,
                result,
                normal,
                unwind,
                ..
            } => Some((result, normal, unwind)),
            _ => None,
        })
        .expect("exit lowers to a process-exit runtime call");
    let (result, normal, unwind) = exit;
    assert!(matches!(result, CallResult::Never));
    assert!(matches!(unwind, CallUnwind::NotApplicable));
    assert!(normal.args.is_empty());
    let continuation = finish
        .blocks
        .iter()
        .find(|block| block.id == normal.target)
        .expect("normal edge targets a block");
    assert!(
        matches!(continuation.terminator, SemTerminator::Unreachable),
        "the process ends at the call; nothing continues past it"
    );
    assert!(
        !continuation
            .ops
            .iter()
            .any(|op| matches!(op.kind, hew_sir::SemOpKind::DestroyValue { .. })),
        "exit runs no scope cleanup"
    );
}

#[test]
fn a_process_exit_that_continues_is_malformed() {
    let lowered = lower_source(EXIT_WITH_LIVE_OWNERS);
    lowered_main(&lowered);
    let mut module = lowered.module;
    let finish = module
        .functions
        .iter_mut()
        .find(|function| module.defs.path(function.declaration) == "finish")
        .expect("finish has a body");
    let continuation = finish
        .blocks
        .iter()
        .find_map(|block| match &block.terminator {
            SemTerminator::RtCall {
                family: RuntimeCallFamily::ProcessExit,
                normal,
                ..
            } => Some(normal.target),
            _ => None,
        })
        .expect("exit lowers to a process-exit runtime call");
    finish
        .blocks
        .iter_mut()
        .find(|block| block.id == continuation)
        .expect("continuation block exists")
        .terminator = SemTerminator::Return { value: None };
    assert!(
        verify_module(&module).iter().any(|diagnostic| matches!(
            &diagnostic.kind,
            SirDiagnosticKind::InvalidOperation { reason, .. } if reason.contains("never returns")
        )),
        "a continuation after exit must be refused: {:#?}",
        verify_module(&module)
    );
}

#[test]
fn catalogue_builtins_lower_through_their_runtime_families() {
    let lowered = lower_source(
        r#"
        fn main() {
            // Exercise the catalogued conversion directly; interpolation
            // specializes primitive rendering into checked append instead.
            let flag = to_string(true);
            let joined = ("a" + "b");
            let empty: bytes = bytes.new();
            println(f"{joined} {flag} {empty.len()}");
        }
        "#,
    );
    let families = runtime_families(lowered_main(&lowered));
    for expected in [
        RuntimeCallFamily::StringConcat,
        RuntimeCallFamily::BoolToString,
        RuntimeCallFamily::BytesNew,
    ] {
        assert!(
            families.contains(&expected),
            "{expected:?} must lower as a runtime family: {families:?}"
        );
    }
}

#[test]
fn an_unconditional_exit_does_not_register_an_unrunnable_defer() {
    let lowered = lower_source(r#"fn main() { defer println("deferred"); exit(3); }"#);
    let main = lowered_main(&lowered);
    assert!(runtime_families(main).contains(&RuntimeCallFamily::ProcessExit));
    assert!(!main
        .blocks
        .iter()
        .flat_map(hew_sir::SemBlock::operations)
        .any(|op| matches!(op.kind, hew_sir::SemOpKind::RegisterDefer { .. })));
}

#[test]
fn a_conditional_exit_retains_cleanup_for_the_returning_path() {
    let lowered = lower_source(
        r#"
        fn finish(code: i64) {
            defer println("deferred");
            if code > 0 { exit(code); }
        }
        fn main() { finish(3); }
    "#,
    );
    lowered_main(&lowered);
    let finish = lowered
        .module
        .functions
        .iter()
        .find(|function| lowered.module.defs.path(function.declaration) == "finish")
        .unwrap();
    assert!(finish
        .blocks
        .iter()
        .any(|block| matches!(block.terminator, SemTerminator::EnterDefer { .. })));
    assert!(runtime_families(finish).contains(&RuntimeCallFamily::ProcessExit));
}

#[test]
fn a_registered_defer_without_a_body_entry_is_still_malformed() {
    let lowered = lower_source(r#"fn main() { defer println("deferred"); }"#);
    lowered_main(&lowered);
    let mut module = lowered.module;
    for function in &mut module.functions {
        for block in &mut function.blocks {
            if matches!(block.terminator, SemTerminator::EnterDefer { .. }) {
                block.terminator = SemTerminator::Unreachable;
            }
        }
    }
    assert!(verify_module(&module).iter().any(
        |diagnostic| matches!(&diagnostic.kind, SirDiagnosticKind::InvalidTerminator { reason, .. }
            if reason.contains("registered defer has no body entry"))
    ));
}

/// The `shutdown` request in `function` and its operand values.
fn shutdown_request(
    function: &SemFunction,
) -> (
    RuntimeCallFamily,
    Vec<hew_sir::ValueId>,
    &CallResult,
    &hew_sir::Edge,
) {
    function
        .blocks
        .iter()
        .find_map(|block| match &block.terminator {
            SemTerminator::RtCall {
                family: family @ RuntimeCallFamily::ProcessShutdown { .. },
                args,
                result,
                normal,
                unwind,
                ..
            } => {
                assert!(matches!(unwind, CallUnwind::NotApplicable));
                Some((
                    *family,
                    args.iter().map(|arg| arg.operand.value).collect(),
                    result,
                    normal,
                ))
            }
            _ => None,
        })
        .expect("shutdown lowers to a process-shutdown runtime call")
}

fn defining_op(function: &SemFunction, value: hew_sir::ValueId) -> &hew_sir::SemOpKind {
    &function
        .blocks
        .iter()
        .flat_map(hew_sir::SemBlock::operations)
        .find(|op| op.results.iter().any(|result| result.id == value))
        .expect("operand has a defining operation")
        .kind
}

#[path = "support/checked.rs"]
mod support;

#[test]
fn shutdown_lowers_the_written_labels_in_operand_order() {
    use hew_sir::SemOpKind::{ConstDuration, ConstInteger};
    for (call, within, code, operands) in [
        ("shutdown()", false, false, vec![]),
        (
            "shutdown(within: 25s)",
            true,
            false,
            vec![ConstDuration(25_000_000_000)],
        ),
        ("shutdown(code: 2)", false, true, vec![ConstInteger(2)]),
        (
            "shutdown(within: 0s, code: 3)",
            true,
            true,
            vec![ConstDuration(0), ConstInteger(3)],
        ),
        (
            "shutdown(code: 4, within: 10ms)",
            true,
            true,
            vec![ConstDuration(10_000_000), ConstInteger(4)],
        ),
    ] {
        let lowered = lower_source(&format!("fn main() {{ {call}; println(\"after\"); }}"));
        let main = lowered_main(&lowered);
        let (family, args, result, normal) = shutdown_request(main);
        assert_eq!(
            family,
            RuntimeCallFamily::ProcessShutdown { within, code },
            "{call}"
        );
        let written: Vec<_> = args
            .iter()
            .map(|value| defining_op(main, support::source(main, *value)).clone())
            .collect();
        assert_eq!(written, operands, "{call}");
        assert!(matches!(result, CallResult::Unit), "{call}: {result:?}");
        let continuation = main
            .blocks
            .iter()
            .find(|block| block.id == normal.target)
            .expect("normal edge targets a block");
        assert!(
            !matches!(continuation.terminator, SemTerminator::Unreachable),
            "{call}: a shutdown request returns and the caller continues"
        );
    }
}

#[test]
fn shutdown_evaluates_its_arguments_in_source_order() {
    let lowered = lower_source(
        r#"
        fn first() -> i32 { println("code"); 2 }
        fn second() -> duration { println("within"); 5s }
        fn main() { shutdown(code: first(), within: second()); }
        "#,
    );
    let main = lowered_main(&lowered);
    let callee = |id| {
        let declaration = lowered
            .module
            .callable(id)
            .expect("call names a callable")
            .declaration;
        lowered.module.defs.path(declaration).to_string()
    };
    // Follow the normal path; each call's result reaches the next block as
    // its argument.
    let mut calls = Vec::new();
    let mut block = main.entry;
    while let Some(current) = main.blocks.iter().find(|candidate| candidate.id == block) {
        let edge = match &current.terminator {
            SemTerminator::Call {
                callee: id,
                normal: Some(normal),
                ..
            } => {
                calls.push((callee(*id), normal.target));
                normal
            }
            SemTerminator::Goto(edge) | SemTerminator::Safepoint { resume: edge, .. } => edge,
            _ => break,
        };
        block = edge.target;
    }
    let forwarded = |target| {
        main.blocks
            .iter()
            .find(|candidate| candidate.id == target)
            .and_then(|block| block.args.first())
            .expect("a call result reaches its continuation")
            .value
    };
    let names: Vec<_> = calls.iter().map(|(name, _)| name.as_str()).collect();
    assert_eq!(
        names,
        ["first", "second"],
        "source order evaluates `code` first"
    );
    let (_, args, _, _) = shutdown_request(main);
    assert_eq!(
        args,
        [forwarded(calls[1].1), forwarded(calls[0].1)],
        "operands follow `within`, `code`"
    );
}

#[test]
fn a_shutdown_request_keeps_the_callers_cleanup() {
    let lowered = lower_source(r#"fn main() { defer println("deferred"); shutdown(); }"#);
    let main = lowered_main(&lowered);
    shutdown_request(main);
    assert!(main
        .blocks
        .iter()
        .flat_map(hew_sir::SemBlock::operations)
        .any(|op| matches!(op.kind, hew_sir::SemOpKind::RegisterDefer { .. })));
}
