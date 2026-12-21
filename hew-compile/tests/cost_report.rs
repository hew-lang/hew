use std::sync::Arc;

use hew_compile::{
    run_source_frontend, CheckSet, CostAction, CostCategory, FrontendOptions, Session,
    SessionOutput, SourceSnapshot,
};

fn compile_cost_report(source: &str, label: &str) -> hew_compile::CostReport {
    let options = FrontendOptions::default();
    let state = run_source_frontend(source, label, &options);
    assert!(
        state.stopped.is_none(),
        "frontend stopped: {:?}\n{:?}",
        state.stopped,
        state.diagnostics
    );
    let tc = state.typecheck_result.expect("typecheck result");
    let tco = tc.tco.expect("typecheck output");
    assert!(tco.errors.is_empty(), "type errors: {:?}", tco.errors);

    let mut session = Session::from_frontend_options(&options);
    session.checks = CheckSet::Build;
    let output: SessionOutput = session
        .lower_program(&state.program, &tco)
        .expect("semantic lowering succeeds")
        .with_sources(Arc::clone(&tc.sources));
    output.cost_report().expect("cost report succeeds")
}

#[test]
fn multiline_ask_attributes_wait_to_invocation_not_last_argument() {
    let source = "\
actor Printer {
    receive fn print_message(msg: string) -> i64 {
        msg.len()
    }
}

fn main() {
    let printer = spawn Printer;
    let _ = printer
        .print_message(
            \"hello\"
        );
}
";
    let report = compile_cost_report(source, "multiline_ask.hew");
    let asks: Vec<_> = report
        .events
        .iter()
        .filter(|e| !e.generated && matches!(e.action_kind, CostAction::ActorAsk { .. }))
        .collect();
    assert_eq!(asks.len(), 1, "expected one ask wait, got: {asks:#?}");
    let ask = asks[0];
    assert_eq!(ask.category_kind, CostCategory::Wait);
    let span = ask.span.as_ref().expect("ask span");
    let ask_line = source
        .lines()
        .position(|l| l.contains("let _ = printer"))
        .unwrap()
        + 1;
    let arg_line = source
        .lines()
        .position(|l| l.contains("\"hello\""))
        .unwrap()
        + 1;
    assert_ne!(
        span.start_line, arg_line,
        "wait must not land on last argument line {arg_line}: {ask:#?}"
    );
    assert!(
        span.start_line >= ask_line && span.start_line < arg_line,
        "wait must attribute to invocation site (lines {ask_line}..{arg_line}), got line {}: {ask:#?}",
        span.start_line
    );
}

#[test]
fn local_live_string_retain_disappears_when_original_becomes_dead() {
    let live_source = "\
fn main() {
    let greeting = \"hello\";
    let copy = greeting;
    println(greeting);
    println(copy);
}
";
    let live_report = compile_cost_report(live_source, "live_copy.hew");
    let retains: Vec<_> = live_report
        .events
        .iter()
        .filter(|e| {
            !e.generated
                && e.category_kind == CostCategory::Copy
                && e.action_kind == CostAction::Retain
                && e.subject.as_deref() == Some("greeting")
        })
        .collect();
    assert_eq!(
        retains.len(),
        1,
        "expected one retain on live `greeting`: {:#?}",
        live_report.events
    );
    assert_eq!(retains[0].detail, "retain string");

    let dead_source = "\
fn main() {
    let greeting = \"hello\";
    let moved = greeting;
    println(moved);
}
";
    let dead_report = compile_cost_report(dead_source, "dead_move.hew");
    let dead_retains: Vec<_> = dead_report
        .events
        .iter()
        .filter(|e| {
            !e.generated
                && e.category_kind == CostCategory::Copy
                && e.action_kind == CostAction::Retain
                && e.subject.as_deref() == Some("greeting")
        })
        .collect();
    assert!(
        dead_retains.is_empty(),
        "retain must disappear when original is dead after move: {dead_retains:#?}"
    );
}

#[test]
fn resource_closes_attribute_to_closing_brace_and_early_return_and_exclude_non_resources() {
    let source = "\
#[resource]
type Lease {
    id: i64;
}

impl Lease {
    fn close(consume self) {
        println(self.id);
    }
}

fn work(early: bool, branch: bool) {
    let s = \"ordinary_non_resource\";
    println(s);
    let lease = Lease { id: 1 };
    if early {
        return;
    }
    if branch {
        let scoped = Lease { id: 2 };
        println(scoped.id);
    } else {
        println(0);
    }
    println(lease.id);
}

fn main() {
    work(false, true);
}
";
    let report = compile_cost_report(source, "resource_close.hew");
    let closes: Vec<_> = report
        .events
        .iter()
        .filter(|e| !e.generated && e.category_kind == CostCategory::Close)
        .collect();

    // Non-resource string `s` must NOT emit a close event.
    assert!(
        closes.iter().all(|e| e.subject.as_deref() != Some("s")),
        "ordinary string release must not appear as a resource close: {closes:#?}"
    );

    let early_line = source.lines().position(|l| l.contains("return;")).unwrap() + 1;
    let then_close_line = source.lines().position(|l| l.contains("} else {")).unwrap() + 1;
    let work_close_line = source[..source.find("fn main()").unwrap()]
        .lines()
        .enumerate()
        .filter(|(_, l)| *l == "}")
        .last()
        .unwrap()
        .0
        + 1;

    assert!(
        closes.iter().any(|e| {
            e.action_kind == CostAction::EarlyReturnClose
                && e.subject.as_deref() == Some("lease")
                && e.span.as_ref().is_some_and(|s| s.start_line == early_line)
        }),
        "expected early-return close for `lease` on line {early_line}: {closes:#?}"
    );
    assert!(
        closes.iter().any(|e| {
            e.action_kind == CostAction::ScopeExitClose
                && e.subject.as_deref() == Some("scoped")
                && e.span
                    .as_ref()
                    .is_some_and(|s| s.start_line == then_close_line)
        }),
        "expected snapped scope-exit close for `scoped` on line {then_close_line}: {closes:#?}"
    );
    assert!(
        closes.iter().any(|e| {
            e.action_kind == CostAction::ScopeExitClose
                && e.subject.as_deref() == Some("lease")
                && e.span
                    .as_ref()
                    .is_some_and(|s| s.start_line == work_close_line)
        }),
        "expected scope-exit close for `lease` on line {work_close_line}: {closes:#?}"
    );
}

#[test]
fn cost_report_covers_copy_variants_and_uses_unsaved_source_snapshot() {
    let dir = tempfile::tempdir().unwrap();
    let file_path = dir.path().join("unsaved.hew");
    // Write completely different stale contents to disk so any disk re-read
    // would produce wrong lines/columns.
    std::fs::write(&file_path, "// stale disk content\nfn main() {}\n").unwrap();

    let unsaved = "\
type Boxed {
    label: string;
}

fn clone_pair(consume b: Boxed) {
    let other = b;
    println(b.label);
    println(other.label);
}

fn main() {
    let v = [\"a\", \"b\"];
    var v2 = v;
    v2.push(\"c\");
    println(v.len());
    println(v2.len());
    let n = 7;
    let m = n;
    println(n + m);
    clone_pair(Boxed { label: \"x\" });
}
";
    let mut options = FrontendOptions::default();
    options.documents.insert(&file_path, unsaved.to_string());
    let label = file_path.display().to_string();
    let state = run_source_frontend(unsaved, &label, &options);
    assert!(state.stopped.is_none(), "{:?}", state.diagnostics);
    let tc = state.typecheck_result.unwrap();
    let tco = tc.tco.unwrap();
    assert!(tco.errors.is_empty(), "{:?}", tco.errors);

    let mut session = Session::from_frontend_options(&options);
    session.checks = CheckSet::Build;
    let output = session
        .lower_program(&state.program, &tco)
        .unwrap()
        .with_sources(Arc::new(SourceSnapshot::root_only(unsaved, &label)));
    let report = output.cost_report().unwrap();

    assert!(
        report
            .events
            .iter()
            .any(|e| !e.generated && e.action_kind == CostAction::StructuralCopy),
        "expected structural copy for Boxed: {:#?}",
        report.events
    );
    assert!(
        report
            .events
            .iter()
            .any(|e| !e.generated && e.action_kind == CostAction::ConditionalDetach),
        "expected conditional detach for shared Vec.push: {:#?}",
        report.events
    );
    // All non-generated root events must resolve against the unsaved buffer's line count,
    // not the 2-line stale disk file.
    assert!(
        report
            .events
            .iter()
            .filter(|e| !e.generated && e.file_index == Some(0))
            .any(|e| e.span.as_ref().is_some_and(|s| s.start_line > 5)),
        "expected line numbers from unsaved SourceSnapshot, got: {:#?}",
        report.events
    );
}
