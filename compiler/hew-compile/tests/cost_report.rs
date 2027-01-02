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
    var n = 7;
    let m = n;
    n = n + 1;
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
        report.events.iter().any(|e| !e.generated
            && e.action_kind == CostAction::Retain
            && e.subject.as_deref() == Some("v")),
        "expected retain for Vec<string> copy (not element_copy): {:#?}",
        report.events
    );
    assert!(
        !report.events.iter().any(|e| !e.generated
            && e.action_kind == CostAction::ElementCopy
            && e.subject.as_deref() == Some("v")),
        "Vec<string> copy must not be mislabelled as element_copy: {:#?}",
        report.events
    );
    assert!(
        report.events.iter().any(|e| !e.generated
            && e.action_kind == CostAction::ConditionalDetach
            && e.subject.as_deref() == Some("v2")),
        "expected conditional detach for shared Vec.push: {:#?}",
        report.events
    );
    assert!(
        report
            .events
            .iter()
            .any(|e| !e.generated && e.action_kind == CostAction::BitCopy),
        "expected bit copy for scalar read: {:#?}",
        report.events
    );
    assert!(
        report.events.iter().all(|e| e
            .subject
            .as_deref()
            .is_none_or(|s| !s.starts_with("__hew_"))),
        "internal __hew_* binding names must never leak into subjects: {:#?}",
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

#[test]
#[expect(
    clippy::too_many_lines,
    reason = "verifies every copy and close variant plus leak-free attribution on one fixture"
)]
fn cost_report_covers_all_copy_and_close_variants_without_internal_leaks() {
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

type Pt {
    x: i64;
    tag: string;
}

impl Clone for Pt {
    fn clone(self) -> Pt {
        Pt { x: self.x + 1, tag: self.tag }
    }
}

gen fn count(n: i64) -> i64 {
    var i = 0;
    while i < n {
        yield i;
        i = i + 1;
    }
}

actor A {
    receive fn f(n: i64) -> i64 { n }
}

actor C {
    let a: A;
    let b: A;
    let c: A;
    receive fn pick(n: i64) -> i64 {
        let w = select {
            r from a.f(1) => match r { .Ok(v) => v, .Err(_) => -1, }
            r from b.f(2) => match r { .Ok(v) => v, .Err(_) => -2, }
            r from c.f(3) => match r { .Ok(v) => v, .Err(_) => -3, }
        };
        w + n
    }
}

fn main() {
    var m: HashMap<string, string> = HashMap.new();
    m.insert(\"a\", \"b\");
    let m2 = m.clone();
    let ks = m.keys();
    let v: Vec<string> = [\"x\", \"y\"];
    let v2 = v.clone();
    let sl = v[0..1];
    let arr: [string; 2] = [\"p\", \"q\"];
    let arr2 = arr;
    let nums: [i64; 3] = [1, 2, 3];
    let nums2 = nums;
    println([arr[0]].len());
    println(arr2[1]);
    println([m[\"a\"]].len());
    let s1 = \"x\";
    let s2 = s1 + \"y\";
    let b1: bytes = b\"ab\";
    let b2 = b1 + b\"cd\";
    let l = Lease { id: 3 };
    l.close();
    let p = Pt { x: 1, tag: \"t\" };
    let q = p.clone();
    let r = p;
    for k in 0..3 {
        println(k);
    }
    for x in count(2) {
        println(x);
    }
    let c = spawn C { a: spawn A, b: spawn A, c: spawn A };
    let _ = c.pick(1);
    println(m2.len() + ks.len() + v2.len() + sl.len() + nums[0] + nums2[0] + s2.len() + b2.len() + q.x + r.x + p.x);
}
";
    let report = compile_cost_report(source, "all_variants.hew");
    let authored: Vec<_> = report.events.iter().filter(|e| !e.generated).collect();

    // 1. No internal compiler names in subjects or types.
    for event in &report.events {
        assert!(
            event
                .subject
                .as_deref()
                .is_none_or(|s| !s.starts_with("__hew_")),
            "internal binding name leaked into subject: {event:#?}"
        );
        assert!(
            event
                .ty
                .as_deref()
                .is_none_or(|ty| !ty.contains("__ActorCall")),
            "internal __ActorCall type leaked: {event:#?}"
        );
    }

    // 2. Collection and array clones are Retain (never ElementCopy/BitCopy).
    for (subject, ty) in [
        ("m", "HashMap<string, string>"),
        ("v", "Vec<string>"),
        ("arr", "[string; 2]"),
        ("nums", "[i64; 3]"),
    ] {
        assert!(
            authored.iter().any(|e| {
                e.action_kind == CostAction::Retain
                    && e.subject.as_deref() == Some(subject)
                    && e.ty.as_deref() == Some(ty)
            }),
            "expected Retain for {subject}: {ty}, got: {authored:#?}"
        );
    }

    // 3. Real ElementCopy (slice & map keys), DeepCopy (bytes concat),
    //    element-read Retain (arr[0], m["a"]), and string append detach.
    assert!(
        authored
            .iter()
            .any(|e| e.action_kind == CostAction::ElementCopy && e.subject.as_deref() == Some("v")),
        "expected ElementCopy for v[0..1]: {authored:#?}"
    );
    assert!(
        authored
            .iter()
            .any(|e| e.action_kind == CostAction::ElementCopy && e.subject.as_deref() == Some("m")),
        "expected ElementCopy for m.keys(): {authored:#?}"
    );
    assert!(
        authored
            .iter()
            .any(|e| e.action_kind == CostAction::DeepCopy && e.subject.as_deref() == Some("b1")),
        "expected DeepCopy for bytes concat: {authored:#?}"
    );
    assert!(
        authored.iter().any(|e| {
            e.action_kind == CostAction::Retain
                && e.subject.as_deref() == Some("arr")
                && e.detail.contains("element read")
        }),
        "expected element-read Retain for arr[0]: {authored:#?}"
    );
    assert!(
        authored.iter().any(|e| {
            e.action_kind == CostAction::Retain
                && e.subject.as_deref() == Some("m")
                && e.detail.contains("map read")
        }),
        "expected map-read Retain for m[\"a\"]: {authored:#?}"
    );
    assert!(
        authored.iter().any(|e| {
            e.action_kind == CostAction::ConditionalDetach
                && e.subject.as_deref() == Some("s1")
                && e.ty.as_deref() == Some("string")
        }),
        "expected ConditionalDetach for string +: {authored:#?}"
    );

    // 4. Both explicit p.clone() and implicit `let r = p` emit UserClone.
    let explicit_line = source
        .lines()
        .position(|l| l.contains("let q = p.clone();"))
        .unwrap()
        + 1;
    let implicit_line = source
        .lines()
        .position(|l| l.contains("let r = p;"))
        .unwrap()
        + 1;
    assert!(
        authored.iter().any(|e| {
            e.action_kind == CostAction::UserClone
                && e.subject.as_deref() == Some("p")
                && e.span
                    .as_ref()
                    .is_some_and(|s| s.start_line == explicit_line)
        }),
        "expected UserClone on explicit p.clone() at line {explicit_line}: {authored:#?}"
    );
    assert!(
        authored.iter().any(|e| {
            e.action_kind == CostAction::UserClone
                && e.subject.as_deref() == Some("p")
                && e.span
                    .as_ref()
                    .is_some_and(|s| s.start_line == implicit_line)
        }),
        "expected UserClone on implicit `let r = p` at line {implicit_line}: {authored:#?}"
    );

    // 5. Consistent field subjects (`self.id`, `q.x`, `r.x`, `p.x`) and no
    //    synthetic `for k in 0..3` bit-copy noise.
    assert!(
        authored.iter().any(|e| {
            e.action_kind == CostAction::BitCopy && e.subject.as_deref() == Some("self.id")
        }),
        "expected consistent field subject self.id: {authored:#?}"
    );
    let for_range_line = source
        .lines()
        .position(|l| l.contains("for k in 0..3"))
        .unwrap()
        + 1;
    assert!(
        !authored.iter().any(|e| {
            e.action_kind == CostAction::BitCopy
                && e.span
                    .as_ref()
                    .is_some_and(|s| s.start_line == for_range_line)
        }),
        "for k in 0..3 must not emit synthetic range bit-copy noise: {authored:#?}"
    );

    // 6. Explicit close, abandon close, and authored exceptional close.
    assert!(
        authored.iter().any(|e| {
            e.action_kind == CostAction::ExplicitClose && e.subject.as_deref() == Some("l")
        }),
        "expected ExplicitClose for l.close(): {authored:#?}"
    );
    assert!(
        authored.iter().any(|e| {
            e.action_kind == CostAction::AbandonClose
                && e.ty.as_deref() == Some("Generator<i64, ()>")
        }),
        "expected AbandonClose for generator: {authored:#?}"
    );

    // 7. Select arm closes: exactly ONE conditional TemporaryClose and ONE
    //    authored conditional ExceptionalClose per arm, attributed to its arm,
    //    with clean `ActorCall` type and `<recv>.<method>` subject.
    for (pattern, expected_subject) in [
        ("r from a.f(1)", "a.f"),
        ("r from b.f(2)", "b.f"),
        ("r from c.f(3)", "c.f"),
    ] {
        let arm_line = source.lines().position(|l| l.contains(pattern)).unwrap() + 1;
        let arm_temps: Vec<_> = authored
            .iter()
            .filter(|e| {
                e.action_kind == CostAction::TemporaryClose
                    && e.ty.as_deref() == Some("ActorCall")
                    && e.span.as_ref().is_some_and(|s| s.start_line == arm_line)
            })
            .collect();
        assert_eq!(
            arm_temps.len(),
            1,
            "expected exactly 1 TemporaryClose on select arm {pattern} (line {arm_line}): {authored:#?}"
        );
        assert!(arm_temps[0].conditional);
        assert_eq!(arm_temps[0].subject.as_deref(), Some(expected_subject));

        let arm_excepts: Vec<_> = authored
            .iter()
            .filter(|e| {
                e.action_kind == CostAction::ExceptionalClose
                    && e.ty.as_deref() == Some("ActorCall")
                    && e.span.as_ref().is_some_and(|s| s.start_line == arm_line)
            })
            .collect();
        assert_eq!(
            arm_excepts.len(),
            1,
            "expected 1 authored ExceptionalClose on select arm {pattern} (line {arm_line}): {authored:#?}"
        );
        assert!(arm_excepts[0].conditional);
        assert_eq!(arm_excepts[0].subject.as_deref(), Some(expected_subject));
    }
}
