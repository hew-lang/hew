use super::*;
use crate::{
    CallableCallMode, ClosureCaptureAccess, ClosureCaptureAcquisition, ClosureCaptureConsumption,
};

fn capture(output: &TypeCheckOutput, name: &str) -> ClosureCaptureFact {
    output
        .closure_capture_facts
        .values()
        .flatten()
        .find(|fact| fact.name == name)
        .expect("capture fact")
        .clone()
}

#[test]
fn private_counter_accepts_immutable_source_and_requires_mutable_callee() {
    let output = check_source(
        "fn main() { let count: i64 = 0; var next = || { count = count + 1; count }; next(); next(); }",
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    let fact = capture(&output, "count");
    assert_eq!(fact.acquisition, ClosureCaptureAcquisition::Snapshot);
    assert_eq!(fact.access, ClosureCaptureAccess::Var);
    assert_eq!(fact.consumption, ClosureCaptureConsumption::Retained);
    assert!(output
        .expr_types
        .values()
        .any(|ty| matches!(ty, Ty::Closure { capabilities, .. }
        if capabilities.call == CallableCallMode::Var && capabilities.clone)));
    let output = check_source(
        "fn main() { let count: i64 = 0; let next = || { count = count + 1; count }; next(); }",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::MutabilityError),
        "{:?}",
        output.errors
    );
}

#[test]
fn private_capture_writes_are_inferred_for_values_and_actors() {
    for source in [
        "fn main() { let n: i64 = 0; var f = || { n = n + 1; }; f(); }",
        "fn main() { let xs: Vec<i32> = Vec.new(); var f = || xs.push(1); f(); }",
        "fn main() { let hits: i64 = 0; let count = actor || -> i64 { hits += 1; hits }; let _ = count(); stop(count); stopped(count); }",
    ] {
        let output = check_source(source);
        assert!(output.errors.is_empty(), "{source}: {:?}", output.errors);
        assert!(output.closure_capture_facts.values().flatten().any(|capture| capture.access == ClosureCaptureAccess::Var));
    }
}

#[test]
fn lambda_actor_body_publishes_its_capture_access() {
    let output = check_source(
        "fn main() { let hits: i64 = 0; let count = actor || -> i64 { hits += 1; hits }; let _ = count(); stop(count); stopped(count); }",
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    assert_eq!(capture(&output, "hits").access, ClosureCaptureAccess::Var);
    let output = check_source(
        "fn main() { let hits: i64 = 0; let count = actor || -> i64 { hits + 1 }; let _ = count(); stop(count); stopped(count); }",
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    assert_eq!(capture(&output, "hits").access, ClosureCaptureAccess::Read);
}

#[test]
fn inferred_captures_respect_body_shadowing() {
    let output = check_source(
        "fn main() { let count: i64 = 0; let f = || { var count: i64 = 2; count = 3; count }; }",
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    assert!(output.closure_capture_facts.values().all(Vec::is_empty));
}

#[test]
fn move_snapshot_acquisition_does_not_require_call_once() {
    let output = check_source("fn main() { let text = \"hew\"; let f = move || text; f(); f(); }");
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    let fact = capture(&output, "text");
    assert_eq!(fact.acquisition, ClosureCaptureAcquisition::Move);
    assert_eq!(fact.consumption, ClosureCaptureConsumption::Retained);
    assert!(output
        .expr_types
        .values()
        .any(|ty| matches!(ty, Ty::Closure { capabilities, .. }
        if capabilities.call == CallableCallMode::Read && capabilities.clone)));
}

#[test]
fn nested_closure_acquisition_is_a_capture_of_the_enclosing_closure() {
    let output = check_source(
        "fn main() { let text = \"hew\"; let outer = || { let inner = || text; inner }; }",
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    let facts: Vec<_> = output
        .closure_capture_facts
        .values()
        .flatten()
        .filter(|fact| fact.name == "text")
        .collect();
    assert_eq!(facts.len(), 2);
    assert_eq!(facts[0].binding_id, facts[1].binding_id);
}

#[test]
fn once_invocation_requires_an_owned_parameter() {
    let output = check_source("fn invoke(f: fn[once]() -> i64) { f(); }");
    let error = output
        .errors
        .iter()
        .find(|error| error.message.contains("E_OWN_CONSUME_BORROWED"))
        .expect("borrowed once diagnostic");
    assert_eq!(error.kind, TypeErrorKind::OwnConsumeBorrowed);
    assert!(error
        .suggestions
        .iter()
        .any(|text| text.contains("consume f:")));
    let output = check_source("fn invoke(consume f: fn[once]() -> i64) { f(); }");
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    let output = check_source("fn invoke(consume f: fn[once]() -> i64) { f(); f(); }");
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::UseAfterMove),
        "{:?}",
        output.errors
    );
}

#[test]
fn ordinary_callable_arguments_remain_borrowed_without_clone() {
    for ty in ["fn() -> i64", "fn[once]() -> i64", "fn[clone]() -> i64"] {
        let output = check_source(&format!(
            "fn inspect(f: {ty}) {{}} fn forward(f: {ty}) {{ inspect(f); inspect(f); }}"
        ));
        assert!(output.errors.is_empty(), "{:?}", output.errors);
    }
}

#[test]
fn zero_argument_function_item_remains_a_callable_value() {
    let output =
        check_source("fn value() -> i64 { 7 } fn main() { let f = value; let n: i64 = f(); }");
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    assert!(output.expr_types.values().any(|ty| matches!(
        ty,
        Ty::Closure {
            capabilities,
            params,
            ret,
            identity: crate::ty::EffectBody::Declaration(id),
            ..
        } if capabilities.clone && params.is_empty() && **ret == Ty::I64 && output.defs.path(*id) == "value"
    )));
}

#[test]
fn generic_snapshots_check_the_bound_and_the_concrete_capture_class() {
    let store = "fn apply<T>(f: fn() -> T) -> T { f() }\n\
                 actor Store<T: Clone> { let value: T; fn get() -> T { value }\n\
                     receive fn snapshot() -> T { apply(|| get()) }\n\
                     receive fn nested() -> T { apply(|| apply(|| value)) } }\n\
                 fn main() { let store = spawn Store { value: \"owned\" }; }";
    let checked = check_source(store);
    assert!(checked.errors.is_empty(), "{:?}", checked.errors);
    let unbounded = check_source(&store.replace("Store<T: Clone>", "Store<T>"));
    assert!(
        unbounded.errors.iter().any(|error| matches!(
            error.kind,
            TypeErrorKind::ClosureExplicitMoveRequired { .. }
        )),
        "{:?}",
        unbounded.errors
    );
    // Rc supplies an explicit retain operation, but it stays affine.
    let affine = check_source(
        "fn capture<T: Clone>(consume value: T) { let f = || value; }\n\
         fn main() { capture(Rc.new(3)); }",
    );
    assert!(
        affine.errors.iter().any(|error| matches!(
            &error.kind,
            TypeErrorKind::ClosureExplicitMoveRequired { ty, .. } if ty == "Rc<i64>"
        )),
        "{:?}",
        affine.errors
    );
}

#[test]
fn resource_capture_requires_move_and_body_consumption_requires_once() {
    let declarations = "#[resource]\ntype Socket {\n    fd: i64;\n}\n\nimpl Socket {\n    fn close(consume self) {}\n    fn take(consume self) -> i64 {\n        self.fd\n    }\n}\n";
    let output = check_source(&format!(
        "{declarations} fn main() {{ let socket = Socket {{ fd: 7 }}; let f = || socket.fd; }}"
    ));
    assert!(
        output.errors.iter().any(|error| matches!(
            error.kind,
            TypeErrorKind::ClosureExplicitMoveRequired { .. }
        )),
        "{:?}",
        output.errors
    );
    let output = check_source(&format!(
        "{declarations} fn main() {{ let socket = Socket {{ fd: 7 }}; let f = move || socket.fd; f(); f(); }}"
    ));
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    assert!(output
        .expr_types
        .values()
        .any(|ty| matches!(ty, Ty::Closure { capabilities, .. }
        if capabilities.call == CallableCallMode::Read && !capabilities.clone)));
    let output = check_source(&format!(
        "{declarations} fn main() {{ let socket = Socket {{ fd: 7 }}; let f = move || socket.take(); f(); f(); }}"
    ));
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::UseAfterMove),
        "{:?}",
        output.errors
    );
    assert_eq!(
        capture(&output, "socket").consumption,
        ClosureCaptureConsumption::Consumed
    );
}

#[test]
fn consumption_in_a_diverging_arm_still_requires_once() {
    let output = check_source(
        "#[resource]\ntype Socket {\n    fd: i64;\n}\n\nimpl Socket {\n    fn close(consume self) {}\n}\n\nfn main() {\n    let socket = Socket { fd: 7 };\n    let f = move |finish: bool| {\n        if finish {\n            socket.close();\n            return;\n        }\n    };\n}\n",
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    assert_eq!(
        capture(&output, "socket").consumption,
        ClosureCaptureConsumption::Consumed
    );
    assert!(output
        .expr_types
        .values()
        .any(|ty| matches!(ty, Ty::Closure { capabilities, .. }
        if capabilities.call == CallableCallMode::Once && !capabilities.clone)));
}

#[test]
fn callable_coercions_only_weaken_guarantees() {
    let modes = [
        "",
        "[clone]",
        "[var]",
        "[var, clone]",
        "[once]",
        "[once, clone]",
    ];
    for (from, actual) in modes.iter().enumerate() {
        for (to, expected) in modes.iter().enumerate() {
            let source = format!(
                "fn accept(f: fn{expected}() -> i64) {{}} fn forward(f: fn{actual}() -> i64) {{ accept(f); }}"
            );
            let output = check_source(&source);
            let accepted = from / 2 <= to / 2 && (to % 2 == 0 || from % 2 == 1);
            assert_eq!(
                output.errors.is_empty(),
                accepted,
                "{source}: {:?}",
                output.errors
            );
        }
    }
}

#[test]
fn callable_parameter_and_result_signatures_remain_invariant() {
    for (expected, actual) in [
        (
            "fn(fn[var]() -> i64) -> i64",
            "fn(fn[once]() -> i64) -> i64",
        ),
        ("fn() -> fn() -> i64", "fn() -> fn[clone]() -> i64"),
        ("fn(i64) -> i64", "fn(i32) -> i64"),
        ("fn() -> i64", "fn[suspends]() -> i64"),
        ("fn(fn() -> i64) -> i64", "fn(fn[suspends]() -> i64) -> i64"),
    ] {
        let source =
            format!("fn accept(f: {expected}) {{}} fn forward(f: {actual}) {{ accept(f); }}");
        let output = check_source(&source);
        assert!(!output.errors.is_empty(), "accepted {source}");
    }
}

#[test]
fn explicit_erasure_controls_later_calls_and_clone() {
    let output = check_source("fn main() { let f: fn[once]() -> i64 = || 1; f(); f(); }");
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::UseAfterMove),
        "{:?}",
        output.errors
    );
    let output = check_source("fn main() { let f: fn() -> i64 = || 1; let duplicate = clone f; }");
    assert!(
        !output.errors.is_empty(),
        "plain fn must not regain Clone through its initializer"
    );
    let output = check_source(
        "fn main() { let f: fn[clone]() -> i64 = || 1; let duplicate = clone f; f(); duplicate(); }",
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
}

#[test]
fn lambda_arguments_cannot_hide_private_mutation() {
    let output = check_source(
        "fn accept(f: fn() -> i64) {} fn main() { let n: i64 = 0; accept(|| { n = n + 1; n }); }",
    );
    assert!(
        !output.errors.is_empty(),
        "a var closure cannot satisfy a read-only function parameter"
    );
}

#[test]
fn callable_joins_forget_guarantees_independently_of_arm_order() {
    for choice in [
        "if flag { a } else { b }",
        "if flag { b } else { a }",
        "match flag { true => a, false => b }",
        "match flag { true => b, false => a }",
    ] {
        let source = format!(
            "fn choose_callable(a: fn() -> i64, b: fn[once, clone]() -> i64, flag: bool) {{ let f = {choice}; f(); f(); }}"
        );
        let output = check_source(&source);
        assert!(
            output
                .errors
                .iter()
                .any(|error| error.kind == TypeErrorKind::UseAfterMove),
            "{source}: {:?}",
            output.errors
        );
        assert!(output
            .expr_types
            .values()
            .any(|ty| matches!(ty, Ty::Function { capabilities, .. }
            if capabilities.call == CallableCallMode::Once && !capabilities.clone)));
    }
}

#[test]
fn callable_qualifiers_survive_aggregate_erasure() {
    let output = check_source(
        "fn main() { let pair: (fn[once]() -> i64, i64) = (|| 1, 0); (pair.0)(); (pair.0)(); }",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::UseAfterMove),
        "{:?}",
        output.errors
    );
    for (expected, actual, accepted) in [
        (
            "Option<fn[once]() -> i64>",
            "Option<fn[clone]() -> i64>",
            true,
        ),
        ("Option<fn[clone]() -> i64>", "Option<fn() -> i64>", false),
        (
            "Result<fn[once]() -> i64, string>",
            "Result<fn[clone]() -> i64, string>",
            true,
        ),
    ] {
        let source = format!(
            "fn accept(value: {expected}) {{}} fn forward(value: {actual}) {{ accept(value); }}"
        );
        let output = check_source(&source);
        assert_eq!(
            output.errors.is_empty(),
            accepted,
            "{source}: {:?}",
            output.errors
        );
    }
}

#[test]
fn once_callable_fields_allow_independent_owned_use() {
    for qualifier in ["once", "once, clone"] {
        let declarations = format!(
            "type Callbacks {{ first: fn[{qualifier}]() -> i64; second: fn[{qualifier}]() -> i64; }}"
        );
        for invocation in ["pair.first()", "(pair.first)()"] {
            let output = check_source(&format!(
                "{declarations} fn invoke(consume pair: Callbacks) {{ {invocation}; }}"
            ));
            assert!(output.errors.is_empty(), "{:?}", output.errors);
        }
        let output = check_source(&format!(
            "{declarations} fn invoke(consume pair: Callbacks) {{ let Callbacks {{ first, second }} = pair; first(); second(); }}"
        ));
        assert!(output.errors.is_empty(), "{:?}", output.errors);
    }
    let output = check_source(
        "type Counter {\n    next: fn[var]() -> i64;\n}\n\nfn invoke(counter: Counter) {\n    counter.next();\n}\n",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::MutabilityError),
        "{:?}",
        output.errors
    );
}

const PARTIAL_JOB: &str = "type Job {\n    done: fn[once]() -> i64;\n    label: string;\n}\n\nfn new_job() -> Job {\n    Job { done: || 7, label: \"ready\" }\n}\n\nfn inspect(job: Job) {\n    println(job.label);\n}\n";

#[test]
fn receive_parameters_own_their_affine_pattern_fields() {
    let declarations = "#[resource]\ntype Ticket {\n    id: i64;\n}\n\nimpl Ticket {\n    fn close(consume self) {}\n}\n";
    let handler = check_source(&format!(
        "{declarations}
         actor Receiver {{
             receive fn take(pair: (Ticket, string)) {{
                 let (ticket, label) = pair;
                 ticket.close(); println(label);
             }}
         }}"
    ));
    assert!(handler.errors.is_empty(), "{:?}", handler.errors);

    let ordinary = check_source(&format!(
        "{declarations}
         fn take(pair: (Ticket, string)) {{
             let (ticket, label) = pair;
             ticket.close(); println(label);
         }}"
    ));
    assert!(
        ordinary
            .errors
            .iter()
            .any(|error| { error.kind == TypeErrorKind::OwnConsumeBorrowed }),
        "ordinary function parameters still borrow: {:?}",
        ordinary.errors
    );
}

#[test]
fn affine_pattern_fields_preserve_siblings_and_reject_reuse() {
    let declarations = r"#[resource]
type Ticket {
    id: i64;
}

impl Ticket {
    fn close(consume self) {}
}

type Booking {
    ticket: Ticket;
    label: string;
}

fn inspect(booking: Booking) {}
";
    for pattern in [
        "let Booking { ticket: t, label: _ } = booking;",
        "let Booking { ticket: t, .. } = booking;",
        "let t = match booking { Booking { ticket: t, .. } => t };",
    ] {
        for (use_after, rejected) in [
            ("println(booking.label);", false),
            ("println(booking.ticket.id);", true),
            ("inspect(booking);", true),
        ] {
            let output = check_source(&format!(
                "{declarations} fn main() {{
                    let booking = Booking {{ ticket: Ticket {{ id: 7 }}, label: \"seat\" }};
                    {pattern} t.close(); {use_after}
                }}"
            ));
            if rejected {
                assert!(
                    output
                        .errors
                        .iter()
                        .any(|error| error.kind == TypeErrorKind::UseAfterMove),
                    "{pattern} {use_after}: {:?}",
                    output.errors
                );
            } else {
                assert!(output.errors.is_empty(), "{pattern}: {:?}", output.errors);
            }
        }
    }
}

#[test]
fn declined_affine_pattern_guard_keeps_the_field_for_the_next_arm() {
    for matched in [
        "let label = match booking { Booking { ticket: t, .. } if false => { t.close(); \"taken\" } Booking { ticket: _, .. } => { println(booking.ticket.id); \"kept\" } }; println(label);",
        "match booking { Booking { ticket: t, .. } if false => { t.close(); } Booking { ticket: _, .. } => { println(booking.ticket.id); } }",
    ] {
        let output = check_source(&format!(
            "#[resource] type Ticket {{ id: i64; }}
             impl Ticket {{ fn close(consume self) {{}} }}
             type Booking {{ ticket: Ticket; label: string; }}
             fn main() {{ let booking = Booking {{ ticket: Ticket {{ id: 7 }}, label: \"seat\" }}; {matched} }}"
        ));
        assert!(output.errors.is_empty(), "{matched}: {:?}", output.errors);
    }
}

#[test]
fn affine_pattern_selection_preserves_guard_reinitialization() {
    let output = check_source(
        "#[resource]\ntype Ticket {\n    id: i64;\n}\n\nimpl Ticket {\n    fn close(consume self) {}\n}\n\ntype Booking {\n    ticket: Ticket;\n    label: string;\n}\n\nfn take(consume ticket: Ticket) {}\n\nfn main() {\n    var other = Ticket { id: 1 };\n    take(other);\n    let booking = Booking { ticket: Ticket { id: 7 }, label: \"seat\" };\n    match booking {\n        Booking { ticket: t, .. } if {\n            other = Ticket { id: 2 };\n            true\n        } => {\n            t.close();\n            println(other.id);\n        }\n        _ => {}\n    }\n}\n",
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
}

#[test]
fn affine_tuple_patterns_track_only_named_fields() {
    for pattern in [
        "let (t, _) = pair; t.close(); println(pair.1);",
        "let t = match pair { (t, _) => t }; t.close(); println(pair.1);",
        "let (_, label) = pair; pair.0.close(); println(label);",
    ] {
        let output = check_source(&format!(
            "#[resource] type Ticket {{ id: i64; }}
             impl Ticket {{ fn close(consume self) {{}} }}
             fn main() {{ let pair = (Ticket {{ id: 7 }}, \"seat\"); {pattern} }}"
        ));
        assert!(output.errors.is_empty(), "{pattern}: {:?}", output.errors);
    }
}

#[test]
fn affine_tuple_pattern_refuses_a_second_field_read() {
    let output = check_source(
        "#[resource]\ntype Ticket {\n    id: i64;\n}\n\nimpl Ticket {\n    fn close(consume self) {}\n}\n\nfn main() {\n    let pair = (Ticket { id: 7 }, \"seat\");\n    let (t, _) = pair;\n    t.close();\n    pair.0.close();\n}\n",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::UseAfterMove),
        "{:?}",
        output.errors
    );
}

#[test]
fn partial_move_complete_job_keeps_siblings_usable() {
    let output = check_source(&format!(
        "{PARTIAL_JOB}
        fn complete_job(consume job: Job) -> i64 {{
            let result = job.done(); println(job.label); result
        }}
        fn main() {{ println(complete_job(new_job())); }}"
    ));
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    let output = check_source(
        "type Pair {\n    left: fn[once]() -> i64;\n    right: fn[once]() -> i64;\n}\n\nfn complete(consume pair: Pair) -> i64 {\n    pair.left() + pair.right()\n}\n\nfn main() {\n    println(complete(Pair { left: || 1, right: || 2 }));\n}\n",
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
}

#[test]
fn partial_move_nested_records_and_tuples_preserve_siblings() {
    let output = check_source(&format!(
        "{PARTIAL_JOB}
        type Batch {{ pair: (Job, fn[once]() -> i64); label: string; }}
        fn complete(consume batch: Batch) {{
            batch.pair.0.done(); println(batch.pair.0.label);
            batch.pair.1(); println(batch.label);
        }}
        fn main() {{ complete(Batch {{ pair: (new_job(), || 9), label: \"batch\" }}); }}"
    ));
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    for body in [
        "let inner = batch.job; batch.job.done();",
        "complete_job(batch.job); batch.job.done();",
    ] {
        let output = check_source(&format!(
            "{PARTIAL_JOB}
            type Batch {{ job: Job; label: string; }}
            fn complete_job(consume job: Job) {{ job.done(); }}
            fn complete(consume batch: Batch) {{ {body} }}"
        ));
        assert!(
            output
                .errors
                .iter()
                .any(|error| error.kind == TypeErrorKind::UseAfterMove),
            "{body}: {:?}",
            output.errors
        );
    }
}

#[test]
fn partial_move_whole_and_selected_use_require_reinitialization() {
    for body in [
        "job.done(); job.done();",
        "job.done(); inspect(job);",
        "if flag { job.done(); } inspect(job);",
        "if flag { job.done(); } job.done();",
        "job.done(); if flag { job.done = || 8; } inspect(job);",
        "job.done(); for i in 0..n { job.done = || 8; } inspect(job);",
        "for i in 0..n { if flag { job.done(); break; } job.done = || 8; } inspect(job);",
    ] {
        let output = check_source(&format!(
            "{PARTIAL_JOB}
            fn complete(consume var job: Job, flag: bool, n: i64) {{ {body} }}"
        ));
        assert!(
            output
                .errors
                .iter()
                .any(|error| error.kind == TypeErrorKind::UseAfterMove),
            "{body}: {:?}",
            output.errors
        );
    }
}

#[test]
fn partial_move_reinitialization_restores_whole_use() {
    for body in [
        "job.done(); job.done = || 8; inspect(job); job.done();",
        "job.done(); job = new_job(); inspect(job); job.done();",
        "job.done(); if flag { job.done = || 8; } else { job.done = || 9; } inspect(job);",
        "for i in 0..n { job.done(); println(job.label); job.done = || 8; } inspect(job);",
        "for i in 0..n { if flag { job.done(); job.done = || 8; continue; } job.done(); job.done = || 9; } inspect(job);",
    ] {
        let output = check_source(&format!(
            "{PARTIAL_JOB}
            fn complete(consume var job: Job, flag: bool, n: i64) {{ {body} }}"
        ));
        assert!(output.errors.is_empty(), "{body}: {:?}", output.errors);
    }
}

#[test]
fn partial_move_borrowed_parameters_and_capture_acquisitions_are_rejected() {
    for body in [
        "job.done();",
        "let done = job.done; done();",
        "let complete = || job.done(); complete();",
        "let complete = move || job.done(); complete();",
    ] {
        let output = check_source(&format!("{PARTIAL_JOB} fn complete(job: Job) {{ {body} }}"));
        assert!(
            output.errors.iter().any(|error| matches!(
                error.kind,
                TypeErrorKind::OwnConsumeBorrowed
                    | TypeErrorKind::ClosureExplicitMoveRequired { .. }
            )),
            "{body}: {:?}",
            output.errors
        );
    }
    let output = check_source(&format!("{PARTIAL_JOB}
        fn complete(consume job: Job) {{ let finish = move || {{ job.done(); println(job.label); }}; finish(); }}"));
    assert!(output.errors.is_empty(), "{:?}", output.errors);
}

/// A moved record field is gone from that place and from nowhere else.
///
/// The refused reads name the moved place so the programmer sees which field
/// left, and the sibling read is the negative control: partial ownership is a
/// fact about a place, so `booking.label` is still the record's to hand out.
#[test]
fn reading_a_moved_record_field_is_refused_and_its_sibling_stays_readable() {
    const BOOKING: &str = r#"#[resource]
type Ticket {
    id: i64;
}

impl Ticket {
    fn close(consume self) {}
}

type Booking {
    ticket: Ticket;
    label: string;
}

fn redeem(consume ticket: Ticket) -> i64 {
    ticket.id
}

fn book() -> Booking {
    Booking { ticket: Ticket { id: 7 }, label: "seat-1" }
}
"#;
    for (reuse, expected) in [
        (
            "let again = redeem(booking.ticket);",
            "use of moved place `booking.ticket`",
        ),
        (
            "let whole = booking;",
            "use of `booking` after its field `booking.ticket` was moved out",
        ),
    ] {
        let output = check_source(&format!(
            "{BOOKING} fn main() {{ let booking = book(); \
             let first = redeem(booking.ticket); {reuse} }}"
        ));
        let messages: Vec<&str> = output
            .errors
            .iter()
            .filter(|error| error.kind == TypeErrorKind::UseAfterMove)
            .map(|error| error.message.as_str())
            .collect();
        assert_eq!(messages, vec![expected], "{reuse}: {:?}", output.errors);
    }

    let output = check_source(&format!(
        "{BOOKING} fn main() {{ let booking = book(); \
         let first = redeem(booking.ticket); println(booking.label); }}"
    ));
    assert!(output.errors.is_empty(), "{:?}", output.errors);
}

#[test]
fn partial_move_custom_cleanup_ancestors_must_remain_whole() {
    for prefix in ["#[resource]", "#[linear]"] {
        let declarations = format!(
            "{prefix} type Bundle {{ done: fn[once]() -> i64; }}
            impl Bundle {{ fn close(consume self) {{ }} }}
            type Outer {{ inner: (Bundle, string); }}"
        );
        for body in [
            "outer.inner.0.done();",
            "let done = outer.inner.0.done; done();",
        ] {
            let output = check_source(&format!(
                "{declarations}
                fn complete(consume outer: Outer) {{ {body} }}"
            ));
            assert!(
                output
                    .errors
                    .iter()
                    .any(|error| error.kind == TypeErrorKind::OwnPartialConsume),
                "{prefix} {body}: {:?}",
                output.errors
            );
        }
        let output = check_source(&format!("{declarations}
            fn complete(consume outer: Outer) {{ let inner = outer.inner.0; inner.close(); println(outer.inner.1); }}"));
        assert!(output.errors.is_empty(), "{prefix}: {:?}", output.errors);
        let output = check_source(&format!("{declarations}
            fn complete(consume outer: Outer) {{ let inner = outer.inner.0; let again = outer.inner.0; }}"));
        assert!(
            output
                .errors
                .iter()
                .any(|error| error.kind == TypeErrorKind::UseAfterMove),
            "{prefix}: {:?}",
            output.errors
        );
    }
}

#[test]
fn resource_close_may_dispose_its_owned_field_only() {
    let output = check_source(
        r#"#[opaque]
type Raw {
}

#[resource]
type Handle {
    raw: Raw;
    label: string;
}

impl Handle {
    fn close(consume self) {
        unsafe {
            free_raw(self.raw)
        };
        println(self.label);
    }
    fn detach(consume self) {
        unsafe {
            free_raw(self.raw)
        };
    }
}

#[resource]
type Outer {
    inner: Handle;
}

impl Outer {
    fn close(consume self) {
        unsafe {
            free_raw(self.inner.raw)
        };
    }
}

extern "C" {
    fn free_raw(consume raw: Raw);
}
"#,
    );
    assert_eq!(
        output
            .errors
            .iter()
            .filter(|error| error.kind == TypeErrorKind::OwnPartialConsume)
            .count(),
        2,
        "non-close moves and bypassing a nested resource's cleanup must be rejected: {:?}",
        output.errors
    );
}

#[test]
fn callable_erasure_cannot_discard_linear_capture_obligations() {
    let output = check_source(
        "#[linear]\ntype Ticket {\n    value: i64;\n}\n\nimpl Ticket {\n    fn finish(consume self) -> i64 {\n        self.value\n    }\n}\n\nfn erase(ticket: Ticket) -> fn[once]() -> i64 {\n    move || ticket.finish()\n}\n",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.message.contains("linear ownership obligation")),
        "{:?}",
        output.errors
    );
}

#[test]
fn transferring_a_captured_owner_requires_once() {
    let declarations = "#[resource]\ntype Socket {\n    fd: i64;\n}\n\nimpl Socket {\n    fn close(consume self) {}\n}\n\ntype Holder {\n    socket: Socket;\n}\n\nenum Envelope {\n    Owned(Socket);\n}\n";
    for body in [
        "{ Holder { socket: socket } }",
        "Envelope.Owned(socket)",
        "socket",
        "{ socket }",
        "{ return socket; }",
        "{ let owned = socket; owned }",
        "if flag { socket } else { socket }",
        "match flag { true => socket, false => socket }",
        "(socket, 7)",
    ] {
        let source = format!(
            "{declarations} fn main() {{ let socket = Socket {{ fd: 7 }}; let f = move |flag: bool| {body}; let owned = f(true); }}"
        );
        let output = check_source(&source);
        assert!(output.errors.is_empty(), "{body}: {:?}", output.errors);
        assert_eq!(
            capture(&output, "socket").consumption,
            ClosureCaptureConsumption::Consumed,
            "{body}"
        );
        assert!(output.expr_types.values().any(|ty| matches!(ty, Ty::Closure { capabilities, .. } if capabilities.call == CallableCallMode::Once && !capabilities.clone)), "{body}");
    }
}

#[test]
fn moving_an_erased_callable_prevents_reuse() {
    let output = check_source("fn invoke(consume f: fn() -> i64) { let other = f; f(); }");
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::UseAfterMove),
        "{:?}",
        output.errors
    );
    let output = check_source("fn invoke(f: fn[clone]() -> i64) { let other = f; f(); other(); }");
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    let output = check_source(
        "fn wrap(consume f: fn() -> i64) { let outer = move || f; outer(); outer(); }",
    );
    assert_eq!(
        capture(&output, "f").consumption,
        ClosureCaptureConsumption::Consumed
    );
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::UseAfterMove),
        "{:?}",
        output.errors
    );
}

#[test]
fn mutable_binding_erasure_preserves_the_initializer_capabilities() {
    let source = "fn main() { let n: i64 = 7; var f: fn[once]() -> i64 = || n; f(); }";
    let output = check_source(source);
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    let literal = source.find("|| n").unwrap();
    assert!(output.expr_types.iter().any(|(span, ty)| span.start == literal && matches!(ty, Ty::Closure { capabilities, .. } if capabilities.call == CallableCallMode::Read && capabilities.clone)));
}

#[test]
fn inferred_lambda_returns_join_callable_guarantees() {
    for returns in [
        "if flag { return a; } return b;",
        "if flag { return b; } return a;",
        "if flag { return a; } b",
        "if flag { return b; } a",
    ] {
        let source = format!(
            "fn choose(consume a: fn[clone]() -> i64, consume b: fn[once, clone]() -> i64) {{ let f = move |flag: bool| {{ {returns} }}; let result = f(true); result(); }}"
        );
        let output = check_source(&source);
        assert!(output.errors.is_empty(), "{returns}: {:?}", output.errors);
        assert!(output.expr_types.values().any(|ty| matches!(ty, Ty::Closure { ret, .. } if matches!(&**ret, Ty::Function { capabilities, .. } if capabilities.call == CallableCallMode::Once && capabilities.clone))), "{returns}");
    }
    let output = check_source("fn main() { let f = |flag: bool| { if flag { return; } 7 }; }");
    assert!(
        !output.errors.is_empty(),
        "unit and value returns must disagree"
    );
}

fn invariant_test_callable(params: Vec<Ty>, ret: Ty) -> Ty {
    Ty::Function {
        capabilities: crate::CallableCapabilities::default(),
        params: params
            .into_iter()
            .map(crate::CallableParameter::borrowed)
            .collect(),
        ret: Box::new(ret),
    }
}

#[test]
fn callable_join_rejects_nested_foreign_owner_without_binding_either_order() {
    for reverse in [false, true] {
        let mut checker = Checker::new(ModuleRegistry::new(vec![]));
        checker.local_type_defs.insert("Widget".to_string());
        checker.source_type_defs.insert("Widget".to_string());
        let speculative = TypeVar::fresh();
        let local = Ty::named_for_test("Carrier", vec![Ty::named_for_test("Widget", vec![])]);
        let foreign = Ty::named_for_test(
            "Carrier",
            vec![Ty::named_for_test("foreign.Widget", vec![])],
        );
        let left = invariant_test_callable(vec![Ty::Var(speculative), local], Ty::Bool);
        let right = invariant_test_callable(vec![Ty::I64, foreign], Ty::Bool);
        let (left, right) = if reverse {
            (&right, &left)
        } else {
            (&left, &right)
        };

        assert!(
            checker.join_callable_types(left, right).is_none(),
            "nested same-leaf nominals from distinct owners must not join"
        );
        assert_eq!(
            checker.subst.resolve(&Ty::Var(speculative)),
            Ty::Var(speculative),
            "a failed callable join must discard earlier parameter inference"
        );
    }
}

#[test]
fn capture_syntax_composes_with_conditional_result_and_option_types() {
    for body in [
        "if flag { .Ok(.Some(|| { count = count + 1; count })) } else { .Ok(.None) }",
        "match flag { true => .Ok(.Some(|| { count = count + 1; count })), false => .Ok(.None) }",
    ] {
        let source = format!(
            "fn choose(flag: bool) -> Result<Option<fn[var, clone]() -> i64>, string> {{ let count: i64 = 0; {body} }}"
        );
        let output = check_source(&source);
        assert!(output.errors.is_empty(), "{body}: {:?}", output.errors);
        assert_eq!(capture(&output, "count").access, ClosureCaptureAccess::Var);
        assert!(output.expr_types.values().any(|ty| matches!(ty, Ty::Closure { capabilities, .. } if capabilities.call == CallableCallMode::Var && capabilities.clone)));
    }
}

#[test]
fn contextual_builtin_composition_keeps_shape_and_payload_errors() {
    for source in [
        "fn make() -> Option<i64> { .None(7) }",
        "fn make() -> Result<i64, string> { .Ok }",
        "fn make() -> Result<i64, string> { .Ok(true) }",
        "fn make() -> Option<i64> { .Missing }",
    ] {
        let output = check_source(source);
        assert!(!output.errors.is_empty(), "accepted {source}");
    }
    let output = check_source(
        r#"enum Outcome {
    Some(string);
    None;
}

fn make() -> Outcome {
    .Some("hew")
}
"#,
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
}

#[test]
fn generic_function_values_instantiate_each_reference() {
    for source in [
        "fn id<T>(x: T) -> T { x } fn main() { let f: fn[clone](i64) -> i64 = id; let g: fn(string) -> string = id; f(4); g(\"hew\"); }",
        "fn id<T>(x: T) -> T { x } fn main() { let f = id<i64>; f(4); }",
        "fn id<T>(x: T) -> T { x } fn main() { let f = id; f(4); }",
    ] {
        let output = check_source(source);
        assert!(output.errors.is_empty(), "{source}: {:?}", output.errors);
        assert!(
            output
                .call_type_args
                .values()
                .any(|args| args == &[Ty::I64])
        );
        assert!(super::root_values(&output.direct_call_targets).any(|target|
            matches!(target, crate::CallTarget::User(declaration) if output.defs.path(*declaration) == "id")));
    }
}

#[test]
fn generic_function_values_enforce_explicit_arity_and_inferred_bounds() {
    for source in [
        "fn id<T>(x: T) -> T { x } fn main() { let f = id<i64, string>; }",
        "fn id(x: i64) -> i64 { x } fn main() { let f = id<i64>; }",
        "type Holder {\n    call: fn(i64) -> i64;\n}\n\nfn bad(holder: Holder) {\n    let f = holder.call<i64>;\n}\n",
        "fn id<T>(x: T) -> T { x } fn main() { let f = id<i64>; let g = f<string>; }",
        "trait Allowed { fn ok(self) -> bool; } fn id<T: Allowed>(x: T) -> T { x } fn main() { let f: fn(i64) -> i64 = id; }",
        "trait Allowed { fn ok(self) -> bool; } fn id<T: Allowed>(x: T) -> T { x } fn main() { let f = id<i64>; }",
    ] {
        let output = check_source(source);
        assert!(
            !output.errors.is_empty(),
            "accepted invalid function value: {source}"
        );
    }
}

#[test]
fn associated_function_values_enforce_bounds_on_the_selected_owner() {
    let source = "trait Stamp { fn stamp(self) -> i64; }
        type Parcel<T> { value: T; }
        impl<T: Stamp> Parcel<T> {
            fn make(value: T) -> Parcel<T> { Parcel { value: value } }
        }
        fn main() { let make = Parcel<i64>.make; make(8); }";
    let output = check_source(source);
    assert!(
        output.errors.iter().any(|error| {
            error.kind == TypeErrorKind::BoundsNotSatisfied
                && &source[error.span.clone()] == "Parcel<i64>.make"
        }),
        "{:?}",
        output.errors
    );
}

#[test]
fn consuming_function_values_preserve_parameter_ownership() {
    for source in [
        "fn invoke(consume f: fn[once]() -> i64) -> i64 { f() } fn main() { let erased = invoke; erased(|| 1); }",
        "fn take<T>(consume value: T) -> T { value } fn main() { let erased = take<i64>; erased(7); }",
        "fn take<T>(consume value: T) -> T { value } fn main() { let erased: fn[suspends](consume i64) -> i64 = take; erased(7); }",
        "fn take<T>(consume value: T) -> T { value } fn main() { let erased = take; erased(7); erased(8); }",
        "fn take<T>(consume value: T) -> T { value } fn main() { let erased: fn[suspends]<T>(consume T) -> T = |value| take(value); erased(7); erased(\"hew\"); }",
    ] {
        let output = check_source(source);
        assert!(output.errors.is_empty(), "{source}: {:?}", output.errors);
        assert!(output.expr_types.values().any(|ty| {
            ty.callable_signature().is_some_and(|(_, params, _)| params.iter().any(|parameter| parameter.ownership == crate::ParameterOwnership::Consume))
        }), "consuming mode must survive function-value typing: {source}");
    }
}

#[test]
fn callable_parameter_ownership_requires_an_exact_match() {
    for source in [
        "fn take(consume value: i64) -> i64 { value } fn main() { let f: fn(i64) -> i64 = take; }",
        "fn inspect(value: i64) -> i64 { value } fn main() { let f: fn(consume i64) -> i64 = inspect; }",
        "fn take<T>(consume value: T) -> T { value } fn main() { let f: fn(i64) -> i64 = take; }",
        "fn inspect<T>(value: T) -> T { value } fn main() { let f: fn(consume i64) -> i64 = inspect; }",
        "fn main() { let f: fn(i64) -> i64 = |consume value: i64| value; }",
        "fn apply(callback: fn(consume i64) -> i64) -> i64 { callback(1) } fn main() { let f: fn(fn(i64) -> i64) -> i64 = apply; }",
        "fn apply(callback: fn(i64) -> i64) -> i64 { callback(1) } fn main() { let f: fn(fn(consume i64) -> i64) -> i64 = apply; }",
    ] {
        let output = check_source(source);
        assert!(output.errors.iter().any(|error| matches!(&error.kind,
            TypeErrorKind::Mismatch { expected, actual }
                if expected.contains("consume") != actual.contains("consume")
        )), "expected ownership mode mismatch for {source}: {:?}", output.errors);
    }
}

#[test]
fn consuming_lambda_parameters_are_explicit_or_inherit_the_expected_mode() {
    for expression in ["|consume f: fn[once]() -> i64| f()", "|f| f()"] {
        let source = format!("fn main() {{ let invoke: fn(consume fn[once]() -> i64) -> i64 = {expression}; invoke(|| 7); }}");
        let output = check_source(&source);
        assert!(output.errors.is_empty(), "{source}: {:?}", output.errors);
        assert!(output.expr_types.values().any(|ty| matches!(ty, Ty::Closure { params, .. } if params.first().is_some_and(|parameter| parameter.ownership == crate::ParameterOwnership::Consume))));
    }
    let output = check_source("type Packet { value: string; } fn inspect(packet: Packet) -> i64 { packet.value.len() } fn main() { let inspect_owned = |consume packet: Packet| inspect(packet); inspect_owned(Packet { value: \"owned\" }); }");
    assert!(output.errors.is_empty(), "{:?}", output.errors);
}

#[test]
fn lambda_parameters_keep_the_ordinary_borrow_contract() {
    for source in [
        "fn main() { let invoke = |f: fn[once]() -> i64| f(); }",
        "fn main() { let invoke: fn(fn[once]() -> i64) -> i64 = |f| f(); }",
    ] {
        let output = check_source(source);
        let error = output
            .errors
            .iter()
            .find(|error| error.kind == TypeErrorKind::OwnConsumeBorrowed)
            .unwrap_or_else(|| panic!("{source}: {:?}", output.errors));
        assert!(error
            .suggestions
            .iter()
            .any(|suggestion| suggestion.contains("consume f")
                && suggestion.contains("consuming callable signature")));
    }
    let output =
        check_source("fn main() { let invoke = |f: fn() -> i64| { f(); f() }; invoke(|| 7); }");
    assert!(output.errors.is_empty(), "{:?}", output.errors);
}

#[test]
fn owning_calls_copy_cloneable_callables() {
    for source in [
        "fn take(consume f: fn[once, clone]() -> i64) { f(); } fn main() { let f: fn[once, clone]() -> i64 = || 7; take(f); f(); f(); }",
        "fn take(consume f: fn[once, clone]() -> i64) { f(); } fn main() { let f: fn[once, clone]() -> i64 = || 7; take(f: f); f(); }",
        "fn take(consume f: fn[clone]() -> i64) {} fn main() { let f: fn[clone]() -> i64 = || 7; take(f); f(); }",
        "fn take(consume f: fn[once, clone]() -> i64) { f(); } fn forward(f: fn[once, clone]() -> i64) { take(f); f(); }",
        "fn take(consume f: fn[once, clone]() -> i64) { f(); } fn forward(consume f: fn[once, clone]() -> i64) { take(f); f(); } fn main() { forward(|| 7); }",
        "fn main() { let invoke = move |f: fn[once, clone]() -> i64| { f(); f() }; invoke(|| 7); }",
    ] {
        let output = check_source(source);
        assert!(output.errors.is_empty(), "{source}: {:?}", output.errors);
    }
}

#[test]
fn borrowed_mutable_callable_requires_clone_only_when_invoked() {
    let output = check_source(
        "fn unused(var cb: fn[var]() -> i64) {} fn invoked(var cb: fn[var]() -> i64) { cb(); }",
    );
    let errors: Vec<_> = output
        .errors
        .iter()
        .filter(|error| error.kind == TypeErrorKind::OwnMutateBorrowed)
        .collect();
    assert_eq!(errors.len(), 1, "{:?}", output.errors);
    assert!(errors[0]
        .suggestions
        .iter()
        .any(|text| text.contains("consume") && text.contains("cb")));
    assert!(errors[0]
        .suggestions
        .iter()
        .any(|text| text.contains("fn[var, clone]")));
    for source in [
        "fn invoke(var cb: fn[var, clone]() -> i64) { cb(); cb(); }",
        "fn invoke(consume var cb: fn[var]() -> i64) { cb(); cb(); }",
    ] {
        let output = check_source(source);
        assert!(output.errors.is_empty(), "{source}: {:?}", output.errors);
    }
}

const FRESH_MUTABLE_CALLBACK: &str =
    "fn fresh_owned() -> fn[var]() -> i64 { let n = 0; || { n += 1; n } }";

#[test]
fn borrowed_mutable_callable_accepts_definite_replacement() {
    for body in [
        "cb = fresh_owned(); cb();",
        "if flag { cb = fresh_owned(); } else { cb = fresh_owned(); } cb();",
        "if flag { return; } else { cb = fresh_owned(); } cb();",
        "match flag { true => { cb = fresh_owned(); } false => { cb = fresh_owned(); } } cb();",
        "cb = fresh_owned(); if flag { cb(); } cb();",
    ] {
        let source = format!(
            "{FRESH_MUTABLE_CALLBACK} fn invoke(var cb: fn[var]() -> i64, flag: bool) {{ {body} }}"
        );
        let output = check_source(&source);
        assert!(output.errors.is_empty(), "{body}: {:?}", output.errors);
    }
}

#[test]
fn borrowed_mutable_callable_keeps_borrow_on_any_reaching_branch() {
    for body in [
        "if flag { cb = fresh_owned(); } cb();",
        "if flag { cb = fresh_owned(); } else {} cb();",
        "if flag {} else { cb = fresh_owned(); } cb();",
        "if flag { cb = fresh_owned(); } else { cb(); }",
        "match flag { true => { cb = fresh_owned(); } false => {} } cb();",
    ] {
        let source = format!(
            "{FRESH_MUTABLE_CALLBACK} fn invoke(var cb: fn[var]() -> i64, flag: bool) {{ {body} }}"
        );
        let output = check_source(&source);
        assert!(
            output
                .errors
                .iter()
                .any(|error| error.kind == TypeErrorKind::OwnMutateBorrowed),
            "{body}: {:?}",
            output.errors
        );
    }
}

#[test]
fn borrowed_mutable_callable_loop_replacement_cannot_hide_zero_iterations() {
    for body in [
        "while flag { cb = fresh_owned(); cb(); } cb();",
        "for i in 0..n { cb = fresh_owned(); cb(); } cb();",
    ] {
        let source = format!(
            "{FRESH_MUTABLE_CALLBACK} fn invoke(var cb: fn[var]() -> i64, flag: bool, n: i64) {{ {body} }}"
        );
        let output = check_source(&source);
        assert!(
            output
                .errors
                .iter()
                .any(|error| error.kind == TypeErrorKind::OwnMutateBorrowed),
            "{body}: {:?}",
            output.errors
        );
    }
}

#[test]
fn borrowed_mutable_callable_field_uses_the_selected_guarantee() {
    let output = check_source(
        "type Holder {\n    next: fn[var]() -> i64;\n    shared: Vec<i64>;\n}\n\nfn invoke(var holder: Holder) {\n    holder.next();\n}\n",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::OwnMutateBorrowed),
        "{:?}",
        output.errors
    );
    let output = check_source(
        "type Holder {\n    next: fn[var, clone]() -> i64;\n    shared: Vec<i64>;\n}\n\nfn invoke(var holder: Holder) {\n    holder.next();\n}\n",
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
}

#[test]
fn borrowed_mutable_callable_shadowing_does_not_replace_the_parameter() {
    let source = format!(
        "{FRESH_MUTABLE_CALLBACK} fn invoke(var cb: fn[var]() -> i64) {{ {{ var cb = fresh_owned(); cb(); }} cb(); }}"
    );
    let output = check_source(&source);
    assert_eq!(
        output
            .errors
            .iter()
            .filter(|error| error.kind == TypeErrorKind::OwnMutateBorrowed)
            .count(),
        1,
        "{:?}",
        output.errors
    );
}

#[test]
fn borrowed_mutable_callable_plain_aggregate_clone_control() {
    for source in [
        "type Holder {\n    next: fn[var, clone]() -> i64;\n    label: string;\n}\n\nfn invoke(var holder: Holder) {\n    if true {\n        holder.next();\n    }\n}\n",
        "fn invoke(var pair: (fn[var, clone]() -> i64, string)) { for i in 0..2 { pair.0(); } }",
        "fn invoke(var pair: (fn[var, clone]() -> i64, i64)) { for i in 0..2 { pair.0(); } }",
    ] {
        let output = check_source(source);
        assert!(output.errors.is_empty(), "{source}: {:?}", output.errors);
    }
}

#[test]
fn borrowed_once_callable_uses_the_same_replacement_provenance() {
    for body in [
        "cb = || 7; cb();",
        "if flag { cb = || 7; } else { cb = || 8; } cb();",
    ] {
        let source = format!("fn invoke(var cb: fn[once]() -> i64, flag: bool) {{ {body} }}");
        let output = check_source(&source);
        assert!(output.errors.is_empty(), "{body}: {:?}", output.errors);
    }
    let output = check_source(
        "fn invoke(var cb: fn[once]() -> i64, flag: bool) { if flag { cb = || 7; } cb(); }",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::OwnConsumeBorrowed),
        "{:?}",
        output.errors
    );
}

#[test]
fn cloneable_once_parameters_preserve_ordinary_value_reuse() {
    for source in [
        "fn invoke(var cb: fn[once, clone]() -> i64) -> i64 { cb() } fn main() { let cb: fn[once, clone]() -> i64 = || 7; invoke(cb); cb(); }",
        "fn take(consume cb: fn[once, clone]() -> i64) { cb(); } fn forward(var cb: fn[once, clone]() -> i64) { take(cb); cb(); }",
        "fn invoke(var cb: fn[once, clone]() -> i64) { cb(); cb(); }",
        "fn invoke(cb: fn[once, clone]() -> i64) { cb(); cb(); }",
    ] {
        let output = check_source(source);
        assert!(output.errors.is_empty(), "{source}: {:?}", output.errors);
    }
}

#[test]
fn reassigning_an_inferred_closure_binding_joins_the_two_closures() {
    // `var f = |v| ...; f = |v| ...` needs no annotation: the binding widens
    // to the callable shape both closures satisfy, the same join `if`/`else`
    // and array literals already perform.
    let output =
        check_source("fn main() { var f = |v: i64| v * 2; f = |v: i64| v * 3; let r = f(7); }");
    assert!(output.errors.is_empty(), "{:?}", output.errors);
}

#[test]
fn reassigning_a_closure_binding_still_rejects_a_different_shape() {
    let output = check_source("fn main() { var f = |v: i64| v * 2; f = |v: i64, w: i64| v + w; }");
    assert!(
        output
            .errors
            .iter()
            .any(|e| e.kind == TypeErrorKind::ClosureShapeMismatch),
        "a closure of a different shape must still be refused: {:?}",
        output.errors
    );
}

/// A collection loan is decided at check time (#3503): `get` over a value with
/// no copy operation lends the slot the map keeps, so every shape that takes
/// ownership of the loan is refused here rather than at the SIR verifier, and
/// every shape that only reads through it stays accepted.
#[test]
fn collection_loans_refuse_ownership_transfers_at_check() {
    let declarations = r"#[resource]
type Token {
    id: i64;
}

impl Token {
    fn close(consume self) {}
}

type Label {
    text: string;
}
";
    let refused = [
        // Returning the loan as an owned value, directly and through a binding.
        "fn lookup(values: HashMap<string, Token>) -> Option<Token> { values.get(\"live\") }",
        "fn lookup(values: HashMap<string, Token>) -> Option<Token> { let r = values.get(\"live\"); r }",
        // A pattern binder under the loan inherits it.
        "fn lookup(values: HashMap<string, Token>) -> Token { match values.get(\"live\") { .Some(t) => t, .None => Token { id: 0 } } }",
        "fn drain(values: HashMap<string, Token>) { if let .Some(t) = values.get(\"live\") { t.close(); } }",
        "fn drain(values: HashMap<string, Token>) { let r = values.get(\"live\"); match r { .Some(t) => t.close(), .None => {} } }",
        // A borrowed-element loop lends each element the same way.
        "fn drain(values: Vec<Token>) { for t in values { t.close(); } }",
    ];
    for shape in refused {
        let output = check_source(&format!("{declarations} {shape} fn main() {{}}"));
        assert!(
            output
                .errors
                .iter()
                .any(|error| error.kind == TypeErrorKind::OwnConsumeBorrowed),
            "{shape}: {:#?}",
            output.errors
        );
    }
    let accepted = [
        // Reads through the loan.
        "fn peek(values: HashMap<string, Token>) -> i64 { match values.get(\"live\") { .Some(t) => t.id, .None => 0 } }",
        "fn peek(values: HashMap<string, Token>) -> i64 { let r = values.get(\"live\"); if let .Some(t) = r { return t.id; } 0 }",
        "fn peek(values: Vec<Token>) -> i64 { var total = 0; for t in values { total += t.id; } total }",
        // A cloneable value is copied out, so returning it owns a copy.
        "fn lookup(values: HashMap<string, Label>) -> Option<Label> { values.get(\"live\") }",
        "fn lookup(values: HashMap<string, string>) -> Option<string> { values.get(\"live\") }",
        // The owning removal moves the value out.
        "fn take(consume values: HashMap<string, Token>) -> Option<Token> { var m = values; m.remove(\"live\") }",
    ];
    for shape in accepted {
        let output = check_source(&format!("{declarations} {shape} fn main() {{}}"));
        assert!(output.errors.is_empty(), "{shape}: {:#?}", output.errors);
    }
}

#[test]
fn inferred_identity_operands_stay_monomorphic_while_other_parameters_generalize() {
    let output = check_source(
        r#"
actor Worker { receive fn ping() {} }
fn main() {
    let worker = spawn Worker;
    let compare = |left, right| left is right;
    assert(compare(worker, worker));
    let tagged = |left, right, value| (left is right, value);
    let number: (bool, i64) = tagged(worker, worker, 42);
    let text: (bool, string) = tagged(worker, worker, "hello");
    stop(worker);
    stopped(worker);
}
"#,
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
}

#[test]
fn inferred_identity_refusals_name_the_concrete_value_type() {
    for (declaration, value, name) in [
        (
            "type Record { value: i64; }",
            "Record { value: 1 }",
            "Record",
        ),
        ("enum Choice { One; }", "Choice.One", "Choice"),
    ] {
        let output = check_source(&format!(
            "{declaration} fn main() {{ let compare = |left, right| left is right; \
             let value = {value}; compare(value, value); }}"
        ));
        assert_eq!(output.errors.len(), 1, "{:?}", output.errors);
        assert!(
            output.errors[0].message.contains("E_IS_VALUE_TYPE")
                && output.errors[0].message.contains(name),
            "{:?}",
            output.errors
        );
    }
}

#[test]
fn directly_bound_literals_generalize_independently_of_counter_state() {
    let output = check_source(
        r#"
fn main() {
    let identity = |value| value;
    let number: i64 = identity(42);
    let text: string = identity("hello");
    let count: i64 = 0;
    var counted = |value| { count += 1; (count, value) };
    let first: (i64, i64) = counted(1);
    let second: (i64, string) = counted("two");
}
"#,
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    assert_eq!(capture(&output, "count").access, ClosureCaptureAccess::Var);
}

#[test]
fn universal_context_checks_literals_with_fresh_rigid_parameters() {
    let output = check_source(
        r#"
fn identity() -> fn<T>(T) -> T { |value| value }
fn use_both(f: fn<T>(T) -> T) { let n: i64 = f(1); let s: string = f("two"); }
fn equal() -> fn<T: Eq>(T, T) -> bool { |left, right| left == right }
fn main() { use_both(|value| value); }
"#,
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    for source in [
        "fn wrong() -> fn<T>(T) -> T { |value| 1 }",
        "fn wrong() -> fn<T>(T) -> T { |value: i64| value }",
        "fn wrong() -> fn<T>(T) -> T { |<U> value: i64| value }",
    ] {
        let output = check_source(source);
        assert!(!output.errors.is_empty(), "accepted {source}");
    }
}

#[test]
fn inferred_universal_var_slots_do_not_specialize_on_assignment() {
    let output = check_source(
        r#"fn main() { var f = |value| value; f = |other| other; let n: i64 = f(1); let s: string = f("two"); }"#,
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    let output = check_source(r"fn main() { var f = |value| value; f = |value: i64| value; }");
    assert!(
        !output.errors.is_empty(),
        "a universal slot became monomorphic"
    );
}

#[test]
fn generic_capture_storage_cannot_change_type_between_invocations() {
    let output = check_source(
        r#"fn main() { let slot: Option<_> = .None; var remember = |value| { slot = .Some(value); value }; let n: i64 = remember(1); let s: string = remember("two"); }"#,
    );
    assert!(
        !output.errors.is_empty(),
        "captured storage was generalized"
    );
    let output = check_source(
        r"fn main() { let slot: Option<_> = .None; let remember: fn[var]<T>(T) -> T = |value| { slot = .Some(value); value }; }",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.message.contains("per-invocation type")),
        "{:?}",
        output.errors
    );
}

#[test]
fn inferred_literals_keep_unambiguous_bounds_and_refuse_operator_guessing() {
    let output = check_source(
        r#"fn main() { let same = |value| value == value; let n = same(1); let s = same("two"); let show = |value| println(value); show(1); show("two"); }"#,
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    for (source, diagnostic) in [
        (
            "fn main() { let add = |left, right| left + right; }",
            "unique generic parameter type",
        ),
        (
            "fn main() { let same = |left, right| left is right; }",
            "`is` operand type",
        ),
    ] {
        let output = check_source(source);
        assert!(
            output
                .errors
                .iter()
                .any(|error| error.message.contains(diagnostic)),
            "{:?}",
            output.errors
        );
    }
}

#[test]
fn nested_literals_keep_inferred_capture_and_trait_obligations() {
    let output = check_source(
        r#"fn main() {
        let same = |value| { let inner = || value == value; inner() };
        assert(same(1)); assert(same("two"));
    }"#,
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
}

#[test]
fn generalization_keeps_environment_holes_shared_between_type_instantiations() {
    let source = r#"fn main() {
        let slot: Option<_> = .None;
        var remember = |key, value| { slot = .Some(key); value };
        let a: string = remember(1, "one");
        let b: i64 = remember(2, 2);
    }"#;
    let output = check_source(source);
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    let output = check_source(&source.replace("remember(2, 2)", "remember(true, 2)"));
    assert!(
        !output.errors.is_empty(),
        "captured monotype was freshly instantiated"
    );
}
#[test]
fn intrinsic_function_values_preserve_bounds_parameter_modes_and_effects() {
    for source in [
        "type Secret { value: i64; } fn main() { let emit: fn(Secret) -> () = println; }",
        "fn main() { let emit: fn(consume string) -> () = println; }",
        "fn main() { let pause: fn(duration) -> () = sleep; }",
        "fn main() { let finish: fn(i64) -> () = stop; }",
        "actor Worker {} fn main() { let wait: fn(Worker) -> () = stopped; }",
        "actor Worker {} fn main() { let observe: fn[suspends](Worker) -> Result<(), LinkError> = link; }",
    ] {
        let output = check_source(source);
        assert!(
            !output.errors.is_empty(),
            "invalid intrinsic callable contract was admitted: {source}"
        );
    }
}

#[test]
fn extern_function_values_require_the_same_unsafe_authority_as_calls() {
    let output = check_source("extern \"C\" { fn foreign_number() -> i64; } fn main() { let read: fn() -> i64 = foreign_number; }");
    assert!(
        output.errors.iter().any(
            |error| matches!(error.kind, TypeErrorKind::InvalidOperation)
                && error.message.contains("requires `unsafe")
        ),
        "{:#?}",
        output.errors
    );
    let output = check_source("extern \"C\" { fn foreign_number() -> i64; } fn main() { let read: fn() -> i64 = unsafe { foreign_number }; }");
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
}

#[test]
fn calling_an_unsettled_closure_parameter_asks_for_its_type() {
    for (source, at) in [
        ("fn main() { let f = |x| x(x); }", "x(x)"),
        (
            "fn main() { let f = |x| x(1); println(f(|n: i64| n + 1)); }",
            "x(1)",
        ),
    ] {
        let output = check_source(source);
        let start = source.find(at).expect("callee");
        assert_eq!(output.errors.len(), 1, "{source}: {:?}", output.errors);
        let error = &output.errors[0];
        assert_eq!(error.kind, TypeErrorKind::InferenceFailed, "{source}");
        assert_eq!(error.span, start..start + 1, "{source}");
        assert!(error.message.contains("parameter `x`"), "{}", error.message);
    }
}

#[test]
fn a_closure_whose_body_was_refused_adds_no_never_type_error() {
    let output = check_source("fn main() { let f = |x: i64| nothere(x); println(f(1)); }");
    assert_eq!(output.errors.len(), 1, "{:?}", output.errors);
    assert_eq!(output.errors[0].kind, TypeErrorKind::UndefinedFunction);
}

mod capture_acquisition_properties {
    use super::*;
    use proptest::prelude::*;

    #[derive(Clone, Copy, Debug)]
    enum PropConstruct {
        Closure,
        MoveClosure,
        ForkOperand,
        SelectSource,
        ActorSend,
        Generator,
    }

    #[derive(Clone, Copy, Debug)]
    enum PropBinding {
        CopyI64,
        CloneString,
        AffineTok,
        GenericUnbounded,
        GenericCopy,
        GenericClone,
    }

    fn arb_construct() -> impl Strategy<Value = PropConstruct> {
        prop_oneof![
            Just(PropConstruct::Closure),
            Just(PropConstruct::MoveClosure),
            Just(PropConstruct::ForkOperand),
            Just(PropConstruct::SelectSource),
            Just(PropConstruct::ActorSend),
            Just(PropConstruct::Generator),
        ]
    }

    fn arb_binding() -> impl Strategy<Value = PropBinding> {
        prop_oneof![
            Just(PropBinding::CopyI64),
            Just(PropBinding::CloneString),
            Just(PropBinding::AffineTok),
            Just(PropBinding::GenericUnbounded),
            Just(PropBinding::GenericCopy),
            Just(PropBinding::GenericClone),
        ]
    }

    fn expected_acquisition(
        construct: PropConstruct,
        binding: PropBinding,
    ) -> ClosureCaptureAcquisition {
        let is_copy = matches!(binding, PropBinding::CopyI64 | PropBinding::GenericCopy);
        let is_independent_clone = matches!(binding, PropBinding::CloneString);
        match construct {
            PropConstruct::Closure => ClosureCaptureAcquisition::Snapshot,
            PropConstruct::MoveClosure => {
                if is_copy {
                    ClosureCaptureAcquisition::Snapshot
                } else {
                    ClosureCaptureAcquisition::Move
                }
            }
            PropConstruct::ForkOperand
            | PropConstruct::SelectSource
            | PropConstruct::ActorSend
            | PropConstruct::Generator => {
                if is_copy || is_independent_clone {
                    ClosureCaptureAcquisition::Snapshot
                } else {
                    ClosureCaptureAcquisition::Move
                }
            }
        }
    }

    fn render_prelude(binding: PropBinding) -> &'static str {
        match binding {
            PropBinding::CopyI64 => {
                "fn touch_val(v: i64) -> i64 { sleep(1ms); v }\n\
                 fn touch_sync(v: i64) -> i64 { v }\n\
                 fn drop_before(v: i64) {}\n\
                 actor Sink { receive fn put(v: i64) {} }\n"
            }
            PropBinding::CloneString => {
                "fn touch_val(v: string) -> i64 { sleep(1ms); v.len() }\n\
                 fn touch_sync(v: string) -> i64 { v.len() }\n\
                 fn drop_before(consume v: string) {}\n\
                 actor Sink { receive fn put(v: string) {} }\n"
            }
            PropBinding::AffineTok => {
                "#[resource]\n\
                 type Tok { id: i64; }\n\
                 impl Tok { fn close(consume self) {} }\n\
                 fn touch_val(consume v: Tok) -> i64 { sleep(1ms); v.id }\n\
                 fn touch_sync(consume v: Tok) -> i64 { v.id }\n\
                 fn drop_before(consume v: Tok) {}\n\
                 actor Sink { receive fn put(consume v: Tok) {} }\n"
            }
            PropBinding::GenericUnbounded => {
                "fn touch_val<T: Send>(consume _v: T) -> i64 { sleep(1ms); 1 }\n\
                 fn touch_sync<T: Send>(consume _v: T) -> i64 { 1 }\n\
                 fn drop_before<T>(consume _v: T) {}\n\
                 actor Sink<T: Send> { receive fn put(consume _v: T) {} }\n"
            }
            PropBinding::GenericCopy => {
                "fn touch_val<T: Copy + Send + Sync>(_v: T) -> i64 { sleep(1ms); 1 }\n\
                 fn touch_sync<T: Copy + Send + Sync>(_v: T) -> i64 { 1 }\n\
                 fn drop_before<T: Copy>(_v: T) {}\n\
                 actor Sink<T: Copy + Send + Sync> { receive fn put(_v: T) {} }\n"
            }
            PropBinding::GenericClone => {
                "fn touch_val<T: Clone + Send + Sync>(consume _v: T) -> i64 { sleep(1ms); 1 }\n\
                 fn touch_sync<T: Clone + Send + Sync>(_v: T) -> i64 { 1 }\n\
                 fn drop_before<T>(consume _v: T) {}\n\
                 actor Sink<T: Clone + Send + Sync> { receive fn put(_v: T) {} }\n"
            }
        }
    }

    fn render_program(
        construct: PropConstruct,
        binding: PropBinding,
        pre_consume: bool,
        post_use: bool,
    ) -> String {
        let prelude = render_prelude(binding);
        let pre = if pre_consume {
            "    drop_before(x);\n"
        } else {
            ""
        };
        let post = if post_use {
            match binding {
                PropBinding::AffineTok => "    println(x.id);\n",
                _ => "    let _after = x;\n",
            }
        } else {
            ""
        };
        let capture = match construct {
            PropConstruct::Closure => match binding {
                PropBinding::AffineTok => "    let _f = || { let _ = x.id; };\n",
                PropBinding::CopyI64
                | PropBinding::CloneString
                | PropBinding::GenericUnbounded
                | PropBinding::GenericCopy
                | PropBinding::GenericClone => "    let _f = || { let _ = touch_sync(x); };\n",
            },
            PropConstruct::MoveClosure => "    let _f = move || { let _ = touch_sync(x); };\n",
            PropConstruct::ForkOperand => {
                "    scope {\n\
                     let _h = fork touch_sync(x);\n\
                 }\n"
            }
            PropConstruct::SelectSource => {
                "    let _sel = select { a from touch_val(x) => a, after 1ms => 0 };\n"
            }
            PropConstruct::ActorSend => match binding {
                PropBinding::CopyI64 | PropBinding::CloneString | PropBinding::AffineTok => {
                    "    let s = spawn Sink;\n    let _ = s.put(x);\n"
                }
                PropBinding::GenericUnbounded
                | PropBinding::GenericCopy
                | PropBinding::GenericClone => {
                    "    let s = spawn Sink<T>;\n    let _ = s.put(x);\n"
                }
            },
            PropConstruct::Generator => match binding {
                PropBinding::AffineTok => "    let _g = gen { yield x.id; };\n",
                _ => "    let _g = gen { yield touch_sync(x); };\n",
            },
        };

        let body_fn = match binding {
            PropBinding::CopyI64 => format!("fn run() {{\n    let x: i64 = 7;\n{pre}{capture}{post}}}\nfn main() {{ run(); }}\n"),
            PropBinding::CloneString => format!("fn run() {{\n    let x = \"hi\";\n{pre}{capture}{post}}}\nfn main() {{ run(); }}\n"),
            PropBinding::AffineTok => format!("fn run() {{\n    let x = Tok {{ id: 7 }};\n{pre}{capture}{post}}}\nfn main() {{ run(); }}\n"),
            PropBinding::GenericUnbounded => format!("fn run<T: Send>(consume x: T) {{\n{pre}{capture}{post}}}\nfn main() {{}}\n"),
            PropBinding::GenericCopy => format!("fn run<T: Copy + Send + Sync>(x: T) {{\n{pre}{capture}{post}}}\nfn main() {{}}\n"),
            PropBinding::GenericClone => format!("fn run<T: Clone + Send + Sync>(consume x: T) {{\n{pre}{capture}{post}}}\nfn main() {{}}\n"),
        };
        format!("{prelude}{body_fn}")
    }

    proptest! {
        #![proptest_config(ProptestConfig::with_cases(64))]

        #[test]
        fn all_six_capture_constructs_agree_on_acquisition_and_flow(
            construct in arb_construct(),
            binding in arb_binding(),
            pre_consume in any::<bool>(),
            post_use in any::<bool>(),
        ) {
            let source = render_program(construct, binding, pre_consume, post_use);
            let output = check_source(&source);

            let is_copy = matches!(binding, PropBinding::CopyI64 | PropBinding::GenericCopy);
            let is_concrete_move = matches!(binding, PropBinding::AffineTok);
            let is_pre_move = matches!(binding, PropBinding::AffineTok);
            let can_snapshot_in_plain_closure =
                is_copy || matches!(binding, PropBinding::CloneString | PropBinding::GenericClone);
            // Ordinary calls (`drop_before`) and `select`/`actor send` defer
            // uninstantiated generic `T` move tracking to SIR instantiation,
            // while `MoveClosure`, `ForkOperand`, and `Generator` mark `Move`
            // directly in the checker even for generic `T`.
            let marks_move_in_checker = match construct {
                PropConstruct::MoveClosure
                | PropConstruct::ForkOperand
                | PropConstruct::Generator => true,
                PropConstruct::Closure
                | PropConstruct::SelectSource
                | PropConstruct::ActorSend => is_concrete_move,
            };
            let pre_moves = pre_consume && is_pre_move;
            let acq = expected_acquisition(construct, binding);
            let expect_explicit_move = matches!(construct, PropConstruct::Closure)
                && !can_snapshot_in_plain_closure
                && !pre_moves;
            let post_move_conflict = !pre_moves
                && !expect_explicit_move
                && acq == ClosureCaptureAcquisition::Move
                && marks_move_in_checker
                && post_use;
            let expect_move_error = pre_moves || post_move_conflict;

            let has_move_error = output.errors.iter().any(|error| {
                matches!(
                    error.kind,
                    TypeErrorKind::UseAfterMove | TypeErrorKind::UseAfterConsume
                )
            });

            if expect_move_error {
                prop_assert!(
                    has_move_error,
                    "expected move error for ({:?}, {:?}, pre={}, post={}), got errors={:?}\nsource:\n{}",
                    construct,
                    binding,
                    pre_consume,
                    post_use,
                    output.errors,
                    source
                );
            } else if expect_explicit_move {
                prop_assert!(
                    output
                        .errors
                        .iter()
                        .any(|error| matches!(error.kind, TypeErrorKind::ClosureExplicitMoveRequired { .. })),
                    "expected ClosureExplicitMoveRequired for ({:?}, {:?}, pre={}, post={}), got errors={:?}\nsource:\n{}",
                    construct,
                    binding,
                    pre_consume,
                    post_use,
                    output.errors,
                    source
                );
            } else {
                prop_assert!(
                    output.errors.is_empty(),
                    "unexpected errors for ({:?}, {:?}, pre={}, post={}): {:?}\nsource:\n{}",
                    construct,
                    binding,
                    pre_consume,
                    post_use,
                    output.errors,
                    source
                );
                // Verify the published single-authority capture/transfer fact matches `acq`.
                match construct {
                    PropConstruct::Closure | PropConstruct::MoveClosure => {
                        let facts: Vec<_> = output
                            .closure_capture_facts
                            .values()
                            .flatten()
                            .filter(|fact| fact.name == "x")
                            .collect();
                        prop_assert_eq!(
                            facts.len(),
                            1,
                            "expected one closure capture fact for `x`, got {:?}\nsource:\n{}",
                            facts,
                            source
                        );
                        prop_assert_eq!(facts[0].acquisition, acq);
                    }
                    PropConstruct::Generator => {
                        let facts: Vec<_> = output
                            .generator_capture_facts
                            .values()
                            .flatten()
                            .filter(|fact| fact.name == "x")
                            .collect();
                        prop_assert_eq!(
                            facts.len(),
                            1,
                            "expected one generator capture fact for `x`, got {:?}\nsource:\n{}",
                            facts,
                            source
                        );
                        prop_assert_eq!(facts[0].acquisition, acq);
                    }
                    PropConstruct::ForkOperand | PropConstruct::SelectSource => {
                        let transfers: Vec<_> = output
                            .suspension_effects
                            .fork_transfers
                            .values()
                            .collect();
                        prop_assert!(
                            !transfers.is_empty(),
                            "expected transfer fact for {:?}\nsource:\n{}",
                            construct,
                            source
                        );
                        prop_assert!(
                            transfers.iter().any(|fact| fact.acquisition == acq),
                            "expected acquisition {:?} in {:?}\nsource:\n{}",
                            acq,
                            transfers,
                            source
                        );
                    }
                    PropConstruct::ActorSend => {
                        let transfers: Vec<_> = output
                            .suspension_effects
                            .fork_transfers
                            .values()
                            .collect();
                        // Statically-Send arguments satisfy `type_is_send` eagerly;
                        // any deferred actor-send transfer fact must match `acq`.
                        if !transfers.is_empty() {
                            prop_assert!(
                                transfers.iter().any(|fact| fact.acquisition == acq),
                                "expected acquisition {:?} in {:?}\nsource:\n{}",
                                acq,
                                transfers,
                                source
                            );
                        }
                    }
                }
            }
        }
    }
}
