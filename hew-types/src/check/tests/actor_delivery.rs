use super::check_source;
use crate::actor_delivery::{ActorDeliveryCall, SendPolicy};
use crate::check::effects::SuspensionEffect;
use crate::error::TypeErrorKind;

/// A call through a mailbox view submits. A rejected submission hands the whole
/// message back, and the two moves left on it — `.to(other)` and `.retry()` —
/// resubmit it.
#[test]
fn mailbox_calls_submit_and_rejections_can_be_resubmitted() {
    let source = r#"actor Worker {
    #[wire] receive fn process(value: string) {}
}

fn main() {
    let worker = mailbox(spawn Worker, on_full: .Reject);
    let backup = spawn Worker;
    match worker.process("work") {
        .Ok(delivery) => {}
        .Err(ActorError.Rejected(rejected)) => {
            let _ = rejected.message.to(backup);
        }
        .Err(_) => {}
    }
    match worker.process("again") {
        .Ok(delivery) => {}
        .Err(ActorError.Rejected(rejected)) => {
            let _ = rejected.message.retry();
        }
        .Err(_) => {}
    }
}
"#;
    let output = check_source(source);
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    // Two calls submit; `.retry()` submits a third time; `.to(backup)`
    // readdresses and submits in one step.
    assert_eq!(
        output
            .actor_delivery_calls
            .values()
            .filter(|call| matches!(
                call,
                ActorDeliveryCall::Submit {
                    policy: SendPolicy::Reject,
                    ..
                } | ActorDeliveryCall::Readdress {
                    policy: SendPolicy::Reject,
                    ..
                }
            ))
            .count(),
        2
    );
    for call in [
        "worker.process(\"work\")",
        "worker.process(\"again\")",
        "rejected.message.to(backup)",
        "rejected.message.retry()",
    ] {
        let start = source.find(call).unwrap();
        assert!(
            output
                .suspension_effects
                .calls
                .iter()
                .any(|(span, effect)| span.start == start
                    && source
                        .get(span.start..span.end)
                        .is_some_and(|spelling| spelling.trim_end() == call)
                    && *effect == SuspensionEffect::MaySuspend),
            "delivery `{call}` must retain its admission suspension: {:?}",
            output.suspension_effects.calls
        );
    }
}

/// Both policies can await destination admission over an imported actor handle.
#[test]
fn mailbox_policies_record_destination_admission_suspension() {
    let source = r"actor Worker { #[wire] receive fn process(value: i64) {} }
        fn main() {
            let worker = spawn Worker;
            let quick = mailbox(worker, on_full: .Reject);
            let sender = mailbox(worker);
            let _ = quick.process(1);
            let _ = sender.process(42);
        }";
    let output = check_source(source);
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    for call in ["quick.process(1)", "sender.process(42)"] {
        let start = source.find(call).unwrap();
        assert!(output
            .suspension_effects
            .calls
            .iter()
            .any(|(span, effect)| span.start == start
                && span.end == start + call.len()
                && *effect == SuspensionEffect::MaySuspend));
    }
}

/// A local rejection never waits for room. A wire handler can also be
/// addressed through an imported handle, which needs an acknowledgement.
#[test]
fn cleanup_can_submit_only_without_an_admission_wait() {
    let local = r"
        actor Audit { receive fn closed() {} }
        #[resource] type Guard { audit: Audit; }
        impl Guard {
            fn close(consume self) {
                let _ = mailbox(self.audit, on_full: .Reject).closed();
            }
        }
        fn main() {}";
    let output = check_source(local);
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
    for program in [
        local
            .replace("actor Audit {", "actor Audit { mailbox 1;")
            .replace(", on_full: .Reject", ""),
        local.replace("receive fn", "#[wire] receive fn"),
    ] {
        let output = check_source(&program);
        assert_eq!(output.errors.len(), 1, "{:#?}", output.errors);
        assert_eq!(output.errors[0].kind, TypeErrorKind::ResourceCloseSuspends);
    }
}

/// A returned message is affine, addressed to one protocol, and opaque.
#[test]
fn actor_delivery_rejects_reuse_and_incompatible_destination() {
    for (body, diagnostic) in [
        ("let _ = m.retry(); let _ = m.retry();", "moved"),
        ("let other = spawn Other; let _ = m.to(other);", "type"),
        ("let x = m.payload;", "sealed"),
        ("m.retry();", "e_result_dropped"),
    ] {
        let source = format!(
            "actor Worker {{ receive fn process(value: i64) {{}} }} \
             actor Other {{ receive fn process(value: i64) {{}} }} \
             fn main() {{ let worker = mailbox(spawn Worker, on_full: .Reject); \
             match worker.process(1) {{ \
                 .Ok(_) => {{}} \
                 .Err(ActorError.Rejected(rejected)) => {{ let m = rejected.message; {body} }} .Err(_) => {{}} \
             }} }}"
        );
        let output = check_source(&source);
        assert!(
            output
                .errors
                .iter()
                .any(|error| error.message.to_lowercase().contains(diagnostic)),
            "{body}: {:?}",
            output.errors
        );
    }
}

/// A statement-position send or ask drops its typed Result, which is
/// how a delivery failure gets lost by accident (HEW-SPEC-2026 §2.1.1, §5.6).
/// Every way of using the outcome keeps the program legal; only the bare
/// statement is refused.
#[test]
fn statement_position_delivery_outcomes_are_refused() {
    const ACTOR: &str = "actor Doubler { receive fn tell(n: i64) {} \
         receive fn process(n: i64) -> i64 { n * 2 } }";

    for (body, error) in [
        ("mailbox(d, on_full: .Reject).tell(1);", "ActorError"),
        ("d.tell(1);", "ActorError"),
        ("d.process(5);", "ActorError"),
        // A call on a lambda actor's handle is the completion call, so its
        // dropped outcome is the same envelope a named actor's call drops.
        (
            "let log = actor |n: i64| { let _ = n; }; log(5);",
            "ActorError",
        ),
    ] {
        let source = format!("{ACTOR} fn main() {{ let d = spawn Doubler; {body} }}");
        let output = check_source(&source);
        let hit = output
            .errors
            .iter()
            .find(|e| e.kind == crate::error::TypeErrorKind::ResultDropped)
            .unwrap_or_else(|| panic!("{body} must be E_RESULT_DROPPED: {:?}", output.errors));
        assert!(
            hit.message.contains("E_RESULT_DROPPED") && hit.message.contains(error),
            "{body}: {}",
            hit.message
        );
        assert!(
            hit.suggestions
                .iter()
                .any(|s| s.contains("let _ = <expr>;")),
            "{body} needs the explicit-discard fix-it: {:?}",
            hit.suggestions
        );
    }
}

#[test]
fn handled_delivery_outcomes_are_accepted() {
    const ACTOR: &str = "actor Doubler { receive fn tell(n: i64) {} \
         receive fn process(n: i64) -> i64 { n * 2 } }";

    for body in [
        "_ = d.tell(1);",
        "let _ = d.tell(1);",
        "let r = d.tell(1); let _ = r;",
        "d.tell(1) handle failure { };",
        "match d.tell(1) { .Ok(_) => {} .Err(_) => {} }",
        "_ = d.process(5);",
        "match d.process(5) { .Ok(_) => {} .Err(_) => {} }",
        "let _ = mailbox(d, on_full: .Reject).tell(1);",
    ] {
        let source = format!("{ACTOR} fn main() {{ let d = spawn Doubler; {body} }}");
        let output = check_source(&source);
        assert!(
            !output
                .errors
                .iter()
                .any(|e| e.kind == crate::error::TypeErrorKind::ResultDropped),
            "{body} uses its outcome and must be accepted: {:?}",
            output.errors
        );
    }
}

/// A tail delivery outcome is the block's value, and `?` propagates it; neither
/// is a discard.
#[test]
fn used_delivery_outcomes_outside_statement_position_are_accepted() {
    const ACTOR: &str = "actor Doubler { receive fn tell(n: i64) {} \
         receive fn process(n: i64) -> i64 { n * 2 } }";

    for signature_and_body in [
        "fn inspect() -> Result<i64, ActorError> { let d = policy(spawn Doubler); d.process(5) }",
        "fn inspect() fails ActorError { let d = policy(spawn Doubler); \
         let _ = d.process(5)?; }",
    ] {
        let source = format!("{ACTOR} {signature_and_body} fn main() {{ let _ = inspect(); }}");
        let output = check_source(&source);
        assert!(
            output.errors.is_empty(),
            "{signature_and_body}: {:?}",
            output.errors
        );
    }
}

#[test]
fn actor_delivery_sealing_does_not_capture_user_record_names() {
    let output = check_source("type Message {\n    payload: i64;\n}\n\ntype ActorMailbox {\n    target: i64;\n}\n\nfn main() {\n    let message = Message { payload: 7 };\n    let sender = ActorMailbox { target: message.payload };\n    let x = sender.target;\n}\n");
    assert!(output.errors.is_empty(), "{:?}", output.errors);
}

#[test]
fn actor_delivery_seals_message_destructuring_and_construction() {
    for body in [
        "let { payload, .. } = m;",
        "let leaked = m.metadata;",
        "let forged = Message { target: worker, message_id: 999, payload: 1, metadata: bytes.new() };",
    ] {
        let source = format!(
            "actor Worker {{ receive fn process(value: i64) {{}} }} \
             fn main() {{ let worker = mailbox(spawn Worker, on_full: .Reject); \
             match worker.process(1) {{ \
                 .Ok(_) => {{}} \
                 .Err(ActorError.Rejected(rejected)) => {{ let m = rejected.message; {body} }} .Err(_) => {{}} \
             }} }}"
        );
        let output = check_source(&source);
        assert!(
            output
                .errors
                .iter()
                .any(|error| error.kind == TypeErrorKind::DeliveryFields),
            "{body}: {:?}",
            output.errors
        );
    }
}

#[test]
fn actor_delivery_named_arguments_preserve_protocol_order() {
    let output = check_source(
        r#"actor Worker { receive fn process(number: i64, text: string) {} }
        fn main() { let worker = spawn Worker; let _ = worker.process(text: "work", number: 7); }"#,
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    let slots = output
        .call_argument_slots
        .values()
        .next()
        .expect("reordered call records its parameter slots");
    assert_eq!(slots, &[1, 0]);
    let output = check_source("actor Worker { receive fn process(first: i64, second: i64) {} } fn main() { let worker = spawn Worker; let _ = worker.process(first: 1, first: 2); }");
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.kind == crate::error::TypeErrorKind::NamedArgDuplicate),
        "{:?}",
        output.errors
    );
}

#[test]
fn actor_delivery_failure_reason_matches_annotated_error_values() {
    let output = check_source("actor Worker {\n    receive fn process() {}\n}\n\nfn reason(error: SendError) -> SendError {\n    error\n}\n\nfn main() {\n    let worker = mailbox(spawn Worker, on_full: .Reject);\n    match worker.process() {\n        .Ok(_) => {}\n        .Err(ActorError.Rejected(failure)) => {\n            let same = reason(failure.reason);\n        }\n        .Err(_) => {}\n    }\n}\n");
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    assert_eq!(
        output
            .type_def_at_path("std.builtins.SendFailure")
            .unwrap()
            .fields["reason"],
        crate::Ty::send_error()
    );
}

/// A call on the handle waits for the handler, so a void handler's call has the
/// unit completion result, not a delivery outcome.
#[test]
fn a_call_on_a_handle_completes_with_a_unit_result() {
    let source = "actor Worker { receive fn work(n: i64) {} } \
         fn main() { let w = spawn Worker; let _ = w.work(1); }";
    let output = check_source(source);
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    assert!(output
        .actor_method_dispatch
        .values()
        .any(|dispatch| matches!(dispatch, crate::ActorMethodKind::Ask { reply_ty, .. } if *reply_ty == crate::Ty::Unit)));
    let start = source.find("w.work(1)").expect("call site");
    let call = output
        .expr_types
        .get(&crate::check::SpanKey::in_module(
            &(start..start + "w.work(1)".len()),
            0,
        ))
        .expect("completion call type");
    let (success, failure) = call.as_result().expect("completion result");
    assert_eq!(success, &crate::Ty::Unit, "{call:?}");
    assert_eq!(failure, &crate::Ty::actor_error(crate::Ty::never_type()));
}

/// A mailbox view only submits, so a value-returning handler has no reply to
/// give through it; the diagnostic names `fork` for the concurrent call.
#[test]
fn a_value_returning_handler_through_a_mailbox_view_names_fork() {
    let output = check_source(
        "actor Worker { receive fn total() -> i64 { 1 } } \
         fn main() { let w = mailbox(spawn Worker, on_full: .Reject); let _ = w.total(); }",
    );
    let message = &output
        .errors
        .iter()
        .find(|error| error.kind == TypeErrorKind::MailboxReply)
        .unwrap_or_else(|| panic!("expected the mailbox-view refusal: {:?}", output.errors))
        .message;
    assert!(
        message.contains("fork") && message.contains("total"),
        "{message}"
    );
}

/// A `fails` handler that owes no value may be submitted one way: its declared
/// error has no caller and becomes the actor's own fault instead.
#[test]
fn a_unit_fails_handler_submits_through_a_mailbox_view() {
    let output = check_source(
        "actor Worker { receive fn note(n: i64) fails string {            if n < 0 { return error \"negative\"; } } }          fn main() { let w = mailbox(spawn Worker, on_full: .Reject); let _ = w.note(1); }",
    );
    assert!(
        output.errors.is_empty(),
        "a unit `fails` handler submits through a view: {:?}",
        output.errors
    );
}

/// The fault a one-way submission raises carries the error's own text, so a
/// failure type with no way to render is refused at the submission.
#[test]
fn a_fails_handler_with_no_display_is_refused_through_a_mailbox_view() {
    let output = check_source(
        "type Opaque {\n    code: i64;\n}\n\nactor Worker {\n    receive fn note(n: i64) fails Opaque {\n        if n < 0 {\n            return error Opaque { code: n };\n        }\n    }\n}\n\nfn main() {\n    let w = mailbox(spawn Worker, on_full: .Reject);\n    let _ = w.note(1);\n}\n",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.message.contains("no `impl Display` body")),
        "expected the un-renderable failure refusal: {:?}",
        output.errors
    );
}

/// `Never` has no values, so an infallible handler's completion envelope needs
/// no `Failed` arm.
#[test]
fn an_infallible_completion_envelope_needs_no_failed_arm() {
    let output = check_source(
        "actor Worker {\n    receive fn total() -> i64 {\n        1\n    }\n}\n\nfn main() {\n    let w = spawn Worker;\n    match w.total() {\n        .Ok(n) => {}\n        .Err(e) => match e {\n            ActorError.Full => {}\n            ActorError.Trapped(_) => {}\n            ActorError.Refused => {}\n            ActorError.Dead => {}\n            ActorError.Restarting => {}\n            ActorError.TimedOut => {}\n            ActorError.NodeNotRunning => {}\n            ActorError.RoutingFailed => {}\n            ActorError.EncodeFailed => {}\n            ActorError.MessageTooLarge => {}\n            ActorError.ConnectionDropped => {}\n            ActorError.Partition => {}\n            _ => {}\n        }\n    }\n}\n",
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
}

/// The negative control: a `fails` handler's envelope carries an inhabited
/// error, so omitting `Failed` is still a non-exhaustive match.
#[test]
fn a_fails_completion_envelope_still_requires_its_failed_arm() {
    let output = check_source(
        "actor Worker {\n    receive fn total() -> i64 fails string {\n        1\n    }\n}\n\nfn main() {\n    let w = spawn Worker;\n    match w.total() {\n        .Ok(n) => {}\n        .Err(e) => match e {\n            ActorError.Full => {}\n            ActorError.Trapped(_) => {}\n            ActorError.Refused => {}\n            ActorError.Dead => {}\n            ActorError.Restarting => {}\n            ActorError.TimedOut => {}\n            ActorError.NodeNotRunning => {}\n            ActorError.RoutingFailed => {}\n            ActorError.EncodeFailed => {}\n            ActorError.MessageTooLarge => {}\n            ActorError.ConnectionDropped => {}\n            ActorError.Partition => {}\n        }\n    }\n}\n",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.message.contains("missing Failed")),
        "{:?}",
        output.errors
    );
}

/// Two handlers that complete-call each other deadlock: each waits for the
/// other to finish. The diagnostic names the ring.
#[test]
fn static_completion_call_cycles_are_refused_and_name_the_path() {
    let output = check_source(
        "actor Beta {\n    var alpha: Alpha;\n    receive fn pong(n: i64) -> i64 {\n        match alpha.ping(n) {\n            .Ok(v) => v,\n            .Err(_) => 0,\n        }\n    }\n}\n\nactor Alpha {\n    var beta: Beta;\n    receive fn ping(n: i64) -> i64 {\n        match beta.pong(n) {\n            .Ok(v) => v,\n            .Err(_) => 0,\n        }\n    }\n}\n\nfn main() {}\n",
    );
    let message = &output
        .errors
        .iter()
        .find(|error| error.kind == TypeErrorKind::CompletionCycle)
        .unwrap_or_else(|| panic!("expected the cycle refusal: {:?}", output.errors))
        .message;
    assert!(message.contains("Alpha.ping"), "{message}");
    assert!(message.contains("Beta.pong"), "{message}");
}

/// The negative control: a one-way chain of completion calls is not a cycle.
#[test]
fn a_completion_call_chain_without_a_cycle_is_accepted() {
    let output = check_source(
        "actor Sink {\n    var n: i64 = 0;\n    receive fn take(v: i64) -> i64 {\n        n = n + v;\n        n\n    }\n}\n\nactor Source {\n    var sink: Sink;\n    receive fn run(v: i64) -> i64 {\n        match sink.take(v) {\n            .Ok(t) => t,\n            .Err(_) => 0,\n        }\n    }\n}\n\nfn main() {\n    let s = spawn Sink;\n    let src = spawn Source { sink: s };\n    match src.run(3) {\n        .Ok(_) => {}\n        .Err(_) => {}\n    }\n}\n",
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
}

/// A completion call to another actor of the caller's own type is not a
/// static ring: a chain of `Stage`s reaches a different instance each time and
/// ends where `next` is empty. Only the runtime can see a ring of instances.
#[test]
fn a_same_type_completion_chain_through_a_field_is_accepted() {
    let output = check_source(
        "actor Stage {\n    let factor: i64;\n    let next: Option<Stage>;\n    receive fn process(v: i64) -> i64 {\n        let out = v * factor;\n        match next {\n            .Some(stage) => stage.process(out).expect(\"next stage\"),\n            .None => out,\n        }\n    }\n}\n\nfn main() {\n    let last = spawn Stage { factor: 3, next: .None };\n    let first = spawn Stage { factor: 2, next: .Some(last) };\n    println(first.process(5).expect(\"first stage\"));\n}\n",
    );
    assert!(
        !output
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::CompletionCycle),
        "{:?}",
        output.errors
    );
}

#[test]
fn self_completion_is_refused_inside_receive_and_private_method_bodies() {
    for body in [
        "receive fn run() { let _ = self.done(); }",
        "receive fn run() { let alias = self; let next = alias; let _ = next.done(); }",
        "receive fn run() { let alias = self; let _ = policy(alias, on_full: .Reject).done(); }",
        "receive fn run() { let view = policy(self); let _ = view.done(); }",
        "receive fn run(flag: bool) { let alias = if flag { self } else { self }; let _ = alias.done(); }",
        "receive fn run(other: Worker) { var alias = other; alias = self; let _ = alias.done(); }",
        "receive fn run() { helper(); } fn helper() { let _ = self.done(); }",
    ] {
        let output = check_source(&format!(
            "actor Worker {{ {body} receive fn done() {{}} }} fn main() {{}}"
        ));
        assert!(
            output.errors.iter().any(|error| error.kind == TypeErrorKind::CompletionCycle),
            "{body}: {:?}",
            output.errors
        );
    }
}

#[test]
fn self_mailbox_submission_and_calls_to_another_instance_remain_valid() {
    let output = check_source(
        "actor Worker { \
           receive fn run(other: Worker) { \
             let _ = mailbox(self, on_full: .Reject).done(); let _ = other.done(); \
           } \
           receive fn done() {} \
         } fn main() {}",
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
}

#[test]
fn self_alias_reassignment_unknown_branches_and_mailbox_remain_valid() {
    for body in [
        "let alias = self; let _ = mailbox(alias, on_full: .Reject).done();",
        "var alias = self; alias = other; let _ = alias.done();",
        "var alias = self; alias = spawn Worker; let _ = alias.done();",
        "let alias = if flag { self } else { other }; let _ = alias.done();",
        "let alias = other; let _ = policy(alias, on_full: .Reject).done();",
    ] {
        let output = check_source(&format!(
            "actor Worker {{ receive fn run(other: Worker, flag: bool) {{ {body} }} \
             receive fn done() {{}} }} fn main() {{}}"
        ));
        assert!(output.errors.is_empty(), "{body}: {:?}", output.errors);
    }
}

#[test]
fn self_call_prepared_by_select_keeps_its_timeout_escape() {
    let output = check_source(
        "actor Worker {\n    receive fn run() {\n        select {\n            reply from self.done() => {}\n            after 1ms => {}\n        }\n    }\n    receive fn done() {}\n}\n\nfn main() {}\n",
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
}

/// `policy(..)` is the completion view: its calls wait for the handler exactly
/// as a bare-handle call does, and the view only chooses the call's admission.
#[test]
fn a_policy_view_completes_and_carries_its_admission_policy() {
    let output = check_source(
        "actor Worker {\n    receive fn total() -> i64 {\n        1\n    }\n}\n\nfn main() {\n    let w = policy(spawn Worker, on_full: .Reject);\n    match w.total() {\n        .Ok(_) => {}\n        .Err(_) => {}\n    }\n}\n",
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    let call_span = output
        .actor_method_dispatch
        .iter()
        .find_map(|(span, dispatch)| {
            matches!(
                dispatch,
                crate::ActorMethodKind::Ask { policy, .. } if *policy == SendPolicy::Reject
            )
            .then_some(span)
        })
        .expect("completion call with rejection policy");
    // Inspect this call, independently of other Result expressions in the prelude.
    let completion = output
        .expr_types
        .get(call_span)
        .and_then(crate::Ty::as_result)
        .expect("completion call type");
    assert_eq!(*completion.0, crate::Ty::I64);
    let crate::Ty::Named { args, .. } = completion.1 else {
        panic!("completion envelope")
    };
    assert_eq!(args[0], crate::Ty::never_type());
    assert!(crate::actor_delivery::message_parts(&args[1]).is_some());
}

#[test]
fn stored_completion_request_preserves_reply_and_rejects_incompatible_redirect() {
    for destination in ["Good", "WrongParameters", "WrongName", "WrongReply"] {
        let source = format!(
            r#"
            actor Worker {{ receive fn echo(value: string) -> string {{ value }} }}
            actor Good {{ receive fn echo(value: string) -> string {{ value }} }}
            actor WrongParameters {{ receive fn echo(value: i64) -> string {{ "wrong" }} }}
            actor WrongName {{ receive fn other(value: string) -> string {{ value }} }}
            actor WrongReply {{ receive fn echo(value: string) -> i64 {{ 0 }} }}
            fn main() {{
                let worker = policy(spawn Worker, on_full: .Reject);
                let result = worker.echo("owned");
                match result {{
                    .Err(ActorError.Rejected(failure)) => {{
                        let reply = failure.message.to(spawn {destination});
                        match reply {{ .Ok(text) => println(text), .Err(_) => {{}} }}
                    }}
                    _ => {{}}
                }}
            }}
        "#
        );
        let output = check_source(&source);
        if destination == "Good" {
            assert!(output.errors.is_empty(), "{:?}", output.errors);
        } else {
            assert!(
                output
                    .errors
                    .iter()
                    .any(|error| error.kind == TypeErrorKind::RequestTarget
                        && error.message.contains("Worker::echo")
                        && error.message.contains(&format!("{destination}::echo"))),
                "{:?}",
                output.errors
            );
        }
    }
}

#[test]
fn completion_recovery_consumes_the_stored_rejection() {
    for repeats in [false, true] {
        let again = if repeats {
            "let _ = failure.retry();"
        } else {
            ""
        };
        let output = check_source(&format!(
            r#"
            actor Worker {{ receive fn echo(value: string) -> string {{ value }} }}
            fn main() {{
                let worker = policy(spawn Worker, on_full: .Reject);
                let result = worker.echo("owned");
                match result {{
                    .Err(ActorError.Rejected(failure)) => {{
                        let _ = failure.retry();
                        {again}
                    }}
                    _ => {{}}
                }}
            }}
        "#
        ));
        if repeats {
            assert!(
                output
                    .errors
                    .iter()
                    .any(|error| error.message.contains("moved")),
                "{:?}",
                output.errors
            );
        } else {
            assert!(output.errors.is_empty(), "{:?}", output.errors);
        }
    }
}

#[test]
fn sealed_request_keeps_the_declared_callable_protocol_after_coercion() {
    for destination in ["Compatible", "Narrower"] {
        let source = format!(
            r"
            fn pure() -> i64 {{ 1 }}
            actor Original {{
                receive fn invoke(operation: fn[send, suspends]() -> i64) -> i64 {{ operation() }}
            }}
            actor Compatible {{
                receive fn invoke(operation: fn[send, suspends]() -> i64) -> i64 {{ operation() }}
            }}
            actor Narrower {{
                receive fn invoke(operation: fn[send]() -> i64) -> i64 {{ operation() }}
            }}
            fn main() {{
                let original = policy(spawn Original, on_full: .Reject);
                let result = original.invoke(pure);
                match result {{
                    .Err(ActorError.Rejected(failure)) => {{
                        let _ = failure.message.to(spawn {destination});
                    }}
                    _ => {{}}
                }}
            }}
        "
        );
        let output = check_source(&source);
        if destination == "Compatible" {
            assert!(output.errors.is_empty(), "{:?}", output.errors);
        } else {
            assert!(
                output
                    .errors
                    .iter()
                    .any(|error| error.kind == TypeErrorKind::RequestTarget
                        && error.message.contains("Original::invoke")
                        && error.message.contains("Narrower::invoke")),
                "{:?}",
                output.errors
            );
        }
    }
}

/// A bare handle waits for admission while waiter credit remains.
#[test]
fn a_bare_handle_completion_waits_for_admission() {
    let output = check_source(
        "actor Worker {\n    receive fn total() -> i64 {\n        1\n    }\n}\n\nfn main() {\n    let w = spawn Worker;\n    match w.total() {\n        .Ok(_) => {}\n        .Err(_) => {}\n    }\n}\n",
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    assert!(output
        .actor_method_dispatch
        .values()
        .any(|dispatch| matches!(
            dispatch,
            crate::ActorMethodKind::Ask { policy, .. } if *policy == SendPolicy::Declared
        )));
}

#[test]
fn only_reject_can_tighten_sender_admission() {
    for view in ["mailbox", "policy"] {
        for variant in ["Wait", "DropNewest"] {
            let output = check_source(&format!(
                "actor Worker {{ mailbox {{ capacity: 1; overflow: fail; }} receive fn note() {{}} }}
                 fn main() {{ let _ = {view}(spawn Worker, on_full: .{variant}); }}"
            ));
            assert_eq!(output.errors.len(), 1, "{:?}", output.errors);
            assert_eq!(output.errors[0].kind, TypeErrorKind::SenderAdmission);
        }
    }
}

#[test]
fn on_full_requires_a_literal_even_for_an_on_full_binding() {
    let output = check_source(
        r"actor Worker { receive fn note() {} }
        fn main() {
            let p: OnFull = .Reject;
            let _ = mailbox(spawn Worker, on_full: p).note();
        }",
    );
    assert_eq!(output.errors.len(), 1, "{:?}", output.errors);
    let error = &output.errors[0];
    assert_eq!(error.kind, TypeErrorKind::SenderAdmission);
    assert!(error.message.contains("literal `.Reject`"), "{error:?}");
}

#[test]
fn retired_sender_witnesses_explain_both_admission_choices() {
    for witness in ["WaitSend", "DropNewestSend"] {
        let output = check_source(&format!(
            "actor Worker {{ receive fn note() {{}} }}
             fn submit(m: ActorMailbox<Worker, {witness}>) {{}}"
        ));
        assert_eq!(output.errors.len(), 1, "{:?}", output.errors);
        let error = &output.errors[0];
        assert_eq!(error.kind, TypeErrorKind::SenderAdmission);
        assert!(error.message.contains(witness), "{error:?}");
        assert!(
            error
                .suggestions
                .iter()
                .any(|help| help.contains("DeclaredSend")
                    && help.contains("RejectSend")
                    && help.contains("omit")),
            "{error:?}"
        );
    }
}

#[test]
fn retired_sender_names_still_resolve_to_user_types() {
    let output = check_source(
        r"type WaitSend { value: i64; }
        type DropNewestSend { value: i64; }
        fn sum(a: WaitSend, b: DropNewestSend) -> i64 { a.value + b.value }",
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
}

#[test]
fn submission_effects_follow_the_destination_and_recovery_view() {
    use SuspensionEffect::{MaySuspend, Never};
    let source = r"
        actor Gate { mailbox 1; receive fn take() {} }
        actor Implicit { receive fn take() {} }
        actor Unlimited { mailbox unbounded; receive fn take() {} }
        actor Quick { mailbox { capacity: 1; overflow: fail; } receive fn take() {} }
        fn main() {
            let gate = spawn Gate;
            let implicit = mailbox(spawn Implicit);
            let unlimited = mailbox(spawn Unlimited);
            let _ = implicit.take();
            let _ = unlimited.take();
            let quick = spawn Quick;
            let alias = mailbox(quick);
            let tight = mailbox(gate, on_full: .Reject);
            let ordinary = mailbox(gate);
            let lambda = actor |n: i64| { let _ = n; };
            let send = mailbox(lambda);
            let _ = send(1);
            let _ = lambda(2);
            let _ = alias.take();
            let _ = policy(quick).take();
            let _ = ordinary.take();
            match tight.take() {
                .Err(ActorError.Rejected(f)) => { let _ = f.message.retry(); }
                _ => {}
            }
            match tight.take() {
                .Err(ActorError.Rejected(g)) => { let _ = g.message.to(ordinary); }
                _ => {}
            }
            match ordinary.take() {
                .Err(ActorError.Rejected(h)) => { let _ = h.message.to(tight); }
                _ => {}
            }
        }";
    let output = check_source(source);
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    for (call, expected) in [
        ("send(1)", MaySuspend),
        ("implicit.take()", MaySuspend),
        ("unlimited.take()", Never),
        ("lambda(2)", MaySuspend),
        ("alias.take()", Never),
        ("policy(quick).take()", MaySuspend),
        ("ordinary.take()", MaySuspend),
        ("tight.take()", Never),
        ("f.message.retry()", Never),
        ("g.message.to(ordinary)", MaySuspend),
        ("h.message.to(tight)", Never),
    ] {
        let start = source.find(call).unwrap();
        let key = crate::check::SpanKey::in_module(&(start..start + call.len()), 0);
        assert_eq!(
            output.suspension_effects.calls.get(&key),
            Some(&expected),
            "{call}"
        );
    }
}

#[test]
fn a_coalesce_key_names_a_receive_parameter_with_a_key_type() {
    let output = check_source(
        "actor Worker {\n    mailbox { capacity: 1; overflow: coalesce(id); fallback: drop_new; }\n    receive fn update(id: i64, value: i64) {}\n}\n\nfn main() {\n    let _ = spawn Worker;\n}\n",
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);

    let unknown = check_source(
        "actor Worker {\n    mailbox { capacity: 1; overflow: coalesce(missing); fallback: drop_new; }\n    receive fn update(id: i64, value: i64) {}\n}\n\nfn main() {\n    let _ = spawn Worker;\n}\n",
    );
    assert!(
        unknown
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::CoalesceKey),
        "{:?}",
        unknown.errors
    );

    let untypeable = check_source(
        "actor Worker {\n    mailbox { capacity: 1; overflow: coalesce(pause); fallback: drop_new; }\n    receive fn update(pause: duration) {}\n}\n\nfn main() {\n    let _ = spawn Worker;\n}\n",
    );
    assert!(
        untypeable
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::CoalesceKey),
        "{:?}",
        untypeable.errors
    );
}

#[test]
fn actor_and_supervisor_interceptors_consume_their_call() {
    let output = check_source(
        r"
actor Worker {
    #[intercept]
    fn guard(call: Call<Self>) -> Outcome<Self> {
        let name = call.handler_name();
        call.proceed()
    }
    receive fn process(value: string) -> string { value }
}
supervisor Group {
    #[intercept]
    fn observe<A>(call: Call<A>) -> Outcome<A> {
        let result = call.proceed();
        let failed = result.failed();
        result
    }
    child worker: Worker;
}
fn main() {}
",
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
}

#[test]
fn interceptor_tokens_cannot_escape_through_generic_calls_or_captures() {
    for (name, body) in [
        ("generic call", "forward(call).proceed()"),
        ("capture", "let later = || call.proceed(); later()"),
        ("collection", "let pending = [call]; panic(\"unreachable\")"),
    ] {
        let source = format!(
            r"
fn forward<T>(consume value: T) -> T {{ value }}
actor Worker {{
    #[intercept]
    fn guard(call: Call<Self>) -> Outcome<Self> {{ {body} }}
    receive fn value() -> i64 {{ 42 }}
}}
fn main() {{}}
"
        );
        let checked = check_source(&source);
        assert!(
            checked
                .errors
                .iter()
                .any(|error| error.kind == TypeErrorKind::InterceptEscape),
            "{name}: {:?}",
            checked.errors
        );
    }
}

/// Peer acquisition uses the discovered identity; credentials belong to admission.
#[test]
fn node_peer_selects_a_typed_node_identity() {
    let valid = check_source("fn acquire(id: NodeId) { let _ = Node.peer(id); } fn main() {}");
    assert!(valid.errors.is_empty(), "{:?}", valid.errors);
    let invalid = check_source("fn main() { let _ = Node.peer(\"credential\"); }");
    assert!(
        invalid
            .errors
            .iter()
            .any(|error| error.message.contains("NodeId")),
        "{:?}",
        invalid.errors
    );
}

/// Completions offer `.retry()` and `.to(actor)` from `recovery_methods`; the
/// checker types the same calls, so the published results are the checked ones.
#[test]
fn published_recovery_signatures_are_the_types_the_checker_gives() {
    let source = r#"actor Worker {
    receive fn process(value: string) {}
}

fn main() {
    let worker = mailbox(spawn Worker, on_full: .Reject);
    let backup = spawn Worker;
    match worker.process("work") {
        .Ok(delivery) => {}
        .Err(ActorError.Rejected(rejected)) => {
            let _ = rejected.message.to(backup);
        }
        .Err(_) => {}
    }
    match worker.process("again") {
        .Ok(delivery) => {}
        .Err(ActorError.Rejected(rejected)) => {
            let _ = rejected.message.retry();
        }
        .Err(_) => {}
    }
}
"#;
    let output = check_source(source);
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    let type_at = |text: &str| {
        let start = source.find(text).expect("expression");
        output
            .expr_types
            .get(&crate::check::SpanKey::in_module(
                &(start..start + text.len()),
                0,
            ))
            .unwrap_or_else(|| panic!("`{text}` has a checked type"))
            .clone()
    };
    let message = type_at("rejected.message");
    let methods = crate::actor_delivery::recovery_methods(&message);
    let published = |name: &str| {
        methods
            .iter()
            .find(|method| method.name == name)
            .unwrap_or_else(|| panic!("`{name}` is published"))
    };
    assert_eq!(
        type_at("rejected.message.retry()"),
        published("retry").result
    );
    assert_eq!(
        type_at("rejected.message.to(backup)"),
        published("to").result
    );
}

#[test]
fn declared_actor_outputs_require_send_at_the_call() {
    for (declaration, subject) in [
        (
            "receive fn next() -> Generator<i64, ()> { gen { yield 7; } }",
            "reply",
        ),
        (
            "receive gen fn next() -> Generator<i64, ()> { yield gen { yield 7; }; }",
            "stream item",
        ),
        (
            "receive gen fn next() -> Rc<i64> { yield Rc.new(7); }",
            "stream item",
        ),
    ] {
        let source = format!(
            "actor Source {{ {declaration} }} fn main() {{ let source = spawn Source; let _ = source.next(); }}"
        );
        let output = check_source(&source);
        assert_eq!(output.errors.len(), 1, "{:?}", output.errors);
        let error = &output.errors[0];
        assert_eq!(&source[error.span.clone()], "source.next()");
        assert!(
            error
                .message
                .starts_with(&format!("E_DUPLEX_NON_SEND: actor {subject} type")),
            "{error:?}"
        );
    }
}

#[test]
fn mailbox_controls_require_an_actor_context_in_main() {
    for call in [
        "set_capacity(1)",
        "set_waiters(0)",
        "set_limits(1, 0)",
        "capacity()",
        "waiters()",
    ] {
        let output = check_source(&format!("fn main() {{ let _ = Mailbox.{call}; }}"));
        assert_eq!(output.errors.len(), 1, "{call}: {:?}", output.errors);
        assert_eq!(
            output.errors[0].kind.as_kind_str(),
            "E_ACTOR_CONTEXT_REQUIRED"
        );
    }
}

#[test]
fn mailbox_controls_have_typed_results_in_actors_and_helpers() {
    let output = check_source(
        "fn adjust() -> Result<(), MailboxError> { Mailbox.set_limits(waiters: 0, capacity: 1) }
         actor A {
             mailbox unbounded;
             receive fn f(n: i64) {
                 let a: Result<(), MailboxError> = Mailbox.set_capacity(n);
                 let b: Result<(), MailboxError> = Mailbox.set_waiters(-1);
                 let c: Option<i64> = Mailbox.capacity();
                 let d: Option<i64> = Mailbox.waiters();
             }
         }
         fn main() { let f = actor |n: i64| { let _ = Mailbox.set_limits(n, n); }; }",
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
}

#[test]
fn mailbox_controls_reject_old_spellings_and_invalid_arguments() {
    for call in [
        "mailbox.set_capacity(1)",
        "mailbox.set_waiters(1)",
        "Mailbox.set_limits(1)",
        "Mailbox.set_limits(waiters: 1, waiters: 2)",
        "Mailbox.set_waiters(true)",
        "Mailbox.capacity(1)",
        "__mailbox_limits(3, 1, 1)",
    ] {
        let output = check_source(&format!(
            "actor A {{ receive fn f() {{ let _ = {call}; }} }}"
        ));
        assert!(!output.errors.is_empty(), "{call}");
    }
}

#[test]
fn a_sealed_request_does_not_derive_structural_equality() {
    let output = check_source(
        r"actor Worker {
        receive fn value() -> i64 { 42 }
    }
    fn main() {
        let worker = policy(spawn Worker, on_full: .Reject);
        assert(worker.value() == .Ok(42));
    }",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.kind == TypeErrorKind::NotComparable),
        "{:?}",
        output.errors
    );
}

#[test]
fn bare_actor_error_annotation_explains_the_rejecting_view_request() {
    for (fails, annotation) in [
        ("", "ActorError<Never, _>"),
        ("fails string", "ActorError<string, _>"),
    ] {
        let source = format!(
            "actor C {{ receive fn bump() -> i64 {fails} {{ 1 }} }}
             fn main() {{ let c = policy(spawn C, on_full: .Reject); let r: Result<i64, ActorError> = c.bump();
                          match r {{ .Ok(v) => println(v), .Err(_) => println(0) }} }}"
        );
        let output = check_source(&source);
        assert_eq!(output.errors.len(), 1, "{:?}", output.errors);
        let error = &output.errors[0];
        assert_eq!(error.kind.as_kind_str(), "E_TYPE_MISMATCH");
        assert!(
            error
                .suggestions
                .iter()
                .any(|help| help.contains(annotation) && help.contains("request")),
            "{error:?}"
        );
        let fixed = check_source(&source.replace("ActorError", annotation));
        assert!(fixed.errors.is_empty(), "{:?}", fixed.errors);
    }
}

#[test]
fn bare_calls_share_the_declared_failure_without_a_request() {
    let output = check_source(
        r"actor Worker {
        receive fn first() -> i64 fails string { 1 }
        receive fn second() -> i64 fails string { 2 }
    }
    fn choose(worker: Worker, flag: bool) -> i64 fails ActorError<string> {
        let answer = if flag { worker.first() } else { policy(worker).second() };
        answer?
    }
    fn main() {}",
    );
    assert!(output.errors.is_empty(), "{:?}", output.errors);
}

#[test]
fn mismatched_completion_requests_name_the_handlers() {
    let output = check_source(
        r"actor Worker {
        receive fn first() -> i64 { 1 }
        receive fn second() -> i64 { 2 }
    }
    fn choose(worker: Worker, flag: bool) {
        let view = policy(worker, on_full: .Reject);
        let _ = if flag { view.first() } else { view.second() };
    }
    fn main() {}",
    );
    assert!(
        output
            .errors
            .iter()
            .any(|error| error.message.contains("first") && error.message.contains("second")),
        "{:?}",
        output.errors
    );
}

fn assert_interceptor_waits(source: &str, expected: &[&str]) {
    let output = check_source(source);
    let mut waits = output
        .errors
        .iter()
        .map(|error| {
            assert_eq!(
                error.kind.as_kind_str(),
                "E_INTERCEPT_WAIT",
                "{:#?}",
                output.errors
            );
            error.span.clone()
        })
        .collect::<Vec<_>>();
    waits.sort_by_key(|s| s.start);
    let actual = waits
        .iter()
        .map(|s| source[s.clone()].trim())
        .collect::<Vec<_>>();
    assert_eq!(actual, expected);
}

#[test]
fn interceptor_admission_is_scoped_to_the_authored_send() {
    assert_interceptor_waits(
        r"
        actor Audit { mailbox { capacity: 1; overflow: drop_new; } #[wire] receive fn record(n: i64) {} }
        fn relay(target: Audit) {
            let _ = mailbox(target, on_full: .Reject).record(2);
        }
        actor Worker {
            let audit: Audit;
            #[intercept] fn guard(call: Call<Self>) -> Outcome<Self> {
                match mailbox(audit, on_full: .Reject).record(1) {
                    .Err(.Rejected(f)) => { let _ = f.message.retry(); }
                    _ => {}
                }
                match mailbox(audit).record(2) {
                    .Err(.Rejected(f)) => { let _ = f.message.to(audit); }
                    _ => {}
                }
                relay(audit);
                call.proceed()
            }
            receive fn run() {}
        }
        fn main() {}
    ",
        &["relay(audit)"],
    );
}

#[test]
fn interceptors_reject_each_wait_at_its_expression() {
    let source =
        include_str!("../../../../tests/core-acceptance/cases/check-interceptor-waits.hew");
    assert_interceptor_waits(
        source,
        &[
            "sleep(0ns)",
            "helper()",
            "apply(helper)",
            "select { n from ready() => n, after 0ms => 0 }",
            "fork { 1 }",
            "await child",
            "target.run()",
            "policy(target, on_full: .Reject).run()",
            "mailbox(target).run()",
            "sleep(2ms)",
        ],
    );
}

#[test]
fn interceptor_checks_each_callback_instantiation_across_proceed() {
    let source = r"
fn invoke(f: fn()) { f(); }
fn pure() {}
fn work() { sleep(0ns); }
actor Worker {
    #[intercept]
    fn guard(call: Call<Self>) -> Outcome<Self> {
        invoke(pure);
        invoke(work);
        let outcome = call.proceed();
        invoke(work);
        invoke(pure);
        outcome
    }
    receive fn run() {}
}
fn main() {}
";
    assert_interceptor_waits(source, &["invoke(work)", "invoke(work)"]);
}

#[test]
fn interceptor_checks_generator_pulls_and_releases_with_their_callbacks() {
    let source = r"
gen fn run(f: fn[clone]() -> i64) -> i64 { yield f(); }
fn pure() -> i64 { 3 }
fn work() -> i64 { sleep(1ms); 4 }
actor Worker {
    #[intercept]
    fn guard(call: Call<Self>) -> Outcome<Self> {
        for n in run(pure) { println(n); }
        for n in run(work) { println(n); }
        let _ = run(pure);
        let _ = run(work);
        call.proceed()
    }
    receive fn handle() {}
}
fn main() {}
";
    assert_interceptor_waits(source, &["for n in run(work) { println(n); }", "run(work)"]);
}

#[test]
fn interceptor_cannot_start_or_retry_a_supervised_member() {
    let source = r"
actor Job { let id: i64; receive fn read() -> i64 { id } }
supervisor Jobs { children job: Job max: 1; }
actor Worker {
    #[intercept]
    fn guard(call: Call<Self>) -> Outcome<Self> {
        let jobs = spawn Jobs;
        let attempt = spawn jobs.job { id: 1 };
        match attempt {
            .Err(.Full(keys)) => { let _ = keys.retry(); }
            _ => {}
        }
        call.proceed()
    }
    receive fn handle() {}
}
fn main() {}
";
    assert_interceptor_waits(
        source,
        &["spawn Jobs", "spawn jobs.job { id: 1 }", "keys.retry()"],
    );
}

#[test]
fn interceptor_refusal_consumes_without_suspending() {
    let source = r#"actor Worker {
        #[intercept]
        fn guard(call: Call<Self>) -> Outcome<Self> { call.refuse("denied") }
        receive fn run() {}
    }
    fn main() {}"#;
    let output = check_source(source);
    assert!(output.errors.is_empty(), "{:?}", output.errors);
    assert!(output
        .suspension_effects
        .calls
        .iter()
        .any(|(span, effect)| span.module_idx == 0
            && source[span.start..span.end].trim() == r#"call.refuse("denied")"#
            && *effect == SuspensionEffect::Never));
}

#[test]
fn interceptor_waits_include_trait_dispatch_iteration_and_cleanup() {
    let source = r"
trait Guard { fn proceed(self); }
type Slow { n: i64; }
impl Guard for Slow { fn proceed(self) { sleep(1ms); } }
impl Iterator for Slow {
    type Item = i64;
    fn next(var self) -> Option<i64> { sleep(0ns); .None }
}
gen fn items() -> i64 { yield 1; }
gen fn delayed() -> i64 { sleep(0ns); yield 2; }
type Ticket { output: Option<Sink<i64>>; }
fn discard<T>(consume item: T) {}
actor Worker {
    #[intercept]
    fn guard(call: Call<Self>) -> Outcome<Self> {
        let slow = Slow { n: 0 };
        slow.proceed();
        let wait = || { sleep(0ns); };
        wait();
        for n in slow { println(n); }
        for n in items() { println(n); }
        for n in delayed() { println(n); }
        discard(Ticket { output: .None });
        let _ = Ticket { output: .None };
        call.proceed()
    }
    receive fn run() {}
}
fn main() {}
";
    assert_interceptor_waits(
        source,
        &[
            "slow.proceed()",
            "wait()",
            "for n in slow { println(n); }",
            "for n in delayed() { println(n); }",
            "discard(Ticket { output: .None })",
            "Ticket { output: .None }",
        ],
    );
}

#[test]
fn interceptor_waits_include_temporary_stream_receivers_and_wildcard_patterns() {
    let source = r"
import std.stream;
actor Source {
    receive gen fn items() -> i64 { yield 1; }
}
actor Target {
    receive fn take(consume s: Stream<Result<i64, ActorError<Never>>>) {}
}
gen fn nums() -> i64 { yield 1; }
fn peek(s: Stream<Result<i64, ActorError<Never>>>) {}
actor Worker {
    let src: Source;
    let target: Target;
    #[intercept]
    fn guard(call: Call<Self>) -> Outcome<Self> {
        let _ = src.items().try_recv();
        let _ = stream.from_generator(nums()).try_recv();
        match src.items() { _ => {} }
        match stream.from_generator(nums()) { _ => {} }
        let (_, n) = (src.items(), 2);
        let (_, m) = (nums(), n);
        let _ = (src.items(), m).1;
        peek(src.items());
        match mailbox(target, on_full: .Reject).take(src.items()) {
            .Ok(_) => {}
            .Err(_) => {}
        }
        call.proceed()
    }
    receive fn run() {}
}
fn main() {}
";
    let output = super::collections::check_source_with_stdlib(source);
    let mut waits = output
        .errors
        .iter()
        .map(|error| {
            assert_eq!(
                error.kind.as_kind_str(),
                "E_INTERCEPT_WAIT",
                "{:#?}",
                output.errors
            );
            error.span.clone()
        })
        .collect::<Vec<_>>();
    waits.sort_by_key(|s| s.start);
    let actual = waits
        .iter()
        .map(|s| source[s.clone()].trim())
        .collect::<Vec<_>>();
    assert_eq!(
        actual,
        &[
            "src.items().try_recv()",
            "stream.from_generator(nums()).try_recv()",
            "src.items()",
            "stream.from_generator(nums())",
            "src.items()",
            "(src.items(), m).1",
            "src.items()",
            "mailbox(target, on_full: .Reject).take(src.items())",
        ]
    );
}

#[test]
fn interceptor_groups_destructured_cleanup_but_preserves_nested_calls() {
    let source = r"
type Ticket { output: Option<Sink<i64>>; }
fn pair() -> (Ticket, Ticket) { (Ticket { output: .None }, Ticket { output: .None }) }
type Slow {}
impl Slow { fn again(self) -> Slow { sleep(0ns); self } }
fn delayed() -> Slow { sleep(0ns); Slow {} }
actor Worker {
    #[intercept]
    fn guard(call: Call<Self>) -> Outcome<Self> {
        let (left, right) = pair();
        let _ = delayed().again();
        call.proceed()
    }
    receive fn run() {}
}
fn main() {}
";
    assert_interceptor_waits(source, &["pair()", "delayed()", "delayed().again()"]);
}

#[test]
fn trace_identifiers_are_opaque_and_context_fields_are_read_only() {
    for body in [
        "let _ = t.trace_id.value;",
        "let _ = t.span_id.value;",
        "let _ = TraceId { value: (0, 0) };",
        "let _ = SpanId { value: 0 };",
        "let _ = TraceContext { trace_id: t.trace_id, span_id: t.span_id, parent_span_id: t.span_id };",
        "t.span_id = t.parent_span_id;",
        "t.trace_id = t.trace_id;",
        "t.parent_span_id = t.span_id;",
    ] {
        let output = check_source(&format!("fn edit(var t: TraceContext) {{ {body} }} fn main() {{}}"));
        assert!(output.errors.iter().any(|e| matches!(e.kind, TypeErrorKind::TraceContext)), "{body} {:#?}", output.errors);
    }
    for field in ["trace_id_hi", "trace_id_lo"] {
        let output = check_source(&format!(
            "fn read(t: TraceContext) {{ let _ = t.{field}; }} fn main() {{}}"
        ));
        assert!(
            output
                .errors
                .iter()
                .any(|e| e.kind.as_kind_str() == "E_UNDEFINED_FIELD"),
            "{field} {:#?}",
            output.errors
        );
    }
}

#[test]
fn metadata_scope_resolves_same_typed_keys_and_infers_lookup() {
    let output = check_source(
        r#"
        const TENANT: MetaKey<i64> = MetaKey.new();
        const REGION: MetaKey<i64> = MetaKey.new();
        actor Worker {
            #[intercept]
            fn guard(call: Call<Self>) -> Outcome<Self> {
                let time_left: Option<duration> = deadline_remaining();
                let tenant: Option<i64> = call.meta(TENANT);
                let region: Option<i64> = call.meta(REGION);
                call.proceed()
            }
            receive fn value() -> i64 { 1 }
        }
        fn main() {
            let worker = spawn Worker;
            let n: i64 = with (TENANT: 2, REGION: 3) {
                with (TENANT: 4) { worker.value().expect("reply") }
            };
        }"#,
    );
    assert!(output.errors.is_empty(), "{:#?}", output.errors);
}

#[test]
fn metadata_disallows_local_keys_duplicates_and_wrong_schemas() {
    for (source, expected) in [
        (
            r#"fn main() { let k = "tenant"; with (k: 1) {} ; }"#,
            "E_META_KEY",
        ),
        ("fn main() { let key = MetaKey.new(); }", "E_META_KEY"),
        ("fn main() { let key = MetaKey<i64> {}; }", "E_META_KEY"),
        (
            "fn main() { let key: MetaKey<i64> = MetaKey {}; }",
            "E_META_KEY",
        ),
        (
            "fn key() -> MetaKey<i64> { MetaKey {} } fn main() {}",
            "E_META_KEY",
        ),
        (
            "fn take(k: MetaKey<i64>) {} fn main() { take(MetaKey<i64> {}); }",
            "E_META_KEY",
        ),
        (
            "const GROUP: (MetaKey<i64>, i64) = (MetaKey {}, 1); fn main() {}",
            "E_META_KEY",
        ),
        (
            "const KEY: MetaKey<i64> = MetaKey.new(0); fn main() {}",
            "E_META_KEY",
        ),
        (
            "const KEY: MetaKey<i64> = MetaKey.new(); fn main() { with (KEY: 1, KEY: 2) {}; }",
            "E_META_DUPLICATE",
        ),
        (
            r#"const KEY: MetaKey<i64> = MetaKey.new(); fn main() { with (KEY: "tenant") {}; }"#,
            "E_TYPE_MISMATCH",
        ),
        (
            "type Untagged { id: i64; } const KEY: MetaKey<Untagged> = MetaKey.new(); fn main() {}",
            "E_META_SCHEMA",
        ),
    ] {
        let output = check_source(source);
        assert!(
            output
                .errors
                .iter()
                .any(|e| e.kind.as_kind_str() == expected),
            "{source} {:#?}",
            output.errors
        );
    }
}

#[test]
fn metadata_identity_separates_declarations_from_wire_schemas() {
    let key = |source: &str| {
        let output = check_source(source);
        assert!(output.errors.is_empty(), "{:#?}", output.errors);
        *output.metadata_keys.values().next().unwrap()
    };
    let first = key("const ONE: MetaKey<i64> = MetaKey.new(); fn main() {}");
    let second = key("const TWO: MetaKey<i64> = MetaKey.new(); fn main() {}");
    let changed = key("const ONE: MetaKey<string> = MetaKey.new(); fn main() {}");
    assert_eq!(first.identity, changed.identity);
    assert_ne!(first.schema, changed.schema);
    assert_ne!(first.identity, second.identity);
    assert_eq!(first.schema, second.schema);
}

#[test]
fn metadata_wire_schema_tracks_tags_and_payloads() {
    let schema = |field: &str| {
        let output = check_source(&format!("#[wire] type Region {{ {field}; }} const KEY: MetaKey<Region> = MetaKey.new(); fn main() {{}}"));
        assert!(output.errors.is_empty(), "{:#?}", output.errors);
        output.metadata_keys.values().next().unwrap().schema
    };
    // Same-typed fields that exchange numbers would swap their values.
    assert_ne!(
        schema("low: i64 @1; high: i64 @2"),
        schema("low: i64 @2; high: i64 @1")
    );
    let initial = schema("number: i64 @1");
    assert_eq!(initial, schema("number: i64 @1"));
    assert_ne!(initial, schema("id: i64 @1"));
    assert_ne!(initial, schema("number: i64 @2"));
    assert_ne!(initial, schema("number: string @1"));
}

#[test]
fn mailbox_declarations_check_each_constant_before_spawn() {
    for limits in [
        "capacity: BASE - 4; waiters: n;",
        "capacity: n; waiters: BASE - 5;",
        "capacity: BASE * 1073741824;",
        "capacity: BASE; waiters: 1 / 0;",
    ] {
        let output = check_source(&format!(
            "actor Gate {{ let n: i64; mailbox {{ {limits} }} receive fn run() {{}} }}
             const BASE: i64 = 4; fn main() {{}}"
        ));
        assert!(
            output
                .errors
                .iter()
                .any(|e| matches!(e.kind, TypeErrorKind::MailboxBound)),
            "{limits}: {:?}",
            output.errors
        );
    }
    for limits in ["true", "state", "late"] {
        let output = check_source(&format!(
            "actor Gate {{ var state: i64; let late: i64; init() {{ late = 3; }} mailbox {limits}; receive fn run() {{}} }}
             fn main() {{}}"
        ));
        assert!(!output.errors.is_empty(), "{limits}");
    }
}

#[test]
fn delivery_view_arguments_and_timer_options() {
    for (call, expected) in [
        ("mailbox(1)", TypeErrorKind::ActorRequired),
        ("policy(self, .Reject)", TypeErrorKind::DeliveryArguments),
        (
            "mailbox(self, full: .Reject)",
            TypeErrorKind::NamedArgUnknown,
        ),
        (
            "mailbox(self, 1s, overdue: 2s)",
            TypeErrorKind::DeliveryArguments,
        ),
        (
            "mailbox(self, after: 1s, late: 2s)",
            TypeErrorKind::NamedArgUnknown,
        ),
        (
            "mailbox(self, after: 1s, after: 2s)",
            TypeErrorKind::NamedArgDuplicate,
        ),
        ("mailbox(self, overdue: 1s)", TypeErrorKind::NamedArgMissing),
    ] {
        let output = check_source(&format!(
            "actor Clock {{ receive fn arm() {{ let _ = {call}; }} }} fn main() {{}}"
        ));
        assert!(
            output.errors.iter().any(|error| error.kind == expected),
            "{call}: {:?}",
            output.errors
        );
    }
}

#[test]
fn returned_messages_and_requests_reject_other_operations() {
    for view in ["mailbox", "policy"] {
        let output = check_source(&format!(
            "actor Worker {{ receive fn tick() {{}} }}
             fn main() {{
                 match {view}(spawn Worker, on_full: .Reject).tick() {{
                     .Err(ActorError.Rejected(f)) => {{ let _ = f.message.again(); }}
                     _ => {{}}
                 }}
             }}"
        ));
        assert!(
            output
                .errors
                .iter()
                .any(|error| error.kind == TypeErrorKind::MessageRecovery),
            "{view}: {:?}",
            output.errors
        );
    }
}

#[test]
fn interceptor_declarations_and_method_calls() {
    for (source, expected) in [
        ("actor W { #[intercept] fn guard() {} }", TypeErrorKind::InterceptSignature),
        ("actor W {} supervisor S { #[intercept] fn guard() {} child w: W; }", TypeErrorKind::InterceptSignature),
        ("actor W { #[intercept] #[intercept] fn guard(call: Call<Self>) -> Outcome<Self> { call.proceed() } }", TypeErrorKind::DuplicateHook),
        ("actor W { #[intercept] fn guard(call: Call<Self>) -> Outcome<Self> { call.proceed(2) } }", TypeErrorKind::ArityMismatch),
    ] {
        let output = check_source(source);
        assert!(output.errors.iter().any(|error| error.kind == expected), "{source}: {:?}", output.errors);
    }
}

#[test]
fn lambda_views_use_the_same_call_syntax_as_handles() {
    for (method, expected) in [
        ("send", TypeErrorKind::LambdaActorSend),
        ("foo", TypeErrorKind::UndefinedMethod),
    ] {
        let output = check_source(&format!(
            "fn main() {{ let w = actor |n: i64| {{}}; let _ = mailbox(w).{method}(1); }}"
        ));
        assert!(
            output.errors.iter().any(|error| error.kind == expected),
            "{method}: {:?}",
            output.errors
        );
    }
}
