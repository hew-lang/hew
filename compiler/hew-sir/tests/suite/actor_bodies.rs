//! Actor methods, lifecycle hooks and generator receives are private actor
//! bodies entered with the exclusive state seat. A malformed body shape is
//! refused by the verifier, never realized by a later stage.

use hew_hir::{lower_program_host_target, ResolutionCtx};
use hew_sir::{
    verify_module, BoundaryDecision, SemCallableKind, SemModule, SemOpKind, SemParamPassing,
    SemTerminator, SirDiagnosticKind, SirLoweringStatus,
};
use hew_types::{module_registry::ModuleRegistry, Checker};

const COUNTER: &str = r#"actor Counter {
    var count: i64 = 0;
    var label: string = "count";
    fn describe(prefix: string) -> string {
        prefix + label
    }
    fn bump(by: i64) {
        count = count + by;
    }
    receive fn increment(by: i64) {
        bump(by);
        println(describe(label));
    }
    #[on(start)]
    fn started() {
        count = 1;
    }
    #[on(stop)]
    fn stopping() {
        println(label);
    }
}

fn main() {
    let counter = spawn Counter;
    let _ = counter.increment(2);
    stop(counter);
    stopped(counter);
}
"#;

fn lower_source(source: &str) -> SemModule {
    let parsed = hew_parser::parse(source);
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    let mut checker = Checker::new(ModuleRegistry::new(Vec::new()));
    let facts = checker.check_program(&parsed.program);
    assert!(facts.errors.is_empty(), "{:?}", facts.errors);
    let hir = lower_program_host_target(&parsed.program, &facts, &ResolutionCtx);
    assert!(hir.diagnostics.is_empty(), "{:?}", hir.diagnostics);
    let lowered = hew_sir::lower_module(&hir.module, &facts);
    for status in &lowered.statuses {
        assert!(
            !matches!(status.status, SirLoweringStatus::Failed { .. }),
            "{}: {:?}",
            status.name,
            status.status
        );
    }
    let errors = verify_module(&lowered.module);
    assert!(errors.is_empty(), "{errors:#?}");
    lowered.module
}

fn body_named(module: &SemModule, suffix: &str) -> hew_sir::CallableId {
    module
        .callables
        .iter()
        .find(|callable| callable.symbol.ends_with(suffix))
        .unwrap_or_else(|| panic!("no callable ends with {suffix}"))
        .id
}

#[test]
fn methods_and_hooks_are_private_bodies_of_their_actor() {
    let module = lower_source(COUNTER);
    let actor = &module.actors[0];
    let method = body_named(&module, "method_describe");
    let start = body_named(&module, "hook_started");
    let stop = body_named(&module, "hook_stopping");
    assert!(actor.methods.contains(&method));
    assert_eq!(actor.start, Some(start));
    assert_eq!(actor.stop, vec![stop]);
    let describe = module.callable(method).unwrap();
    assert_eq!(describe.kind, SemCallableKind::HewActor(actor.id));
    assert_eq!(
        describe.signature.params[0].passing,
        SemParamPassing::BorrowMut
    );
    // The method appends to its prefix, independently of the state loan.
    assert_eq!(
        describe.signature.params[1].passing,
        SemParamPassing::Consume
    );
    let handler = module
        .functions
        .iter()
        .find(|function| function.callable == actor.handlers[0].callable)
        .unwrap();
    let seats: Vec<_> = handler
        .blocks
        .iter()
        .filter_map(|block| match &block.terminator {
            SemTerminator::Call { callee, args, .. } if actor.methods.contains(callee) => {
                Some(args[0].clone())
            }
            _ => None,
        })
        .collect();
    assert_eq!(seats.len(), 2, "both method calls lend the state seat");
    assert!(seats.iter().all(|seat| {
        seat.decision == BoundaryDecision::BorrowMut
            && seat.operand.value == handler.params[0].value
    }));
}

#[test]
fn mailbox_bounds_must_fit_the_signed_spawn_abi_together() {
    let mut module = lower_source(COUNTER);
    for (capacity, waiters) in [
        (Some(0), Some(1)),
        (Some(u32::MAX), Some(1)),
        (Some(1), Some(u32::MAX)),
        (None, Some(0)),
        (Some(1), None),
    ] {
        module.actors[0].mailbox_capacity = capacity;
        module.actors[0].mailbox_waiters = waiters;
        assert!(
            verify_module(&module).iter().any(|diagnostic| {
                matches!(&diagnostic.kind, SirDiagnosticKind::InvalidTerminator { reason }
                if reason.contains("mailbox bounds"))
            }),
            "{capacity:?}, {waiters:?}"
        );
    }
}

#[test]
fn private_method_cannot_read_a_field_omitted_from_its_input_contract() {
    let mut module = lower_source(COUNTER);
    let describe = body_named(&module, "method_describe");
    // The caller may leave an omitted field uninitialized. The body must
    // verify with either incoming state, including at a forwarded call.
    module.actors[0]
        .method_fields
        .get_mut(&describe)
        .unwrap()
        .clear();
    assert!(verify_module(&module).iter().any(|diagnostic| {
        diagnostic.callable == Some(describe)
            && matches!(diagnostic.kind, SirDiagnosticKind::OwnershipLifetime { .. })
    }));
}

#[test]
fn service_acquisition_cannot_reuse_a_local_suspend_contract() {
    let mut module = lower_source(COUNTER);
    let main = body_named(&module, "main");
    let actor = module.actors[0].id;
    let kind = module
        .functions
        .iter_mut()
        .find(|function| function.callable == main)
        .unwrap()
        .blocks
        .iter_mut()
        .find_map(|block| match &mut block.terminator {
            SemTerminator::Suspend { kind, .. } => Some(kind),
            _ => None,
        })
        .expect("main observes actor completion");
    *kind = hew_sir::SuspendKind::ServiceAcquire {
        actor,
        operation: hew_types::runtime_call::ServiceOp::Receive,
    };
    assert!(verify_module(&module).iter().any(|diagnostic| matches!(
        &diagnostic.kind,
        SirDiagnosticKind::InvalidTerminator { reason }
            if reason.contains("ServiceAcquire {")
                && reason.contains("no matching input/result/resume contract")
    )));
}

#[test]
fn a_body_returning_an_owned_state_field_copies_it_out_of_the_seat() {
    const SOURCE: &str = r#"actor Ledger {
    var label: string = "ledger";
    fn describe() -> string {
        label
    }
    receive fn show() -> string {
        describe()
    }
    receive fn raw() -> string {
        label
    }
}

fn main() {
    let ledger = spawn Ledger;
    match ledger.show() {
        .Ok(label) => println(label),
        .Err(_) => panic("show failed"),
    }
    stop(ledger);
    stopped(ledger);
}
"#;
    let module = lower_source(SOURCE);
    for suffix in ["method_describe", "Ledger__raw"] {
        let id = body_named(&module, suffix);
        let body = module
            .functions
            .iter()
            .find(|function| function.callable == id)
            .unwrap();
        let mut copies = 0;
        let mut takes = 0;
        for block in &body.blocks {
            for op in block.operations() {
                match op.kind {
                    hew_sir::SemOpKind::LoadCopy { .. } => copies += 1,
                    hew_sir::SemOpKind::LoadTake { .. } => takes += 1,
                    _ => {}
                }
            }
        }
        assert_eq!((copies, takes), (1, 0), "{suffix} must copy the field out");
    }
}

#[test]
fn verifier_refuses_a_method_call_that_consumes_the_state_seat() {
    let mut module = lower_source(COUNTER);
    let actor = module.actors[0].clone();
    let handler = module
        .functions
        .iter_mut()
        .find(|function| function.callable == actor.handlers[0].callable)
        .unwrap();
    let mut changed = false;
    for block in &mut handler.blocks {
        if let SemTerminator::Call { callee, args, .. } = &mut block.terminator {
            if actor.methods.contains(callee) {
                args[0].decision = BoundaryDecision::Move;
                changed = true;
                break;
            }
        }
    }
    assert!(changed);
    let diagnostics = verify_module(&module);
    assert!(
        diagnostics.iter().any(|diagnostic| matches!(
            &diagnostic.kind,
            SirDiagnosticKind::InvalidOperation { reason, .. }
                if reason.contains("expected BorrowMut")
        )),
        "{diagnostics:#?}"
    );
}

#[test]
fn verifier_refuses_a_method_whose_seat_is_not_exclusive() {
    let mut module = lower_source(COUNTER);
    let method = body_named(&module, "method_bump");
    let callable = module
        .callables
        .iter_mut()
        .find(|callable| callable.id == method)
        .unwrap();
    callable.signature.params[0].passing = SemParamPassing::Consume;
    let diagnostics = verify_module(&module);
    assert!(
        diagnostics.iter().any(|diagnostic| matches!(
            &diagnostic.kind,
            SirDiagnosticKind::InvalidTerminator { reason }
                if reason.contains("exclusive state ABI")
        )),
        "{diagnostics:#?}"
    );
}

#[test]
fn verifier_refuses_a_method_call_from_another_actor() {
    let mut module = lower_source(COUNTER);
    let actor = module.actors[0].clone();
    let method = body_named(&module, "method_bump");
    // Detach the method from its actor: the same call now names a body the
    // caller does not own.
    module.actors[0].methods.retain(|body| *body != method);
    module.actors[0]
        .handlers
        .retain(|handler| handler.callable != actor.handlers[0].callable);
    let diagnostics = verify_module(&module);
    assert!(
        diagnostics.iter().any(|diagnostic| matches!(
            &diagnostic.kind,
            SirDiagnosticKind::InvalidOperation { reason, .. }
                if reason.contains("outside SIR's default HewDirect ABI domain")
        )),
        "{diagnostics:#?}"
    );
}

const STREAM: &str = r"actor Source {
    var base: i64 = 10;
    receive gen fn items(count: i64) -> i64 {
        for index in 0 .. count {
            base = base + 1;
            yield base + index;
        }
    }
}

fn main() {
    let source = spawn Source;
    for item in source.items(3) {
        if let .Ok(value) = item { println(value); }
    }
    stop(source);
    stopped(source);
}
";

#[test]
fn stream_producers_yield_into_the_request_sink_and_update_live_state() {
    let module = lower_source(STREAM);
    let actor = &module.actors[0];
    let handler = &actor.handlers[0];
    assert_eq!(
        handler.stream.as_ref().unwrap().user_facing().to_string(),
        "Result<i64, ActorError>"
    );
    assert_eq!(handler.return_ty, hew_types::ResolvedTy::Unit);
    let sink = handler.params.last().unwrap();
    assert_eq!(hew_sir::sink_element(sink), handler.stream.as_ref());
    let producer = module
        .callable(handler.callable)
        .expect("producer callable");
    assert_eq!(
        producer.signature.params.last().unwrap().passing,
        SemParamPassing::Consume,
        "the sink is owned by the producer turn"
    );
    let body = module
        .functions
        .iter()
        .find(|function| function.callable == handler.callable)
        .unwrap();
    let sends: Vec<_> = body
        .blocks
        .iter()
        .filter_map(|block| match &block.terminator {
            SemTerminator::Suspend {
                kind: hew_sir::SuspendKind::StreamSend { .. },
                inputs,
                resumes,
                ..
            } => Some((inputs.clone(), resumes.len())),
            _ => None,
        })
        .collect();
    assert_eq!(sends.len(), 1);
    let (inputs, resumes) = &sends[0];
    assert_eq!(
        *resumes, 3,
        "an accepted send, a closed consumer and a passed write deadline each resume"
    );
    assert_eq!(inputs[0].decision, BoundaryDecision::Borrow);
    assert_eq!(inputs[0].operand.value, body.params.last().unwrap().value);
    assert_eq!(inputs[1].decision, BoundaryDecision::Move);
    // A producer owns the actor turn and writes `base` in the live state.
    assert!(body
        .blocks
        .iter()
        .flat_map(hew_sir::SemBlock::operations)
        .any(|op| matches!(
            op.kind,
            hew_sir::SemOpKind::StoreAssign { place, .. }
                if body.places.iter().any(|declaration| declaration.id == place
                    && matches!(declaration.origin, hew_sir::PlaceOrigin::ActorState { .. }))
        )));
    let main = module
        .functions
        .iter()
        .find(|function| Some(function.callable) == module.entry_callable)
        .unwrap();
    assert!(main
        .blocks
        .iter()
        .flat_map(hew_sir::SemBlock::operations)
        .any(|op| matches!(op.kind, hew_sir::SemOpKind::StreamPipe { .. })));
    assert!(main.blocks.iter().any(|block| matches!(
        block.terminator,
        SemTerminator::ActorCall {
            operation: hew_sir::ActorOperation::StreamStart { .. },
            ..
        }
    )));
    assert!(main.blocks.iter().any(|block| matches!(
        block.terminator,
        SemTerminator::Suspend {
            kind: hew_sir::SuspendKind::StreamNext { park: true },
            ..
        }
    )));
}

#[test]
fn verifier_refuses_a_stream_send_that_keeps_its_element() {
    let mut module = lower_source(STREAM);
    let handler = module.actors[0].handlers[0].callable;
    let body = module
        .functions
        .iter_mut()
        .find(|function| function.callable == handler)
        .unwrap();
    let mut changed = false;
    for block in &mut body.blocks {
        if let SemTerminator::Suspend {
            kind: hew_sir::SuspendKind::StreamSend { .. },
            inputs,
            ..
        } = &mut block.terminator
        {
            inputs[1].decision = BoundaryDecision::Borrow;
            changed = true;
        }
    }
    assert!(changed);
    let diagnostics = verify_module(&module);
    assert!(
        diagnostics.iter().any(|diagnostic| matches!(
            &diagnostic.kind,
            SirDiagnosticKind::InvalidTerminator { reason }
                if reason.contains("StreamSend")
        )),
        "{diagnostics:#?}"
    );
}

#[test]
fn verifier_refuses_a_notification_hook_with_a_scalar_payload() {
    for exit_hook in [true, false] {
        let mut module = lower_source(COUNTER);
        let actor = &mut module.actors[0];
        let hook = actor.stop.pop().expect("counter stop hook");
        if exit_hook {
            actor.exit = Some(hook);
        } else {
            actor.down = Some(hook);
        }
        let callable = module
            .callables
            .iter_mut()
            .find(|callable| callable.id == hook)
            .unwrap();
        callable.signature.params.push(hew_sir::SemAbiParam {
            ty: hew_types::ResolvedTy::I64,
            passing: SemParamPassing::ReadOnly,
            caller_visible_projection: false,
        });
        let diagnostics = verify_module(&module);
        assert!(
            diagnostics.iter().any(|diagnostic| matches!(
                &diagnostic.kind,
                SirDiagnosticKind::InvalidTerminator { reason }
                    if reason.contains("lifecycle hook signature differs")
            )),
            "{diagnostics:#?}"
        );
    }
}

#[test]
fn lifecycle_target_temporaries_end_before_scope_recovery_joins() {
    lower_source(
        r"actor Worker { receive fn ping() {} }
fn main() {
    let worker = spawn Worker;
    scope {
        stop(worker);
        stopped(worker);
    } handle failure {
        match failure {
            .Fault { message } => println(message),
            .Deadline { message } => println(message),
        }
    };
    stopped(worker);
}
",
    );
}

/// Only a scope with children or a deadline exists at run time, whatever else
/// its function does, and it hangs from its nearest remaining ancestor.
#[test]
fn only_scopes_with_children_or_a_deadline_remain() {
    let module = lower_source(
        r"fn leaf(n: i64) -> i64 { n }
fn recovers(n: i64) -> i64 {
    if n < 0 { return scope { 100 / n } handle failure { 0 }; }
    n
}
fn forks(n: i64) -> i64 {
    scope {
        let inner = scope { let t = fork leaf(n); await t };
        inner + scope within 1s { 100 / n }
    } handle failure { 0 }
}
fn main() { println(recovers(1) + forks(2)); }
",
    );
    let scopes = |name: &str| -> Vec<_> {
        let body = body_named(&module, name);
        module
            .functions
            .iter()
            .find(|function| function.callable == body)
            .expect("the callable has a body")
            .blocks
            .iter()
            .flat_map(hew_sir::SemBlock::operations)
            .filter_map(|op| match &op.kind {
                SemOpKind::TaskScopeEnter {
                    parent, duration, ..
                } => Some((*parent, duration.is_some())),
                _ => None,
            })
            .collect()
    };
    assert_eq!(scopes("recovers"), []);
    assert_eq!(scopes("forks"), [(None, false), (None, true)]);
}

#[test]
fn waiting_submission_target_temporaries_end_before_deadline_recovery_joins() {
    lower_source(
        r#"actor Probe {
    receive fn run() {
        println("other-actor");
    }
}

actor Sink {
    mailbox 1;
    receive fn hold(me: Sink, driver: Driver, probe: Probe) {
        let _ = mailbox(driver, on_full: .Reject).run(me, probe);
        sleep(500ms);
    }
    receive fn process(value: string) {
        println(value);
    }
}

actor Driver {
    receive fn run(sink: Sink, probe: Probe) {
        let _ = mailbox(sink, on_full: .Reject).process("first".to_upper());
        let _ = mailbox(probe, on_full: .Reject).run();
        let waiting = mailbox(sink);
        let outcome = scope within 50ms {
            defer println("sender-cleanup");
            let _ = waiting.process("must-not-arrive".to_upper());
            "unexpected acceptance"
        } handle failure {
            match failure {
                .Deadline { message } => "deadline",
                .Fault { message } => "unexpected fault",
            }
        };
        println(outcome);
    }
}

fn main() {
    let sink = spawn Sink;
    let driver = spawn Driver;
    let probe = spawn Probe;
    let _ = mailbox(sink, on_full: .Reject).hold(sink, driver, probe);
}
"#,
    );
}

#[test]
fn lifecycle_target_temporaries_end_before_value_recovery_joins() {
    lower_source(
        r#"actor Broken { receive fn fail() { defer println("receiver-cleanup"); sleep(1ms); panic("receiver-failed"); } }
fn main() {
    let broken = spawn Broken;
    let _ = mailbox(broken, on_full: .Reject).fail();
    let result = scope { stopped(broken); "unexpected clean termination" } handle failure {
        match failure { .Fault { message } => "observed fault", .Deadline { message } => "unexpected deadline", }
    };
    println(result);
}
"#,
    );
}

#[test]
fn termination_after_deadline_recovery_releases_lifecycle_temporaries() {
    lower_source(
        r#"actor Holder { receive fn wait() {} }
actor Closer {
    receive fn started(holder: Holder) {
        let result = scope within 1ms {
            stopped(holder);
            "unexpected clean wait"
        } handle failure {
            match failure {
                .Deadline { message } => "waiter-deadline",
                .Fault { message } => "unexpected fault",
            }
        };
        println(result);
        terminate(holder);
        stopped(holder);
        println("terminated");
    }
}
fn main() {
    let holder = spawn Holder;
    let closer = spawn Closer;
    let _ = mailbox(closer, on_full: .Reject).started(holder);
}
"#,
    );
}

#[test]
fn supervisor_wiring_uses_owner_token_and_rejects_reversed_dependency_order() {
    let mut module = lower_source(
        r"
actor Backend { receive fn ping() {} }
actor Frontend { init(backend: Backend) {} receive fn ping() {} }
supervisor Shop {
    child frontend: Frontend wired_to: { backend: backend };
    child backend: Backend;
}
fn main() { let app = spawn Shop; stop(app); stopped(app); }
",
    );
    let supervisor = &module.supervisors[0];
    assert_eq!(supervisor.startup_order, vec![1, 0]);
    let callable = module
        .callable(supervisor.children[0].spawn.expect("singleton constructor"))
        .unwrap();
    assert_eq!(callable.signature.params[0].ty, supervisor.handle_ty);
    assert_eq!(
        callable.signature.params[0].passing,
        SemParamPassing::Consume
    );
    module.supervisors[0].startup_order = vec![0, 1];
    let errors = verify_module(&module);
    assert!(
        format!("{errors:?}").contains("dependent before its sibling"),
        "{errors:#?}"
    );
    module.supervisors[0].startup_order = vec![1, 1];
    let errors = verify_module(&module);
    assert!(
        format!("{errors:?}").contains("declaration permutation"),
        "{errors:#?}"
    );
}

#[test]
fn nested_stop_bounds_preserve_declared_spawn_identities() {
    let mut module = lower_source(
        r"
        actor Worker { receive fn ping() -> i64 { 1 } }
        supervisor Inner { child worker: Worker; }
        fn slack() -> duration { 50ms }
        supervisor Outer(grace: duration) {
            child configured: Inner stop: grace + slack();
            child literal: Inner stop: 1s;
        }
        fn main() {
            let root = spawn Outer { grace: 1s };
            println(root.configured.worker.ping() handle _ { -1 });
            stop(root);
            stopped(root);
        }
    ",
    );
    let outer = module
        .supervisors
        .iter()
        .find(|supervisor| module.defs.path(supervisor.declaration) == "Outer")
        .unwrap();
    let hew_sir::SemStopDeadline::Evaluated(bound) = outer.children[0].stop_deadline else {
        panic!("a computed bound is evaluated at construction");
    };
    let callable = module.callable(bound).unwrap();
    assert_eq!(
        callable.instance,
        hew_sir::CallableInstance::SupervisorStopBound {
            supervisor: outer.id,
            child: 0,
        }
    );
    assert_eq!(
        callable.signature.return_ty,
        hew_types::ResolvedTy::Duration
    );
    assert_eq!(
        outer.children[1].stop_deadline,
        hew_sir::SemStopDeadline::Literal(1_000_000_000)
    );
    let outer_index = outer.id.0 as usize;
    let mut detached = module.clone();
    detached.supervisors[outer_index].children[0].stop_deadline =
        hew_sir::SemStopDeadline::Literal(0);
    let errors = verify_module(&detached);
    assert!(
        format!("{errors:?}").contains("declaration's checked bound"),
        "{errors:#?}"
    );
    module.supervisors[outer_index].children.swap(0, 1);
    let errors = verify_module(&module);
    assert!(
        format!("{errors:?}").contains("declared child's spawn callable"),
        "{errors:#?}"
    );
}

#[test]
fn supervisor_sir_reads_checked_budget_and_rejects_cyclic_descriptors() {
    let mut module = lower_source(
        "
        actor Worker { receive fn ping() -> i64 { 1 } }
        supervisor Inner {
            intensity: 4 within 2m;
            child w: Worker;
        }
        supervisor Outer {
            child inner: Inner;
        }
        fn main() {
            let root = spawn Outer;
            let _ = root.inner.w.ping();
        }
        ",
    );
    let inner = module
        .supervisors
        .iter()
        .find(|s| module.defs.path(s.declaration) == "Inner")
        .unwrap();
    assert_eq!(inner.max_restarts, hew_hir::node::SupervisorBound::Fixed(4));
    assert_eq!(
        inner.window_ns,
        hew_hir::node::SupervisorBound::Fixed(120_000_000_000)
    );
    let outer = module
        .supervisors
        .iter()
        .find(|s| module.defs.path(s.declaration) == "Outer")
        .unwrap();
    assert_eq!(
        outer.max_restarts,
        hew_hir::node::SupervisorBound::Fixed(10)
    );
    assert_eq!(
        outer.window_ns,
        hew_hir::node::SupervisorBound::Fixed(5_000_000_000)
    );
    assert!(verify_module(&module).is_empty());

    // Mutate Inner's child role to point back at Outer to verify SIR's own
    // acyclic descriptor invariant fails closed.
    let inner_idx = inner.id.0 as usize;
    let outer_id = outer.id;
    module.supervisors[inner_idx].children[0].role =
        hew_sir::SemSupervisedRole::Supervisor(outer_id);
    let errors = verify_module(&module);
    assert!(
        format!("{errors:?}").contains("supervisor descriptor graph contains a cycle"),
        "{errors:#?}"
    );
}

#[test]
fn completion_receivers_borrow_stable_places_and_snapshot_effectful_arguments() {
    for (argument, expected) in [
        ("7", hew_sir::OwnKind::Guaranteed),
        ("{ target = second; 7 }", hew_sir::OwnKind::Owned),
    ] {
        let semantic = lower_source(&format!(
            "actor Counter {{ let base: i64; receive fn add(n: i64) -> i64 {{ base + n }} }}
             fn main() {{
                 let first = spawn Counter {{ base: 1 }};
                 let second = spawn Counter {{ base: 100 }};
                 var target = first;
                 let result = target.add({argument});
             }}"
        ));
        assert!(verify_module(&semantic).is_empty());
        let (function, target) = semantic
            .functions
            .iter()
            .find_map(|function| {
                function.blocks.iter().find_map(|block| {
                    if let SemTerminator::Suspend {
                        kind: hew_sir::SuspendKind::Ask { .. },
                        inputs,
                        ..
                    } = &block.terminator
                    {
                        Some((function, inputs[0].operand.value))
                    } else {
                        None
                    }
                })
            })
            .expect("completion call");
        let owner = function
            .blocks
            .iter()
            .flat_map(|block| &block.ops)
            .flat_map(|operation| &operation.results)
            .map(|value| (value.id, value.own))
            .chain(
                function
                    .blocks
                    .iter()
                    .flat_map(|block| &block.args)
                    .map(|value| (value.value, value.own)),
            )
            .find(|(value, _)| *value == target)
            .expect("target definition");
        assert_eq!(owner.1, expected, "argument: {argument}");
    }
}

#[test]
fn defer_can_register_an_actor_stream_without_reading_it() {
    let module = lower_source(
        r"
actor Feed {
    receive gen fn numbers() -> i64 { yield 7; }
}
fn main() {
    let feed = spawn Feed;
    defer {
        let reader = feed.numbers();
        reader.close();
    }
}
",
    );
    let start = module
        .functions
        .iter()
        .flat_map(|function| &function.blocks)
        .find_map(|block| match &block.terminator {
            SemTerminator::ActorCall {
                operation: operation @ hew_sir::ActorOperation::StreamStart { .. },
                ..
            } => Some(operation),
            _ => None,
        })
        .expect("defer registers the actor request");
    assert!(!start.may_suspend());
}
