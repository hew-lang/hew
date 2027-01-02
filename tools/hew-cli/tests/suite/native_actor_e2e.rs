//! Native actor ownership and checked cleanup through the process scheduler.

use crate::support;

use std::process::Command;
use support::{describe_output, hew_binary, require_codegen, run_bounded_command, tempdir};

#[test]
fn actor_scope_deadlines_retain_their_closure_source() {
    run_actor(
        include_str!("../../../../examples/actor/scope_deadline_suspend.hew"),
        "timeout=7\nwork=0\n",
        0,
        "",
    );
}

#[test]
fn nested_actor_closures_retain_captured_values() {
    run_actor(
        r#"
actor Worker {
    receive fn work(text: string) -> string {
        let outer = || {
            let inner = || text + " nested";
            inner()
        };
        outer()
    }
}
fn main() {
    let worker = spawn Worker;
    match worker.work("kept") {
        .Ok(text) => println(text),
        .Err(_) => panic("actor closure failed"),
    }
}
"#,
        "kept nested\n",
        0,
        "",
    );
}

fn run_actor(source: &str, expected: &str, status: i32, diagnostic: &str) {
    run_actor_with(source, expected, status, diagnostic, ("HEW_WORKERS", "1"));
}

/// Run on the deterministic driver, whose clock is virtual.
fn run_actor_on_driver(source: &str, expected: &str, status: i32, diagnostic: &str) {
    run_actor_with(
        source,
        expected,
        status,
        diagnostic,
        ("HEW_DETERMINISTIC", "schedule=fifo"),
    );
}

fn run_actor_with(
    source: &str,
    expected: &str,
    status: i32,
    diagnostic: &str,
    (variable, value): (&str, &str),
) {
    require_codegen();
    let dir = tempdir();
    let input = dir.path().join("actor.hew");
    std::fs::write(&input, source).unwrap();
    for opt in ["0", "2"] {
        let binary = hew_testutil::compiled_binary_path(dir.path(), &format!("actor-{opt}"));
        let mut build = Command::new(hew_binary());
        build
            .args(["build", crate::support::LINK])
            .arg(&input)
            .arg("--opt-level")
            .arg(opt)
            .arg("-o")
            .arg(&binary);
        let output = run_bounded_command(build, format!("build native actor O{opt}"));
        assert!(output.status.success(), "{}", describe_output(&output));
        let mut run = Command::new(binary);
        run.env(variable, value);
        let output = run_bounded_command(run, format!("run native actor O{opt}"));
        assert_eq!(
            output.status.code(),
            Some(status),
            "{}",
            describe_output(&output)
        );
        assert_eq!(
            String::from_utf8_lossy(&output.stdout),
            expected,
            "{}",
            describe_output(&output)
        );
        if diagnostic.is_empty() {
            assert!(output.stderr.is_empty(), "{}", describe_output(&output));
        } else {
            assert!(
                String::from_utf8_lossy(&output.stderr).contains(diagnostic),
                "{}",
                describe_output(&output)
            );
        }
    }
}

#[test]
fn same_type_actor_ring_faults_with_multiple_workers() {
    require_codegen();
    let dir = tempdir();
    let input = dir.path().join("ring.hew");
    std::fs::write(
        &input,
        include_str!("../../../../tests/core-acceptance/cases/actor-same-type-completion-ring.hew"),
    )
    .unwrap();
    for opt in ["0", "2"] {
        let binary = hew_testutil::compiled_binary_path(dir.path(), &format!("ring-{opt}"));
        let mut build = Command::new(hew_binary());
        build.args(["build", crate::support::LINK, "--opt-level", opt, "-o"]);
        build.arg(&binary).arg(&input);
        let output = run_bounded_command(build, format!("build actor ring O{opt}"));
        assert!(output.status.success(), "{}", describe_output(&output));
        for workers in ["2", "4"] {
            for _ in 0..8 {
                let mut run = Command::new(&binary);
                run.env("HEW_WORKERS", workers);
                let output =
                    run_bounded_command(run, format!("actor ring O{opt}, {workers} workers"));
                assert_eq!(
                    output.status.code(),
                    Some(1),
                    "{}",
                    describe_output(&output)
                );
                assert_eq!(
                    String::from_utf8_lossy(&output.stdout),
                    "trapped\ndone\n",
                    "{}",
                    describe_output(&output)
                );
                let stderr = String::from_utf8_lossy(&output.stderr);
                // Either pending waiter can close the cycle (`ActorWaitCycle (217)`),
                // while its peer observes Trapped and faults (`UserPanic (212)`).
                // Both handlers must fault, regardless of diagnostic order,
                // actor IDs or the explanation attached to each fault.
                assert_eq!(
                    stderr.matches("ActorWaitCycle (217)").count(),
                    1,
                    "{}",
                    describe_output(&output)
                );
                assert_eq!(
                    stderr.matches("UserPanic (212)").count(),
                    1,
                    "{}",
                    describe_output(&output)
                );
                assert_eq!(
                    stderr.matches("Stage.process").count(),
                    2,
                    "{}",
                    describe_output(&output)
                );
            }
        }
    }
}

#[test]
fn messages_and_state_preserve_independent_values() {
    run_actor(
        r#"actor Recorder {
    var label: string;
    receive fn append(text: string) {
        label = label + text;
        println(label);
    }
}

fn main() {
    var prefix = "original:";
    let recorder = spawn Recorder { label: prefix };
    prefix = "changed:";
    var message = "one";
    let _ = mailbox(recorder, on_full: .Reject).append(message);
    message = message + "two";
    let _ = mailbox(recorder, on_full: .Reject).append(message);
}
"#,
        "original:one\noriginal:oneonetwo\n",
        0,
        "",
    );
}

#[test]
fn actor_handles_copy_through_records_and_vectors() {
    run_actor(
        r"actor Ledger {
    var total: i64;
    receive fn add(amount: i64) {
        total += amount;
        println(total);
    }
}

type Directory {
    ledgers: Vec<Ledger>;
}

fn deliver(directory: Directory) {
    for ledger in directory.ledgers {
        let _ = mailbox(ledger, on_full: .Reject).add(3);
    }
}

fn main() {
    let ledger = spawn Ledger { total: 4 };
    let directory = Directory { ledgers: [ledger] };
    let copied = directory;
    deliver(copied);
    deliver(directory);
}
",
        "7\n10\n",
        0,
        "",
    );
}

#[test]
fn initializer_finishes_before_message_delivery() {
    run_actor(
        r#"actor Recorder {
    var label: string = "boot:";
    init(initial: string) {
        label = label + initial;
    }
    receive fn append(text: string) {
        label = label + text;
        println(label);
    }
}

fn main() {
    let recorder = spawn Recorder { initial: "ready:" };
    let _ = mailbox(recorder, on_full: .Reject).append("done");
}
"#,
        "boot:ready:done\n",
        0,
        "",
    );
}

#[test]
fn spawn_arguments_evaluate_in_source_order_before_defaults() {
    run_actor(
        r#"fn mark(label: string) -> string {
    println(label);
    label
}

actor Ordered {
    var first: string;
    var second: string;
    var third: string = mark("default");
    receive fn show() {
        println(first + second + third);
    }
}

fn main() {
    let ordered = spawn Ordered { second: mark("second"), first: mark("first") };
    let _ = mailbox(ordered, on_full: .Reject).show();
}
"#,
        "second\nfirst\ndefault\nfirstseconddefault\n",
        0,
        "",
    );
}

#[test]
fn handler_fault_runs_message_and_state_defers() {
    run_actor(
        r#"actor Worker {
    var label: string;
    receive fn fail(message: string) {
        defer {
            println(label);
        }
        defer {
            println(message);
        }
        label = "actor-cleanup";
        panic("handler-fault");
    }
}

fn main() {
    let worker = spawn Worker { label: "initial" };
    let _ = mailbox(worker, on_full: .Reject).fail("message-cleanup");
}
"#,
        "message-cleanup\nactor-cleanup\n",
        1,
        "actor crash",
    );
}

#[test]
fn native_ask_aggregate_reply_preserves_fields_and_argument_order() {
    run_actor(
        r#"type Parcel {
    label: string;
    notes: Vec<string>;
}

fn number() -> i64 {
    println("number");
    7
}

fn text() -> string {
    println("text");
    "label".to_upper()
}

actor Maker {
    receive fn make(number: i64, label: string) -> Parcel {
        sleep(1ms);
        println(number);
        Parcel { label: label, notes: ["owned".to_upper()] }
    }
}

fn main() {
    let maker = spawn Maker;
    match maker.make(label: text(), number: number()) {
        .Ok(parcel) => {
            println(parcel.label);
            println(parcel.notes[0]);
        }
        .Err(_) => panic("unexpected ask failure"),
    }
}
"#,
        "text\nnumber\n7\nLABEL\nOWNED\n",
        0,
        "",
    );
}

#[test]
fn native_ask_direct_and_fork_return_owned_replies() {
    run_actor(
        r#"actor Echo {
    receive fn echo(message: string) -> string { message.to_upper() }
}
fn main() {
    let echo = spawn Echo;
    match echo.echo("direct".to_upper()) {
        .Ok(value) => println(value),
        .Err(_) => println("unexpected-error"),
    }
    let child = fork echo.echo("forked".to_upper());
    match await child {
        .Ok(value) => println(value),
        .Err(_) => println("unexpected-error"),
    }
    println("caller-continues");
}
"#,
        "DIRECT\nFORKED\ncaller-continues\n",
        0,
        "",
    );
}

#[test]
fn native_ask_preserves_strict_turn_while_another_actor_replies() {
    run_actor(
        r#"actor Echo {
    receive fn echo(message: string) -> string {
        sleep(1ms);
        message.to_upper()
    }
}

actor Relay {
    var phase: string;
    receive fn run(echo: Echo, message: string) {
        phase = "waiting";
        match echo.echo(message) {
            .Ok(value) => {
                phase = value;
            }
            .Err(_) => {
                phase = "unexpected-error";
            }
        }
        println("reply-complete");
    }
    receive fn observe() {
        println(phase);
    }
}

fn main() {
    let echo = spawn Echo;
    let relay = spawn Relay { phase: "initial" };
    let _ = mailbox(relay, on_full: .Reject).run(echo, "finished".to_upper());
    let _ = mailbox(relay, on_full: .Reject).observe();
}
"#,
        "reply-complete\nFINISHED\n",
        0,
        "",
    );
}

#[test]
fn native_ask_receiver_fault_returns_error_without_cancelling_caller() {
    run_actor(
        r#"actor Broken {
    receive fn fail(message: string) -> string {
        defer { println(message); }
        sleep(1ms);
        panic("receiver-fault");
    }
}

fn report(value: string) { println(value); }
fn main() {
    let first = spawn Broken;
    match first.fail("direct-cleanup".to_upper()) {
        .Ok(value) => report(value),
        .Err(ActorError.Trapped(_)) => println("handler-trapped"),
        .Err(_) => println("unexpected-error"),
    }
    let second = spawn Broken;
    let child = fork second.fail("fork-cleanup".to_upper());
    match await child {
        .Ok(value) => report(value),
        .Err(ActorError.Trapped(_)) => println("handler-trapped"),
        .Err(_) => println("unexpected-error"),
    }
    println("caller-continues");
}
"#,
        "DIRECT-CLEANUP\nhandler-trapped\nFORK-CLEANUP\nhandler-trapped\ncaller-continues\n",
        1,
        "actor crash",
    );
}

#[test]
fn crash_info_survives_actor_cleanup_and_preserves_optional_trace() {
    require_codegen();
    let dir = tempdir();
    let input = dir.path().join("crash-info.hew");
    std::fs::write(
        &input,
        r#"import std.failure as failure;
actor Broken {
    receive fn fail() -> i64 { panic("debug message"); }
    #[on(crash)]
    fn crashed(info: CrashInfo) -> CrashAction {
        assert(info.message == "debug message");
        assert(match info.trap { .Some(.UserPanic) => true, _ => false });
        .GiveUp
    }
}
fn main() {
    let broken = spawn Broken;
    let info = match broken.fail() {
        .Err(.Trapped(info)) => info,
        _ => panic("expected trapped handler"),
    };
    stopped(broken);
    assert(info.message == "debug message");
    assert(match info.trap { .Some(.UserPanic) => true, _ => false });
    assert(match info.site { .Some(site) => site.line == 3, .None => false });
    match failure.backtrace(info) {
        .Some(frames) => { assert(frames.len() > 0); println("trace captured"); }
        .None => println("trace absent"),
    }
}
"#,
    )
    .unwrap();
    for opt in ["0", "2"] {
        let binary = hew_testutil::compiled_binary_path(dir.path(), &format!("crash-info-{opt}"));
        let mut build = Command::new(hew_binary());
        build
            .args(["build", crate::support::LINK, "-g", "--opt-level", opt])
            .arg(&input)
            .arg("-o")
            .arg(&binary);
        let output = run_bounded_command(build, format!("build crash information O{opt}"));
        assert!(output.status.success(), "{}", describe_output(&output));
        for (setting, expected) in [("0", "trace absent\n"), ("1", "trace captured\n")] {
            let mut run = Command::new(&binary);
            run.env("HEW_WORKERS", "1").env("HEW_BACKTRACE", setting);
            let output = run_bounded_command(run, format!("run crash information O{opt}"));
            assert_eq!(
                output.status.code(),
                Some(1),
                "{}",
                describe_output(&output)
            );
            assert_eq!(
                String::from_utf8_lossy(&output.stdout),
                expected,
                "{}",
                describe_output(&output)
            );
            assert!(String::from_utf8_lossy(&output.stderr).contains("debug message"));
        }
    }
}

#[test]
fn crash_info_degrades_without_recursing_at_the_heap_limit() {
    // The crash hook runs inside the cleanup window, so its `CrashInfo` may use
    // the 512-byte reserve above the limit. The deferred spill keeps the whole
    // reserve, so a trace of any size no longer fits.
    require_codegen();
    let dir = tempdir();
    let input = dir.path().join("heap-failure.hew");
    std::fs::write(&input, r#"#[max_heap(48)]
actor Buffer {
    var values: Vec<i64> = Vec.new();
    var spill: string = "";
    receive fn fill() { for i in 0..4 { values.push(i); } }
    receive fn exceed() {
        defer { spill = "s".repeat(512); }
        values.push(4);
    }
    #[on(crash)]
    fn crashed(info: CrashInfo) -> CrashAction {
        assert(spill.byte_len() == 512);
        assert(match info.kind { .HeapExceeded => true, _ => false });
        assert(match info.trap { .Some(.HeapExceeded) => true, _ => false });
        assert(match info.trace { .None => true, _ => false });
        .GiveUp
    }
}
supervisor Group {
    intensity: 1 within 60s;
    child buffer: Buffer;
}
fn main() {
    let group = spawn Group;
    group.buffer.fill().expect("fill");
    match group.buffer.exceed() {
        .Err(.Trapped(info)) => assert(match info.trap { .Some(.HeapExceeded) => true, _ => false }),
        _ => panic("expected limit"),
    }
    stopped(group.buffer);
    stop(group);
    stopped(group);
    println("hook gave up");
}
"#).unwrap();
    for opt in ["0", "2"] {
        let binary = hew_testutil::compiled_binary_path(dir.path(), &format!("heap-failure-{opt}"));
        let mut build = Command::new(hew_binary());
        build
            .args(["build", crate::support::LINK, "-g", "--opt-level", opt])
            .arg(&input)
            .arg("-o")
            .arg(&binary);
        let output = run_bounded_command(build, format!("build heap failure O{opt}"));
        assert!(output.status.success(), "{}", describe_output(&output));
        let mut run = Command::new(binary);
        run.env("HEW_WORKERS", "1").env("HEW_BACKTRACE", "1");
        let output = run_bounded_command(run, format!("run heap failure O{opt}"));
        // The hook's `GiveUp` settles the crash, so the run does not fail.
        assert_eq!(
            output.status.code(),
            Some(0),
            "{}",
            describe_output(&output)
        );
        assert_eq!(String::from_utf8_lossy(&output.stdout), "hook gave up\n");
        let diagnostic = String::from_utf8_lossy(&output.stderr);
        assert!(diagnostic.contains("HeapExceeded"), "{diagnostic}");
        assert!(!diagnostic.contains("secondary failure"), "{diagnostic}");
    }
}

#[test]
fn native_ask_deadline_settles_receiver_and_releases_owned_values() {
    run_actor(
        r#"actor Slow {
    var entered: bool = false;
    var cleaned: bool = false;
    receive fn echo(message: string) -> string {
        entered = true;
        defer {
            cleaned = true;
        }
        sleep(30ms);
        message.to_upper()
    }
    receive fn settled() -> bool {
        entered == cleaned
    }
}

fn main() {
    let slow = spawn Slow;
    let outcome = scope within 1ms {
        match slow.echo("late".to_upper()) {
            .Ok(value) => value,
            .Err(_) => "unexpected-error",
        }
    } handle failure {
        match failure {
            .Deadline { message } => "timed-out",
            .Fault { message } => "unexpected fault",
        }
    };
    println(outcome);
    println("caller-continues");
    // The deadline may win before admission or while the receiver runs.
    // A strict-turn call observes cleanup after any admitted work completes.
    match slow.settled() {
        .Ok(cleaned) => assert(cleaned),
        .Err(_) => panic("receiver failed after deadline"),
    }
    println("receiver-settled");
}
"#,
        "timed-out\ncaller-continues\nreceiver-settled\n",
        0,
        "",
    );
}

#[test]
fn suspended_turn_preserves_state_and_releases_the_only_worker() {
    run_actor(
        r#"import std.stream;

actor Probe {
    receive fn run(ran: stream.Sink<i64>) {
        println("other-actor");
        ran.send(1).expect("ran");
    }
}

actor Gate {
    var phase: string;
    receive fn observe() {
        println(phase);
    }
    // Suspends until Probe has run on the only worker.
    receive fn slow(message: string, probe_ran: stream.Stream<i64>) {
        phase = "before";
        probe_ran.recv();
        phase = message;
        println("finished");
    }
}

fn main() {
    let (ran, probe_ran): (stream.Sink<i64>, stream.Stream<i64>) = stream.pipe(1).expect("pipe");
    let probe = spawn Probe;
    let gate = spawn Gate { phase: "initial" };
    let _ = mailbox(gate, on_full: .Reject).slow("after".to_upper(), probe_ran);
    let _ = mailbox(gate, on_full: .Reject).observe();
    let _ = mailbox(probe, on_full: .Reject).run(ran);
}
"#,
        "other-actor\nfinished\nAFTER\n",
        0,
        "",
    );
}

#[test]
fn resumed_handler_fault_runs_owned_defers_before_actor_failure() {
    run_actor(
        r#"actor Worker {
    var label: string;
    receive fn fail(message: string) {
        defer {
            println(label);
        }
        defer {
            println(message);
        }
        sleep(1ms);
        label = "actor-cleanup";
        panic("resumed-handler-fault");
    }
}

fn main() {
    let worker = spawn Worker { label: "initial" };
    let _ = mailbox(worker, on_full: .Reject).fail("message-cleanup".to_upper());
}
"#,
        "MESSAGE-CLEANUP\nactor-cleanup\n",
        1,
        "actor crash",
    );
}

#[test]
fn initializer_fault_cleans_state_and_root_before_publication() {
    run_actor(
        r#"actor Broken {
    var label: string = "seed".to_upper();
    init(message: string) {
        defer {
            println(label);
        }
        label = message;
        panic("init-fault");
    }
    receive fn show() {
        println("must-not-run");
    }
}

fn main() {
    defer {
        println("root-cleanup");
    }
    let broken = spawn Broken { message: "init-cleanup".to_upper() };
    let _ = mailbox(broken, on_full: .Reject).show();
}
"#,
        "INIT-CLEANUP\nroot-cleanup\n",
        1,
        "UserPanic",
    );
}

#[test]
fn receive_arguments_evaluate_in_source_order_before_protocol_ordering() {
    run_actor(
        r#"fn number() -> i64 { println("number"); 7 }
fn text() -> string { println("text"); "payload" }
actor Worker { receive fn process(number: i64, text: string) { println(number); println(text); } }
fn main() {
    let worker = spawn Worker;
    let _ = mailbox(worker, on_full: .Reject).process(text: text(), number: number());
}
"#,
        "text\nnumber\n7\npayload\n",
        0,
        "",
    );
}

#[test]
fn full_mailbox_returns_message_for_retry_and_shed_discards_it() {
    run_actor(
        r#"type Parcel {
    label: string;
    notes: Vec<string>;
}

fn payload(label: string) -> Parcel {
    Parcel { label: label.to_upper(), notes: ["owned".to_upper()] }
}

actor Worker {
    mailbox 1;
    receive fn process(parcel: Parcel) {
        if parcel.label == "RETRY" {
            println(parcel.label + ":" + parcel.notes[0]);
        }
    }
    receive fn exercise(me: Worker, backup: Worker) {
        let _ = mailbox(me, on_full: .Reject).process(payload("filler"));
        match shed(mailbox(me, on_full: .Reject).process(payload("discard"))) {
            .Ok(.Discarded) => println("discarded"),
            _ => panic("expected explicit discard"),
        }
        match mailbox(me, on_full: .Reject).process(payload("retry")) {
            .Err(ActorError.Rejected(rejected)) => {
                match rejected.reason {
                    .Full => println("full"),
                    _ => panic("expected full mailbox"),
                }
                let _ = rejected.message.to(backup);
            }
            _ => panic("expected rejection"),
        }
    }
}

fn main() {
    let worker = spawn Worker;
    let backup = spawn Worker;
    let _ = mailbox(worker, on_full: .Reject).exercise(worker, backup);
}
"#,
        "discarded\nfull\nRETRY:OWNED\n",
        0,
        "",
    );
}

#[test]
fn a_handler_can_submit_an_owned_message_to_its_own_actor() {
    run_actor(
        r"actor Gate {
    receive fn observe() { println(42); }
    receive fn relay(me: Gate) {
        let _ = mailbox(me, on_full: .Reject).observe();
    }
}
fn main() {
    let gate = spawn Gate;
    let _ = mailbox(gate, on_full: .Reject).relay(gate);
}
",
        "42\n",
        0,
        "",
    );
}

#[test]
fn waiting_submission_releases_worker_and_transfers_owned_message_on_capacity() {
    run_actor(
        r#"import std.stream;

actor Probe {
    var ran: stream.Sink<i64>;
    receive fn run() {
        println("other-actor");
        ran.send(1).expect("ran");
    }
}

actor Queue {
    var probe_ran: stream.Stream<i64>;
    mailbox 1;
    // Holds the queue until Probe has run, which happens only once the
    // waiting Driver has released the only worker.
    receive fn hold(me: Queue, driver: Driver, probe: Probe) {
        let _ = mailbox(driver, on_full: .Reject).run(me, probe);
        probe_ran.recv();
    }
    receive fn process(value: string) {
        println(value);
    }
}

actor Driver {
    receive fn run(sink: Queue, probe: Probe) {
        let _ = mailbox(sink, on_full: .Reject).process("first".to_upper());
        let _ = mailbox(probe, on_full: .Reject).run();
        let waiting = mailbox(sink);
        match waiting.process("second".to_upper()) {
            .Ok(.Accepted) => println("admitted"),
            _ => panic("unexpected wait failure"),
        }
    }
}

fn main() {
    let (ran, probe_ran): (stream.Sink<i64>, stream.Stream<i64>) = stream.pipe(1).expect("pipe");
    let sink = spawn Queue { probe_ran: probe_ran };
    let driver = spawn Driver;
    let probe = spawn Probe { ran: ran };
    let _ = mailbox(sink, on_full: .Reject).hold(sink, driver, probe);
}
"#,
        "other-actor\nFIRST\nadmitted\nSECOND\n",
        0,
        "",
    );
}

#[test]
fn waiting_submission_deadline_cleans_sender_without_delivering_pending_message() {
    run_actor(
        r#"import std.stream;

actor Queue {
    mailbox 1;
    receive fn hold(me: Queue, driver: Driver) {
        let (release, gate): (Sink<i64>, Stream<i64>) = stream.pipe(1).expect("pipe");
        mailbox(driver, on_full: .Reject).run(me, release).expect("driver");
        gate.recv().expect("released");
    }
    receive fn process(value: string) {
        println(value);
    }
}

actor Driver {
    receive fn run(sink: Queue, release: Sink<i64>) {
        // The queue cannot drain until cancellation has released the pending send.
        mailbox(sink, on_full: .Reject).process("first".to_upper()).expect("fill");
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
        release.send(1).expect("release");
    }
}

fn main() {
    let sink = spawn Queue;
    let driver = spawn Driver;
    sink.hold(sink, driver).expect("hold");
}
"#,
        "sender-cleanup\ndeadline\nFIRST\n",
        0,
        "",
    );
}

#[test]
fn actor_termination_drains_handler_cleanup() {
    run_actor(
        r#"import std.stream;

actor Holder {
    let label: string;
    // Parks on a pipe nothing feeds, so termination must end the turn.
    receive fn slow(me: Holder, closer: Closer) {
        defer println(label);
        let (_keep, gate): (stream.Sink<i64>, stream.Stream<i64>) = stream.pipe(1).expect("pipe");
        let _ = mailbox(closer, on_full: .Reject).started(me);
        gate.recv();
        println("must-not-complete");
    }
}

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
    let holder = spawn Holder { label: "cleaned".to_upper() };
    let closer = spawn Closer;
    let _ = mailbox(holder, on_full: .Reject).slow(holder, closer);
}
"#,
        "waiter-deadline\nCLEANED\nterminated\n",
        0,
        "",
    );
}

#[test]
fn actor_termination_wait_does_not_raise_the_original_crash() {
    run_actor(
        r#"actor Broken { receive fn fail() { defer println("receiver-cleanup"); sleep(1ms); panic("receiver-failed"); } }
fn main() {
    let broken = spawn Broken;
    let _ = mailbox(broken, on_full: .Reject).fail();
    stopped(broken);
    println("observed termination");
}
"#,
        "receiver-cleanup\nobserved termination\n",
        1,
        "actor crash",
    );
}

#[test]
fn local_actor_ask_cycle_runs_cleanup_and_can_be_recovered() {
    run_actor(
        r#"actor Peer {
    receive fn run(other: Peer, me: Peer) -> string {
        match other.reply(me) {
            .Ok(value) => value,
            .Err(_) => "unexpected ask failure",
        }
    }
    receive fn reply(other: Peer) -> string {
        let answer = scope {
            defer println("cycle-cleanup");
            let result = other.leaf();
            match result {
                .Ok(value) => value,
                .Err(_) => "unexpected response",
            }
        } handle failure {
            match failure {
                .Fault { message } => {
                    println(message);
                    "recovered"
                }
                .Deadline { message } => "unexpected deadline",
            }
        };
        answer
    }
    receive fn leaf() -> string {
        "leaf"
    }
}

fn main() {
    let first = spawn Peer;
    let second = spawn Peer;
    match first.run(second, first) {
        .Ok(value) => println(value),
        .Err(_) => panic("unexpected failure"),
    }
    println("caller-continues");
}
"#,
        "cycle-cleanup\nlocal actor wait cycle at ask: 2 -> 1 -> 2\nrecovered\ncaller-continues\n",
        0,
        "",
    );
}

#[test]
fn a_refused_stream_reports_to_the_reader_without_a_mailbox_warning() {
    run_actor(
        include_str!("../../../../tests/core-acceptance/cases/actor-stream-split.hew"),
        "dead\n",
        0,
        "",
    );
}

// The last phase's 10 ms request deadline starts at send. On the real clock a
// busy host can let it pass before Reader dispatches, and the runtime then
// withdraws the request unrun. The driver's virtual clock only advances once
// nothing is ready, so Reader is parked on the read when the deadline fires.
#[test]
fn deferred_actor_stream_reads_release_mailbox_waiter_credit() {
    run_actor_on_driver(
        r#"import std.stream;

actor Source {
    mailbox { capacity: 1; waiters: 1; }

    receive fn hold(consume ready: Sink<i64>, consume gate: Stream<i64>) {
        ready.send(1).expect("ready");
        ready.close();
        let _ = gate.recv();
        gate.close();
    }

    receive fn fill() {}

    receive fn ping() -> i64 {
        7
    }

    receive gen fn rows() -> i64 {
        yield 42;
    }
}

actor Reader {
    receive fn expire_stream(
        source: Source,
        consume ready: Sink<i64>,
        consume gate: Stream<i64>,
    ) {
        let rows = source.rows();
        match rows.recv().expect("timed out") {
            .Err(ActorError.TimedOut) => println("expired"),
            _ => panic("expected TimedOut"),
        }
        ready.send(1).expect("ready");
        ready.close();
        let _ = gate.recv();
        gate.close();
        rows.close();
    }
}

fn check_single_waiter_credit(source: Source) {
    select {
        first from source.ping() => panic("first caller did not park"),
        second from source.ping() => match second {
            .Err(ActorError.Full) => {}
            _ => panic("expected Full"),
        }
    };
}

fn main() {
    let source = spawn Source;
    let reader = spawn Reader;
    let (go, gate): (Sink<i64>, Stream<i64>) = stream.pipe(1).expect("gate");
    let (ready, entered): (Sink<i64>, Stream<i64>) = stream.pipe(1).expect("ready");
    mailbox(source).hold(ready, gate).expect("hold");
    let _ = entered.recv().expect("entered");
    entered.close();
    mailbox(source).fill().expect("fill");

    let rows = source.rows();
    // Nonblocking try_recv must not leak the sole waiter credit.
    assert(rows.try_recv().is_none());
    check_single_waiter_credit(source);

    // A losing timed select must release the waiter credit too.
    select {
        _ from rows.recv() => panic("unadmitted stream became ready"),
        after 1ms => {}
    };
    check_single_waiter_credit(source);

    // Cancelling a blocked stream read must release the waiter credit.
    scope within 1ms {
        let _ = rows.recv();
    } handle failure {
        match failure {
            .Deadline { message } => {}
            .Fault { message } => panic(message),
        }
    };
    check_single_waiter_credit(source);
    rows.close();

    // Expiring a stream read via an incoming request deadline must release
    // the waiter credit even while the stream handle remains open.
    let (exp_go, exp_gate): (Sink<i64>, Stream<i64>) = stream.pipe(1).expect("exp_gate");
    let (exp_ready, exp_entered): (Sink<i64>, Stream<i64>) = stream.pipe(1).expect("exp_ready");
    scope within 10ms {
        let _ = reader.expire_stream(source, exp_ready, exp_gate);
    } handle failure {
        match failure {
            .Deadline { message } => {}
            .Fault { message } => panic(message),
        }
    };
    let _ = exp_entered.recv().expect("expired observed");
    exp_entered.close();
    check_single_waiter_credit(source);
    exp_go.send(1).expect("exp_go");
    exp_go.close();

    go.send(1).expect("go");
    go.close();
    println(source.ping().expect("ping"));
    stop(reader);
    stopped(reader);
    stop(source);
    stopped(source);
}
"#,
        "expired\n7\n",
        0,
        "",
    );
}

/// Interrupt a real lookup after its grant is ready but before the compiler
/// takes the result. The other branch waits on the poll probe's condition.
#[cfg(target_os = "linux")]
#[test]
fn cancelling_a_ready_lookup_releases_its_untaken_handle() {
    require_codegen();
    let dir = tempdir();
    let fixtures = support::repo_root().join("tools/hew-cli/tests/fixtures/publication");
    let object = dir.path().join("poll.o");
    let mut cc = Command::new("cc");
    cc.args(["-c", "-std=c11"])
        .arg(fixtures.join("poll.c"))
        .arg("-o")
        .arg(&object);
    support::assert_success(
        &run_bounded_command(cc, "compile lookup probe"),
        "lookup probe",
    );
    for opt in ["0", "2"] {
        let binary = dir.path().join(format!("lookup-{opt}"));
        let mut build = Command::new(hew_binary());
        build
            .arg("build")
            .arg(fixtures.join("cancel.hew"))
            .args([
                "--opt-level",
                opt,
                "--link-lib",
                "-Wl,--wrap=hew_remote_call_poll",
                "--link-lib",
                "-Wl,--wrap=hew_remote_call_free",
                "--link-lib",
            ])
            .arg(&object)
            .arg("-o")
            .arg(&binary);
        support::assert_success(
            &run_bounded_command(build, "build lookup cancellation"),
            "lookup cancellation",
        );
        // The probe polls from C, outside the deterministic driver's clock.
        let mut run = Command::new(binary);
        run.env_remove("HEW_DETERMINISTIC");
        let output = run_bounded_command(run, "cancel a ready lookup");
        support::assert_success(&output, "cancel lookup");
        assert_eq!(output.stdout, b"cancelled\n");
    }
}
