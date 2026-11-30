//! Verified SIR packages execute concurrency, recovery and owned cleanup through
//! the public browser compiler and the sandbox VM.

use hew_wasm::sandbox::sir_emit;
use std::fmt::Write as _;

fn semantics(source: &str) -> hew_compile::SessionOutput {
    let state = hew_compile::run_source_frontend(
        source,
        "actor_package.hew",
        &hew_compile::FrontendOptions::default(),
    );
    let tco = state
        .typecheck_result
        .as_ref()
        .and_then(|result| result.tco.as_ref())
        .expect("the program type-checks");
    hew_compile::Session::new(
        hew_compile::SessionTarget::browser(),
        hew_compile::DiagnosticPolicy::default(),
    )
    .lower_program(&state.program, tco)
    .expect("the program lowers")
}

const COUNTER: &str = r"actor Counter {
    var count: i64;
    receive fn bump(n: i64) -> i64 {
        count = count + n;
        count
    }
}

fn main() {
    let c = spawn Counter { count: 0 };
    println(match c.bump(3) {
        .Ok(v) => v,
        .Err(_e) => 0 - 1,
    });
}
";

#[test]
fn an_actor_declaration_reaches_the_package_with_its_handlers() {
    let module = semantics(COUNTER);
    let package = sir_emit::emit_package(&module, "sandbox-vm-export", "0", "test")
        .expect("an actor module projects into a package");

    let actor = package
        .actors
        .first()
        .expect("the actor reaches the package");
    assert_eq!(actor.state_fields.len(), 1, "one state seat");
    assert!(
        actor.state_fields[0].mutable,
        "`var count` is a mutable seat"
    );
    let handler = actor
        .handlers
        .first()
        .expect("the handler reaches the package");
    assert_eq!(handler.name, "bump");
    assert_eq!(handler.params, 1, "one message parameter");
    assert!(
        package.functions.get(handler.callable as usize).is_some(),
        "the handler names a function in this package"
    );
}

fn execute(source: &str) -> serde_json::Value {
    execute_expected(source, "ok")
}

fn execute_expected(source: &str, status: &str) -> serde_json::Value {
    execute_options(source, status, "{}", hew_compile::SourceSet::in_memory())
}

fn execute_options(
    source: &str,
    status: &str,
    options: &str,
    inputs: hew_compile::SourceSet,
) -> serde_json::Value {
    let compiled = hew_wasm::sandbox::compile_to_sandbox_bytecode_with_inputs(
        source,
        Some("sandbox-vm-export"),
        inputs,
    )
    .expect("compile through the public browser entry point");
    assert!(
        compiled
            .diagnostics
            .iter()
            .all(|diagnostic| diagnostic.severity != "error"),
        "{:?}",
        compiled.diagnostics
    );
    let package = compiled.bytecode.expect("verified source emits bytecode");
    assert_eq!(package.schema_version, sir_emit::SchemaVersion::V1);
    let file = tempfile::NamedTempFile::new().expect("package file");
    serde_json::to_writer(file.as_file(), &package).expect("serialize package");
    let output = std::process::Command::new("node")
        .current_dir(concat!(env!("CARGO_MANIFEST_DIR"), "/../hew-sandbox-vm"))
        .args([
            "--input-type=module",
            "-e",
            r"
            import fs from 'node:fs';
            import path from 'node:path';
            import { pathToFileURL } from 'node:url';
            import { runBytecode } from './dist/interpreter/index.js';
            import { bridgesFromWasmModule, packageNeedsWasmBridges } from './dist/interpreter/wasm-bridges.js';
            const package_ = JSON.parse(fs.readFileSync(process.argv[1], 'utf8'));
            let bridges = {};
            if (packageNeedsWasmBridges(package_)) {
              const local = path.resolve('../hew-wasm/pkg/hew_wasm.js');
              const location = process.env.HEW_WASM_MODULE ?? (fs.existsSync(local) ? pathToFileURL(local).href : null);
              if (!location) throw new Error('hew-wasm pkg missing; run make wasm or set HEW_WASM_MODULE');
              const wasm = await import(location);
              if (typeof wasm.default === 'function') {
                const resolved = location.startsWith('file:') ? location : import.meta.resolve(location);
                await wasm.default({ module_or_path: fs.readFileSync(new URL(resolved.replace(/\.js$/, '_bg.wasm'))) });
              }
              bridges = bridgesFromWasmModule(wasm);
            }
            process.stdout.write(JSON.stringify(await runBytecode(package_, { ...bridges, ...JSON.parse(process.argv[2]) })));
        ",
        ])
        .arg(file.path())
        .arg(options)
        .output()
        .expect("run the package in Node");
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    let trace: serde_json::Value = serde_json::from_slice(&output.stdout).expect("VM trace");
    assert_eq!(trace["result"], status, "{trace:#}");
    trace
}

fn stdout(trace: &serde_json::Value) -> String {
    trace["final_state"]["stdout"]
        .as_array()
        .unwrap()
        .iter()
        .map(|value| value.as_str().unwrap())
        .collect()
}

#[test]
fn actor_state_is_shared_between_completed_turns() {
    let trace = execute(
        r"actor Counter {
    var count: i64;
    receive fn bump(n: i64) -> i64 {
        count = count + n;
        count
    }
}

fn main() {
    let counter = spawn Counter { count: 2 };
    println(match counter.bump(3) {
        .Ok(n) => n,
        .Err(_) => -1,
    });
    println(match counter.bump(4) {
        .Ok(n) => n,
        .Err(_) => -1,
    });
}
",
    );
    assert_eq!(stdout(&trace), "5\n9\n");
}

#[test]
fn a_parked_handler_resumes_with_its_state_after_another_actor_replies() {
    let trace = execute(
        r"actor Doubler {
    receive fn twice(n: i64) -> i64 {
        n * 2
    }
}

actor Relay {
    let worker: Doubler;
    var calls: i64;
    receive fn forward(n: i64) -> i64 {
        calls = calls + 1;
        let result = match worker.twice(n) {
            .Ok(value) => value,
            .Err(_) => -1,
        };
        result + calls
    }
}

fn main() {
    let worker = spawn Doubler;
    let relay = spawn Relay { worker: worker, calls: 0 };
    println(match relay.forward(5) {
        .Ok(n) => n,
        .Err(_) => -1,
    });
    println(match relay.forward(7) {
        .Ok(n) => n,
        .Err(_) => -1,
    });
}
",
    );
    assert_eq!(stdout(&trace), "11\n16\n");
}

#[test]
fn a_handler_fault_is_contained_and_later_calls_observe_the_dead_actor() {
    let trace = execute(
        r#"
actor Worker {
    receive fn fail() -> i64 { panic("worker failed"); }
}
fn main() {
    let worker = spawn Worker;
    println(match worker.fail() {
        .Err(.Trapped(_)) => "contained",
        _ => "wrong outcome",
    });
    println(match worker.fail() {
        .Err(.Dead) => "dead",
        _ => "wrong outcome",
    });
}
"#,
    );
    assert_eq!(stdout(&trace), "contained\ndead\n");
}

#[test]
fn wired_supervisors_keep_sibling_roles_and_declaration_restart_membership() {
    for case in [
        "supervisor-wired-sibling-restart",
        "supervisor-wired-declaration-restarts",
        "supervisor-wired-nested-prerequisite",
        "supervisor-wired-declaration-shutdown",
    ] {
        assert_native_manifest(case, hew_compile::SourceSet::in_memory());
    }
}

#[test]
fn wired_supervisor_construction_cancellation_drains_before_recovery() {
    for case in [
        "supervisor-wired-construction-cancel",
        "supervisor-wired-stop-during-reconstruction",
    ] {
        assert_native_manifest(case, hew_compile::SourceSet::in_memory());
    }
}

#[test]
fn wired_supervisor_construction_preserves_caught_prerequisite_faults() {
    for case in [
        "supervisor-wired-caught-init-crash",
        "supervisor-wired-caught-start-crash",
    ] {
        assert_native_manifest(case, hew_compile::SourceSet::in_memory());
    }
}

#[test]
fn wired_supervisor_failed_init_rolls_back_a_caught_prerequisite_fault() {
    let trace = execute_expected(
        include_str!(
            "../../tests/core-acceptance/cases/supervisor-wired-caught-crash-rollback.hew"
        ),
        "panic",
    );
    assert_eq!(stdout(&trace), "caught\n");
    assert_eq!(
        trace["final_state"]["runtime_failures"][0]["message"],
        "dependent init failed"
    );
}

#[test]
fn supervisor_children_execute_their_declared_spawn_functions() {
    let trace = execute(include_str!(
        "../../examples/playground/concurrency/supervisor.hew"
    ));
    assert_eq!(
        stdout(&trace),
        "Worker 1 processing 10\nWorker 2 processing 20\nw1 -> 10\nw2 -> 20\n"
    );
}

#[test]
fn supervisor_backoff_uses_the_same_virtual_delays_and_role_semantics() {
    let options = r#"{"replay":{"virtual_clock":{"epoch_ms":0,"current_ms":0,"tick_ms":0}}}"#;
    for (source, expected) in [
        (
            include_str!("../../tests/core-acceptance/cases/supervisor-restart-backoff.hew"),
            "configured\n100\n200\n400\n500\n500\nconfigured\nbackoff recovered\n",
        ),
        (
            include_str!(
                "../../tests/core-acceptance/cases/supervisor-restart-backoff-strategies.hew"
            ),
            "strategies retain their roles\n",
        ),
        (
            include_str!(
                "../../tests/core-acceptance/cases/supervisor-restart-backoff-invalid.hew"
            ),
            "invalid policies refused before construction\n",
        ),
        (
            include_str!("../../tests/core-acceptance/cases/driver-virtual-supervisor-backoff.hew"),
            "true\n",
        ),
        (
            include_str!("../../tests/core-acceptance/cases/supervisor-restart-immediate.hew"),
            "true\n",
        ),
        (
            include_str!(
                "../../tests/core-acceptance/cases/supervisor-restart-backoff-default-maximum.hew"
            ),
            "true\n20000\n30000\n30000\n60000\n60000\n60000\n60000\n",
        ),
        (
            include_str!("../../tests/core-acceptance/cases/supervisor-child-backoff.hew"),
            "supervisor\nupstream\nchild backoff\n",
        ),
        (
            include_str!(
                "../../tests/core-acceptance/cases/supervisor-group-restart-absorbs-delay.hew"
            ),
            "start slow\nstart quick\nstart slow\nstart quick\n0\none group restart\n",
        ),
        (
            include_str!("../../tests/core-acceptance/cases/supervisor-group-restart-repeated.hew"),
            "repeated group restarts recovered\n",
        ),
    ] {
        let trace = execute_options(source, "ok", options, hew_compile::SourceSet::in_memory());
        assert_eq!(stdout(&trace), expected);
        assert_eq!(trace["final_state"]["exit_code"], 0);
    }
}

#[test]
fn supervisor_backoff_cancellation_keeps_the_unrecovered_fault() {
    let source =
        include_str!("../../tests/core-acceptance/cases/supervisor-restart-backoff-cancel.hew");
    let trace = execute_options(
        source,
        "ok",
        r#"{"replay":{"virtual_clock":{"epoch_ms":0,"current_ms":0,"tick_ms":0}}}"#,
        hew_compile::SourceSet::in_memory(),
    );
    assert_eq!(stdout(&trace), "pending restart cancelled\n");
    assert_eq!(trace["final_state"]["exit_code"], 1);
    assert_eq!(trace["final_state"]["virtual_clock"]["current_ms"], 0);
}

#[test]
fn supervised_restarting_role_reports_restarting_and_retries_after_recovery() {
    let source = include_str!("../../tests/core-acceptance/cases/supervisor-restarting-error.hew");
    let trace = execute_options(
        source,
        "ok",
        r#"{"replay":{"virtual_clock":{"epoch_ms":0,"current_ms":0,"tick_ms":0}}}"#,
        hew_compile::SourceSet::in_memory(),
    );
    assert_eq!(
        stdout(&trace),
        "bare:restarting\nwait:restarting\npolicy:rejected:restarting\nmailbox:rejected:restarting\nretried:ok\nstopped:dead\nbudget:dead\nbudget:policy:dead\nbudget:mailbox:dead\n"
    );
    assert_eq!(trace["final_state"]["exit_code"], 1);
}

#[test]
fn fmt_fixed_and_math_predicates_match_native_edge_cases_in_sandbox() {
    let trace = execute(
        r#"import std.fmt;
import std.math;

fn main() {
    assert(fmt.fixed(3.14159, 2) == "3.14");
    assert(fmt.fixed(3.14159, 0) == "3");
    assert(fmt.fixed(3.14159, -5) == "3");
    assert(fmt.fixed(2.5, 0) == "2");
    assert(fmt.fixed(3.5, 0) == "4");
    assert(fmt.fixed(0.25, 1) == "0.2");
    assert(fmt.fixed(0.75, 1) == "0.8");
    assert(fmt.fixed(1.005, 2) == "1.00");
    assert(fmt.fixed(-0.0, 2) == "-0.00");
    assert(fmt.fixed(-0.0, 0) == "-0");
    assert(fmt.fixed(-1.0e-20, 2) == "-0.00");
    assert(fmt.fixed(0.0 / 0.0, 2) == "NaN");
    assert(fmt.fixed(1.0 / 0.0, 2) == "inf");
    assert(fmt.fixed(-1.0 / 0.0, 2) == "-inf");
    assert(fmt.fixed(1.0e25, 2) == "10000000000000000905969664.00");
    let capped = fmt.fixed(1.5, 500);
    assert(capped.len() == 327);
    assert(capped.starts_with("1.500000"));
    let sub = fmt.fixed(math.from_bits(1), 325);
    assert(sub.len() == 327);
    assert(sub.ends_with("00049"));

    assert(math.is_nan(0.0 / 0.0));
    assert(!math.is_nan(1.0));
    assert(math.is_infinite(1.0 / 0.0));
    assert(math.is_infinite(-1.0 / 0.0));
    assert(!math.is_infinite(1.0));
    assert(math.is_finite(42.5));
    assert(math.is_finite(-0.0));
    assert(!math.is_finite(1.0 / 0.0));
    assert(!math.is_finite(0.0 / 0.0));
    println("fmt-math-sandbox-ok");
}
"#,
    );
    assert_eq!(stdout(&trace), "fmt-math-sandbox-ok\n");
}

#[test]
fn os_args_tail_drops_program_name_in_sandbox() {
    let source = r"import std.os;

fn main() {
    let tail = os.args_tail();
    println(tail.len());
    for arg in tail {
        println(arg);
    }
}
";
    let empty = execute_options(
        source,
        "ok",
        r#"{"argv":[]}"#,
        hew_compile::SourceSet::in_memory(),
    );
    assert_eq!(stdout(&empty), "0\n");

    let prog_only = execute_options(
        source,
        "ok",
        r#"{"argv":["myprog"]}"#,
        hew_compile::SourceSet::in_memory(),
    );
    assert_eq!(stdout(&prog_only), "0\n");

    let with_args = execute_options(
        source,
        "ok",
        r#"{"argv":["myprog","--flag","hello"]}"#,
        hew_compile::SourceSet::in_memory(),
    );
    assert_eq!(stdout(&with_args), "2\n--flag\nhello\n");
}

#[test]
fn toml_wire_decode_roundtrips_tables_before_scalars_in_sandbox() {
    let trace = execute(include_str!(
        "../../tests/core-acceptance/cases/toml-wire-decode.hew"
    ));
    assert_eq!(stdout(&trace), "toml-wire-ok\n");
}

#[test]
fn a_supervised_role_resolves_the_fresh_state_after_a_fault() {
    let trace = execute(
        r#"actor Worker {
    var count: i64;
    receive fn bump() -> i64 {
        count = count + 1;
        count
    }
    receive fn fail() {
        panic("restart me");
    }
}

supervisor Tree {
    strategy: one_for_one;
    intensity: 3 within 10s;
    child worker: Worker { count: 10 };
}

fn main() {
    let tree = spawn Tree;
    let role = tree.worker;
    println(match role.bump() {
        .Ok(n) => n,
        .Err(_) => -1,
    });
    let _ = role.fail();
    restarted(role);
    println(match role.bump() {
        .Ok(n) => n,
        .Err(_) => -1,
    });
}
"#,
    );
    assert_eq!(stdout(&trace), "11\n11\n");
}

#[test]
fn close_waits_for_the_stop_hook() {
    let trace = execute(
        r#"
actor Worker {
    #[on(stop)]
    fn stopped() { println("stopped"); }
    receive fn work() { println("worked"); }
}
fn main() {
    let worker = spawn Worker;
    let _ = worker.work();
    stop(worker);
    stopped(worker);
    println("closed");
}
"#,
    );
    assert_eq!(stdout(&trace), "worked\nstopped\nclosed\n");
}

#[test]
fn a_declared_handler_failure_is_the_callers_typed_error() {
    let trace = execute(
        r#"
actor Worker {
    receive fn work(n: i64) -> i64 fails string {
        if n < 0 { return error "negative"; }
        n * 2
    }
}
fn main() {
    let worker = spawn Worker;
    println(match worker.work(-1) { .Err(.Failed(message)) => message, _ => "wrong outcome" });
    println(match worker.work(5) { .Ok(n) => n, .Err(_) => -1 });
}
"#,
    );
    assert_eq!(stdout(&trace), "negative\n10\n");
}

#[test]
fn forked_tasks_publish_values_and_a_scope_joins_discarded_handles() {
    let trace = execute(
        r#"
fn double(n: i64) -> i64 { sleep(1ms); n * 2 }
fn main() {
    scope {
        let first = fork double(3);
        let second = fork double(4);
        println(await first);
        println(await second);
        fork { sleep(2ms); println("drained"); };
    }
    println("scope finished");
}
"#,
    );
    assert_eq!(stdout(&trace), "6\n8\ndrained\nscope finished\n");
}

#[test]
fn select_plain_call_source_executes() {
    assert_native_manifest("select-plain-call-arm", hew_compile::SourceSet::in_memory());
}

#[test]
fn select_keeps_a_losing_task_joinable() {
    let trace = execute(
        r"fn delayed(n: i64, delay: duration) -> i64 {
    sleep(delay);
    n
}

fn main() {
    scope {
        let slow = fork delayed(2, 20ms);
        let fast = fork delayed(1, 1ms);
        select {
            value from slow => println(value),
            value from fast => {
                println(value);
                println(await slow);
            }
        }
    }
}
",
    );
    assert_eq!(stdout(&trace), "1\n2\n");
}

#[test]
fn select_waits_on_actor_completions() {
    let trace = execute(
        r#"actor Worker {
    let delay: duration;
    receive fn work(n: i64) -> i64 {
        sleep(delay);
        n
    }
}

fn main() {
    let slow = spawn Worker { delay: 20ms };
    let fast = spawn Worker { delay: 1ms };
    select {
        result from slow.work(2) => println(result.expect("slow")),
        result from fast.work(1) => println(result.expect("fast")),
    }
}
"#,
    );
    assert_eq!(stdout(&trace), "1\n");
}

#[test]
fn an_actor_handler_joins_parallel_requests_without_reentering_its_state() {
    let trace = execute(include_str!(
        "../../tests/core-acceptance/cases/scope-result-task-handle.hew"
    ));
    assert_eq!(stdout(&trace), "18\n");
}

#[test]
fn positional_record_payloads_cannot_hide_a_scoped_task() {
    let rejected = hew_wasm::sandbox::compile_to_sandbox_bytecode_with_inputs(
        include_str!("../../tests/core-acceptance/cases/task-generic-record-callback-escape.hew"),
        Some("sandbox-vm-export"),
        hew_compile::SourceSet::in_memory(),
    )
    .expect("source refusal is a diagnostic");
    assert!(rejected.bytecode.is_none());
    assert!(rejected.diagnostics.iter().any(|diagnostic| {
        diagnostic.kind == "InvalidOperation"
            && diagnostic
                .message
                .contains("a task handle cannot outlive its scope")
    }));
}

#[test]
fn pipe_send_and_receive_resume_through_backpressure() {
    let trace = execute(
        r#"
import std.stream;
fn main() {
    let (sink, input): (stream.Sink<string>, stream.Stream<string>) =
        stream.pipe(1).expect("pipe");
    scope {
        fork {
            sink.send("first").expect("send");
            sink.send("second").expect("send");
            sink.close();
        };
        println(input.recv().expect("first"));
        println(input.recv().expect("second"));
        println(match input.recv() { .None => "EOF", .Some(_) => "extra" });
        input.close();
    }
}
"#,
    );
    assert_eq!(stdout(&trace), "first\nsecond\nEOF\n");
}

#[test]
fn selection_timeout_leaves_the_pipe_read_half_usable() {
    let trace = execute(include_str!(
        "../../tests/core-acceptance/cases/select-timer-arm.hew"
    ));
    assert_eq!(stdout(&trace), "timeout\nreceived late\nclosed\n");
}

#[test]
fn actor_task_and_pipe_selection_compose_without_consuming_losers() {
    let trace = execute(include_str!(
        "../../tests/core-acceptance/cases/select-actor-call-arm.hew"
    ));
    assert_eq!(
        stdout(&trace),
        "OWNED ACTOR REPLY\ntask still joinable\nreceiver still usable\nreceiver evaluated once\nprepared receiver\n"
    );
}

#[test]
fn a_scope_deadline_runs_cleanup_before_recovery() {
    let trace = execute(
        r#"
fn main() {
    let result = scope within 2ms {
        defer println("cleaned");
        sleep(10s);
        "unreachable"
    } handle failure {
        println(f"{failure}");
        match failure {
            .Deadline { message } => message,
            .Fault { message } => "wrong failure",
        }
    };
    println(f"structured message: {result}");
    let contextual = ScopeFailure.Deadline { message: "reading purchase orders" };
    println(f"{contextual}");
}
"#,
    );
    assert_eq!(
        stdout(&trace),
        "cleaned\nDeadline\nstructured message: Deadline\nDeadline: reading purchase orders\n"
    );
    assert_eq!(trace["final_state"]["virtual_clock"]["current_ms"], 2);
}

#[test]
fn race_cancels_and_drains_the_loser_before_returning() {
    let trace = execute(
        r"
fn delayed(value: i64, delay: duration) -> i64 {
    defer println(value);
    sleep(delay);
    value
}
fn main() {
    println(await race [delayed(1, 1ms), delayed(2, 10s)]);
}
",
    );
    assert_eq!(stdout(&trace), "1\n2\n1\n");
    assert_eq!(trace["final_state"]["virtual_clock"]["current_ms"], 1);
}

#[test]
fn a_task_fault_reaches_scope_recovery_after_deferred_cleanup() {
    assert_native_manifest(
        "task-fault-cleanup-diagnostic",
        hew_compile::SourceSet::in_memory(),
    );
}

#[test]
fn mailbox_submission_reports_acceptance_and_full_rejection() {
    let trace = execute(
        r#"actor Worker {
    mailbox 1 overflow block;
    receive fn work(value: i64) {
        println(value);
    }
}

actor Driver {
    receive fn run(worker: Worker) {
        let inbox = mailbox(worker, on_full: .Reject);
        println(match inbox.work(1) {
            .Ok(.Accepted) => "accepted",
            _ => "wrong first outcome",
        });
        println(match inbox.work(2) {
            .Err(ActorError.Rejected(failure)) => match failure.reason {
                .Full => "full",
                _ => "wrong reason",
            }
            _ => "wrong second outcome",
        });
    }
}

fn main() {
    let worker = spawn Worker;
    let driver = spawn Driver;
    let _ = driver.run(worker);
}
"#,
    );
    assert_eq!(stdout(&trace), "accepted\nfull\n1\n");
}

#[test]
fn waiting_submission_resumes_when_a_mailbox_slot_opens() {
    let trace = execute(
        r#"actor Worker {
    mailbox 1 overflow block;
    receive fn work(value: i64) {
        println(value);
    }
}

actor Driver {
    receive fn run(worker: Worker) {
        let inbox = mailbox(worker, on_full: .Wait);
        let _ = inbox.work(1);
        let _ = inbox.work(2);
        println("submitted");
    }
}

fn main() {
    let worker = spawn Worker;
    let driver = spawn Driver;
    let _ = driver.run(worker);
}
"#,
    );
    assert_eq!(stdout(&trace), "1\nsubmitted\n2\n");
}

#[test]
fn a_clean_actor_close_releases_every_forked_pipe_producer() {
    let trace = execute(include_str!(
        "../../tests/core-acceptance/cases/actor-fork-sink-clean-close.hew"
    ));
    assert_eq!(
        stdout(&trace),
        "handler returned\nfirst=1\nsecond=2\nclean-none-3\n"
    );
}

#[test]
fn a_crashed_actor_discloses_its_fault_after_buffered_pipe_values() {
    let trace = execute_expected(
        include_str!("../../tests/core-acceptance/cases/actor-fork-sink-crash-disclosed.hew"),
        "panic",
    );
    assert_eq!(stdout(&trace), "handler crashed\nfirst=1\n");
    assert_eq!(
        trace["final_state"]["runtime_failures"][0]["message"],
        "producer crash"
    );
}

#[test]
fn a_failed_child_cancels_other_work_before_scope_recovery() {
    let trace = execute(
        r#"
fn fail() { sleep(1ms); panic("child failed"); }
fn slow() {
    defer println("slow cleaned");
    sleep(10s);
    println("unreachable");
}
fn main() {
    scope {
        fork fail();
        fork slow();
    } handle failure {
        match failure {
            .Fault { message } => println(message),
            .Deadline { message } => println("wrong failure"),
        }
    };
}
"#,
    );
    assert_eq!(stdout(&trace), "slow cleaned\nchild failed\n");
    assert_eq!(trace["final_state"]["virtual_clock"]["current_ms"], 1);
}

#[test]
fn rejected_completion_requests_keep_owned_payloads_for_retry_and_redirection() {
    let trace = execute(include_str!(
        "../../tests/core-acceptance/cases/actor-policy-reject.hew"
    ));
    assert_eq!(
        stdout(&trace),
        "submitted: accepted\nrejected: Full: the destination mailbox is full\ntrue\n2\n2\ntrue\ntrue\nclosed\n"
    );
}

#[test]
fn a_crash_hook_observes_the_last_valid_state_before_restart() {
    let trace = execute(include_str!(
        "../../tests/core-acceptance/cases/actor-crash-last-valid-state.hew"
    ));
    assert_eq!(
        stdout(&trace),
        "CHANGED!\nlast valid crash state, fresh restart\n"
    );
    // The 100ms compute deadline crosses 100 compiler-authored 4000-poll slices.
    let trace = assert_native_manifest_options(
        "crash-hook-suspension",
        hew_compile::SourceSet::in_memory(),
        r#"{"stepBudget":2000000}"#,
        "ok",
    );
    // One helper millisecond, two authored 100ms deadlines and eight 1ms releases.
    assert_eq!(trace["final_state"]["virtual_clock"]["current_ms"], 209);
}

#[test]
fn crash_info_uses_the_native_public_crash_kind() {
    let trace = execute(include_str!(
        "../../tests/core-acceptance/cases/crash-info-hook-fields.hew"
    ));
    assert_eq!(stdout(&trace), "Fault\ncrash hook payload\n");
    assert_eq!(trace["final_state"]["exit_code"], 42);
    let trace = execute(include_str!(
        "../../tests/core-acceptance/cases/actor-mailbox-fails-faults.hew"
    ));
    assert_eq!(
        stdout(&trace),
        "open\nvault\n60\nHandlerFailed\nopen\n100\nHandlerFailed\nvault\n50\n"
    );
}

#[test]
fn actor_periodic_handlers_follow_lifecycle_and_restart() {
    assert_native_manifest(
        "actor-periodic-handlers",
        hew_compile::SourceSet::in_memory(),
    );
}

#[test]
fn actor_one_shot_timers_preserve_ownership_and_overdue_faults() {
    for name in [
        "actor-one-shot-lifetime",
        "actor-timer-overdue-compute",
        "actor-timer-discard-overdue",
    ] {
        assert_native_manifest(name, hew_compile::SourceSet::in_memory());
    }
    let failed = execute_options(
        include_str!("../../tests/core-acceptance/cases/actor-timer-construction-overdue.hew"),
        "panic",
        "{}",
        hew_compile::SourceSet::in_memory(),
    );
    let closed = stdout(&failed);
    let mut closed: Vec<_> = closed.lines().collect();
    assert_eq!(closed.pop(), Some("closed state"));
    closed.sort_unstable();
    assert_eq!(
        closed,
        ["closed overdue", "closed pending", "closed queued"]
    );
    let mut module = semantics(include_str!(
        "../../tests/core-acceptance/cases/actor-one-shot-lifetime.hew"
    ))
    .into_semantics();
    let operation = module
        .module
        .functions
        .iter_mut()
        .flat_map(|function| &mut function.blocks)
        .find_map(|block| match &mut block.terminator {
            hew_sir::SemTerminator::ActorCall {
                operation: hew_sir::ActorOperation::TimerSchedule { policy, .. },
                ..
            } => Some(policy),
            _ => None,
        })
        .expect("source demanded a timer operation");
    *operation = hew_types::actor_delivery::SendPolicy::Wait;
    let diagnostics = hew_sir::verify_module(&module.module);
    assert!(format!("{diagnostics:?}").contains("a timer cannot wait for mailbox capacity"));
}

#[test]
fn actor_timer_eviction_before_sleep_preserves_the_pending_fault() {
    let trace = execute(
        r#"
        actor Latest {
            mailbox 1 overflow drop_old;
            receive fn run() {
                let _ = mailbox(self, after: 0ms, overdue: 1h).tick();
                sleep(10ms);
                match mailbox(self, on_full: .Reject).filler() {
                    .Ok(_) => {}
                    .Err(_) => panic("filler was not admitted"),
                }
                sleep(1h);
                panic("pending timer fault was lost");
            }
            receive fn filler() {}
            receive fn tick() { panic("evicted timer started"); }
            receive fn ping() {}
            #[on(crash)]
            fn crashed(info: CrashInfo) -> CrashAction {
                assert(match info.kind {
                    .TimerOverdue => true,
                    _ => false,
                });
                println("pending overdue preserved");
                CrashAction.Restart
            }
        }
        supervisor App {
            strategy: one_for_one;
            intensity: 5 within 60s;
            child latest: Latest;
        }
        fn main() {
            let app = spawn App;
            assert(app.latest.run().is_err());
            restarted(app.latest);
            app.latest.ping().expect("latest restarted");
            stop(app);
            stopped(app);
        }
        "#,
    );
    assert_eq!(stdout(&trace), "pending overdue preserved\n");
    let errors = trace["final_state"]["stderr"].as_array().unwrap();
    assert!(errors.iter().any(|line| line
        .as_str()
        .unwrap()
        .contains("actor crash in Latest.run (actor 1): ActorTimerOverdue")));
    assert!(!errors
        .iter()
        .any(|line| line.as_str().unwrap().contains("UserPanic")));
}

#[test]
fn indexed_unicode_values_preserve_scalar_operations_and_snapshots() {
    let trace = execute(include_str!(
        "../../tests/core-acceptance/cases/string-indexed-unicode.hew"
    ));
    assert_eq!(
        stdout(&trace),
        "222:407\n222:407\nindexed Unicode preserved\n"
    );
}

#[test]
fn structural_display_preserves_checked_nested_and_alias_selections() {
    for (source, expected) in [
        (
            include_str!("../../tests/core-acceptance/cases/alias-trait-impls.hew"),
            "alias traits preserved\n",
        ),
        (
            include_str!("../../tests/core-acceptance/cases/structural-rendering-display.hew"),
            "Report { current: west=3C, history: [Some(west=3C), None], tagged: reviewed:9 }\n(west=3C, archived:kept)\n[Circle { radius: 3 }, Square(1), Sample { reading: west=3C }, Missing]\n{latest: west=3C}\nwest=3C\nwest\n",
        ),
        (
            include_str!("../../tests/core-acceptance/cases/structural-rendering-aliases.hew"),
            "Report { readings: readings(2), archived: Some(readings(2)), plain: [3, 5], pair: (readings(2), west) }\n[Update { readings: readings(2) }, History(Some(readings(2)))]\nStations { values: {west: readings(2)} }\nreadings(2)\n",
        ),
    ] {
        assert_eq!(stdout(&execute(source)), expected);
    }
}

#[test]
fn a_nested_display_fault_skips_later_callbacks_and_unwinds() {
    let trace = execute_expected(
        include_str!("../../tests/core-acceptance/cases/structural-rendering-display-fault.hew"),
        "trap",
    );
    assert_eq!(trace["result"], "trap");
    assert_eq!(stdout(&trace), "");
}

#[test]
fn generators_stay_lazy_and_drain_early_close_before_returning() {
    let trace = execute(include_str!(
        "../../tests/core-acceptance/cases/generator-values.hew"
    ));
    assert_eq!(
        stdout(&trace),
        "WORD\nWORD:0\nWORD:1\nWORD:2\nWORD cleaned\nEARLY:0\nEARLY cleaned\nafter early\ndone\n"
    );
}

#[test]
fn generators_close_through_records_variants_captures_and_lazy_owners() {
    let trace = execute(include_str!(
        "../../tests/core-acceptance/cases/generator-nested-values.hew"
    ));
    assert_eq!(
        stdout(&trace),
        "record\nrecord cleaned\nenum\nenum cleaned\nclosure\nclosure cleaned\npartial\nEXTRACTED\npartial cleaned\nlazy\nlazy cleaned\ndone\n"
    );
}

#[test]
fn a_generator_cleanup_fault_unwinds_its_consumer() {
    let trace = execute_expected(
        include_str!("../../tests/core-acceptance/cases/generator-close-fault.hew"),
        "panic",
    );
    assert_eq!(stdout(&trace), "first\n");
}

#[test]
fn generator_close_composes_with_race_cancellation() {
    let trace = execute(include_str!(
        "../../tests/core-acceptance/cases/race-loser-generator-cleanup.hew"
    ));
    assert_eq!(
        stdout(&trace),
        "closed loser\nselected\ndone\nclosed winner\n"
    );
}

#[test]
fn generator_deadline_drains_producer_and_consumer_cleanup() {
    let trace = execute_expected(
        include_str!("../../tests/core-acceptance/cases/generator-deadline.hew"),
        "panic",
    );
    assert_eq!(
        stdout(&trace),
        "PRODUCER\nPRODUCER cleaned\nCONSUMER cleaned\n"
    );
}

#[test]
fn yielded_and_returned_generators_keep_distinct_owned_outputs() {
    let trace = execute(include_str!(
        "../../tests/core-acceptance/cases/generator-nested-outputs.hew"
    ));
    assert_eq!(
        stdout(&trace),
        "yielded\nreceived\nyielded cleaned\nreturned\nreturned cleaned\nfinished\ndone\n"
    );
}

#[test]
fn generic_actors_stream_owned_values_with_backpressure() {
    let trace = execute(include_str!(
        "../../tests/core-acceptance/cases/actor-generic-instances.hew"
    ));
    assert_eq!(
        stdout(&trace),
        "distinct generic actors and owned replies\n"
    );
}

#[test]
fn nested_supervisor_roles_follow_group_replacements() {
    let trace = execute(include_str!(
        "../../tests/core-acceptance/cases/supervisor-mixed-strategies.hew"
    ));
    assert_eq!(
        stdout(&trace),
        "mixed child kinds obey declaration-ordered restart strategies\n"
    );
    assert_eq!(trace["final_state"]["exit_code"], 0);
}

#[test]
fn pools_restart_only_the_failed_member_from_its_template() {
    assert_native_manifest(
        "supervisor-pool-lifecycle",
        hew_compile::SourceSet::in_memory(),
    );
}

#[test]
fn pool_count_refusal_precedes_child_bootstrap_and_cleans_the_caller() {
    for source in [
        include_str!("../../tests/core-acceptance/cases/supervisor-pool-count-zero.hew"),
        include_str!("../../tests/core-acceptance/cases/supervisor-pool-count-negative.hew"),
        include_str!("../../tests/core-acceptance/cases/supervisor-pool-count-overflow.hew"),
    ] {
        let trace = execute_expected(source, "panic");
        assert_eq!(stdout(&trace), "count evaluated\ncaller cleaned\n");
        assert_eq!(
            trace["final_state"]["runtime_failures"][0]["message"],
            "supervisor pool count must be between 1 and 2147483647",
        );
    }
}

#[test]
fn pool_count_expression_fault_cleans_borrowed_construction_config() {
    let trace = execute_expected(
        include_str!("../../tests/core-acceptance/cases/supervisor-pool-count-fault.hew"),
        "panic",
    );
    assert_eq!(stdout(&trace), "count evaluated\ncaller cleaned\n");
    assert_eq!(
        trace["final_state"]["runtime_failures"][0]["message"],
        "count evaluated"
    );
}

#[test]
fn declined_roles_stay_spent_and_keep_the_run_unsuccessful() {
    let trace = execute(include_str!(
        "../../tests/core-acceptance/cases/supervisor-declined-role-group-restart.hew"
    ));
    assert_eq!(
        stdout(&trace),
        "a declined role stays dead through a sibling group restart\n"
    );
    assert_eq!(trace["final_state"]["exit_code"], 1);
}

#[test]
fn a_nested_start_failure_drains_previously_started_siblings() {
    let trace = execute_expected(
        include_str!("../../tests/core-acceptance/cases/supervisor-nested-init-fault.hew"),
        "panic",
    );
    assert_eq!(stdout(&trace), "COMPLETED CHILD RELEASED\n");
}

#[test]
fn zero_restart_budget_settles_nested_roles_without_restarting() {
    let trace = execute(include_str!(
        "../../tests/core-acceptance/cases/supervisor-zero-budget.hew"
    ));
    assert_eq!(
        stdout(&trace),
        "ONE INITIAL INCARNATION\nzero budget performs no restart\n"
    );
    assert_eq!(trace["final_state"]["exit_code"], 1);
}

#[test]
fn simultaneous_sibling_faults_settle_after_effective_group_recovery() {
    let source = r#"actor Worker {
    var value: i64 = 7;
    receive fn fail() {
        sleep(1ms);
        panic("group failure");
    }
    receive fn get() -> i64 {
        value
    }
}

supervisor Group {
    strategy: one_for_all;
    intensity: 1 within 60s;
    child first: Worker;
    child second: Worker;
}

fn main() {
    let group = spawn Group;
    scope {
        let first = fork group.first.fail();
        let second = fork group.second.fail();
        let _ = await first;
        let _ = await second;
    };
    restarted(group.first);
    println(group.first.get().expect("recovered first"));
    println(group.second.get().expect("recovered second"));
    stop(group);
    stopped(group);
}
"#;
    for seed in [0, 1, 7, 42] {
        let options =
            serde_json::json!({"schedulerPolicy": "chaos", "replay": {"seed": seed}}).to_string();
        let trace = execute_options(source, "ok", &options, hew_compile::SourceSet::in_memory());
        assert_eq!(stdout(&trace), "7\n7\n");
        assert_eq!(trace["final_state"]["exit_code"], 0, "{trace:#}");
        let replay = serde_json::json!({"replay": trace["replay"]}).to_string();
        assert_eq!(
            execute_options(source, "ok", &replay, hew_compile::SourceSet::in_memory()),
            trace
        );
    }
}

#[test]
fn nested_display_resumes_peer_calls_and_drains_actor_close_cancellation() {
    let trace = execute(include_str!(
        "../../tests/core-acceptance/cases/structural-rendering-actor-lifecycle.hew"
    ));
    assert_eq!(
        stdout(&trace),
        "start [1, 2]\nfinished ONE\n{west: [ONE]}\nfinished ONE\nfault returned\nstart [1, 2]\nfinished CANCELLED\ncancelled formatter closed\n"
    );
    assert_eq!(trace["final_state"]["exit_code"], 1);
    assert_eq!(trace["final_state"]["virtual_clock"]["current_ms"], 0);
}

#[test]
fn authored_resource_close_runs_once_for_explicit_and_implicit_release() {
    let trace = execute(include_str!(
        "../../tests/core-acceptance/cases/resource-close-consumes.hew"
    ));
    assert_eq!(
        stdout(&trace),
        "close e1\nreleased early\nlate live 2\nclose l2\n"
    );
}

#[test]
fn authored_close_compute_helpers_yield_to_the_queued_peer() {
    assert_native_manifest_options(
        "compute-close-safepoints",
        hew_compile::SourceSet::in_memory(),
        r#"{"stepBudget":2000000}"#,
        "ok",
    );
}

#[test]
fn seeded_driver_covers_serialized_and_lost_deposits() {
    for (name, seed) in [
        ("driver-lost-update-random-1", 1),
        ("driver-lost-update-random-13", 13),
        ("driver-lost-update-hooks-random-1", 1),
        ("driver-lost-update-hooks-random-13", 13),
    ] {
        let options =
            serde_json::json!({"schedulerPolicy": "chaos", "replay": {"seed": seed}}).to_string();
        let trace = assert_native_manifest_options(
            name,
            hew_compile::SourceSet::in_memory(),
            &options,
            "ok",
        );
        let replay = serde_json::json!({"replay": trace["replay"]}).to_string();
        assert_eq!(
            assert_native_manifest_options(
                name,
                hew_compile::SourceSet::in_memory(),
                &replay,
                "ok"
            ),
            trace
        );
    }
}

#[test]
fn an_owned_return_transfers_its_close_fault_to_the_caller() {
    let trace = execute_expected(
        include_str!("../../tests/core-acceptance/cases/resource-close-fault-returned-owner.hew"),
        "panic",
    );
    assert_eq!(stdout(&trace), "working\nclose 7\n");
}

#[test]
fn resource_close_faults_drain_remaining_handler_and_actor_owners() {
    let frame = execute(include_str!(
        "../../tests/core-acceptance/cases/resource-close-fault-frame-owners.hew"
    ));
    assert_eq!(stdout(&frame), "close 2\nclose 1\nrestarted\n");
    assert_eq!(frame["final_state"]["exit_code"], 0);
    let state = execute_expected(
        include_str!("../../tests/core-acceptance/cases/resource-close-fault-actor-state.hew"),
        "panic",
    );
    assert_eq!(stdout(&state), "close 2\nclose 1\n");
}

#[test]
fn cancellation_preserves_a_resource_close_failure() {
    let trace = execute_expected(
        include_str!("../../tests/core-acceptance/cases/resource-close-fault-cancel-edge.hew"),
        "panic",
    );
    assert_eq!(stdout(&trace), "close 9\n");
}

#[test]
fn dead_actor_calls_drain_their_consumed_message_before_returning() {
    let source = include_str!("../../tests/core-acceptance/cases/resource-close-dead-ask.hew");
    let trace = execute(source);
    assert_eq!(stdout(&trace), "closed 9\ndead\n");
    assert_eq!(trace["final_state"]["exit_code"], 0);

    let failure = source.replace(
        "expect(\"audit\");",
        "expect(\"audit\"); panic(\"close failed\");",
    );
    let trace = execute_expected(&failure, "panic");
    assert_eq!(stdout(&trace), "closed 9\n");
}

#[test]
fn observed_machine_feeds_snapshot_lag_and_detach() {
    assert_native_manifest("machine-observed-feed", hew_compile::SourceSet::in_memory());
}

#[test]
fn http_routing_and_strict_url_decoding_use_shared_source_oracles() {
    for name in ["http-router", "example-http-router"] {
        assert_native_manifest(name, hew_compile::SourceSet::in_memory());
    }
}

#[test]
fn quantified_closures_keep_one_environment_across_instantiations() {
    assert_native_manifest(
        "generic-closure-composition",
        hew_compile::SourceSet::in_memory(),
    );
}

#[test]
fn invoked_once_callables_release_their_resource_captures() {
    for name in ["once-callable-capture-cleanup", "callable-parameter-modes"] {
        assert_native_manifest(name, hew_compile::SourceSet::in_memory());
    }
}

#[test]
fn once_callable_cleanup_preserves_body_and_result_faults() {
    for name in [
        "callable-once-close-body-fault",
        "callable-once-close-result-fault",
        "callable-once-suspending-close-fault",
    ] {
        assert_native_manifest_options(name, hew_compile::SourceSet::in_memory(), "{}", "panic");
    }
}

#[test]
fn lazy_values_preserve_single_owner_initialization_and_terminal_failure() {
    for name in ["lazy-values", "lazy-values-terminal"] {
        assert_native_manifest(name, hew_compile::SourceSet::in_memory());
    }
}

#[test]
fn streams_satisfy_generic_iterator_bounds() {
    assert_native_manifest(
        "stream-generic-iterator",
        hew_compile::SourceSet::in_memory(),
    );
}

#[test]
fn pipelines_preserve_order_and_drain_on_every_exit() {
    for name in [
        "pipeline-generator-composition",
        "example-concurrent-pipeline",
        "pipeline-owned-forwarding",
        "pipeline-bounded-admission",
        "pipeline-stdlib-pipeline-owned-normal",
        "pipeline-stdlib-pipeline-owned-shutdown-drain",
        "pipeline-stdlib-pipeline-owned-cancellation",
        "pipeline-stdlib-pipeline-owned-crash",
    ] {
        let mut inputs = hew_compile::SourceSet::in_memory();
        inputs.insert(
            "pipeline_support/items.hew",
            include_str!("../../tests/core-acceptance/cases/pipeline_support/items.hew"),
        );
        assert_native_manifest(name, inputs);
    }
}

#[test]
fn bounded_semaphore_handles_retain_only_runtime_bookkeeping() {
    assert_native_manifest(
        "actor-owned-budget-semaphore",
        hew_compile::SourceSet::in_memory(),
    );
}

#[test]
fn content_adapters_share_typed_generator_ownership() {
    assert_native_manifest(
        "guarded_arms_sink_fallthrough",
        hew_compile::SourceSet::in_memory(),
    );
    assert_native_manifest(
        "actor-owned-budget-stream-adapters",
        hew_compile::SourceSet::in_memory(),
    );
    assert_native_manifest("stream-adapter-select", hew_compile::SourceSet::in_memory());
    assert_native_manifest(
        "stream-content-framing",
        hew_compile::SourceSet::in_memory(),
    );
    assert_native_manifest(
        "stream-adapter-invalid-utf8",
        hew_compile::SourceSet::in_memory(),
    );
}

#[test]
fn pipelines_close_actor_streams_before_next_turn() {
    assert_native_manifest("pipeline-actor-stream", hew_compile::SourceSet::in_memory());
}

#[test]
fn generator_send_local_and_imported_producers_execute() {
    let mut inputs = hew_compile::SourceSet::in_memory();
    inputs.insert(
        "generator_send_support/safe.hew",
        include_str!("../../tests/core-acceptance/cases/generator_send_support/safe.hew"),
    );
    assert_native_manifest("generator-send-local-state", inputs);
}

#[test]
fn generator_send_refusals_match_native_source_contracts() {
    let root = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../tests/core-acceptance");
    for name in [
        "generator-send-retained-reject",
        "generator-send-callback-reject",
        "generator-send-reassigned-reject",
        "generator-send-factory-reject",
        "generator-send-imported-reject",
        "generator-send-retained-value-reject",
    ] {
        let manifest = std::fs::read_to_string(root.join(format!("cases/{name}.toml"))).unwrap();
        let manifest: toml::Value = toml::from_str(&manifest).unwrap();
        let case = &manifest["case"][0];
        let source = std::fs::read_to_string(root.join(case["source"].as_str().unwrap())).unwrap();
        let mut inputs = hew_compile::SourceSet::in_memory();
        inputs.insert(
            "generator_send_support/retained.hew",
            include_str!("../../tests/core-acceptance/cases/generator_send_support/retained.hew"),
        );
        let compiled = hew_wasm::sandbox::compile_to_sandbox_bytecode_with_inputs(
            &source,
            Some("sandbox-vm-export"),
            inputs,
        )
        .unwrap();
        assert!(
            compiled.bytecode.is_none(),
            "{name} must refuse before emitting executable bytecode"
        );
        let errors: Vec<_> = compiled
            .diagnostics
            .iter()
            .filter(|diagnostic| diagnostic.severity == "error")
            .collect();
        let expected = case["expected"]["diagnostics"].as_array().unwrap();
        assert_eq!(errors.len(), expected.len(), "{name}: {errors:?}");
        for (error, expected) in errors.iter().zip(expected) {
            assert_eq!(error.kind, expected["code"].as_str().unwrap(), "{name}");
            let line = usize::try_from(expected["line"].as_integer().unwrap()).unwrap();
            let column = usize::try_from(expected["column"].as_integer().unwrap()).unwrap();
            let start = source
                .split_inclusive('\n')
                .take(line - 1)
                .map(str::len)
                .sum::<usize>()
                + column
                - 1;
            assert_eq!(
                error.start_offset, start,
                "{name} attributes the refusal to its source Send call"
            );
        }
    }
}

#[test]
fn shared_native_manifests_execute_with_matching_results() {
    for name in [
        "machine-deep-handshake",
        "actor_state_closure_field",
        "resource-close-actor-composition",
        "resource-close-actor-queued",
        "resource-close-erased-owners",
        "resource-close-task-results",
        "resource-close-sealed-request",
        "resource-close-displaced-values",
        "resource-close-displaced-fault",
        "resource-close-actor-generator",
        "resource-receiver-fallible-argument",
        "actor-reference-identity",
        "actor-call-deadline-budget",
        "generator-callable-view",
        "float-sort-values",
        "string-ordering",
    ] {
        assert_native_manifest(name, hew_compile::SourceSet::in_memory());
    }
    let mut inputs = hew_compile::SourceSet::in_memory();
    inputs.insert(
        "worker.hew",
        include_str!("../../tests/core-acceptance/fixtures/construction-capabilities/worker.hew"),
    );
    assert_native_manifest("construction-capabilities-memory", inputs);
}

#[test]
fn imported_associated_projection_bounds_execute() {
    let mut inputs = hew_compile::SourceSet::in_memory();
    inputs.insert(
        "projection_bound_support/labels.hew",
        include_str!("../../tests/core-acceptance/cases/projection_bound_support/labels.hew"),
    );
    assert_native_manifest("associated-projection-bounds", inputs);
}

#[test]
fn imported_generic_resources_specialize_and_drain_on_every_exit() {
    let mut inputs = hew_compile::SourceSet::in_memory();
    inputs.insert(
        "generic_resource_support/wrapper.hew",
        include_str!("../../tests/core-acceptance/cases/generic_resource_support/wrapper.hew"),
    );
    assert_native_manifest("generic-resource-lifecycle", inputs.clone());
    let rejected = hew_wasm::sandbox::compile_to_sandbox_bytecode_with_inputs(
        include_str!("../../tests/core-acceptance/cases/generic-resource-consume-reject.hew"),
        Some("sandbox-vm-export"),
        inputs,
    )
    .expect("source refusal is a diagnostic");
    assert!(rejected.bytecode.is_none());
    assert!(rejected
        .diagnostics
        .iter()
        .any(|diagnostic| diagnostic.severity == "error" && diagnostic.kind == "UseAfterMove"));
    assert!(rejected
        .diagnostics
        .iter()
        .any(|diagnostic| diagnostic.severity == "error" && diagnostic.kind == "UseAfterConsume"));
}

#[test]
fn parent_relative_generic_actor_imports_execute() {
    let mut inputs = hew_compile::SourceSet::in_memory();
    inputs.insert(
        "../worker.hew",
        "pub actor Worker<T> { let value: T; receive fn read() -> i64 { 1 } }",
    );
    let source = "import \"../worker.hew\"; fn main() { let worker = spawn Worker { value: 1 }; assert(worker.read().expect(\"read\") == 1); stop(worker); stopped(worker); }";
    let trace = execute_options(source, "ok", "{}", inputs);
    assert_eq!(trace["final_state"]["exit_code"], 0);
}

#[test]
fn confined_supplied_services_keep_generic_and_erased_cleanup_authority() {
    let mut inputs = hew_compile::SourceSet::in_memory();
    inputs.insert(
        "confined_service_support/component.hew",
        include_str!("../../tests/core-acceptance/cases/confined_service_support/component.hew"),
    );
    assert_native_manifest("confined-service-summaries", inputs.clone());
    let source = include_str!("../../tests/core-acceptance/cases/confined-service-summaries.hew");
    let trace = execute_options(source, "ok", "{}", inputs.clone());
    assert_eq!(stdout(&trace), "confined supplied service closed\n");
    assert_eq!(trace["final_state"]["exit_code"], 0);
    for (source, kind, message) in [
        (
            include_str!(
                "../../tests/core-acceptance/cases/confined-service-summaries-refused.hew"
            ),
            "E_CONFINED_AUTHORITY",
            "confined `run_factory` reaches `fs.open_read`",
        ),
        (
            include_str!("../../tests/core-acceptance/cases/generic-resource-bounds-refused.hew"),
            "BoundsNotSatisfied",
            "trait `ValueChild<i64>`",
        ),
    ] {
        let rejected = hew_wasm::sandbox::compile_to_sandbox_bytecode_with_inputs(
            source,
            Some("sandbox-vm-export"),
            inputs.clone(),
        )
        .expect("source refusal is a diagnostic");
        assert!(rejected.bytecode.is_none());
        assert!(
            rejected.diagnostics.iter().any(|diagnostic| {
                diagnostic.severity == "error"
                    && diagnostic.kind == kind
                    && diagnostic.message.contains(message)
            }),
            "{:?}",
            rejected.diagnostics
        );
    }
}

fn assert_native_manifest(name: &str, inputs: hew_compile::SourceSet) -> serde_json::Value {
    assert_native_manifest_options(name, inputs, "{}", "ok")
}

fn assert_native_manifest_options(
    name: &str,
    inputs: hew_compile::SourceSet,
    options: &str,
    status: &str,
) -> serde_json::Value {
    let root = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../tests/core-acceptance");
    let manifest = std::fs::read_to_string(root.join(format!("cases/{name}.toml")))
        .expect("shared native manifest");
    let manifest: toml::Value = toml::from_str(&manifest).expect("valid manifest");
    let case = &manifest["case"][0];
    let source_path = root.join(case["source"].as_str().unwrap());
    let source = std::fs::read_to_string(&source_path).expect("shared native source");
    let mut options: serde_json::Value = serde_json::from_str(options).expect("VM options");
    if let Some(arguments) = case.get("argv").and_then(toml::Value::as_array) {
        let mut argv = vec![source_path
            .file_name()
            .unwrap()
            .to_string_lossy()
            .into_owned()];
        argv.extend(arguments.iter().map(|value| {
            value
                .as_str()
                .expect("manifest argument string")
                .to_string()
        }));
        options["argv"] = serde_json::json!(argv);
    }
    let trace = execute_options(&source, status, &options.to_string(), inputs);
    assert_eq!(
        stdout(&trace),
        case["expected"]["stdout"].as_str().unwrap(),
        "{name}: {:?}",
        trace["final_state"]["stderr"]
    );
    assert_eq!(
        // The parity runner maps a terminal fault without an explicit exit to 1.
        trace["final_state"]["exit_code"].as_i64().unwrap_or(1),
        case["expected"]["exit"].as_integer().unwrap(),
        "{name}: {:?}",
        trace["final_state"]["stderr"]
    );
    trace
}

#[test]
fn cli_parser_and_examples_share_native_source_arguments_and_output() {
    for case in ["cli-commands", "example-cli-argparse"] {
        assert_native_manifest(case, hew_compile::SourceSet::in_memory());
    }
}

#[test]
fn cli_arguments_have_owned_strings_and_a_stable_default() {
    let trace = execute(
        r#"
import std.os;
fn main() {
    var arguments = os.args();
    let retained = arguments;
    assert(arguments.len() == 1);
    arguments.set(0, "changed");
    assert(os.args()[0] == "main.hew");
    println(retained[0]);
}
"#,
    );
    assert_eq!(stdout(&trace), "main.hew\n");
}

#[test]
fn cli_argument_admission_keeps_native_environment_operations_refused() {
    let trace = execute_expected(
        r#"
import std.os;
fn main() {
    println("must not execute");
    let _ = os.env("HOME");
}
"#,
        "sandbox_rejected",
    );
    assert!(stdout(&trace).is_empty());
    assert!(trace["final_state"]["sandbox_rejections"]
        .as_array()
        .unwrap()
        .iter()
        .any(|refusal| refusal["capability"]
            .as_str()
            .is_some_and(|symbol| symbol.starts_with("hew_env_"))));
}

#[test]
fn a_nested_deadline_drains_descendants_before_recovery() {
    assert_native_manifest("task-nested-deadline", hew_compile::SourceSet::in_memory());
}

#[test]
fn a_close_observer_recovers_complete_actor_cleanup_faults() {
    assert_native_manifest(
        "actor-close-retains-fault-message",
        hew_compile::SourceSet::in_memory(),
    );
}

#[test]
fn coalescing_preserves_obligations_and_closes_displaced_resources() {
    assert_native_manifest(
        "mailbox-coalesce-obligations",
        hew_compile::SourceSet::in_memory(),
    );
}

#[test]
fn coalescing_accepts_replacement_and_reports_fallback_discard() {
    assert_native_manifest(
        "mailbox_declared_loss_visible",
        hew_compile::SourceSet::in_memory(),
    );
}

#[test]
fn suspended_start_hooks_finish_before_actor_calls() {
    for case in ["on-start-suspension-low", "on-start-suspension-high"] {
        assert_native_manifest(case, hew_compile::SourceSet::in_memory());
    }
}

#[test]
fn actor_constructor_cleanup_preserves_child_rc_owner() {
    assert_native_manifest(
        "actor-rc-constructor-close",
        hew_compile::SourceSet::in_memory(),
    );
}

#[test]
fn actor_stop_drains_owned_work_in_both_runtimes() {
    assert_native_manifest("actor-stop-drains", hew_compile::SourceSet::in_memory());
    let trace = assert_native_manifest("actor-rc-survivors", hew_compile::SourceSet::in_memory());
    let sweeps: Vec<_> = trace["events"]
        .as_array()
        .expect("trace events")
        .iter()
        .filter(|event| event["message"] == "actor.rc_sweep")
        .map(|event| {
            serde_json::from_str::<serde_json::Value>(
                event["text"].as_str().expect("snapshot payload"),
            )
            .expect("typed sweep")
        })
        .collect();
    assert_eq!(
        sweeps
            .iter()
            .map(|event| event["rc_sweep"]["count"].as_str().unwrap())
            .collect::<Vec<_>>(),
        // Worker includes its later close allocation; Faulting and failed
        // Broken construction each drain their two remaining cycles.
        ["132", "2", "2"]
    );
}

#[test]
fn a_cancelled_unadmitted_call_closes_its_payload_before_recovery() {
    let trace = execute(include_str!(
        "../../tests/core-acceptance/cases/resource-close-pending-ask.hew"
    ));
    assert_eq!(
        stdout(&trace),
        "closed 2\ndeadline\nclosed 1\ngate closed\n"
    );
    assert_eq!(trace["final_state"]["exit_code"], 0);
}

#[test]
fn a_late_owned_reply_drains_before_the_next_actor_turn() {
    let source = include_str!("../../tests/core-acceptance/cases/resource-close-late-reply.hew");
    let trace = execute(source);
    assert_eq!(stdout(&trace), "deadline\nclosed 9\nready\n");
    assert_eq!(trace["final_state"]["exit_code"], 0);
    // Both losing calls must finish their ticket cleanup before the worker
    // accepts its next turn. Other audit observations are not ordering evidence.
    let assert_close_before_ready = |trace: &serde_json::Value| {
        let received: Vec<String> = trace["events"]
            .as_array()
            .unwrap()
            .iter()
            .filter(|event| event["message"] == "actor.receive")
            .map(|event| {
                let text: serde_json::Value =
                    serde_json::from_str(event["text"].as_str().unwrap()).unwrap();
                format!(
                    "{}.{}",
                    text["actor_id"].as_str().unwrap(),
                    text["handler"].as_str().unwrap()
                )
            })
            .collect();
        let closed = received
            .iter()
            .position(|event| event == "actor:a1.record")
            .unwrap();
        let ready = received
            .iter()
            .position(|event| event == "actor:a2.ready")
            .unwrap();
        assert!(closed < ready, "{trace:#}");
    };
    assert_close_before_ready(&trace);

    let definitions = &source[..source.find("fn main()").unwrap()];
    let selection = format!(
        r#"{definitions}
fn main() {{
    let audit = spawn Audit;
    let worker = spawn Worker;
    let (release, gate): (stream.Sink<i64>, stream.Stream<i64>) = stream.pipe(1).expect("gate");
    select {{
        value from worker.create(audit, gate) => println(value.expect("created").id),
        after 1ms => println("timeout"),
    }}
    let _ = release.send(1);
    let created = worker.ready().expect("ready");
    assert(audit.receipt(created).expect("receipt") == 1);
    let closed = audit.last_closed().expect("last");
    assert(closed == 9);
    println(f"closed {{closed}}");
    println("ready");
    stop(worker);
    stopped(worker);
    stop(audit);
    stopped(audit);
}}
"#
    );
    let trace = execute(&selection);
    assert_eq!(stdout(&trace), "timeout\nclosed 9\nready\n");
    assert_eq!(trace["final_state"]["exit_code"], 0);
    assert_close_before_ready(&trace);
}

#[test]
fn trait_object_release_waits_for_its_resources_peer_call() {
    let trace = execute(
        r#"actor Audit {
    receive fn record(id: i64) {
        sleep(1ms);
        println(f"closed {id}");
    }
}

#[resource]
type Ticket {
    audit: Audit;
    id: i64;
}

impl Ticket {
    fn close(consume self) {
        self.audit.record(self.id).expect("close ticket");
    }
}

trait Identified {
    fn id(self) -> i64;
}

impl Identified for Ticket {
    fn id(self) -> i64 {
        self.id
    }
}

actor Worker {
    receive fn run(audit: Audit) {
        {
            let ticket: dyn Identified = Ticket { audit: audit, id: 7 };
            println(ticket.id());
        };
        println("released");
    }
}

fn main() {
    let audit = spawn Audit;
    let worker = spawn Worker;
    worker.run(audit).expect("run worker");
    stop(worker);
    stopped(worker);
    stop(audit);
    stopped(audit);
}
"#,
    );
    assert_eq!(stdout(&trace), "7\nclosed 7\nreleased\n");
    assert_eq!(trace["final_state"]["exit_code"], 0);
}

#[test]
fn task_results_transfer_or_close_their_owned_resources() {
    let trace = execute(
        r#"#[resource]
type Ticket {
    id: i64;
}

impl Ticket {
    fn close(consume self) {
        println(f"closed {self.id}");
    }
}

fn ticket(id: i64) -> Ticket {
    Ticket { id: id }
}

fn main() {
    scope {
        let taken = fork ticket(1);
        let value = await taken;
        println(f"taken {value.id}");
        value.close();
        let _unused = fork ticket(2);
        sleep(1ms);
    };
    println("drained");
}
"#,
    );
    assert_eq!(stdout(&trace), "taken 1\nclosed 1\nclosed 2\ndrained\n");
}

#[test]
fn closing_a_pipe_releases_buffered_and_rejected_owned_items() {
    let trace = execute(
        r#"import std.stream;

#[resource]
type Ticket {
    id: i64;
}

impl Ticket {
    fn close(consume self) {
        println(f"closed {self.id}");
    }
}

fn main() {
    let (output, input): (Sink<Ticket>, Stream<Ticket>) = stream.pipe(2).expect("pipe");
    let _ = output.send(Ticket { id: 1 });
    let _ = output.send(Ticket { id: 2 });
    input.close();
    let _ = output.send(Ticket { id: 3 });
    output.close();
    println("drained");
}
"#,
    );
    assert_eq!(stdout(&trace), "closed 1\nclosed 2\nclosed 3\ndrained\n");
}

#[test]
fn main_return_drains_accepted_work_before_closing_actor_resources() {
    let trace = execute(include_str!(
        "../../tests/core-acceptance/cases/resource-field-record-drop.hew"
    ));
    assert_eq!(
        stdout(&trace),
        "held 1 scope\nclosed 1\nworked task\nclosed 2\nkept actor\ndone\nclosed 3\n"
    );
}

#[test]
fn collection_hash_and_equality_callbacks_resume_actor_calls() {
    let trace = execute(include_str!(
        "../../tests/core-acceptance/cases/collection-callback-actor.hew"
    ));
    assert_eq!(stdout(&trace), "collection callbacks complete\n");
    assert_eq!(trace["final_state"]["exit_code"], 0);
}

#[test]
fn a_missing_map_index_takes_the_checked_fault_cleanup_edge() {
    let trace = execute_expected(
        r#"
fn main() {
    defer { println("map lookup cleaned"); }
    let values: HashMap<string, i64> = HashMap.new();
    println(values["missing"]);
}
"#,
        "trap",
    );
    assert_eq!(stdout(&trace), "map lookup cleaned\n");
}

#[test]
fn collection_callbacks_drain_affine_owners_on_cancellation_and_fault() {
    let trace = execute(include_str!(
        "../../tests/core-acceptance/cases/collection-callback-lifecycle.hew"
    ));
    let mut expected = String::new();
    for phase in 0..3 {
        for collection in ["map", "set"] {
            writeln!(expected, "cancel {collection} phase {phase}\nCALLBACK LOCAL CLOSED\nowner 99 closed\nowner 0 closed\n{collection} closed").unwrap();
        }
    }
    expected.push_str("fault during rehash\nCALLBACK LOCAL CLOSED\nowner 99 closed\nowner 0 closed\ncallback fault returned\n");
    assert_eq!(stdout(&trace), expected);
    assert_eq!(trace["final_state"]["exit_code"], 1);
}

#[test]
fn displaced_map_close_fault_releases_the_published_replacement() {
    let trace = execute_expected(
        include_str!("../../tests/core-acceptance/cases/resource-close-fault-map-insert.hew"),
        "panic",
    );
    assert_eq!(stdout(&trace), "close 1\nclose 2\nclose 99\n");
}

#[test]
fn sets_own_affine_elements_through_duplicate_remove_and_clear() {
    let trace = execute(include_str!(
        "../../tests/core-acceptance/cases/resource-set-lifecycle.hew"
    ));
    assert_eq!(
        stdout(&trace),
        "close 12\nclose 11\nclose 22\nempty\nclose 15\n"
    );
}

#[test]
fn displaced_resource_faults_drain_shared_vector_and_array_owners() {
    for (source, expected) in [
        (
            include_str!("../../tests/core-acceptance/cases/resource-close-fault-rc-set.hew"),
            "working\nclose 1\nclose 2\n",
        ),
        (
            include_str!("../../tests/core-acceptance/cases/resource-close-fault-vec-set.hew"),
            "working\nclose 1\nclose 2\n",
        ),
        (
            include_str!("../../tests/core-acceptance/cases/resource-close-fault-vec-clear.hew"),
            "close 1\nclose 99\n",
        ),
        (
            include_str!("../../tests/core-acceptance/cases/resource-close-fault-array-set.hew"),
            "working\nclose 1\nclose 2\nclose 3\n",
        ),
    ] {
        let trace = execute_expected(source, "panic");
        assert_eq!(stdout(&trace), expected);
    }
}

#[test]
fn map_removal_owns_its_result_before_retiring_the_query() {
    let trace = execute_expected(
        include_str!("../../tests/core-acceptance/cases/resource-close-fault-map-remove.hew"),
        "panic",
    );
    assert_eq!(stdout(&trace), "close 1\nclose 3\nclose 2\nclose 99\n");
}

#[test]
fn actor_close_drains_active_and_queued_resource_messages_before_its_barrier() {
    let source = r#"import std.stream;

actor Audit {
    receive fn record(id: i64) {
        sleep(1ms);
        println(f"closed {id}");
    }
}

#[resource]
type Ticket {
    audit: Audit;
    id: i64;
    fail_close: bool;
}

impl Ticket {
    fn close(consume self) {
        self.audit.record(self.id).expect("audit");
        if self.fail_close {
            panic("queued close failed");
        }
    }
}

actor Worker {
    receive fn hold(ticket: Ticket, started: Sink<i64>) {
        started.send(ticket.id).expect("started");
        sleep(1h);
        println("unreached");
    }
}

fn main() {
    let audit = spawn Audit;
    let worker = spawn Worker;
    let (output, input): (Sink<i64>, Stream<i64>) = stream.pipe(1).expect("pipe");
    mailbox(worker).hold(Ticket { audit: audit, id: 1, fail_close: false }, output.clone()).expect("first");
    input.recv().expect("started");
    mailbox(worker).hold(Ticket { audit: audit, id: 2, fail_close: FAIL_CLOSE }, output.clone()).expect("queued");
    terminate(worker);
    stopped(worker);
    println("barrier");
    output.close();
    input.close();
    stop(audit);
    stopped(audit);
}
"#;
    for fails in [false, true] {
        let trace = execute_expected(
            &source.replace("FAIL_CLOSE", if fails { "true" } else { "false" }),
            if fails { "panic" } else { "ok" },
        );
        let output = stdout(&trace);
        let mut lines: Vec<_> = output.lines().collect();
        if !fails {
            assert_eq!(lines.pop(), Some("barrier"));
            assert_eq!(trace["final_state"]["exit_code"], 0);
        }
        lines.sort_unstable();
        assert_eq!(lines, ["closed 1", "closed 2"]);
        assert!(
            trace["final_state"]["virtual_clock"]["current_ms"]
                .as_f64()
                .unwrap()
                < 100.0
        );
    }
}

#[test]
fn an_actor_state_close_fault_reaches_its_sibling_pipe_sink() {
    let trace = execute_expected(
        r#"import std.stream;

#[resource]
type Ticket {
    id: i64;
}

impl Ticket {
    fn close(consume self) {
        println(self.id);
        panic("state close failed");
    }
}

actor Owner {
    var output: Sink<i64>;
    var ticket: Ticket;
    receive fn ready() {
        output.send(42).expect("queued item");
    }
}

fn main() {
    let (output, input): (Sink<i64>, Stream<i64>) = stream.pipe(1).expect("pipe");
    let owner = spawn Owner { output: output, ticket: Ticket { id: 7 } };
    owner.ready().expect("ready");
    scope {
        stop(owner);
        stopped(owner);
        println("incorrect clean close");
    } handle failure {
        match failure {
            .Fault { message } => println("close fault"),
            .Deadline { message } => println("incorrect deadline"),
        }
    };
    println(input.recv().expect("buffered item"));
    let _end = input.recv();
    println("incorrect clean end");
}
"#,
        "panic",
    );
    assert_eq!(stdout(&trace), "7\nclose fault\n42\n");
    assert!(trace["final_state"]["runtime_failures"]
        .to_string()
        .contains("state close failed"));
}

#[test]
fn a_main_fault_still_closes_idle_actor_resources() {
    let trace = execute_expected(
        r#"#[resource]
type Ticket {
    name: string;
}

impl Ticket {
    fn close(consume self) {
        println(self.name);
    }
}

actor Owner {
    var ticket: Ticket;
    receive fn ready() {}
}

fn main() {
    let owner = spawn Owner { ticket: Ticket { name: "actor owner closed" } };
    owner.ready().expect("ready");
    let _local = Ticket { name: "main owner closed" };
    panic("main failed");
}
"#,
        "panic",
    );
    assert_eq!(stdout(&trace), "main owner closed\nactor owner closed\n");
}

/// The destination's declaration answers a full queue before the sender's
/// `on_full`: a refusing `fail` leaves an explicit wait to park for each
/// slot, while `drop_old` evicts the queued message and `drop_new` discards
/// the arriving one, exactly as a native single-worker run does.
#[test]
fn a_declared_overflow_answers_a_full_queue_before_an_explicit_wait() {
    let source = r#"
actor Worker {
    mailbox 1 overflow OVERFLOW;
    receive fn work(value: i64) { println(value); }
}
actor Driver {
    receive fn run(worker: Worker) {
        let inbox = mailbox(worker, on_full: .Wait);
        for value in 0..3 { inbox.work(value).expect("waited admission"); }
    }
}
fn main() {
    let worker = spawn Worker;
    let driver = spawn Driver;
    driver.run(worker).expect("driver");
    sleep(1ms);
    stop(worker);
    stopped(worker);
    stop(driver);
    stopped(driver);
}
"#;
    for (overflow, handled) in [
        ("fail", "0\n1\n2\n"),
        ("drop_old", "2\n"),
        ("drop_new", "0\n"),
    ] {
        let trace = execute(&source.replace("OVERFLOW", overflow));
        assert_eq!(stdout(&trace), handled, "{overflow}");
        assert_eq!(trace["final_state"]["exit_code"], 0);
    }
}

#[test]
fn drop_newest_runs_the_discarded_messages_authored_close() {
    let trace = execute(
        r#"#[resource]
type Ticket {
    id: i64;
}

impl Ticket {
    fn close(consume self) {
        println(f"closed {self.id}");
    }
}

actor Worker {
    mailbox 1 overflow fail;
    receive fn work(ticket: Ticket) {
        println(f"handled {ticket.id}");
    }
}

actor Driver {
    receive fn run(worker: Worker) {
        let inbox = mailbox(worker, on_full: .DropNewest);
        inbox.work(Ticket { id: 1 }).expect("first");
        inbox.work(Ticket { id: 2 }).expect("discarded");
    }
}

fn main() {
    let worker = spawn Worker;
    let driver = spawn Driver;
    driver.run(worker).expect("driver");
    stop(worker);
    stopped(worker);
    stop(driver);
    stopped(driver);
    println("barrier");
}
"#,
    );
    let output = stdout(&trace);
    let mut lines: Vec<_> = output.lines().collect();
    assert_eq!(lines.pop(), Some("barrier"));
    lines.sort_unstable();
    assert_eq!(lines, ["closed 1", "closed 2", "handled 1"]);
}

#[test]
fn actor_interceptor_preserves_turns_and_refuses_without_a_crash() {
    let trace = execute(include_str!(
        "../../tests/core-acceptance/cases/actor-interceptor-turn.hew"
    ));
    assert_eq!(
        stdout(&trace),
        "task\necho\nbefore\nafter\nhello\ntask\nblocked\nrefused\ntask\ncount\nbefore\nafter\n"
    );
    let refusal = trace["events"]
        .as_array()
        .unwrap()
        .iter()
        .find(|event| event["message"] == "actor.delivery_refused")
        .expect("refusal is observable");
    let details: serde_json::Value =
        serde_json::from_str(refusal["text"].as_str().unwrap()).unwrap();
    assert_eq!(details["handler"], "blocked");
    assert_eq!(details["reason"], "blocked by guard");
}

#[test]
fn actor_interceptor_chain_specializes_only_supervised_instances() {
    let trace = execute(include_str!(
        "../../tests/core-acceptance/cases/actor-interceptor-chain.hew"
    ));
    assert_eq!(
        stdout(&trace),
        "root before\nbranch before\nactor before\nhandler\nactor after\nbranch after\nroot after\nactor before\nhandler\nactor after\n"
    );
}

#[test]
fn actor_interceptor_faults_restart_the_child_before_and_after_proceed() {
    let trace = execute(include_str!(
        "../../tests/core-acceptance/cases/actor-interceptor-fault.hew"
    ));
    assert_eq!(
        stdout(&trace),
        "0\n1\ninterceptor faults restart the child\n"
    );
}

#[test]
fn actor_interceptor_distinguishes_declared_failures_from_result_values() {
    let trace = execute(include_str!(
        "../../tests/core-acceptance/cases/actor-interceptor-declared-failure.hew"
    ));
    assert_eq!(stdout(&trace), "declared failures remain distinct\n");
}

#[test]
fn actor_interceptor_stream_preserves_typed_completion() {
    let trace = execute(include_str!(
        "../../tests/core-acceptance/cases/actor-interceptor-stream.hew"
    ));
    assert_eq!(
        stdout(&trace),
        "stream interception preserves typed completion\n"
    );
}

#[test]
fn actor_interceptor_refusal_retains_the_actual_cleanup_fault() {
    let trace = execute(include_str!(
        "../../tests/core-acceptance/cases/actor-interceptor-cleanup-fault.hew"
    ));
    assert_eq!(stdout(&trace), "refusal cleanup fault is preserved\n");
    let crashes: Vec<_> = trace["events"]
        .as_array()
        .unwrap()
        .iter()
        .filter(|event| event["message"] == "actor.crash")
        .collect();
    assert_eq!(crashes.len(), 1);
    let details: serde_json::Value =
        serde_json::from_str(crashes[0]["text"].as_str().unwrap()).unwrap();
    assert_eq!(details["message"], "refused request cleanup failed");
}

#[test]
fn inline_actor_arguments_transfer_owned_fields_once() {
    // Node registration and links/monitors are native capabilities. Keep the
    // shared constructors, stream transfers and ordinary calls unchanged.
    let mut source =
        include_str!("../../tests/core-acceptance/cases/actor-inline-owned-argument.hew")
            .replace("    native_registration();\n", "")
            .replace(
                "    harness.native_observations().expect(\"native observations\");\n",
                "",
            );
    let native_start = source.find("fn native_registration()").unwrap();
    let native_end = source.find("actor Harness").unwrap();
    source.replace_range(native_start..native_end, "");
    let native_start = source.find("    receive fn native_observations()").unwrap();
    let native_end = source.find("    receive fn run()").unwrap();
    source.replace_range(native_start..native_end, "");
    let trace = execute(&source);
    assert_eq!(stdout(&trace), "actor arguments evaluated once\n");
}

#[test]
fn generic_cleanup_effect_composition_executes() {
    assert_native_manifest(
        "effect-graph-cleanup-composition",
        hew_compile::SourceSet::in_memory(),
    );
}

// ── Program end ─────────────────────────────────────────────────────────────
//
// A program runs until its accepted work is done (HEW-SPEC-2026 §5.9), on the
// VM's virtual clock. Report text is the native runtime's, to the letter.

fn stderr(trace: &serde_json::Value) -> String {
    trace["final_state"]["stderr"]
        .as_array()
        .unwrap()
        .iter()
        .map(|value| value.as_str().unwrap())
        .collect()
}

fn virtual_ms(trace: &serde_json::Value) -> i64 {
    trace["final_state"]["virtual_clock"]["current_ms"]
        .as_i64()
        .unwrap()
}

fn exit_code(trace: &serde_json::Value) -> i64 {
    trace["final_state"]["exit_code"].as_i64().unwrap()
}

#[test]
fn queued_one_way_work_finishes_after_main_returns() {
    // There is no time limit; every queued sleep runs on the virtual clock.
    let trace = execute(
        r#"
actor Sink {
    var written: i64 = 0;
    receive fn write(n: i64) {
        sleep(200ms);
        written += n;
    }
    #[on(stop)]
    fn flush() {
        println(f"flushed {written}");
    }
}

fn main() {
    let sink = spawn Sink;
    for i in 0..100 {
        let _ = mailbox(sink).write(1);
    }
    println("submitted");
}
"#,
    );
    assert_eq!(stdout(&trace), "submitted\nflushed 100\n");
    assert_eq!(stderr(&trace), "");
    assert_eq!(exit_code(&trace), 0);
    assert_eq!(virtual_ms(&trace), 20_000);
}

#[test]
fn sleeping_handlers_and_pending_one_shot_timers_hold_the_program_open() {
    // A handler sleeping an hour after `main` returns still wakes.
    let trace = execute(
        r#"
actor Sleeper {
    receive fn nap() {
        sleep(1h);
        println("woke");
    }
}

fn main() {
    let sleeper = spawn Sleeper;
    let _ = mailbox(sleeper).nap();
}
"#,
    );
    assert_eq!(stdout(&trace), "woke\n");
    assert_eq!(exit_code(&trace), 0);
    assert_eq!(virtual_ms(&trace), 3_600_000);
    // A one-shot delivery pending when `main` returns is work.
    let trace = execute(
        r#"
actor Later {
    receive fn arm() {
        let _ = mailbox(self, after: 30s).fire();
    }
    receive fn fire() {
        println("fired");
    }
}

fn main() {
    let later = spawn Later;
    let _ = later.arm();
}
"#,
    );
    assert_eq!(stdout(&trace), "fired\n");
    assert_eq!(exit_code(&trace), 0);
    assert_eq!(virtual_ms(&trace), 30_000);
}

#[test]
fn periodic_handlers_tick_beside_work_but_do_not_hold_the_program_open() {
    // Idle actors end the program at once, a periodic one
    // included, and stop in reverse spawn order.
    let trace = execute(
        r#"
actor Ticker {
    #[every(1s)]
    receive fn tick() {
        println("tick");
    }
    #[on(stop)]
    fn done() {
        println("ticker stop");
    }
}

actor Idle {
    #[on(stop)]
    fn done() {
        println("idle stop");
    }
}

fn main() {
    let _ticker = spawn Ticker;
    let _idle = spawn Idle;
    println("main done");
}
"#,
    );
    assert_eq!(stdout(&trace), "main done\nidle stop\nticker stop\n");
    assert_eq!(exit_code(&trace), 0);
    assert_eq!(virtual_ms(&trace), 0);
    // While other work remains, periodic handlers keep ticking.
    let trace = execute(
        r#"
actor Flusher {
    var ticks: i64 = 0;
    #[every(50ms)]
    receive fn flush() {
        ticks += 1;
    }
    #[on(stop)]
    fn done() {
        println(f"flushed {ticks} times");
    }
}

actor Worker {
    receive fn work() {
        sleep(1s);
        println("work done");
    }
}

fn main() {
    let _flusher = spawn Flusher;
    let worker = spawn Worker;
    let _ = mailbox(worker).work();
}
"#,
    );
    assert_eq!(stdout(&trace), "work done\nflushed 20 times\n");
    assert_eq!(exit_code(&trace), 0);
    assert_eq!(virtual_ms(&trace), 1_000);
}

const STALLED_CONSUMER: &str = r#"
import std.stream;

actor Producer {
    let output: stream.Sink<i64>;
    receive fn produce() {
        PRODUCE
    }
}

actor Consumer {
    let input: stream.Stream<i64>;
    receive fn drain() {
        match input.recv() {
            .Some(v) => println(f"got {v}"),
            .None => println("closed"),
        }
    }
    #[on(stop)]
    fn done() {
        println("consumer stop");
    }
}

fn main() {
    let (output, input): (stream.Sink<i64>, stream.Stream<i64>) = stream.pipe(4).expect("pipe");
    let producer = spawn Producer { output: output };
    let consumer = spawn Consumer { input: input };
    let _ = mailbox(consumer).drain();
    let _ = mailbox(producer).produce();
}
"#;

#[test]
fn work_that_nothing_can_wake_is_reported_and_stops_in_order() {
    // The consumer waits on a producer that is idle. The stall is reported at
    // once, without moving the clock, and the run fails after the stop order
    // runs every hook.
    let trace = execute(&STALLED_CONSUMER.replace("PRODUCE", ""));
    assert_eq!(
        stderr(&trace),
        "hew: program cannot finish: 1 actor waits on work that cannot arrive\n\
         hew:   Consumer#2: suspended\n"
    );
    assert_eq!(stdout(&trace), "consumer stop\n");
    assert_eq!(exit_code(&trace), 1);
    assert_eq!(virtual_ms(&trace), 0);
    let trace = execute(&STALLED_CONSUMER.replace("PRODUCE", "let _ = output.send(7);"));
    assert_eq!(stderr(&trace), "");
    assert_eq!(stdout(&trace), "got 7\nconsumer stop\n");
    assert_eq!(exit_code(&trace), 0);
}

/// Asserts a run's output, report and status together.
fn ends(trace: &serde_json::Value, out: &str, report: &str, status: i64) {
    assert_eq!(
        (
            stdout(trace).as_str(),
            stderr(trace).as_str(),
            exit_code(trace)
        ),
        (out, report, status)
    );
}

#[test]
fn a_stall_discards_what_waits_behind_the_stuck_turn() {
    // One report for the program, however much is queued: the stuck turn is
    // cancelled, its queue is discarded, and the actor stops with its hooks.
    let stuck = |body: &str, main: &str| {
        execute(&format!(
            r#"
import std.stream;

actor Keep {{
    let o: stream.Sink<i64>;
}}

actor Holder {{
    let input: stream.Stream<i64>;
    receive fn wait(n: i64) {{
        {body}
        let _ = input.recv();
        println("woke");
    }}
    #[on(stop)]
    fn done() {{
        println("holder stop");
    }}
}}

fn main() {{
    let (o, i): (stream.Sink<i64>, stream.Stream<i64>) = stream.pipe(1).expect("pipe");
    let _k = spawn Keep {{ o: o }};
    let h = spawn Holder {{ input: i }};
    {main}
}}
"#
        ))
    };
    let queued = stuck(
        "println(f\"turn {n}\");",
        "for n in 1..4 { let _ = mailbox(h).wait(n); }",
    );
    ends(
        &queued,
        "turn 1\nholder stop\n",
        "hew: program cannot finish: 1 actor waits on work that cannot arrive\n\
         hew:   Holder#2: suspended, 2 queued\n",
        1,
    );
    // A turn that queues its own successor before it parks is no different.
    let resending = stuck(
        "let _ = mailbox(self).wait(n + 1);",
        "let _ = mailbox(h).wait(1);",
    );
    ends(
        &resending,
        "holder stop\n",
        "hew: program cannot finish: 1 actor waits on work that cannot arrive\n\
         hew:   Holder#2: suspended, 1 queued\n",
        1,
    );
    // A requested code outranks the stall's failure status.
    let coded = stuck("", "let _ = mailbox(h).wait(1); shutdown(code: 7);");
    assert_eq!(stdout(&coded), "holder stop\n");
    assert_eq!(exit_code(&coded), 7);
}

#[test]
fn a_stall_cancels_a_turn_parked_on_admission() {
    // The feeder waits for a seat in the stuck actor's mailbox. Both turns
    // unwind, and the message the feeder was admitting is never delivered.
    let trace = execute(
        r#"
import std.stream;

actor Keep {
    let o: stream.Sink<i64>;
}

actor Holder {
    mailbox 1;
    let input: stream.Stream<i64>;
    receive fn wait(n: i64) {
        println(f"turn {n}");
        let _ = input.recv();
    }
    #[on(stop)]
    fn done() {
        println("holder stop");
    }
}

actor Feeder {
    let h: Holder;
    receive fn feed() {
        defer println("feeder deferred");
        for n in 1..6 {
            let _ = mailbox(h, on_full: .Wait).wait(n);
            println(f"fed {n}");
        }
    }
    #[on(stop)]
    fn done() {
        println("feeder stop");
    }
}

fn main() {
    let (o, i): (stream.Sink<i64>, stream.Stream<i64>) = stream.pipe(1).expect("pipe");
    let _k = spawn Keep { o: o };
    let h = spawn Holder { input: i };
    let f = spawn Feeder { h: h };
    let _ = mailbox(f).feed();
}
"#,
    );
    ends(
        &trace,
        "fed 1\nturn 1\nfed 2\nfeeder deferred\nfeeder stop\nholder stop\n",
        "hew: program cannot finish: 2 actors wait on work that cannot arrive\n\
         hew:   Holder#2: suspended, 1 queued\n\
         hew:   Feeder#3: suspended\n",
        1,
    );
}

#[test]
fn a_stop_hook_that_can_never_finish_is_a_stall_of_its_own() {
    let trace = execute(
        r#"
import std.stream;

actor Holder {
    let input: stream.Stream<i64>;
    let o: stream.Sink<i64>;
    receive fn wait() {
        println("turn");
        let _ = input.recv();
    }
    #[on(stop)]
    fn done() {
        println("hook start");
        let _ = input.recv();
        println("unreachable");
    }
}

fn main() {
    let (o, i): (stream.Sink<i64>, stream.Stream<i64>) = stream.pipe(1).expect("pipe");
    let h = spawn Holder { input: i, o: o };
    let _ = mailbox(h).wait();
}
"#,
    );
    let report = "hew: program cannot finish: 1 actor waits on work that cannot arrive\n\
                  hew:   Holder#1: suspended\n";
    ends(&trace, "turn\nhook start\n", &report.repeat(2), 1);
}

const STALLED_MAIN: &str = r#"
import std.stream;

#[resource]
type Lease {
    id: i64;
}

impl Lease {
    fn close(consume self) {
        println(f"lease {self.id} closed");
    }
}

actor Keep {
    let o: stream.Sink<i64>;
}

actor Holder {
    let input: stream.Stream<i64>;
    receive fn wait() -> i64 {
        let _ = input.recv();
        1
    }
    #[on(stop)]
    fn done() {
        println("holder stop");
    }
}

actor Starter {
    let input: stream.Stream<i64>;
    #[on(start)]
    fn begin() {
        println("begin");
        let _ = input.recv();
    }
    #[on(stop)]
    fn done() {
        println("starter stop");
    }
}

fn main() {
    let lease = Lease { id: 1 };
    defer println("main deferred");
    let (o, i): (stream.Sink<i64>, stream.Stream<i64>) = stream.pipe(1).expect("pipe");
    let _k = spawn Keep { o: o };
    WAIT
    println(f"unreachable {lease.id}");
}
"#;

#[test]
fn a_main_that_can_never_finish_is_a_stall() {
    // `main` is reported, uncounted, and unwinds before the actors stop.
    let trace = execute(&STALLED_MAIN.replace("WAIT", "let _ = i.recv();"));
    ends(
        &trace,
        "main deferred\nlease 1 closed\n",
        "hew: program cannot finish: 0 actors wait on work that cannot arrive\n\
         hew:   main: suspended\n",
        1,
    );
    // Its own cancellation reaches it before the loss of the actor it calls.
    let trace = execute(&STALLED_MAIN.replace(
        "WAIT",
        "let h = spawn Holder { input: i }; let _ = h.wait();",
    ));
    ends(
        &trace,
        "main deferred\nlease 1 closed\nholder stop\n",
        "hew: program cannot finish: 1 actor waits on work that cannot arrive\n\
         hew:   main: suspended\n\
         hew:   Holder#2: suspended\n",
        1,
    );
    // An actor it is still starting is its own wait, not an actor's.
    let trace = execute(&STALLED_MAIN.replace("WAIT", "let _ = spawn Starter { input: i };"));
    ends(
        &trace,
        "begin\nmain deferred\nlease 1 closed\n",
        "hew: program cannot finish: 0 actors wait on work that cannot arrive\n\
         hew:   main: suspended\n",
        1,
    );
}

#[test]
fn an_armed_deadline_is_a_timer_that_a_stuck_program_waits_for() {
    // The work can never wake, but the deadline will cut it: terminate
    // semantics, so the stuck actor's stop hook does not run.
    let trace = execute(
        r#"
import std.stream;

actor Keep {
    let o: stream.Sink<i64>;
}

actor Holder {
    let input: stream.Stream<i64>;
    receive fn wait() {
        println("turn");
        let _ = input.recv();
    }
    #[on(stop)]
    fn done() {
        println("unreachable");
    }
}

fn main() {
    let (o, i): (stream.Sink<i64>, stream.Stream<i64>) = stream.pipe(1).expect("pipe");
    let _k = spawn Keep { o: o };
    let h = spawn Holder { input: i };
    let _ = mailbox(h).wait();
    shutdown(within: 10s);
}
"#,
    );
    ends(
        &trace,
        "turn\n",
        "hew: shutdown deadline (10s) reached; cancelled 1 actor\n\
         hew:   Holder#2: suspended\n",
        1,
    );
    assert_eq!(virtual_ms(&trace), 10_000);
}

#[test]
fn unsupervised_actors_stop_before_the_services_they_call() {
    // The client's stop hook still reaches the supervised journal, and the
    // tree then stops in reverse declaration order.
    let trace = execute(
        r#"
actor Journal {
    receive fn record(entry: string) -> i64 {
        println(f"journal {entry}");
        1
    }
    #[on(stop)]
    fn done() {
        println("journal stop");
    }
}

actor Store {
    #[on(stop)]
    fn done() {
        println("store stop");
    }
}

actor Api {
    #[on(stop)]
    fn done() {
        println("api stop");
    }
}

supervisor Service {
    child journal: Journal;
    child store: Store;
    child api: Api;
}

actor Client {
    let journal: Journal;
    #[on(stop)]
    fn done() {
        match journal.record("client") {
            .Ok(_) => println("client stop"),
            .Err(_) => println("client stop refused"),
        }
    }
}

fn main() {
    let service = spawn Service;
    let _client = spawn Client { journal: service.journal };
}
"#,
    );
    assert_eq!(
        stdout(&trace),
        "journal client\nclient stop\napi stop\nstore stop\njournal stop\n"
    );
    assert_eq!(exit_code(&trace), 0);
}

#[test]
fn a_stop_hook_without_a_stop_clause_has_no_time_limit() {
    let trace = execute(
        r#"
actor Wal {
    #[on(stop)]
    fn sync() {
        sleep(30s);
        println("wal synced");
    }
}

supervisor Store {
    child wal: Wal;
}

fn main() {
    let _store = spawn Store;
}
"#,
    );
    assert_eq!(stdout(&trace), "wal synced\n");
    assert_eq!(exit_code(&trace), 0);
    assert_eq!(virtual_ms(&trace), 30_000);
}

const BACKOFF_RESTART: &str = r#"
import std.restart;

actor Flaky {
    receive fn boom() {
        panic("boom");
    }
    #[on(start)]
    fn begin() {
        println("flaky started");
    }
}

supervisor Tree {
    strategy: one_for_one;
    intensity: 5 within 60s;
    child flaky: Flaky backoff: restart.exponential(initial: 2s, maximum: 2s);
}

fn main() {
    let tree = spawn Tree;
    let _ = mailbox(tree.flaky).boom();
    REQUEST
}
"#;

#[test]
fn an_armed_restart_backoff_is_work_until_a_shutdown_cancels_it() {
    // The restart takes effect after `main` returns.
    let trace = execute(&BACKOFF_RESTART.replace("REQUEST", ""));
    assert_eq!(stdout(&trace), "flaky started\nflaky started\n");
    assert_eq!(exit_code(&trace), 0);
    assert_eq!(virtual_ms(&trace), 2_000);
    // A request before the backoff fires cancels it, and the crash it would
    // have recovered stays unrecovered (§5.8).
    let trace = execute(&BACKOFF_RESTART.replace("REQUEST", "sleep(1s); shutdown();"));
    assert_eq!(stdout(&trace), "flaky started\n");
    assert_eq!(exit_code(&trace), 1);
    assert_eq!(virtual_ms(&trace), 1_000);
}

#[test]
fn exit_ends_the_run_at_once_without_cleanup() {
    // Queued work and stop hooks do not run.
    let trace = execute(
        r#"
actor Worker {
    receive fn work(n: i64) {
        sleep(10ms);
        println(f"work {n}");
    }
    #[on(stop)]
    fn done() {
        println("worker stop");
    }
}

fn main() {
    let worker = spawn Worker;
    for i in 0..3 {
        let _ = mailbox(worker).work(i);
    }
    exit(0);
}
"#,
    );
    assert_eq!(stdout(&trace), "");
    assert_eq!(exit_code(&trace), 0);
    // A deliberate code is kept, and a zero does not hide an unrecovered
    // crash (D428(2)).
    let crashed = r#"
actor Fragile {
    receive fn fail() {
        panic("fragile");
    }
}

fn main() {
    let fragile = spawn Fragile;
    let _ = fragile.fail();
    exit(CODE);
}
"#;
    assert_eq!(exit_code(&execute(&crashed.replace("CODE", "0"))), 1);
    assert_eq!(exit_code(&execute(&crashed.replace("CODE", "3"))), 3);
}

const DEADLINE_CUT: &str = r#"
#[resource]
type Lease {
    id: i64;
}

impl Lease {
    fn close(consume self) {
        println(f"lease {self.id} closed");
    }
}

actor Sleeper {
    let lease: Lease;
    receive fn nap() {
        sleep(10s);
        println("sleeper woke");
    }
    #[on(stop)]
    fn done() {
        println("sleeper stop");
    }
}

actor Worker {
    receive fn work() {
        sleep(3s);
        println("worked");
    }
    #[on(stop)]
    fn done() {
        println("worker stop");
    }
}

actor Idle {
    #[on(stop)]
    fn done() {
        println("idle stop");
    }
}

fn main() {
    let sleeper = spawn Sleeper { lease: Lease { id: 1 } };
    let worker = spawn Worker;
    let _idle = spawn Idle;
    let _ = mailbox(sleeper).nap();
    for i in 0..4 {
        let _ = mailbox(worker).work();
    }
    shutdown(within: WITHIN);
}
"#;

#[test]
fn a_shutdown_deadline_cancels_unfinished_work_and_fails_the_run() {
    // The cut names each busy actor and what waits behind it. A cancelled
    // actor skips its stop hook but still closes its resources; the idle
    // actor stops in order.
    let trace = execute(&DEADLINE_CUT.replace("WITHIN", "2s"));
    assert_eq!(
        stderr(&trace),
        "hew: shutdown deadline (2s) reached; cancelled 2 actors\n\
         hew:   Sleeper#1: suspended\n\
         hew:   Worker#2: suspended, 3 queued\n"
    );
    assert_eq!(stdout(&trace), "lease 1 closed\nidle stop\n");
    assert_eq!(exit_code(&trace), 1);
    assert_eq!(virtual_ms(&trace), 2_000);
    // A deadline the work meets changes nothing.
    let trace = execute(&DEADLINE_CUT.replace("WITHIN", "20s"));
    assert_eq!(stderr(&trace), "");
    assert_eq!(
        stdout(&trace),
        "worked\nworked\nworked\nsleeper woke\nworked\nidle stop\nworker stop\nsleeper stop\nlease 1 closed\n"
    );
    assert_eq!(exit_code(&trace), 0);
    assert_eq!(virtual_ms(&trace), 12_000);
}

#[test]
fn a_zero_deadline_with_nothing_unfinished_stops_cleanly() {
    // The deadline alone does not fail a run.
    let trace = execute(
        r#"
actor Idle {
    #[on(stop)]
    fn done() {
        println("idle stop");
    }
}

fn main() {
    let _first = spawn Idle;
    let _second = spawn Idle;
    shutdown(within: 0s);
}
"#,
    );
    assert_eq!(stderr(&trace), "");
    assert_eq!(stdout(&trace), "idle stop\nidle stop\n");
    assert_eq!(exit_code(&trace), 0);
}

#[test]
fn a_due_deadline_comes_before_ready_work() {
    // `within: 0s` cancels now: turns already queued do not run first,
    // whether `main` has returned or waits, or a handler made the request.
    let zero = |request: &str, main: &str| {
        execute(&format!(
            r#"
actor Worker {{
    receive fn work(n: i64) {{
        println(f"work {{n}}");
        {request}
    }}
    #[on(stop)]
    fn done() {{
        println("worker stop");
    }}
}}

fn main() {{
    let w = spawn Worker;
    for n in 0..3 {{
        let _ = mailbox(w).work(n);
    }}
    {main}
}}
"#
        ))
    };
    ends(
        &zero("", "shutdown(within: 0s);"),
        "",
        "hew: shutdown deadline (0s) reached; cancelled 1 actor\n\
         hew:   Worker#1: runnable, 3 queued\n",
        1,
    );
    // A negative deadline has already passed.
    ends(
        &zero("", "shutdown(within: 0s - 5s);"),
        "",
        "hew: shutdown deadline (0s) reached; cancelled 1 actor\n\
         hew:   Worker#1: runnable, 3 queued\n",
        1,
    );
    ends(
        &zero(
            "",
            "shutdown(within: 0s); sleep(1s); println(\"unreachable\");",
        ),
        "",
        "hew: shutdown deadline (0s) reached; cancelled 1 actor\n\
         hew:   main: suspended\n\
         hew:   Worker#1: runnable, 3 queued\n",
        1,
    );
    ends(
        &zero("if n == 0 { shutdown(within: 0s); }", ""),
        "work 0\n",
        "hew: shutdown deadline (0s) reached; cancelled 1 actor\n\
         hew:   Worker#1: runnable, 2 queued\n",
        1,
    );
    // Work that renews itself is cut as well.
    ends(
        &zero(
            "if n == 2 { shutdown(within: 0s); } let _ = mailbox(self).work(n + 1);",
            "",
        ),
        "work 0\nwork 1\nwork 2\n",
        "hew: shutdown deadline (0s) reached; cancelled 1 actor\n\
         hew:   Worker#1: runnable, 3 queued\n",
        1,
    );
}

#[test]
fn a_turn_woken_at_the_deadline_is_cut_before_it_runs() {
    // The sleep and the deadline are due together, whichever was armed first.
    for (before, within) in [("", "1s"), ("sleep(1ms);", "999ms")] {
        let trace = execute(&format!(
            r#"
actor S {{
    receive fn nap() {{
        sleep(1s);
        println("unreachable");
    }}
}}

fn main() {{
    let s = spawn S;
    let _ = mailbox(s).nap();
    {before}
    shutdown(within: {within});
}}
"#
        ));
        ends(
            &trace,
            "",
            &format!(
                "hew: shutdown deadline ({within}) reached; cancelled 1 actor\n\
                 hew:   S#1: runnable\n"
            ),
            1,
        );
        assert_eq!(virtual_ms(&trace), 1_000);
    }
}

#[test]
fn a_cut_takes_a_spinning_turn_and_a_stopping_actor() {
    // A turn that only reaches safepoints is cut at one of them.
    let trace = execute(
        r#"
actor Busy {
    receive fn spin() {
        defer println("busy deferred");
        var i: i64 = 0;
        while i >= 0 {
            i += 1;
        }
    }
    #[on(stop)]
    fn done() {
        println("unreachable");
    }
}

fn main() {
    let b = spawn Busy;
    let _ = mailbox(b).spin();
    shutdown(within: 3ms);
}
"#,
    );
    ends(
        &trace,
        "busy deferred\n",
        "hew: shutdown deadline (3ms) reached; cancelled 1 actor\n\
         hew:   Busy#1: runnable\n",
        1,
    );
    // A stop hook the program asked for is Finish's work: the deadline bounds
    // it, and an actor parked in it is suspended like any other.
    let trace = execute(
        r#"
actor Slow {
    #[on(stop)]
    fn done() {
        println("hook start");
        sleep(10s);
        println("unreachable");
    }
}

fn main() {
    let s = spawn Slow;
    stop(s);
    shutdown(within: 1s);
}
"#,
    );
    ends(
        &trace,
        "hook start\n",
        "hew: shutdown deadline (1s) reached; cancelled 1 actor\n\
         hew:   Slow#1: suspended\n",
        1,
    );
}

const CUT_MAIN: &str = r#"
#[resource]
type Lease {
    id: i64;
}

impl Lease {
    fn close(consume self) {
        println(f"lease {self.id} closed");
    }
}

actor Idle {
    #[on(stop)]
    fn done() {
        println("idle stop");
    }
}

actor Slow {
    #[on(start)]
    fn begin() {
        println("slow begin");
        sleep(1h);
    }
}

actor Requester {
    receive fn go() {
        shutdown(within: 1s);
    }
}

fn nap(n: i64) {
    defer println(f"child {n} deferred");
    sleep(1h);
}

fn spin() {
    var i: i64 = 0;
    while i >= 0 {
        i += 1;
    }
}

fn main() -> i32 {
    let lease = Lease { id: 1 };
    defer println("main deferred");
    let idle = spawn Idle;
    WAIT
    println(f"unreachable {lease.id}");
    4
}
"#;

#[test]
fn a_cut_cancels_main_wherever_it_waits() {
    // `main` is listed first and uncounted, and unwinds as an expired scope
    // does: deferred actions run and resources close. Actors then stop.
    let alone = "hew: shutdown deadline (1s) reached; cancelled 0 actors\n\
                 hew:   main: suspended\n";
    let unwound = "main deferred\nlease 1 closed\nidle stop\n";
    for (wait, out) in [
        ("shutdown(within: 1s); sleep(1h);", unwound.to_owned()),
        // `stopped` waits for an actor nobody stops.
        ("shutdown(within: 1s); stopped(idle);", unwound.to_owned()),
        // So does a scope for the tasks it joins, which it cancels.
        (
            "shutdown(within: 1s); scope { fork nap(1); fork nap(2); }",
            format!("child 1 deferred\nchild 2 deferred\n{unwound}"),
        ),
        // An actor it is starting is abandoned.
        (
            "let r = spawn Requester; let _ = mailbox(r).go(); let _ = spawn Slow;",
            format!("slow begin\n{unwound}"),
        ),
    ] {
        ends(&execute(&CUT_MAIN.replace("WAIT", wait)), &out, alone, 1);
    }
    // A requested code outranks the failure status, and a cut `main` returns
    // none of its own.
    let coded = CUT_MAIN.replace("WAIT", "shutdown(within: 1s, code: 3); sleep(1h);");
    ends(&execute(&coded), unwound, alone, 3);
    // Spinning through safepoints is no escape.
    let spun = execute(&CUT_MAIN.replace("WAIT", "shutdown(within: 10ms); spin();"));
    ends(
        &spun,
        unwound,
        "hew: shutdown deadline (10ms) reached; cancelled 0 actors\n\
         hew:   main: running\n",
        1,
    );
    assert_eq!(virtual_ms(&spun), 10);
}

#[test]
fn a_cut_main_does_not_wake_on_the_loss_of_the_actor_it_calls() {
    let trace = execute(
        r#"
actor W {
    receive fn work() -> i64 {
        sleep(10s);
        1
    }
}

actor R {
    receive fn go() {
        sleep(1s);
        shutdown(within: 1s);
    }
}

fn main() {
    let w = spawn W;
    let r = spawn R;
    let _ = mailbox(r).go();
    match w.work() {
        .Ok(_) => println("ok"),
        .Err(e) => println(f"err {e}"),
    }
    println("unreachable");
}
"#,
    );
    ends(
        &trace,
        "",
        "hew: shutdown deadline (1s) reached; cancelled 1 actor\n\
         hew:   main: suspended\n\
         hew:   W#1: suspended\n",
        1,
    );
    assert_eq!(virtual_ms(&trace), 2_000);
}

#[test]
fn a_fault_in_a_cut_mains_cleanup_is_reported_after_its_cancellation() {
    let trace = execute_expected(
        r#"
fn cleanup() {
    panic("cleanup boom");
}

fn main() {
    defer cleanup();
    shutdown(within: 1s);
    sleep(1h);
}
"#,
        "panic",
    );
    assert_eq!(
        stderr(&trace),
        "hew: shutdown deadline (1s) reached; cancelled 0 actors\n\
         hew:   main: suspended\n\
         hew: failure: Cancelled (-1)\n\
         hew: secondary failure: UserPanic (212): cleanup boom\n"
    );
}

const PARKED_AT_CLOSE: &str = r#"
import std.stream;

actor Keep {
    let o: stream.Sink<i64>;
}

actor Stopper {
    receive fn go() {
        sleep(1s);
        shutdown();
    }
}

actor Feeder {
    let o: stream.Sink<i64>;
    receive fn go() {
        sleep(2s);
        let _ = o.send(5);
    }
}

actor Drain {
    receive fn run(i: stream.Stream<i64>) {
        sleep(2s);
        for n in i {
            println(n);
        }
    }
}

actor Reader {
    let input: stream.Stream<i64>;
    receive fn run() {
        match input.recv() {
            .Some(n) => println(f"got {n}"),
            .None => println("ended"),
        }
    }
    #[on(stop)]
    fn done() {
        println("reader stop");
    }
}

actor Writer {
    let o: stream.Sink<i64>;
    receive fn run() {
        for n in 0..2 {
            match o.send(n) {
                .Ok(_) => println(f"sent {n}"),
                .Err(e) => println(f"{e}"),
            }
        }
    }
}

actor Holder {
    let i: stream.Stream<i64>;
}

fn main() {
    let (o, i): (stream.Sink<i64>, stream.Stream<i64>) = stream.pipe(1).expect("pipe");
    let (p, j): (stream.Sink<i64>, stream.Stream<i64>) = stream.pipe(1).expect("pipe");
    let stopper = spawn Stopper;
    let _ = mailbox(stopper).go();
    MAIN
}
"#;

#[test]
fn a_shutdown_request_ends_the_stream_waits_already_parked() {
    let quiet = |main: &str, out: &str| {
        let trace = execute(&PARKED_AT_CLOSE.replace("MAIN", main));
        ends(&trace, out, "", 0);
        trace
    };
    // A receive ends with `None`, in an actor and in `main`.
    quiet(
        "let _k = spawn Keep { o: o }; let r = spawn Reader { input: i }; let _ = mailbox(r).run();",
        "ended\nreader stop\n",
    );
    quiet(
        "let _k = spawn Keep { o: o }; println(match i.recv() { .Some(_) => \"item\", .None => \"ended\" });",
        "ended\n",
    );
    // A send reports that it was cancelled.
    quiet(
        "let _h = spawn Holder { i: i }; let w = spawn Writer { o: o }; let _ = mailbox(w).run();",
        "sent 0\nCancelled: the send was cancelled before it completed\n",
    );
    // A forwarder delivers what it has read, and ends with its source.
    quiet(
        r#"let d = spawn Drain;
    let _ = mailbox(d).run(j);
    o.send(1).expect("send");
    o.close();
    p.send(0).expect("send");
    stream.forward(i, p);"#,
        "0\n1\n",
    );
    quiet(
        r#"let _k = spawn Keep { o: o };
    let d = spawn Drain;
    let _ = mailbox(d).run(j);
    stream.forward(i, p);
    println("ended");"#,
        "ended\n",
    );
    // An adapter of an ended source has ended with it.
    quiet(
        r#"let (b, c): (stream.Sink<bytes>, stream.Stream<bytes>) = stream.pipe(1).expect("pipe");
    b.send(b"one\nhal\xc3").expect("send");
    for line in c.chunks(16).lines() {
        println(line);
    }
    b.close();
    o.close();"#,
        "one\nhal\n",
    );
    // A selection ends with one of its streams, and only that one.
    let picked = quiet(
        r#"let _k = spawn Keep { o: o };
    let _l = spawn Keep { o: p };
    for _ in 0..2 {
        println(select {
            x from i.recv() => match x { .Some(_) => "i item", .None => "i ended" },
            x from j.recv() => match x { .Some(_) => "j item", .None => "j ended" },
            after 1h => "timeout",
        });
    }"#,
        "i ended\ntimeout\n",
    );
    assert_eq!(virtual_ms(&picked), 3_601_000);
    // A wait that begins after the request runs as before.
    let later = quiet(
        r#"let f = spawn Feeder { o: o };
    let _ = mailbox(f).go();
    println(match i.recv() { .Some(_) => "item", .None => "ended" });
    println(match i.recv() { .Some(n) => f"then {n}", .None => "ended" });"#,
        "ended\nthen 5\n",
    );
    assert_eq!(virtual_ms(&later), 2_000);
}

#[test]
fn only_a_parking_send_that_reports_its_outcome_can_be_ended() {
    let compiled = hew_wasm::sandbox::compile_to_sandbox_bytecode_with_inputs(
        r#"
import std.stream;

actor Counter {
    receive gen fn items() -> i64 {
        yield 1;
    }
}

fn wait_to_send(o: stream.Sink<i64>) {
    let _ = o.send(1);
}

fn offer(o: stream.Sink<i64>) {
    let _ = o.try_send(1);
}

fn main() {
    let (o, _i): (stream.Sink<i64>, stream.Stream<i64>) = stream.pipe(4).expect("pipe");
    wait_to_send(o);
    offer(o);
    let c = spawn Counter;
    for n in c.items() {
        println(f"{n}");
    }
}
"#,
        Some("sandbox-vm-export"),
        hew_compile::SourceSet::in_memory(),
    )
    .expect("compile through the public browser entry point");
    let package = serde_json::to_value(compiled.bytecode.expect("a package")).unwrap();
    let resumes = |function: &str| {
        let function = package["functions"]
            .as_array()
            .unwrap()
            .iter()
            .filter(|each| each["name"].as_str().unwrap().contains(function));
        let mut sends = function
            .flat_map(|each| each["blocks"].as_array().unwrap())
            .map(|block| &block["term"])
            .filter(|term| term["kind"] == "StreamSend");
        let send = sends.next().expect("one send");
        assert!(sends.next().is_none(), "one send");
        send["resumes"].as_array().unwrap().len()
    };
    assert_eq!(
        (resumes("wait_to_send"), resumes("offer"), resumes("items")),
        (4, 3, 3)
    );
}

#[test]
fn a_request_ends_sends_that_wait_for_a_shared_encoder() {
    // One send fills the pipe, one parks on it and one waits for the codec.
    let trace = execute(
        r#"
import std.stream;

actor Keep {
    let i: stream.Stream<bytes>;
}

actor Sender {
    let o: stream.Sink<string>;
    receive fn push(n: i64) {
        match o.send(f"line {n}") {
            .Ok(_) => println(f"sent {n}"),
            .Err(SendError.Cancelled) => println("cancelled"),
            .Err(e) => println(f"{e}"),
        }
    }
}

actor Stopper {
    receive fn go() {
        sleep(1s);
        shutdown();
    }
}

fn main() {
    let (o, i): (stream.Sink<bytes>, stream.Stream<bytes>) = stream.pipe(1).expect("pipe");
    let _k = spawn Keep { i: i };
    let lines: stream.Sink<string> = o.framed(stream.Lines {});
    let one = spawn Sender { o: lines.clone() };
    let two = spawn Sender { o: lines.clone() };
    let three = spawn Sender { o: lines };
    let _ = mailbox(one).push(1);
    let _ = mailbox(two).push(2);
    let _ = mailbox(three).push(3);
    let s = spawn Stopper;
    let _ = mailbox(s).go();
}
"#,
    );
    ends(&trace, "sent 1\ncancelled\ncancelled\n", "", 0);
}

#[test]
fn a_request_lets_a_producer_turn_finish_its_parked_yield() {
    // A yield has no outcome to report a cancelled wait through: it belongs
    // to an accepted turn, whose reader still takes every item.
    let trace = execute(
        r#"
actor Counter {
    receive gen fn items() -> i64 {
        for n in 0..40 {
            yield n;
        }
        println("produced");
    }
}

actor Reader {
    let c: Counter;
    receive fn run() {
        var total: i64 = 0;
        for n in c.items() {
            total += 1;
            sleep(10ms);
        }
        println(f"read {total}");
    }
}

fn main() {
    let c = spawn Counter;
    let r = spawn Reader { c: c };
    let _ = mailbox(r).run();
    sleep(15ms);
    shutdown();
}
"#,
    );
    assert!(stdout(&trace).ends_with("read 40\n"), "{}", stdout(&trace));
    assert!(stdout(&trace).contains("produced\n"), "{}", stdout(&trace));
    assert_eq!(stderr(&trace), "");
    assert_eq!(exit_code(&trace), 0);
}

const FINISH_CRASH: &str = r#"
import std.restart;

actor Flaky {
    receive fn boom() {
        sleep(500ms);
        panic("boom");
    }
    receive fn ping() -> i64 {
        1
    }
    #[on(start)]
    fn begin() {
        println("flaky started");
        START
    }
}

supervisor Tree {
    strategy: one_for_one;
    intensity: 5 within 60s;
    child flaky: Flaky BACKOFF;
}

actor Caller {
    let f: Flaky;
    receive fn go() {
        sleep(2s);
        match f.ping() {
            .Ok(_) => println("ping ok"),
            .Err(e) => println(f"{e}"),
        }
    }
}

fn main() {
    let tree = spawn Tree;
    let _ = mailbox(tree.flaky).boom();
    MAIN
}
"#;

#[test]
fn a_supervisor_recovers_a_crash_while_accepted_work_finishes() {
    // A crash after the request restarts within the budget, backoff included,
    // so the calls queued behind it can be answered.
    let crash = "hew: failure: UserPanic (212): boom\n\
                 hew: actor crash in Flaky.boom (actor 1): UserPanic\n";
    let finish = |backoff: &str, main: &str| {
        execute(
            &FINISH_CRASH
                .replace("START", "")
                .replace("BACKOFF", backoff)
                .replace("MAIN", main),
        )
    };
    ends(
        &finish(
            "",
            "let c = spawn Caller { f: tree.flaky }; let _ = mailbox(c).go(); shutdown();",
        ),
        "flaky started\nflaky started\nping ok\n",
        crash,
        0,
    );
    let backoff = "backoff: restart.exponential(initial: 1h, maximum: 1h)";
    let restarted = finish(backoff, "shutdown();");
    ends(&restarted, "flaky started\nflaky started\n", crash, 0);
    assert_eq!(virtual_ms(&restarted), 3_600_500);
    // A deadline bounds it: the armed backoff is cancelled, and the crash it
    // would have recovered stays unrecovered.
    let cut = finish(backoff, "shutdown(within: 1s);");
    ends(
        &cut,
        "flaky started\n",
        &format!(
            "{crash}hew: shutdown deadline (1s) reached; cancelled 1 actor\n\
             hew:   supervisor#2/flaky: restart pending\n"
        ),
        1,
    );
    assert_eq!(virtual_ms(&cut), 1_000);
}

#[test]
fn a_restart_in_progress_is_work_that_a_deadline_cuts() {
    let start = |main: &str| {
        execute(
            &FINISH_CRASH
                .replace("START", "sleep(10s); println(\"flaky ready\");")
                .replace("BACKOFF", "")
                .replace("MAIN", main),
        )
    };
    let crash = "hew: failure: UserPanic (212): boom\n\
                 hew: actor crash in Flaky.boom (actor 1): UserPanic\n";
    // The program waits for the replacement to start.
    ends(
        &start(""),
        "flaky started\nflaky ready\nflaky started\nflaky ready\n",
        crash,
        0,
    );
    // The replacement being started is what the deadline cuts; the restart
    // does not try again.
    let cut = start("shutdown(within: 1s);");
    ends(
        &cut,
        "flaky started\nflaky ready\nflaky started\n",
        &format!(
            "{crash}hew: shutdown deadline (1s) reached; cancelled 1 actor\n\
             hew:   supervisor#2/flaky: restart pending\n"
        ),
        1,
    );
    assert_eq!(virtual_ms(&cut), 11_000);
}

#[test]
fn a_cut_leaves_the_rest_of_a_group_restart_down() {
    // The group is stopping a sibling when the deadline arrives. The sibling
    // and the restart are cut, and no member starts again.
    let trace = execute(
        r#"
actor Other {
    #[on(start)]
    fn begin() {
        println("other start");
    }
    #[on(stop)]
    fn done() {
        println("other stop");
        sleep(1h);
    }
}

actor Boom {
    receive fn boom() {
        panic("boom");
    }
    #[on(start)]
    fn begin() {
        println("boom start");
    }
}

supervisor Tree {
    strategy: one_for_all;
    intensity: 5 within 60s;
    child a: Other;
    child b: Boom;
}

fn main() {
    let t = spawn Tree;
    let _ = mailbox(t.b).boom();
    sleep(1s);
    shutdown(within: 1s);
}
"#,
    );
    ends(
        &trace,
        "other start\nboom start\nother stop\n",
        "hew: failure: UserPanic (212): boom\n\
         hew: actor crash in Boom.boom (actor 2): UserPanic\n\
         hew: shutdown deadline (1s) reached; cancelled 2 actors\n\
         hew:   Other#1: suspended\n\
         hew:   supervisor#3/b: restart pending\n",
        1,
    );
    assert_eq!(virtual_ms(&trace), 2_000);
}

#[test]
fn a_requested_status_is_one_byte_and_never_reads_as_success() {
    for (body, status) in [
        ("exit(256);", 1),
        ("exit(0 - 256);", 1),
        ("exit(300);", 44),
        ("shutdown(code: 256);", 1),
        ("shutdown(code: 0 - 1);", 255),
        (
            "shutdown(code: 0); shutdown(code: 512); shutdown(code: 2);",
            1,
        ),
    ] {
        let trace = execute(&format!("fn main() {{ {body} }}"));
        assert_eq!(exit_code(&trace), status, "{body}");
    }
    for (code, status) in [(512, 1), (300, 44), (7, 7), (0, 0)] {
        let trace = execute(&format!("fn main() -> i32 {{ {code} }}"));
        assert_eq!(exit_code(&trace), status, "main returns {code}");
    }
}

#[test]
fn a_supervisor_takes_an_identity_after_its_children() {
    // Reports name an actor by the identity the native runtime gives it,
    // where each supervisor is an actor of its own.
    let trace = execute(
        r"
actor A {
    receive fn nap() {
        sleep(10s);
    }
}

supervisor Inner {
    child a: A;
}

supervisor Outer {
    child inner: Inner;
    child a: A;
}

fn main() {
    let outer = spawn Outer;
    let a = spawn A;
    let _ = mailbox(outer.a).nap();
    let _ = mailbox(a).nap();
    shutdown(within: 1s);
}
",
    );
    assert_eq!(
        stderr(&trace),
        "hew: shutdown deadline (1s) reached; cancelled 2 actors\n\
         hew:   A#3: suspended\n\
         hew:   A#5: suspended\n"
    );
}

#[test]
fn main_may_spawn_after_a_request_but_not_call() {
    // `main` observes a request only through refused calls and cancelled
    // waits; an actor it spawns late stops with the rest.
    let trace = execute(
        r#"
actor W {
    receive fn work() {
        println("worked");
    }
    #[on(stop)]
    fn done() {
        println("w stop");
    }
}

fn main() {
    shutdown();
    let w = spawn W;
    match mailbox(w).work() {
        .Ok(_) => println("sent"),
        .Err(ActorError.Rejected(failure)) => println(f"{failure.reason}"),
        .Err(_) => println("failed"),
    }
}
"#,
    );
    ends(
        &trace,
        "LocalShutdown: the local node is shutting down before the send could complete\nw stop\n",
        "",
        0,
    );
    // A stream call has no outcome to report the refusal through.
    let refused = execute_expected(
        r#"
actor Counter {
    receive gen fn items() -> i64 {
        yield 1;
    }
}

fn main() {
    let c = spawn Counter;
    shutdown();
    for n in c.items() {
        println(f"unreachable {n}");
    }
}
"#,
        "panic",
    );
    assert_eq!(stdout(&refused), "");
    assert_eq!(stderr(&refused), "hew: failure: ActorSendFailed (206)\n");
}

#[test]
fn a_scope_deadline_ends_a_wait_for_an_actor_to_stop() {
    let trace = execute_expected(
        r#"
actor Idle {
    #[on(stop)]
    fn done() {
        println("idle stop");
    }
}

fn main() {
    let idle = spawn Idle;
    scope within 1s {
        stopped(idle);
        println("unreachable");
    }
    println("unreachable");
}
"#,
        "panic",
    );
    assert_eq!(stdout(&trace), "idle stop\n");
    assert_eq!(stderr(&trace), "hew: failure: Deadline (-2)\n");
    assert_eq!(virtual_ms(&trace), 1_000);
}

const REQUESTED_CODE: &str = r#"
actor Stopper {
    receive fn request() {
        shutdown(code: 3);
    }
    receive fn ping() -> i64 {
        1
    }
    receive fn note() {}
}

fn main() -> i32 {
    let stopper = spawn Stopper;
    let _ = stopper.request();
    match policy(stopper, on_full: .Reject).ping() {
        .Ok(_) => println("ping accepted"),
        .Err(ActorError.Rejected(failure)) => println(f"ping rejected: {failure.reason}"),
        .Err(_) => println("ping failed"),
    }
    match stopper.ping() {
        .Ok(_) => println("call accepted"),
        .Err(ActorError.NodeNotRunning) => println("call refused"),
        .Err(_) => println("call failed"),
    }
    match mailbox(stopper).note() {
        .Ok(_) => println("note accepted"),
        .Err(ActorError.Rejected(failure)) => println(f"note rejected: {failure.reason}"),
        .Err(_) => println("note failed"),
    }
    STATUS
}
"#;

#[test]
fn a_shutdown_request_refuses_root_calls_and_sets_the_status() {
    // Once a handler requests shutdown, new root work is refused with
    // `LocalShutdown`, and the request's code is the exit status.
    let trace = execute(&REQUESTED_CODE.replace("STATUS", "0"));
    let reason = "LocalShutdown: the local node is shutting down before the send could complete";
    assert_eq!(
        stdout(&trace),
        format!("ping rejected: {reason}\ncall refused\nnote rejected: {reason}\n")
    );
    assert_eq!(exit_code(&trace), 3);
    // `main`'s own non-zero status wins.
    let trace = execute(&REQUESTED_CODE.replace("STATUS", "4"));
    assert_eq!(exit_code(&trace), 4);
}

#[test]
fn the_step_budget_failure_names_what_holds_the_program_open() {
    // A self-resender is not a stall; the budget ends it and the held-open
    // report names the actor that keeps the program running.
    let trace = execute_options(
        r"
actor Echo {
    receive fn again() {
        sleep(1s);
        let _ = mailbox(self).again();
    }
}

fn main() {
    let echo = spawn Echo;
    let _ = mailbox(echo).again();
}
",
        "budget_exhausted",
        r#"{"stepBudget": 400}"#,
        hew_compile::SourceSet::in_memory(),
    );
    let report = stderr(&trace);
    let (header, actors) = report.split_once('\n').expect("a held-open header");
    assert!(
        header.starts_with("hew: main returned ") && header.ends_with(" ago; held open by 1 actor"),
        "{report}"
    );
    assert_eq!(
        actors,
        "hew:   Echo#1 handler again: running on the main thread\n"
    );
}

#[test]
fn a_requested_code_outranks_the_failure_status_of_a_cut() {
    // Both labelled arguments, and the earliest of two deadlines. The cut
    // still reports, but a non-zero requested code is the status (§5.8).
    let trace = execute(
        r#"
actor Sleeper {
    receive fn nap() {
        sleep(10s);
        println("sleeper woke");
    }
}

fn main() {
    let sleeper = spawn Sleeper;
    let _ = mailbox(sleeper).nap();
    shutdown(within: 5s);
    shutdown(within: 1s, code: 5);
    shutdown(within: 3s);
}
"#,
    );
    assert_eq!(
        stderr(&trace),
        "hew: shutdown deadline (1s) reached; cancelled 1 actor\n\
         hew:   Sleeper#1: suspended\n"
    );
    assert_eq!(stdout(&trace), "");
    assert_eq!(exit_code(&trace), 5);
    assert_eq!(virtual_ms(&trace), 1_000);
}

#[test]
fn a_root_call_parked_on_a_full_mailbox_is_refused_by_the_request() {
    // The call waits for a seat when the request closes root admission; it
    // was never accepted, so it reports `NodeNotRunning` (§5.9).
    let trace = execute(
        r#"
import std.stream;

actor Gate {
    mailbox 1;
    receive fn hold(input: stream.Stream<i64>) {
        let _ = input.recv();
    }
    receive fn ping() -> i64 {
        1
    }
}

actor Stopper {
    receive fn request() {
        sleep(10ms);
        shutdown(code: 2);
    }
}

fn main() {
    let gate = spawn Gate;
    let (release, first): (stream.Sink<i64>, stream.Stream<i64>) = stream.pipe(1).expect("pipe");
    let (_spare, second): (stream.Sink<i64>, stream.Stream<i64>) = stream.pipe(1).expect("pipe");
    let _ = mailbox(gate).hold(first);
    let _ = mailbox(gate).hold(second);
    let stopper = spawn Stopper;
    let _ = mailbox(stopper).request();
    match gate.ping() {
        .Ok(_) => println("ping accepted"),
        .Err(ActorError.NodeNotRunning) => println("ping refused"),
        .Err(_) => println("ping failed"),
    }
    let _ = release.send(1);
}
"#,
    );
    assert_eq!(stdout(&trace), "ping refused\n");
    assert_eq!(exit_code(&trace), 2);
    assert_eq!(virtual_ms(&trace), 10);
}
