//! When a program ends (HEW-SPEC-2026 §5.9), on every engine the runtime has:
//! worker threads, the deterministic driver and WASI. One program says what it
//! prints, what it reports and how it exits; the engines agree unless a case
//! says why they cannot.

mod support;

use std::path::Path;
use std::process::{Command, Output};

use support::{describe_output, hew_binary, repo_root, require_codegen, require_wasi_runner};

/// The request the `shutdown` builtin makes, as the runtime's embedders spell
/// it.
const REQUEST: &str = r#"
extern "C" {
    fn hew_shutdown_request(within_ns: i64, code: i32, has_code: bool);
}

fn request() {
    unsafe { hew_shutdown_request(0 - 1, 0, false) };
}

fn request_within(deadline: duration) {
    unsafe { hew_shutdown_request(deadline.nanos(), 0, false) };
}
"#;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Engine {
    Threads,
    Driver,
    Wasi,
}

/// The engines that run every turn on one thread, in one order.
const SERIAL: &[Engine] = &[Engine::Driver, Engine::Wasi];
const ALL: &[Engine] = &[Engine::Threads, Engine::Driver, Engine::Wasi];

struct Case {
    intent: &'static str,
    engines: &'static [Engine],
    source: &'static str,
    stdout: &'static str,
    /// The program-end reports, in the native runtime's text.
    report: &'static str,
    /// The reports on worker threads, where a turn runs while others do.
    threads_report: Option<&'static str>,
    exit: i32,
}

/// A program that ends quietly with status 0.
const QUIET: Case = Case {
    intent: "",
    engines: ALL,
    source: "",
    stdout: "",
    report: "",
    threads_report: None,
    exit: 0,
};

fn run(binary: &Path, source: &Path, engine: Engine, opt_level: &str) -> Output {
    let label = format!("{engine:?} O{opt_level}");
    let mut command = match engine {
        Engine::Threads | Engine::Driver => Command::new(binary),
        Engine::Wasi => {
            let mut command = Command::new(hew_binary());
            command
                .args(["run", "--target", "wasm32-wasi"])
                .arg(source)
                .env("HEW_OPT_LEVEL", opt_level)
                .current_dir(repo_root());
            command
        }
    };
    if engine == Engine::Driver {
        command.env("HEW_DETERMINISTIC", "");
    }
    support::run_bounded_command(command, label)
}

/// The program-end reports in `stderr`. A worker's number, and under WASI an
/// actor's type (its runtime keeps no type names), are not the report's text.
fn reports(stderr: &[u8], engine: Engine) -> String {
    const HEADINGS: [&str; 5] = [
        "hew: program cannot finish",
        "hew: shutdown deadline",
        "hew: stopping",
        "hew: main ",
        "hew: exiting without",
    ];
    let mut reported = String::new();
    let mut within = false;
    for line in String::from_utf8_lossy(stderr).lines() {
        let detail = line
            .strip_prefix("hew:   ")
            .filter(|detail| !detail.starts_with("in actor") && !detail.starts_with("supervised"));
        within = match detail {
            Some(_) => within,
            None => HEADINGS.iter().any(|heading| line.starts_with(heading)),
        };
        if within {
            reported.push_str(&without_worker(line));
            reported.push('\n');
        }
    }
    if engine == Engine::Wasi {
        without_types(&reported)
    } else {
        reported
    }
}

fn without_worker(line: &str) -> String {
    match line.split_once("running on worker ") {
        Some((before, after)) => {
            let rest = after.trim_start_matches(|c: char| c.is_ascii_digit());
            format!("{before}running on worker N{rest}")
        }
        None => line.to_owned(),
    }
}

fn without_types(report: &str) -> String {
    report
        .lines()
        .map(|line| match line.split_once('#') {
            Some((before, after)) if before.starts_with("hew:   ") => {
                format!("hew:   Actor#{after}\n")
            }
            _ => format!("{line}\n"),
        })
        .collect()
}

fn check(case: &Case) {
    require_codegen();
    let dir = support::tempdir();
    let source = dir.path().join("program_end.hew");
    std::fs::write(&source, format!("{}{REQUEST}", case.source)).expect("write the program");
    for opt_level in ["0", "2"] {
        let binary = hew_testutil::compiled_binary_path(dir.path(), "program_end");
        let built = Command::new(hew_binary())
            .args(["build", "--opt-level", opt_level, "-o"])
            .arg(&binary)
            .arg(&source)
            .current_dir(repo_root())
            .output()
            .expect("invoke hew build");
        assert!(built.status.success(), "{}", describe_output(&built));
        for &engine in case.engines {
            if engine == Engine::Wasi {
                require_wasi_runner();
            }
            let output = run(&binary, &source, engine, opt_level);
            let context = format!(
                "{} on {engine:?} at O{opt_level}\n{}",
                case.intent,
                describe_output(&output)
            );
            let report = match (engine, case.threads_report) {
                (Engine::Threads, Some(report)) => report.to_owned(),
                (Engine::Wasi, _) => without_types(case.report),
                _ => case.report.to_owned(),
            };
            assert_eq!(
                String::from_utf8_lossy(&output.stdout),
                case.stdout,
                "{context}"
            );
            assert_eq!(reports(&output.stderr, engine), report, "{context}");
            assert_eq!(output.status.code(), Some(case.exit), "{context}");
        }
    }
}

#[test]
fn an_accepted_turns_tasks_call_and_spawn_after_the_request() {
    check(&Case {
        intent: "a task of an accepted turn is accepted work",
        source: r#"
actor Peer {
    receive fn answer() -> i64 { 3 }
}

actor Worker {
    let peer: Peer;
    receive fn go() {
        request();
        let mine = peer;
        scope {
            fork {
                println(f"called {show(mine.answer())}");
                let late = spawn Peer;
                println(f"spawned {show(late.answer())}");
            };
        }
        println(f"turn {show(peer.answer())}");
    }
}

fn show(answer: Result<i64, ActorError<Never, Never>>) -> string {
    match answer {
        .Ok(value) => f"{value}",
        .Err(error) => f"{error}",
    }
}

fn main() {
    let peer = spawn Peer;
    let worker = spawn Worker { peer: peer };
    let _ = mailbox(worker).go();
}
"#,
        stdout: "called 3\nspawned 3\nturn 3\n",
        ..QUIET
    });
}

#[test]
fn a_supervisor_restarts_a_child_that_crashes_after_the_request() {
    check(&Case {
        intent: "accepted work finishes behind a restart",
        source: r#"
actor Fragile {
    receive fn crash() { panic("fragile"); }
    receive fn answer() -> i64 { 4 }
    #[on(stop)]
    fn stopped() { println("child stopped"); }
}

supervisor Tree {
    strategy: one_for_one;
    intensity: 5 within 60s;
    child fragile: Fragile;
}

actor Client {
    let fragile: Fragile;
    receive fn go() {
        request();
        let _ = fragile.crash();
        for _ in 0..1000 {
            match fragile.answer() {
                .Ok(value) => {
                    println(f"answered {value}");
                    return;
                }
                .Err(_) => sleep(1ms),
            }
        }
        println("never came back");
    }
}

fn main() {
    let tree = spawn Tree;
    let client = spawn Client { fragile: tree.fragile };
    let _ = mailbox(client).go();
}
"#,
        stdout: "answered 4\nchild stopped\n",
        ..QUIET
    });
}

#[test]
fn a_request_refuses_mains_later_calls_and_sends() {
    check(&Case {
        intent: "root admission closes",
        source: r#"
actor Late {
    receive fn note() { println("ran"); }
    receive fn answer() -> i64 { 3 }
    #[on(stop)]
    fn stopped() { println("stopped"); }
}

fn main() {
    let late = spawn Late;
    request();
    match mailbox(late).note() {
        .Ok(_) => println("sent"),
        .Err(refused) => println(f"{refused}"),
    }
    match late.answer() {
        .Ok(_) => println("answered"),
        .Err(error) => println(f"{error}"),
    }
}
"#,
        stdout: "Rejected: LocalShutdown: the local node is shutting down before the send could complete\n\
                 NodeNotRunning: the local node is not running or is shutting down\n\
                 stopped\n",
        ..QUIET
    });
}

#[test]
fn a_deadline_cuts_a_main_that_only_reaches_safepoints() {
    const SPIN: &str = r#"
fn main() {
    START
    request_within(20ms);
    var count = 0;
    while count >= 0 {
        count += 1;
        if count > 1000000000000 { break; }
    }
    println("never");
}
"#;
    let report = "hew: shutdown deadline (20ms) reached; cancelled 0 actors\n\
                  hew:   main: running\n";
    let alone: &'static str = Box::leak(SPIN.replace("START", "").into_boxed_str());
    check(&Case {
        intent: "a program that starts no actor runtime is cut too",
        source: alone,
        report,
        exit: 1,
        ..QUIET
    });
    let beside = SPIN.replace("START", "let idle = spawn Idle; let _ = idle.ping();");
    let beside: &'static str = Box::leak(
        format!(
            "actor Idle {{ receive fn ping() {{}} #[on(stop)] fn stopped() {{ println(\"hook\"); }} }}\n{beside}"
        )
        .into_boxed_str(),
    );
    check(&Case {
        intent: "an idle actor still runs its hook",
        source: beside,
        stdout: "hook\n",
        report,
        exit: 1,
        ..QUIET
    });
}

#[test]
fn a_deadline_cuts_a_turn_that_only_reaches_safepoints() {
    check(&Case {
        intent: "the turn is cut at a safepoint, `main` having returned",
        source: r#"
actor Spin {
    receive fn turn() {
        var count = 0;
        loop {
            count = (count + 1) % 1000003;
            if count < 0 { break; }
        }
        println("never");
    }
    #[on(stop)]
    fn stopped() { println("hook"); }
}

fn main() {
    let spin = spawn Spin;
    let _ = mailbox(spin).turn();
    request_within(20ms);
}
"#,
        report: "hew: shutdown deadline (20ms) reached; cancelled 1 actor\n\
                 hew:   Spin#1: runnable\n",
        threads_report: Some(
            "hew: shutdown deadline (20ms) reached; cancelled 1 actor\n\
             hew:   Spin#1 handler turn: running on worker N\n",
        ),
        exit: 1,
        ..QUIET
    });
}

#[test]
fn a_due_deadline_goes_ahead_of_ready_work() {
    check(&Case {
        intent: "`within: 0s` cuts what is queued before it runs",
        engines: SERIAL,
        source: r#"
actor Worker {
    receive fn work() { println("worked"); }
    #[on(stop)]
    fn stopped() { println("hook"); }
}

fn main() {
    let worker = spawn Worker;
    let _ = mailbox(worker).work();
    let _ = mailbox(worker).work();
    request_within(0ms);
}
"#,
        report: "hew: shutdown deadline (0s) reached; cancelled 1 actor\n\
                 hew:   Worker#1: runnable, 2 queued\n",
        exit: 1,
        ..QUIET
    });
    check(&Case {
        intent: "work that renews itself is cut as well",
        engines: SERIAL,
        source: r"
actor Worker {
    receive fn work() {
        let _ = mailbox(self).work();
        request_within(0ms);
    }
}

fn main() {
    let worker = spawn Worker;
    let _ = mailbox(worker).work();
}
",
        report: "hew: shutdown deadline (0s) reached; cancelled 1 actor\n\
                 hew:   Worker#1: runnable, 1 queued\n",
        exit: 1,
        ..QUIET
    });
}

#[test]
fn a_stall_is_reported_once_and_every_hook_runs() {
    check(&Case {
        intent: "the stuck turn is cancelled, and its actor stops with its hooks",
        engines: SERIAL,
        source: r#"
import std.stream;

actor Producer {
    let out: Sink<i64>;
    receive fn produce() { let _ = out.send(7); }
    #[on(stop)]
    fn stopped() { println("producer stopped"); }
}

actor Consumer {
    let input: Stream<i64>;
    receive fn drain() {
        match input.recv() {
            .Some(value) => println(f"got {value}"),
            .None => println("ended"),
        }
    }
    #[on(stop)]
    fn stopped() { println("consumer stopped"); }
}

fn main() {
    let (out, input): (Sink<i64>, Stream<i64>) = stream.pipe(1).expect("pipe");
    let producer = spawn Producer { out: out };
    let consumer = spawn Consumer { input: input };
    let _ = mailbox(consumer).drain();
    let _ = producer;
}
"#,
        stdout: "producer stopped\nconsumer stopped\n",
        report: "hew: program cannot finish: 1 actor waits on work that cannot arrive\n\
                 hew:   Consumer#2: suspended\n",
        exit: 1,
        ..QUIET
    });
}

#[test]
fn a_request_does_not_wait_for_an_armed_restart() {
    check(&Case {
        intent: "Stop cancels the backoff, and its fault stays unrecovered",
        source: r#"
import std.restart;

actor Fragile {
    receive fn crash() { panic("fragile"); }
}

supervisor Tree {
    backoff: restart.exponential(initial: 1h, maximum: 2h);
    child fragile: Fragile;
}

fn main() {
    let tree = spawn Tree;
    let _ = tree.fragile.crash();
    request();
    println("main returns");
}
"#,
        stdout: "main returns\n",
        exit: 1,
        ..QUIET
    });
}

#[test]
fn a_request_ends_the_pipe_waits_already_parked() {
    check(&Case {
        intent: "a receive ends, a selection with its first stream, and later waits run",
        engines: SERIAL,
        source: r#"
import std.stream;

actor Keep {
    let out: Sink<i64>;
    receive fn hold() {}
}

actor Reader {
    let input: Stream<i64>;
    receive fn run() {
        println(f"reader {show(input.recv())}");
    }
}

actor Feeder {
    let out: Sink<i64>;
    receive fn go() {
        sleep(20ms);
        request();
        sleep(20ms);
        let _ = out.send(5);
    }
}

fn show(item: Option<i64>) -> string {
    match item {
        .Some(value) => f"{value}",
        .None => "ended",
    }
}

fn main() {
    let (read_out, read_in): (Sink<i64>, Stream<i64>) = stream.pipe(1).expect("pipe");
    let read_keep = spawn Keep { out: read_out };
    let reader = spawn Reader { input: read_in };
    let _ = mailbox(reader).run();
    let (first_out, first): (Sink<i64>, Stream<i64>) = stream.pipe(1).expect("pipe");
    let first_keep = spawn Keep { out: first_out };
    let (second_out, second): (Sink<i64>, Stream<i64>) = stream.pipe(1).expect("pipe");
    let feeder = spawn Feeder { out: second_out };
    let _ = mailbox(feeder).go();
    let chosen = select {
        item from first.recv() => f"first {show(item)}",
        item from second.recv() => f"second {show(item)}",
    };
    println(chosen);
    println(f"second {show(second.recv())}");
    let _ = read_keep;
    let _ = first_keep;
}
"#,
        stdout: "first ended\nreader ended\nsecond 5\n",
        ..QUIET
    });
}

#[test]
fn an_accepted_turns_timer_is_cancelled_rather_than_refused() {
    check(&Case {
        intent: "a self-rearming poller stops cleanly",
        source: r#"
actor Poller {
    receive fn fired() { println("fired"); }
    receive fn poll() {
        request();
        let _ = mailbox(self, after: 1ms).fired();
        sleep(20ms);
        println("polled");
    }
    #[on(stop)]
    fn stopped() { println("flushed"); }
}

fn main() {
    let poller = spawn Poller;
    let _ = mailbox(poller).poll();
}
"#,
        stdout: "polled\nflushed\n",
        ..QUIET
    });
}

#[test]
fn a_pipeline_finishes_the_items_an_accepted_turn_gave_it() {
    // The step that makes the request, and the pipeline it is a step of. On one
    // thread a sleep ends once everything else waits, so every wait inside the
    // pipeline is parked as the request takes effect.
    let pipelines = [
        "pipeline.prefetch(upto(20, true), capacity: 2)",
        "pipeline.map(upto(20, true), |v: i64| -> i64 { v }, concurrency: 3)",
        "pipeline.map(upto(20, false), |v: i64| -> i64 { step(v); v }, concurrency: 3)",
    ];
    for pipeline in pipelines {
        let source = r"
import std.pipeline;

fn step(i: i64) {
    sleep(1ms);
    if i == 10 {
        request();
    }
}

gen fn upto(n: i64, requests: bool) -> i64 {
    for i in 0..n {
        if requests {
            step(i);
        }
        yield i;
    }
}

actor Batch {
    receive fn run() {
        var total = 0;
        for v in PIPELINE {
            total += v;
        }
        println(total);
    }
}

fn main() {
    let batch = spawn Batch;
    let _ = mailbox(batch).run();
}
";
        check(&Case {
            intent: "the waits inside std.pipeline lose nothing",
            engines: SERIAL,
            source: source.replace("PIPELINE", pipeline).leak(),
            stdout: "190\n",
            ..QUIET
        });
    }
}

#[test]
fn stream_adapters_end_with_the_receive_a_request_ended() {
    // The adapter one actor drains, what its source held, and what it yields.
    let adapters = [
        (
            "for line in input.lines() { println(line); }",
            r#"b"one\nhal\xc3""#,
            "one\nhal\n",
        ),
        (
            "for line in input.chunks(16).lines() { println(line); }",
            r#"b"one\nhal\xc3""#,
            "one\nhal\n",
        ),
        (
            "for chunk in input.chunks(4) { println(chunk.len()); }",
            r#"b"abcdef""#,
            "4\n2\n",
        ),
        (
            r#"
        let codec = stream.LengthPrefixed { width: 1, order: binary.ByteOrder.Big, max: 9 };
        let frames: Stream<Result<bytes, stream.CodecError>> = input.frames(codec);
        for frame in frames {
            match frame {
                .Ok(frame) => println(frame.len()),
                .Err(error) => println(f"{error}"),
            }
        }
"#,
            r#"b"\x01a\x03b""#,
            "1\nmalformed frame: incomplete frame at end of stream\n",
        ),
        (
            r#"
        let (copy_out, copy_in): (Sink<bytes>, Stream<bytes>) = stream.pipe(1).expect("pipe");
        fork stream.forward(input, copy_out);
        for copied in copy_in {
            println(copied.len());
        }
"#,
            r#"b"abc""#,
            "3\n",
        ),
    ];
    for (drain, item, yielded) in adapters {
        let source = r#"
import std.encoding.binary;
import std.stream;

actor Reader {
    receive fn run(input: Stream<bytes>) {
        DRAIN
        println("ended");
    }
}

fn main() {
    let (output, input): (Sink<bytes>, Stream<bytes>) = stream.pipe(1).expect("pipe");
    let reader = spawn Reader;
    let _ = mailbox(reader).run(input);
    output.send(ITEM).expect("send");
    sleep(20ms);
    request();
    sleep(20ms);
    output.close();
}
"#;
        check(&Case {
            intent: "an adapter ends as at the end of its source",
            engines: SERIAL,
            source: source.replace("DRAIN", drain).replace("ITEM", item).leak(),
            stdout: format!("{yielded}ended\n").leak(),
            ..QUIET
        });
    }
}

#[test]
fn an_observed_feed_ends_for_main_and_waits_again_for_an_actor() {
    check(&Case {
        intent: "a feed's parked wait ends, and a later one hears the next step",
        engines: SERIAL,
        source: r#"
import std.concurrency.lifecycle.{Lifecycle};
import std.machine.watch;

actor Observer {
    receive fn run() {
        let initial: Lifecycle<i64> = .Created;
        let (owner, feed) = watch.observe(initial, capacity: 4, subscribers: 1).expect("observe");
        var lifecycle = owner;
        let updates = feed.subscribe().expect("subscribe");
        println(f"actor {show(updates.recv())}");
        let _ = lifecycle.step(.Initialise);
        println(f"actor {show(updates.recv())}");
        lifecycle.close();
    }
}

fn show(notice: Result<Option<watch.Notice<Lifecycle<i64>>>, watch.Lag>) -> string {
    match notice {
        .Ok(.Some(notice)) => notice.state.state_name(),
        .Ok(.None) => "ended",
        .Err(lag) => f"{lag}",
    }
}

actor Late {
    receive fn stop() {
        sleep(20ms);
        request();
    }
}

fn main() {
    let observer = spawn Observer;
    let _ = mailbox(observer).run();
    let initial: Lifecycle<i64> = .Created;
    let (owner, feed) = watch.observe(initial, capacity: 4, subscribers: 1).expect("observe");
    let updates = feed.subscribe().expect("subscribe");
    let late = spawn Late;
    let _ = mailbox(late).stop();
    println(f"main {show(updates.recv())}");
    println(f"main {show(updates.recv())}");
    var lifecycle = owner;
    let _ = lifecycle.step(.Initialise);
    println("main stepped on");
    lifecycle.close();
}
"#,
        stdout: "main ended\nmain ended\nmain stepped on\nactor ended\nactor Initialising\n",
        ..QUIET
    });
}
