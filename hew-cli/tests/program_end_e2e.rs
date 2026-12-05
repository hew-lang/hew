//! When a program ends (HEW-SPEC-2026 §5.9), on every engine the runtime has:
//! worker threads, the deterministic driver and WASI. One program says what it
//! prints, what it reports and how it exits; the engines agree unless a case
//! says why they cannot.

mod support;

use std::path::Path;
use std::process::{Command, Output};

use support::{describe_output, hew_binary, repo_root, require_codegen, require_wasi_runner};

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
    threaded_reports: &'static [&'static str],
    exit: i32,
}

/// A program that ends quietly with status 0.
const QUIET: Case = Case {
    intent: "",
    engines: ALL,
    source: "",
    stdout: "",
    report: "",
    threaded_reports: &[],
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

/// The program-end reports in `stderr`. A worker's number is not the report's
/// text.
fn reports(stderr: &[u8]) -> String {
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
    reported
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

fn check(case: &Case) {
    require_codegen();
    let dir = support::tempdir();
    let source = dir.path().join("program_end.hew");
    std::fs::write(&source, case.source).expect("write the program");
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
            assert_eq!(
                String::from_utf8_lossy(&output.stdout),
                case.stdout,
                "{context}"
            );
            let actual = reports(&output.stderr);
            if engine == Engine::Threads && !case.threaded_reports.is_empty() {
                assert!(
                    case.threaded_reports.contains(&actual.as_str()),
                    "{context}"
                );
            } else {
                assert_eq!(actual, case.report, "{context}");
            }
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
        shutdown();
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
        shutdown();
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
fn main_can_give_a_new_actor_its_first_turn_after_close() {
    check(&Case {
        intent: "only main may hand off its accepted work to a new actor",
        source: include_str!("../../tests/core-acceptance/cases/program-end-main-first-turn.hew"),
        stdout: "served\n",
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
    shutdown();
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
    shutdown(within: 20ms);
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
    shutdown(within: 20ms);
}
"#,
        report: "hew: shutdown deadline (20ms) reached; cancelled 1 actor\n\
                 hew:   Spin#1: runnable\n",
        threaded_reports: &["hew: shutdown deadline (20ms) reached; cancelled 1 actor\n\
             hew:   Spin#1 handler turn: running on worker N\n"],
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
    shutdown(within: 0ms);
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
        shutdown(within: 0ms);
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
        intent: "the stuck turn is cancelled, and its actor stops in order with its hooks",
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
        stdout: "consumer stopped\nproducer stopped\n",
        report: "hew: program cannot finish: 1 actor waits on work that cannot arrive\n\
                 hew:   Consumer#2 handler drain: waiting on a stream\n",
        exit: 1,
        ..QUIET
    });
}

#[test]
fn close_honours_an_armed_restart() {
    check(&Case {
        intent: "Close preserves an armed backoff",
        engines: SERIAL,
        source: include_str!(
            "../../tests/core-acceptance/cases/program-end-close-preserves-backoff.hew"
        ),
        stdout: "started\nstarted\n",
        ..QUIET
    });
}

#[test]
fn programs_observe_close_on_every_engine() {
    for (source, stdout) in [
        (
            include_str!(
                "../../tests/core-acceptance/cases/program-end-cancel-shutdown-observer.hew"
            ),
            "observer released\ndeadline\nobserved\n",
        ),
        (
            include_str!("../../tests/core-acceptance/cases/program-end-observe-shutdown.hew"),
            "all observed\n",
        ),
        (
            include_str!("../../tests/core-acceptance/cases/program-end-idle-observer.hew"),
            "closed\nstopped\n",
        ),
        (
            include_str!(
                "../../tests/core-acceptance/cases/program-end-observer-with-live-fork.hew"
            ),
            "work done\nclosed\n",
        ),
        (
            include_str!("../../tests/core-acceptance/cases/program-end-select-only-observer.hew"),
            "closed\n",
        ),
        (
            include_str!("../../tests/core-acceptance/cases/program-end-data-through-close.hew"),
            "complete\n",
        ),
        (
            include_str!(
                "../../tests/core-acceptance/cases/program-end-scope-fault-cancels-observer.hew"
            ),
            "cleaned\nchild failed\n",
        ),
    ] {
        check(&Case {
            intent: "observe Close and preserve data on every engine",
            source,
            stdout,
            ..QUIET
        });
    }
}

#[test]
fn an_expired_cut_cancels_a_sticky_shutdown_observer() {
    check(&Case {
        intent: "a due cut cancels main at its next wait and releases its scope",
        source: include_str!(
            "../../tests/core-acceptance/cases/program-end-cut-shutdown-observer.hew"
        ),
        stdout: "released\n",
        report: "hew: shutdown deadline (0s) reached; cancelled 0 actors\nhew:   main: running\n",
        // The worker may snapshot main as it reaches the wait or once it has parked.
        threaded_reports: &[
            "hew: shutdown deadline (0s) reached; cancelled 0 actors\nhew:   main: running\n",
            "hew: shutdown deadline (0s) reached; cancelled 0 actors\nhew:   main: suspended\n",
        ],
        exit: 1,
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
        shutdown();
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
    // Request Close from the source or a map worker partway through the input.
    let pipelines = [
        "pipeline.prefetch(upto(20, true), capacity: 2)",
        "pipeline.map(upto(20, true), |v: i64| -> i64 { v }, concurrency: 3)",
        "pipeline.map(upto(20, false), |v: i64| -> i64 { step(v); v }, concurrency: 3)",
    ];
    for pipeline in pipelines {
        let source = r"
import std.pipeline;

fn step(i: i64) {
    if i == 10 {
        shutdown();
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
        var count: i64 = 0;
        for v in PIPELINE {
            assert(v == count);
            count += 1;
        }
        println(count);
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
            stdout: "20\n",
            ..QUIET
        });
    }
}

#[test]
fn a_feed_delivers_its_next_transition_after_close() {
    check(&Case {
        intent: "an observed machine feed stays open until its owner closes it",
        source: r#"
import std.concurrency.lifecycle.{Lifecycle};
import std.machine.watch;

fn main() {
    let initial: Lifecycle<i64> = .Created;
    let (owner, feed) = watch.observe(initial, capacity: 4, subscribers: 1).expect("observe");
    var lifecycle = owner;
    let updates = feed.subscribe().expect("subscribe");
    shutdown();
    let _ = lifecycle.step(.Initialise);
    println(updates.recv().expect("transition").expect("open feed").state.state_name());
    lifecycle.close();
    assert(updates.recv().expect("closed feed").is_none());
}
"#,
        stdout: "Initialising\n",
        ..QUIET
    });
}

#[test]
fn a_background_sleeper_ends_at_once() {
    check(&Case {
        intent: "a #[background] actor sleeping in a handler is terminated when main returns: \
                 its resource closes and its stop hook does not run",
        source: include_str!(
            "../../tests/core-acceptance/cases/program-end-background-sleeper.hew"
        ),
        stdout: "report written\nlease closed at once\n",
        ..QUIET
    });
}

#[test]
fn background_actors_end_quietly_before_the_stop_order() {
    check(&Case {
        intent: "supervised and busy #[background] actors never hold the program and end \
                 without their hooks before the foreground actors stop",
        source: include_str!(
            "../../tests/core-acceptance/cases/program-end-background-actors-end-quietly.hew"
        ),
        stdout: "worked 499500\nworker stop\nstore stop\n",
        ..QUIET
    });
}

#[test]
fn a_background_childs_backoff_does_not_hold_the_program() {
    check(&Case {
        intent: "a crashed #[background] child's hour-long backoff is not work; the crash \
                 is never recovered and fails the run",
        source: include_str!(
            "../../tests/core-acceptance/cases/program-end-background-backoff-is-not-work.hew"
        ),
        stdout: "main done\nstore stop\n",
        exit: 1,
        ..QUIET
    });
}

#[test]
fn background_pool_members_and_hook_spawns_end_quietly() {
    check(&Case {
        intent: "#[background] pool members never hold the program, and a background actor \
                 a stop hook starts is terminated too",
        source: include_str!(
            "../../tests/core-acceptance/cases/program-end-background-pool-and-hook-spawn.hew"
        ),
        stdout: "main done\ncloser stop\n",
        ..QUIET
    });
}

#[test]
fn stop_runs_clients_before_the_services_they_call() {
    check(&Case {
        intent: "unsupervised clients stop first and their hooks call supervised services",
        source: include_str!(
            "../../tests/core-acceptance/cases/program-end-stop-order-clients-first.hew"
        ),
        stdout: "client stop: call succeeded\napi stop\nstore stop\njournal stop at 2 entries\n",
        ..QUIET
    });
}

#[test]
fn a_supervisor_stop_goes_on_beside_other_work() {
    check(&Case {
        intent: "each child stops as soon as the one before it has, while a chain keeps work ready",
        engines: SERIAL,
        source: include_str!(
            "../../tests/core-acceptance/cases/supervisor-stop-goes-on-beside-other-work.hew"
        ),
        stdout: "main done\nsecond stop\nfirst stop\nchain done\n",
        ..QUIET
    });
}

#[test]
fn stop_none_beside_a_function_sets_no_limit() {
    check(&Case {
        intent: "`stop: none` beside a function named `none` sets no limit; `none()` bounds",
        source: include_str!(
            "../../tests/core-acceptance/cases/supervisor-stop-none-beside-a-function.hew"
        ),
        stdout: "open flushed\nmain done\n",
        ..QUIET
    });
}

#[test]
fn a_nested_give_up_after_a_graceful_stop_succeeds() {
    check(&Case {
        intent: "a budget a graceful stop spent gives up without a fault, nested or not",
        source: include_str!(
            "../../tests/core-acceptance/cases/supervisor-nested-graceful-give-up-succeeds.hew"
        ),
        stdout: "root gave up\n",
        ..QUIET
    });
}

#[test]
fn stop_none_is_a_bound_where_it_names_a_parameter() {
    check(&Case {
        intent: "`stop: none` naming a parameter bounds the hook; with no such value it does not",
        source: include_str!(
            "../../tests/core-acceptance/cases/program-end-stop-none-names-a-parameter.hew"
        ),
        stdout: "main done\nopen flushed\n",
        ..QUIET
    });
}

#[test]
fn a_supervised_stall_still_runs_its_stop_hook() {
    check(&Case {
        intent:
            "a supervised child stuck in a turn is reported, cancelled and stopped with its hook",
        source: include_str!(
            "../../tests/core-acceptance/cases/program-end-supervised-stall-runs-hooks.hew"
        ),
        stdout: "main done\nconsumer stop\n",
        report: "hew: program cannot finish: 1 actor waits on work that cannot arrive\n\
                 hew:   Consumer#1 handler drain: waiting on a stream\n",
        exit: 1,
        ..QUIET
    });
}

/// The unsupervised actors stop together, so only the relay's hook prints: on
/// worker threads the others' hooks run in either order.
#[test]
fn close_refuses_a_root_call_parked_on_a_full_mailbox() {
    check(&Case {
        intent: "Close refuses main's parked call at once while the relay's parked calls deliver",
        source: r#"
actor Slow {
    mailbox 1;
    receive fn work() {
        sleep(1s);
    }
}

actor Relay {
    let slow: Slow;
    var delivered: i64 = 0;
    receive fn forward() {
        for _ in 0..3 {
            if mailbox(slow, on_full: .Wait).work().is_ok() {
                delivered += 1;
            }
        }
    }
    #[on(stop)]
    fn finish() { println(f"relay delivered {delivered}"); }
}

actor Stopper {
    receive fn stop_soon() {
        sleep(10ms);
        shutdown();
    }
}

fn main() {
    let started = instant.now();
    let direct = spawn Slow;
    let relayed = spawn Slow;
    let relay = spawn Relay { slow: relayed };
    let stopper = spawn Stopper;
    let _ = mailbox(relay).forward();
    let _ = mailbox(stopper).stop_soon();
    var sent = 0;
    var refused = 0;
    for _ in 0..5 {
        match mailbox(direct, on_full: .Wait).work() {
            .Ok(_) => { sent += 1; }
            .Err(_) => { refused += 1; }
        }
    }
    let before_a_slot = instant.now().duration_since(started).millis() < 500;
    println(f"main sent {sent}, refused {refused}, before a slot freed: {before_a_slot}");
}
"#,
        stdout: "main sent 2, refused 3, before a slot freed: true\nrelay delivered 3\n",
        ..QUIET
    });
}

/// A stop that nothing can finish while `main` waits for it stalls the
/// program: it is reported and `main` is cancelled, and the stuck turn is
/// cancelled so the child's hook still runs.
#[test]
fn a_stuck_stop_while_main_waits_is_a_stall() {
    check(&Case {
        intent: "stopping a supervisor whose child waits on nothing stalls the program and runs the hook",
        source: include_str!(
            "../../tests/core-acceptance/cases/program-end-stuck-stop-while-main-waits.hew"
        ),
        stdout: "consumer stop\n",
        report: "hew: program cannot finish: 1 actor waits on work that cannot arrive\n\
                 hew:   main: suspended\n\
                 hew:   Consumer#1 handler drain: waiting on a stream\n",
        exit: 1,
        ..QUIET
    });
}

/// A stall that holds a turn in each later phase of the stop order: every phase
/// settles on its own actors, so the turn of each phase is cancelled when its
/// phase comes and both hooks run.
#[test]
fn a_stall_is_cancelled_by_the_phase_that_owns_it() {
    check(&Case {
        intent: "an unsupervised and a supervised stuck turn beside a background actor both run their hooks",
        source: include_str!(
            "../../tests/core-acceptance/cases/program-end-stall-reaches-every-phase.hew"
        ),
        stdout: "main done\nunsupervised stop\nsupervised stop\n",
        report: "hew: program cannot finish: 2 actors wait on work that cannot arrive\n\
                 hew:   Consumer#2 handler drain: waiting on a stream\n\
                 hew:   Consumer#3 handler drain: waiting on a stream\n",
        exit: 1,
        ..QUIET
    });
}

/// A stuck stop under way finishes, hooks included, before `#[background]`
/// actors end, so its recovered hook can still call one.
#[test]
fn a_stuck_stop_finishes_before_background_actors_end() {
    check(&Case {
        intent: "the recovered hook of a stop main waits for reaches a background actor",
        source: include_str!(
            "../../tests/core-acceptance/cases/program-end-stuck-stop-hook-calls-background.hew"
        ),
        stdout: "consumer stop saw 7\n",
        report: "hew: program cannot finish: 1 actor waits on work that cannot arrive\n\
                 hew:   main: suspended\n\
                 hew:   Consumer#2 handler drain: waiting on a stream\n",
        exit: 1,
        ..QUIET
    });
}

/// The same stall under a nested supervisor, and for a pool member: the stuck
/// turn is found through the teardown of each.
#[test]
fn a_stuck_stop_below_a_nested_supervisor_or_in_a_pool_is_a_stall() {
    check(&Case {
        intent: "a stuck child of a nested supervisor stalls the program and runs the hook",
        source: include_str!(
            "../../tests/core-acceptance/cases/program-end-stuck-stop-in-nested-supervisor.hew"
        ),
        stdout: "consumer stop\n",
        report: "hew: program cannot finish: 1 actor waits on work that cannot arrive\n\
                 hew:   main: suspended\n\
                 hew:   Consumer#1 handler drain: waiting on a stream\n",
        exit: 1,
        ..QUIET
    });
    check(&Case {
        intent: "a stuck pool member stalls the program and every member's hook runs",
        source: include_str!(
            "../../tests/core-acceptance/cases/program-end-stuck-stop-of-pool-member.hew"
        ),
        stdout: "consumer stop\nconsumer stop\n",
        report: "hew: program cannot finish: 1 actor waits on work that cannot arrive\n\
                 hew:   main: suspended\n\
                 hew:   Consumer#2 handler drain: waiting on a stream\n",
        exit: 1,
        ..QUIET
    });
}

/// A supervisor stop that `main` starts and does not wait for finishes before
/// the program ends, with every hook in reverse start order.
#[test]
fn a_stop_under_way_finishes_before_the_program_ends() {
    check(&Case {
        intent: "a supervisor stop main does not wait for runs every child's hook in order",
        source: include_str!(
            "../../tests/core-acceptance/cases/program-end-stop-under-way-finishes.hew"
        ),
        stdout: "main done\nthird stop\nsecond stop\nfirst stop\n",
        ..QUIET
    });
}

/// The stop order waits for a supervisor stop under way, so the hooks of that
/// stop still reach unsupervised, supervised and `#[background]` actors.
#[test]
fn a_stop_under_way_finishes_before_the_stop_order_begins() {
    check(&Case {
        intent: "a stop under way calls actors the stop order would stop next",
        source: include_str!(
            "../../tests/core-acceptance/cases/program-end-stop-under-way-finishes-first.hew"
        ),
        stdout: "main done\njournal 2\nstore 10\ncache 101\njournal stop\nstore stop\n",
        ..QUIET
    });
}

/// A stuck stop under way recovers its own stall before the stop order goes on.
#[test]
fn a_stuck_stop_under_way_runs_its_hook_before_the_stop_order() {
    check(&Case {
        intent: "a stuck stop main does not wait for still runs the child's hook first",
        source: include_str!(
            "../../tests/core-acceptance/cases/program-end-stuck-stop-under-way.hew"
        ),
        stdout: "main done\nconsumer stop\nother stop\n",
        report: "hew: program cannot finish: 1 actor waits on work that cannot arrive\n\
                 hew:   Consumer#2 handler drain: waiting on a stream\n",
        exit: 1,
        ..QUIET
    });
}

/// A stall in a stop that a stop hook started belongs to that stop.
#[test]
fn a_stop_order_leaves_a_hook_started_stall_to_its_stop() {
    check(&Case {
        intent: "the stop order waits while a stop a hook started recovers its stall",
        source: include_str!(
            "../../tests/core-acceptance/cases/program-end-hook-stop-with-stuck-hook.hew"
        ),
        stdout: "main done\nowner stop\nconsumer stopping\n",
        report: "hew: program cannot finish: 1 actor waits on work that cannot arrive\n\
                 hew:   Consumer#1: waiting on a stream\n",
        exit: 1,
        ..QUIET
    });
}

/// A cut names each cancelled turn's handler and what the turn itself parked
/// on, on every engine: not the sleep of the callee it waits for, the deadline
/// timer of its call, or the sleep of the task it joins.
#[test]
fn a_cut_names_what_each_turn_waits_on() {
    check(&Case {
        intent: "a deadline cut names each turn's handler and wait on every engine",
        source: include_str!("../../tests/core-acceptance/cases/program-end-cut-names-waits.hew"),
        stdout: "",
        report: "hew: shutdown deadline (1s) reached; cancelled 6 actors\n\
                 hew:   Callee#1 handler slow: sleeping, wakes in 59m\n\
                 hew:   Caller#2 handler call: waiting for a reply\n\
                 hew:   Joiner#3 handler join: waiting for a task\n\
                 hew:   Reader#4 handler read: waiting on a stream\n\
                 hew:   Callee#6 handler slow: sleeping, wakes in 59m\n\
                 hew:   Picker#7 handler pick: suspended\n",
        exit: 1,
        ..QUIET
    });
}

/// `main` waits on a pipe that nothing can feed: worker threads find the stall
/// when the last of them parks, as the driver does, and the actor's hook runs.
#[test]
fn main_waiting_on_a_pipe_nothing_feeds_is_a_stall() {
    check(&Case {
        intent: "main parked on a pipe an idle actor holds stalls the program on every engine",
        source: include_str!(
            "../../tests/core-acceptance/cases/program-end-main-stalls-on-a-pipe.hew"
        ),
        stdout: "producer stopped\n",
        report: "hew: program cannot finish: main waits on work that cannot arrive\n\
                 hew:   main: suspended\n",
        exit: 1,
        ..QUIET
    });
}

/// A sleeping handler that will feed `main`'s pipe can still wake it, so the
/// workers that park meanwhile find no stall.
#[test]
fn main_waiting_on_a_late_feed_is_not_a_stall() {
    check(&Case {
        intent: "main parked on a pipe a sleeping handler feeds ends normally",
        source: include_str!(
            "../../tests/core-acceptance/cases/program-end-main-waits-on-a-late-feed.hew"
        ),
        stdout: "got 7\n",
        ..QUIET
    });
}

/// While `main` runs it can still wake a stopping child, so the stop waits.
#[test]
fn a_stop_waits_while_main_can_still_wake_the_child() {
    check(&Case {
        intent: "a stop whose child main later feeds finishes the turn and its hook",
        source: r#"
import std.stream;

actor Feeder {
    var sink: Option<Sink<i64>> = .None;

    receive fn hold(tx: Sink<i64>) {
        sink = .Some(tx);
    }

    receive fn feed() {
        if let .Some(tx) = sink {
            tx.send(7).expect("send");
        }
    }
}

actor Consumer {
    receive fn drain(feeder: Feeder) {
        let (tx, rx): (Sink<i64>, Stream<i64>) = stream.pipe(1).expect("pipe");
        feeder.hold(tx).expect("hold");
        if let .Some(value) = rx.recv() {
            println(f"got {value}");
        }
    }

    #[on(stop)]
    fn finish() {
        println("consumer stop");
    }
}

supervisor Pipeline {
    child consumer: Consumer;
}

fn main() {
    let feeder = spawn Feeder;
    let pipeline = spawn Pipeline;
    let _ = mailbox(pipeline.consumer).drain(feeder);
    sleep(10ms);
    stop(pipeline);
    var n = 0;
    for i in 0..30000000 {
        n += i % 7;
    }
    feeder.feed().expect("feed");
    stopped(pipeline);
    assert(n > 0);
    println("main after stop");
}
"#,
        stdout: "got 7\nconsumer stop\nmain after stop\n",
        ..QUIET
    });
}

/// The stop order closes every unsupervised actor before any of their hooks
/// runs, so whichever hook runs first, no session reaches the logger.
#[test]
fn unsupervised_actors_close_together_before_their_hooks_run() {
    check(&Case {
        intent: "each unsupervised session hook's call to the unsupervised logger is refused",
        source: include_str!(
            "../../tests/core-acceptance/cases/program-end-unsupervised-close-together.hew"
        ),
        stdout: "main done\nsession log refused\nsession log refused\nsession log refused\n\
                 session log refused\n",
        ..QUIET
    });
}

/// A stall cancels the stuck turns and keeps their actors, so a hook that asks
/// a stuck actor is answered, before or after its own stop, in any tree.
#[test]
fn a_stall_cancels_stuck_turns_before_it_stops_anything() {
    check(&Case {
        intent: "an unsupervised hook's call to a stuck supervised child is answered; its queue is dropped",
        source: include_str!(
            "../../tests/core-acceptance/cases/program-end-stall-cancels-turns-before-stopping.hew"
        ),
        stdout: "main done\nreporter stop begins\nreporter saw 3\nconsumer stop\n",
        report: "hew: program cannot finish: 1 actor waits on work that cannot arrive\n\
                 hew:   Consumer#1 handler drain: waiting on a stream, 1 queued\n",
        exit: 1,
        ..QUIET
    });
    check(&Case {
        intent: "a later supervisor's hook call to an earlier supervisor's stuck child is answered",
        source: r#"
import std.stream;

actor Consumer {
    var input: Stream<i64>;
    var out: Sink<i64>;

    init() {
        let (tx, rx): (Sink<i64>, Stream<i64>) = stream.pipe(1).expect("pipe");
        self.input = rx;
        self.out = tx;
    }

    receive fn drain() {
        if let .Some(value) = input.recv() {
            println(f"got {value}");
        }
    }

    receive fn count() -> i64 { 3 }

    #[on(stop)]
    fn finish() { println("consumer stop"); }
}

actor Reporter {
    let target: Consumer;

    #[on(stop)]
    fn finish() {
        match target.count() {
            .Ok(value) => println(f"reporter saw {value}"),
            .Err(_) => println("reporter refused"),
        }
    }
}

supervisor Pipeline {
    child consumer: Consumer;
}

supervisor Clients(target: Consumer) {
    child reporter: Reporter { target: target };
}

fn main() {
    let pipeline = spawn Pipeline;
    let clients = spawn Clients { target: pipeline.consumer };
    let _ = mailbox(pipeline.consumer).drain();
    println("main done");
}
"#,
        stdout: "main done\nreporter saw 3\nconsumer stop\n",
        report: "hew: program cannot finish: 1 actor waits on work that cannot arrive\n\
                 hew:   Consumer#1 handler drain: waiting on a stream\n",
        exit: 1,
        ..QUIET
    });
}

/// An actor whose resource close never returns cannot end: the stall is
/// reported once, the actor is left behind and everything else still stops.
#[test]
fn an_actor_whose_close_never_returns_is_left_behind() {
    check(&Case {
        intent: "a stuck unsupervised close leaves its actor behind; the rest stop",
        source: include_str!(
            "../../tests/core-acceptance/cases/program-end-close-never-returns-unsupervised.hew"
        ),
        stdout: "main done\nloose stop\nsupervised stop\n",
        report: "hew: program cannot finish: 1 actor waits on work that cannot arrive\n\
                 hew:   Holder#3: waiting on a stream\n",
        exit: 1,
        ..QUIET
    });
    check(&Case {
        intent: "a stuck supervised close leaves its child behind; its siblings and trees stop",
        source: include_str!(
            "../../tests/core-acceptance/cases/program-end-close-never-returns-supervised.hew"
        ),
        stdout: "main done\nloose stop\nc stop\nholder stop\nlease close begins\na stop\n\
                 first stop\n",
        report: "hew: program cannot finish: 1 actor waits on work that cannot arrive\n\
                 hew:   Holder#5: waiting on a stream\n",
        exit: 1,
        ..QUIET
    });
    check(&Case {
        intent: "stuck closes in a nested tree and a pool are left behind; the outer tree stops",
        source: include_str!(
            "../../tests/core-acceptance/cases/program-end-close-never-returns-nested.hew"
        ),
        stdout: "main done\nouter last stop\ninner last stop\nholder stop\nlease close begins\n\
                 inner first stop\nlease close begins\nlease close begins\nouter first stop\n",
        report: "hew: program cannot finish: 1 actor waits on work that cannot arrive\n\
                 hew:   Holder#6: waiting on a stream\n",
        exit: 1,
        ..QUIET
    });
    check(&Case {
        intent: "a tree a role stop left behind is passed over by its parent's stop",
        source: include_str!(
            "../../tests/core-acceptance/cases/program-end-close-never-returns-role-stop.hew"
        ),
        stdout: "inner last stop\nholder stop\nlease close begins\ninner first stop\n\
                 outer last stop\nlease close begins\nlease close begins\nouter first stop\n",
        report: "hew: program cannot finish: 1 actor waits on work that cannot arrive\n\
                 hew:   main: suspended\n\
                 hew:   Holder#6: waiting on a stream\n",
        exit: 1,
        ..QUIET
    });
    check(&Case {
        intent: "a stuck close in a stop main waits for cancels main and leaves the child behind",
        source: include_str!(
            "../../tests/core-acceptance/cases/program-end-close-never-returns-while-main-waits.hew"
        ),
        stdout: "c stop\nholder stop\nlease close begins\na stop\nloose stop\nfirst stop\n",
        report: "hew: program cannot finish: 1 actor waits on work that cannot arrive\n\
                 hew:   main: suspended\n\
                 hew:   Holder#4: waiting on a stream\n",
        exit: 1,
        ..QUIET
    });
}

/// Two stops under way at once: the nested tree's own stop recovers the stall
/// in it, and its parent's stop waits for that tree before it goes on.
#[test]
fn a_parent_stop_waits_for_a_nested_stop_to_recover_its_stall() {
    check(&Case {
        intent: "a parent stop waits while the nested tree's own stop recovers its stall",
        source: include_str!(
            "../../tests/core-acceptance/cases/program-end-stall-in-a-stop-another-stop-waits-on.hew"
        ),
        stdout: "inner last stop\nholder stop begins\ninner first stop\nlease close begins\n\
                 lease close begins\nouter first stop\n",
        report: "hew: program cannot finish: 1 actor waits on work that cannot arrive\n\
                 hew:   main: suspended\n\
                 hew:   Holder#6: waiting on a stream\n",
        exit: 1,
        ..QUIET
    });
}

/// A `#[background]` actor that is always ready never holds the clock.
#[test]
fn a_background_actor_with_constant_work_never_holds_the_clock() {
    check(&Case {
        intent:
            "sleeps, replies, a timer and a hook's call all arrive beside a busy background actor",
        source: include_str!(
            "../../tests/core-acceptance/cases/program-end-background-spinner-yields-the-clock.hew"
        ),
        stdout: "main woke\nledger answered 41\ntimer fired\nflusher stop saw 41\nmain done\n",
        ..QUIET
    });
}

/// An ask queued behind the message that crashes its actor is refused.
#[test]
fn an_ask_queued_behind_a_crash_is_refused() {
    check(&Case {
        intent: "main's ask queued behind a crashing message is answered as refused",
        source: include_str!(
            "../../tests/core-acceptance/cases/actor-ask-queued-behind-crash-refused.hew"
        ),
        stdout: "x-first\nshow refused\ndone\n",
        exit: 1,
        ..QUIET
    });
}
