//! `HEW_OBSERVE_RECORD` leaves the state a program ended in: its actors as they
//! were before the end stopped or cancelled them, and every crash.

use crate::support;

use std::process::Command;

use hew_observe_protocol::{decode_envelope, ActorInfo, MessageEdge, Recording};
use support::{describe_output, hew_command, require_codegen, tempdir};

/// Build `source`, run it to its end and read its recording.
fn record(source: &str) -> (Option<i32>, Recording) {
    record_with(source, &[])
}

fn record_with(source: &str, env: &[(&str, &str)]) -> (Option<i32>, Recording) {
    require_codegen();
    let dir = tempdir();
    let input = dir.path().join("recorded.hew");
    std::fs::write(&input, source).unwrap();
    let binary = hew_testutil::compiled_binary_path(dir.path(), "recorded");
    let built = hew_command()
        .args(["build", crate::support::LINK])
        .arg(&input)
        .arg("-o")
        .arg(&binary)
        .output()
        .expect("invoke hew build");
    assert!(built.status.success(), "{}", describe_output(&built));
    let recording = dir.path().join("recording.json");
    let ended = Command::new(&binary)
        .env("HEW_OBSERVE_RECORD", &recording)
        .env_remove("HEW_PPROF")
        .env_remove("HEW_OBSERVE")
        .envs(env.iter().copied())
        .current_dir(dir.path())
        .output()
        .expect("run the program");
    let bytes = std::fs::read(&recording)
        .unwrap_or_else(|error| panic!("no recording: {error}\n{}", describe_output(&ended)));
    let recording = decode_envelope(&bytes).expect("a v1 recording");
    (ended.status.code(), recording)
}

fn actor<'a>(recording: &'a Recording, name: &str) -> &'a ActorInfo {
    recording
        .actors
        .iter()
        .find(|actor| actor.actor_type == name)
        .unwrap_or_else(|| panic!("no {name} in {:?}", recording.actors))
}

#[test]
fn a_finished_program_leaves_its_actors_crashes_and_messages() {
    let (code, recording) = record(
        r"
actor Counter {
    receive fn add(n: i64) -> i64 { n + 1 }
}

actor Parser {
    receive fn parse(items: Vec<i64>, at: i64) -> i64 { items[at] }
}

fn main() {
    let counter = spawn Counter;
    let _ = counter.add(1);
    let parser = spawn Parser;
    let _ = parser.parse([1, 2, 3], 3);
}
",
    );
    assert_eq!(code, Some(1));
    assert_eq!(actor(&recording, "Counter").msgs, 1);
    let [crash] = recording.crashes.as_slice() else {
        panic!("one crash in {:?}", recording.crashes);
    };
    assert_eq!(crash.trap_kind, "IndexOutOfBounds");
    assert_eq!(crash.line, Some(7));
    let handlers: Vec<&str> = recording
        .traces
        .iter()
        .flat_map(|batch| &batch.events)
        .filter(|event| event.event_type == "send")
        .filter_map(|event| event.handler_name.as_deref())
        .collect();
    assert!(
        ["Counter.add", "Parser.parse"]
            .iter()
            .all(|sent| handlers.contains(sent)),
        "{handlers:?}"
    );
    assert!(recording.uptime_ns > 0);
}

#[test]
fn a_cut_program_leaves_the_waits_that_the_cut_cancelled() {
    let (code, recording) = record_with(
        r"
actor Db {
    receive fn query() -> i64 {
        sleep(1h);
        1
    }
}

actor Api {
    let db: Db;
    receive fn get() {
        let _ = db.query();
    }
}

fn main() {
    let api = spawn Api { db: spawn Db };
    let _ = mailbox(api).get();
    sleep(100ms);
    shutdown(within: 1ms);
}
",
        // The virtual clock passes the sleep only when both actors have parked.
        &[("HEW_DETERMINISTIC", "")],
    );
    assert_ne!(code, Some(0));
    let db = actor(&recording, "Db");
    let api = actor(&recording, "Api");
    let activity = |info: &ActorInfo| info.activity.clone().expect("a turn");
    assert_eq!(activity(db).wait.as_deref(), Some("sleep"));
    assert_eq!(activity(api).wait.as_deref(), Some("reply"));
    assert_eq!(activity(api).waiting_for[0].actor_id, db.id);
}

#[test]
fn messages_are_counted_by_sender_receiver_and_handler() {
    let (_, recording) = record(
        r#"
import std.stream;

actor Db {
    receive fn query(n: i64) -> i64 {
        if n == 3 { sleep(20ms); }
        n + 1
    }
    receive fn fail(items: Vec<i64>) -> i64 { items[9] }
}

actor Web {
    let db: Db;
    receive fn get(n: i64) -> i64 { db.query(n).expect("db") }
    receive fn stick(consume started: stream.Sink<i64>) {
        started.send(1).expect("started");
        sleep(1h);
    }
}

fn main() {
    let db = spawn Db;
    let web = spawn Web { db: db };
    for n in 0..5 { let _ = web.get(n); }
    let _ = db.fail([1]);
    let (started, stuck) = stream.pipe<i64>(1).expect("pipe");
    let _ = mailbox(web).stick(started);
    let _ = stuck.recv();
    shutdown(within: 1ms);
}
"#,
    );
    let edge = |from: Option<&str>, handler: &str| {
        recording
            .edges
            .iter()
            .find(|edge| {
                edge.from_type.as_deref() == from && edge.handler.as_deref() == Some(handler)
            })
            .unwrap_or_else(|| panic!("no {from:?} to {handler} in {:?}", recording.edges))
    };
    let counts = |edge: &MessageEdge| (edge.started, edge.handled, edge.failed);

    let query = edge(Some("Web"), "Db.query");
    assert_eq!(counts(query), (5, 5, 0));
    // The turn that slept counts once, from its start past its resume.
    assert!(query.handling.max_ns >= 20_000_000, "{query:?}");
    let timed: u64 = query
        .handling
        .buckets
        .iter()
        .map(|bucket| bucket.count)
        .sum();
    assert_eq!(timed, 5);

    let get = edge(None, "Web.get");
    assert_eq!((get.from_kind.as_str(), counts(get)), ("task", (5, 5, 0)));
    assert!(get.handling.max_ns >= query.handling.max_ns);
    assert_eq!(counts(edge(None, "Db.fail")), (1, 0, 1));
    assert_eq!(counts(edge(None, "Web.stick")), (1, 0, 0));
}

#[test]
fn a_forked_task_sends_for_its_actor_from_the_first_instant() {
    let (_, recording) = record_with(
        r#"
actor Db {
    receive fn query(n: i64) -> i64 { n + 1 }
}

actor Web {
    let db: Db;
    receive fn get(n: i64) -> i64 {
        scope {
            let t = fork { db.query(n).expect("db") };
            await t
        }
    }
}

fn main() {
    let web = spawn Web { db: spawn Db };
    for n in 0..3 { let _ = web.get(n); }
}
"#,
        &[("HEW_DETERMINISTIC", "seed=1")],
    );
    let edges: Vec<_> = recording
        .edges
        .iter()
        .map(|edge| {
            (
                edge.from_type.as_deref(),
                edge.handler.as_deref(),
                edge.started,
                edge.handled,
            )
        })
        .collect();
    assert!(
        edges.contains(&(Some("Web"), Some("Db.query"), 3, 3)),
        "{edges:?}"
    );
    assert!(edges.contains(&(None, Some("Web.get"), 3, 3)), "{edges:?}");
}

#[test]
fn a_supervisor_has_its_type_before_any_child_restarts() {
    let (code, recording) = record(
        r"
actor Counter {
    receive fn add(n: i64) -> i64 { n + 1 }
}

supervisor Shop {
    strategy: one_for_one;
    intensity: 3 within 60s;
    child counter: Counter;
}

fn main() {
    let shop = spawn Shop;
    let _ = shop.counter.add(1);
}
",
    );
    assert_eq!(code, Some(0));
    let supervisor = recording
        .supervisors
        .iter()
        .filter_map(|row| row.details.as_ref())
        .find(|details| details.kind == "supervisor")
        .expect("the supervisor's row");
    let identity = supervisor.actor.as_ref().expect("its own actor");
    assert_eq!(identity.actor_type.as_deref(), Some("Shop"));
    assert_eq!(actor(&recording, "Shop").id, identity.actor_id);
    let mut spawned: Vec<_> = recording
        .traces
        .iter()
        .flat_map(|batch| &batch.events)
        .filter(|event| event.event_type == "spawn")
        .map(|event| {
            event
                .subject
                .as_ref()?
                .actor
                .as_ref()?
                .actor_type
                .as_deref()
        })
        .collect();
    spawned.sort_unstable();
    assert_eq!(spawned, [Some("Counter"), Some("Shop")]);
}

/// Meets every supervisor decision, link, monitor and kind of end once.
const EVERY_END: &str = r#"
import std.link_monitor.{DownNotification, MonitorRef};
import std.restart;

actor Plain {
    receive fn ping() {}
    receive fn fail() { panic("plain"); }
}

actor Hooked {
    receive fn ping() {}
    receive fn fail() { panic("hooked"); }
    #[on(stop)]
    fn bye() {}
}

actor Linked {
    receive fn arm(peer: Plain) { link(peer).expect("linked"); }
}

actor Watcher {
    var downs: i64 = 0;
    var watching: Vec<MonitorRef> = [];
    receive fn arm(peer: Hooked) { watching.push(monitor(peer).expect("monitored")); }
    receive fn seen() -> i64 { downs }
    #[on(down)]
    fn down(_note: DownNotification) { downs = downs + 1; }
}

supervisor Inner {
    intensity: 0 within 60s;
    child plain: Plain;
}

supervisor Group {
    strategy: one_for_all;
    backoff: restart.exponential(initial: 10ms, maximum: 10ms);
    child first: Hooked;
    child second: Hooked;
}

supervisor Outer {
    child inner: Inner;
    child group: Group;
    child last: Inner restart: temporary;
}

fn main() {
    let outer = spawn Outer;
    let _ = outer.last.plain.fail();
    restarted(outer.last);
    let _ = outer.group.first.fail();
    restarted(outer.group.first);
    outer.group.second.ping().expect("the group is back");
    let _ = outer.inner.plain.fail();
    restarted(outer.inner);
    outer.inner.plain.ping().expect("the subtree is back");

    let linked = spawn Linked;
    let peer = spawn Plain;
    linked.arm(peer).expect("armed");
    let _ = peer.fail();
    stopped(linked);

    let watcher = spawn Watcher;
    let watched = spawn Hooked;
    watcher.arm(watched).expect("armed");
    stop(watched);
    stopped(watched);
    while watcher.seen().expect("the watcher runs") == 0 { sleep(1ms); }

    stop(watcher);
    stopped(watcher);
    stop(outer);
    stopped(outer);
}
"#;

/// Every event that supervisors, links, monitors and ending actors record. The
/// program meets each kind once, so an event that goes missing or is recorded
/// twice changes the list.
#[test]
fn every_end_and_supervisor_decision_is_traced() {
    let (code, recording) = record(EVERY_END);
    assert_eq!(code, Some(1), "two crashes had no supervisor");
    let mut traced: Vec<String> = recording
        .traces
        .iter()
        .flat_map(|batch| &batch.events)
        .filter(|event| {
            !matches!(
                event.event_type.as_str(),
                "send" | "begin" | "end" | "spawn"
            )
        })
        .map(|event| {
            let actor = event
                .subject
                .as_ref()
                .and_then(|subject| subject.actor.as_ref());
            let name = actor.and_then(|actor| actor.actor_type.as_deref());
            format!("{} {}", event.event_type, name.unwrap_or("?"))
        })
        .collect();
    traced.sort();
    let mut expected = vec![
        // The group restart, which stops the second child.
        "crash Hooked",
        "supervisor_backoff Group",
        "supervisor_restart Group",
        "stop Hooked",
        // The inner supervisor gives up, and the outer one replaces it.
        "crash Plain",
        "supervisor_max_restarts Inner",
        "supervisor_escalate Inner",
        "stop Inner",
        "supervisor_restart Outer",
        // One that the outer supervisor leaves down.
        "crash Plain",
        "supervisor_max_restarts Inner",
        "supervisor_escalate Inner",
        "stop Inner",
        // The link and the monitor.
        "link_created Linked",
        "crash Plain",
        "link_exit Linked",
        "crash Linked",
        "monitor_created Hooked",
        "stop Hooked",
        "monitor_down Watcher",
        "stop Watcher",
        // The stop of the whole tree.
        "stop Outer",
        "stop Inner",
        "stop Plain",
        "stop Group",
        "stop Hooked",
        "stop Hooked",
    ];
    expected.sort_unstable();
    assert_eq!(traced, expected);
}
