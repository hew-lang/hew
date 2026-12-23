//! A fixed state that shows every kind of row, for `--demo` and the tests.

use hew_observe_protocol::{
    ActorOrigin, DurationBucket, Durations, MailboxStats, MessageEdge, SupervisorDetails,
    TraceSubject,
};

use crate::engine::client::{
    ActorActivity, ActorIdentity, ActorInfo, ClusterMember, CrashEntry, Metrics, SupervisorRow,
    TraceBatch, TraceContinuity, TraceEvent, TracePage,
};
use crate::engine::map::{MapHistory, SystemMap};
use crate::engine::session::{Session, Snapshot};
use crate::engine::system::System;
use crate::engine::trace::TraceLog;

const PRODUCER: &str = "0000000000000000000000000000000a";
const SECOND: u64 = 1_000_000_000;

fn identity(serial: u64, name: &str) -> ActorIdentity {
    ActorIdentity {
        actor_id: serial,
        spawn_serial: Some(serial),
        actor_type: Some(name.to_owned()),
    }
}

fn actor(serial: u64, name: &str, msgs: u64, mean_ns: u64, queued: i64) -> ActorInfo {
    ActorInfo {
        id: serial,
        pid: serial,
        actor_type: name.to_owned(),
        state: "idle".to_owned(),
        msgs,
        time_ns: msgs * mean_ns,
        mbox_depth: queued,
        mbox_hwm: queued.max(1),
        origin: Some(ActorOrigin {
            producer_instance_id: PRODUCER.to_owned(),
            identity: identity(serial, name),
        }),
        mailbox: Some(MailboxStats {
            capacity: 1_024,
            policy: "block".to_owned(),
            ..MailboxStats::default()
        }),
        activity: None,
    }
}

fn running(mut info: ActorInfo, handler: &str, elapsed_ns: u64) -> ActorInfo {
    "running".clone_into(&mut info.state);
    info.activity = Some(ActorActivity {
        kind: "running".to_owned(),
        handler: Some(format!("{}.{handler}", info.actor_type)),
        elapsed_ns: Some(elapsed_ns),
        ..ActorActivity::default()
    });
    info
}

fn waiting(info: ActorInfo, handler: &str, elapsed_ns: u64, on: ActorIdentity) -> ActorInfo {
    let mut info = running(info, handler, elapsed_ns);
    "suspended".clone_into(&mut info.state);
    if let Some(activity) = &mut info.activity {
        "waiting".clone_into(&mut activity.kind);
        activity.wait = Some("reply".to_owned());
        activity.waiting_for = vec![on];
    }
    info
}

fn sleeping(info: ActorInfo, handler: &str, elapsed_ns: u64, left_ns: u64) -> ActorInfo {
    let mut info = running(info, handler, elapsed_ns);
    "suspended".clone_into(&mut info.state);
    if let Some(activity) = &mut info.activity {
        "waiting".clone_into(&mut activity.kind);
        activity.wait = Some("sleep".to_owned());
        activity.wakes_in_ns = Some(left_ns);
    }
    info
}

fn actors(tick: u64) -> Vec<ActorInfo> {
    let payments = || identity(12, "Payments");
    vec![
        waiting(
            actor(1, "Orders", 1_270 + tick * 15, 58_000, 2),
            "place",
            6 * SECOND + tick * SECOND,
            payments(),
        ),
        running(
            actor(12, "Payments", 640 + tick * 15, 6_500, 0),
            "charge",
            6 * SECOND + tick * SECOND,
        ),
        actor(2, "Inventory", 1_268 + tick * 15, 15_000, 0),
        running(
            actor(
                3,
                "Mailer",
                762 + tick * 10,
                95_000_000,
                481 + tick.cast_signed() * 5,
            ),
            "send",
            62_000_000,
        ),
        sleeping(
            actor(5, "Report", 1, 900_000, 0),
            "nightly",
            80 * SECOND,
            3_520 * SECOND,
        ),
        waiting(
            actor(7, "Web", 1_265, 71_000, 9),
            "checkout",
            6 * SECOND,
            identity(1, "Orders"),
        ),
        waiting(
            actor(10, "Ledger", 88, 40_000, 0),
            "post",
            21 * SECOND,
            identity(11, "Audit"),
        ),
        waiting(
            actor(11, "Audit", 87, 52_000, 1),
            "check",
            21 * SECOND,
            identity(10, "Ledger"),
        ),
    ]
}

fn supervisors() -> Vec<SupervisorRow> {
    let owner = || Some(identity(4, "Shop"));
    let row = |depth, actor: ActorIdentity, role: Option<&str>, restarts| SupervisorRow {
        depth,
        label: String::new(),
        state: "Idle".to_owned(),
        details: Some(SupervisorDetails {
            producer_instance_id: PRODUCER.to_owned(),
            kind: role.map_or("supervisor", |_| "actor").to_owned(),
            actor: Some(actor),
            owner: role.and_then(|_| owner()),
            role: role.map(str::to_owned),
            strategy: "one_for_one".to_owned(),
            restarts,
            pool_members: None,
        }),
    };
    vec![
        row(0, identity(4, "Shop"), None, None),
        row(1, identity(1, "Orders"), Some("orders"), Some(0)),
        row(1, identity(12, "Payments"), Some("payments"), Some(2)),
        row(1, identity(2, "Inventory"), Some("inventory"), Some(0)),
        row(1, identity(3, "Mailer"), Some("mailer"), Some(0)),
    ]
}

fn crashes() -> Vec<CrashEntry> {
    let crash = |serial, name: &str, time_s, supervisor: Option<&str>, message: &str| CrashEntry {
        time_s,
        actor_id: serial,
        spawn_serial: Some(serial),
        actor_type: Some(name.to_owned()),
        trap_kind: "UserPanic".to_owned(),
        handler: Some(format!(
            "{name}.{}",
            supervisor.map_or("load", |_| "charge")
        )),
        supervisor: supervisor.map(str::to_owned),
        message: Some(message.to_owned()),
        file: Some("./shop.hew".to_owned()),
        line: Some(supervisor.map_or(48, |_| 10)),
        col: Some(39),
        ..CrashEntry::default()
    };
    vec![
        crash(
            6,
            "Payments",
            12.6,
            Some("Shop#4/payments"),
            "card declined twice for order 105",
        ),
        crash(9, "Import", 31.0, None, "stock.csv: no such file"),
        crash(
            8,
            "Payments",
            77.2,
            Some("Shop#4/payments"),
            "card declined twice for order 210",
        ),
    ]
}

fn events() -> Vec<TraceEvent> {
    let sends = [
        (7, "Web", 1, "Orders", "place"),
        (1, "Orders", 2, "Inventory", "reserve"),
        (1, "Orders", 12, "Payments", "charge"),
        (1, "Orders", 3, "Mailer", "send"),
    ];
    let mut events = Vec::new();
    for (from, sender, to, receiver, handler) in sends.into_iter().cycle().take(64) {
        events.push(TraceEvent {
            source_attribution: "local_actor".to_owned(),
            source_actor: Some(identity(from, sender)),
            destination_attribution: "local_actor".to_owned(),
            destination_actor: Some(identity(to, receiver)),
            event_type: "send".to_owned(),
            handler_name: Some(format!("{receiver}.{handler}")),
            ..TraceEvent::default()
        });
    }
    for (at, event_type) in [(20, "crash"), (21, "supervisor_restart"), (22, "spawn")] {
        let serial = if at == 22 { 12 } else { 8 };
        events.insert(
            at,
            TraceEvent {
                source_attribution: "not_applicable".to_owned(),
                destination_attribution: "not_applicable".to_owned(),
                subject: Some(TraceSubject {
                    kind: "actor".to_owned(),
                    id: serial,
                    actor: Some(identity(serial, "Payments")),
                }),
                event_type: event_type.to_owned(),
                ..TraceEvent::default()
            },
        );
    }
    for (sequence, event) in (1..).zip(&mut events) {
        event.sequence = sequence;
        event.span_id = sequence;
        event.trace_id = format!("{:032x}", sequence / 4);
        event.timestamp_ns = sequence * 16_700_000;
    }
    events
}

/// Mostly near `usual_ns`, with one in twenty eight times as long.
fn durations(messages: u64, usual_ns: u64) -> Durations {
    let bucket = |up_to_ns, count| DurationBucket { up_to_ns, count };
    let slow = messages / 20;
    Durations {
        total_ns: (messages - slow) * usual_ns + slow * usual_ns * 8,
        max_ns: usual_ns * 8,
        buckets: vec![
            bucket(usual_ns / 2, messages / 4),
            bucket(usual_ns, messages - messages / 4 - slow),
            bucket(usual_ns * 8, slow),
        ],
    }
}

fn edges(tick: u64) -> Vec<MessageEdge> {
    let paths = [
        (None, "Web", "checkout", 1_265, 15, 9_000, 1_100_000),
        (Some("Web"), "Orders", "place", 1_270, 15, 14_000, 900_000),
        (
            Some("Orders"),
            "Inventory",
            "reserve",
            1_268,
            15,
            3_000,
            15_000,
        ),
        (Some("Orders"), "Payments", "charge", 640, 15, 4_000, 6_500),
        (
            Some("Orders"),
            "Mailer",
            "send",
            762,
            10,
            4_800_000_000,
            95_000_000,
        ),
        (Some("Ledger"), "Audit", "check", 87, 0, 2_000, 52_000),
        (Some("Audit"), "Ledger", "post", 88, 0, 2_000, 40_000),
    ];
    paths
        .into_iter()
        .map(|(from, to, handler, base, each, queued_ns, handling_ns)| {
            let handled = base + tick * each;
            let crashed = if to == "Payments" { 2 } else { 0 };
            MessageEdge {
                from_kind: from.map_or("task", |_| "actor").to_owned(),
                from_type: from.map(str::to_owned),
                to_type: to.to_owned(),
                handler: Some(format!("{to}.{handler}")),
                msg_type: 1,
                started: handled + crashed + u64::from(to != "Inventory"),
                handled,
                failed: crashed,
                queued: durations(handled, queued_ns),
                handling: durations(handled, handling_ns),
            }
        })
        .collect()
}

fn map() -> SystemMap {
    let mut history = MapHistory::default();
    (0..6).fold(SystemMap::default(), |_, tick| {
        history.read(std::time::Duration::from_secs(tick), &edges(tick))
    })
}

pub fn session() -> Session {
    let mut system = System::default();
    for tick in 0..6 {
        system = System::read(actors(tick), &supervisors(), &crashes(), &system, 1.0);
    }
    let mut trace = TraceLog::default();
    trace.ingest(vec![(
        "demo".to_owned(),
        TracePage {
            continuity: TraceContinuity::Initial,
            batch: TraceBatch {
                producer_instance_id: PRODUCER.to_owned(),
                stream_id: PRODUCER.to_owned(),
                events: events(),
                ..TraceBatch::default()
            },
        },
    )]);
    let member = |route_slot, state: &str, last_seen_ms| ClusterMember {
        route_slot,
        state: state.to_owned(),
        incarnation: 1,
        addr: format!("10.0.0.{route_slot}:7000"),
        last_seen_ms,
    };
    Session::fixed(
        "demo",
        Snapshot {
            metrics: Metrics {
                timestamp_secs: 85,
                bytes_live: 8_093_642,
                ..Metrics::default()
            },
            uptime_ns: 85 * SECOND,
            system,
            map: map(),
            trace,
            members: vec![member(2, "alive", 210), member(3, "suspect", 4_900)],
            message_rate: Some(64.0),
            ..Snapshot::default()
        },
    )
}
