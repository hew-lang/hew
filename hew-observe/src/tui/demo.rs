//! The demo program, six seconds into being watched.

use std::time::Duration;

use crate::engine::client::{TraceContinuity, TracePage};
use crate::engine::demo::reading;
use crate::engine::map::MapHistory;
use crate::engine::session::{Session, Snapshot};
use crate::engine::system::System;
use crate::engine::trace::TraceLog;

pub fn session() -> Session {
    let mut history = MapHistory::default();
    let mut now = Snapshot::default();
    for tick in 0..6 {
        let reading = reading(tick);
        now.system = System::read(
            reading.actors,
            &reading.supervisors,
            &reading.crashes,
            &now.system,
            1.0,
        );
        now.map = history.read(Duration::from_secs(tick), &reading.edges);
        let sent = reading.metrics.messages_sent - now.metrics.messages_sent;
        now.message_rate = Some(f64::from(u32::try_from(sent).unwrap_or(u32::MAX)));
        now.uptime_ns = reading.uptime_ns;
        now.metrics = reading.metrics;
        now.members = reading.members;
        now.trace = TraceLog::default();
        now.trace.ingest(
            reading
                .traces
                .into_iter()
                .map(|batch| {
                    let continuity = TraceContinuity::Initial;
                    ("demo".to_owned(), TracePage { batch, continuity })
                })
                .collect(),
        );
    }
    Session::fixed("demo", now)
}
