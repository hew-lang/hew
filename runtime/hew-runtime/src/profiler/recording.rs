//! The state of the program as it ends, for an observer that reads it later.
//!
//! `HEW_OBSERVE_RECORD=<file>` asks for it. The actors matter as they were
//! before the end touched them, so the first caller's reading is kept: a
//! stall, a cut and a normal stop each read them before they cancel or stop
//! anything. Every call writes the file again, since a crash or a message may
//! come after.

use std::fmt::Write as _;
use std::path::{Path, PathBuf};
use std::sync::{Mutex, OnceLock};
use std::time::Instant;

use super::{metrics::MetricsSnapshot, server};
use crate::util::MutexExt as _;

/// The latest trace events a recording holds.
const RECORDED_EVENTS: u64 = 4_096;

struct Recorder {
    path: PathBuf,
    started: Instant,
    /// The actors, supervisors and message edges of the first reading.
    actors: Mutex<Option<(String, String, String)>>,
}

static RECORDER: OnceLock<Recorder> = OnceLock::new();

/// Record this program if the environment asks for it.
pub(super) fn configure() {
    let Some(path) = std::env::var_os("HEW_OBSERVE_RECORD").filter(|path| !path.is_empty()) else {
        return;
    };
    let _ = RECORDER.set(Recorder {
        path: path.into(),
        started: Instant::now(),
        actors: Mutex::new(None),
    });
    crate::tracing::hew_trace_enable(1);
}

/// Write the program's state, with the actors as the first call found them.
pub fn record() {
    let Some(recorder) = RECORDER.get() else {
        return;
    };
    let mut actors = recorder.actors.lock_or_recover();
    let (actors, supervisors, edges) = actors.get_or_insert_with(|| {
        let actors = super::actor_registry::snapshot_all();
        (
            server::actors_json(&actors),
            crate::supervisor::snapshot_tree_json(),
            server::edges_json(),
        )
    });
    let body = format!(
        r#"{{"uptime_ns":"{}","metrics":{},"actors":{actors},"supervisors":{supervisors},"crashes":{},"edges":{edges},"traces":{},"members":{},"connections":{},"routing":{}}}"#,
        recorder.started.elapsed().as_nanos(),
        server::current_metrics_json(&MetricsSnapshot::capture(recorder.started)),
        crate::crash::snapshot_crashes_json(),
        traces(),
        server::cluster_members_json(),
        server::connections_json(),
        server::routing_table_json(),
    );
    let body = hew_observe_protocol::envelope_json_raw(&body);
    if let Err(error) = replace(&recorder.path, body.as_bytes()) {
        eprintln!(
            "hew: cannot write HEW_OBSERVE_RECORD {}: {error}",
            recorder.path.display()
        );
    }
}

/// Batches of the latest events as a JSON array, oldest first.
fn traces() -> String {
    let mut out = String::from("[");
    let mut after = crate::tracing::trace_snapshot(None, None, 0)
        .ok()
        .and_then(|snapshot| snapshot.next_sequence.checked_sub(RECORDED_EVENTS + 1));
    while let Ok(snapshot) =
        crate::tracing::trace_snapshot(None, after, server::MAX_TRACE_BATCH_LIMIT)
    {
        let batch = server::trace_batch_model(&snapshot);
        if out.len() > 1 {
            out.push(',');
        }
        let batch = serde_json::to_string(&batch).expect("TraceBatch must serialize");
        let _ = out.write_str(&batch);
        if !snapshot.has_more {
            break;
        }
        after = Some(snapshot.next_cursor);
    }
    out.push(']');
    out
}

/// A reader sees one whole recording, never part of one.
fn replace(path: &Path, body: &[u8]) -> std::io::Result<()> {
    let mut partial = path.as_os_str().to_owned();
    partial.push(".partial");
    std::fs::write(&partial, body)?;
    std::fs::rename(&partial, path)
}
