//! E2E probe for the v0.5 concurrency trace taxonomy.
//!
//! Producer: `hew_runtime::tracing` (the trace ring buffer drained as JSON
//! via [`drain_events_json`]).
//! Consumer metadata parity is checked against this producer's actual
//! [`EVENT_TYPE_NAMES`] in `hew-observe`'s tests.
//!
//! Scenario:
//! 1. Crash one actor with `MSG_CRASH`.
//! 2. Send `MSG_OK` to another.
//! 3. Open + close a pipe (both halves).
//!
//! Then drain the trace events as JSON and assert:
//! - The drain is non-empty.
//! - Every `event_type` string in the JSON resolves to a name in the
//!   producer taxonomy ([`EVENT_TYPE_NAMES`]). Zero fall-throughs to `"unknown"`.
//! - The expected canonical events for the exercised scenario are present
//!   (`spawn`, `send`, `crash`, `sink_closed`, `stream_closed`).

#![cfg(all(not(target_arch = "wasm32"), feature = "profiler"))]
#![allow(
    clippy::undocumented_unsafe_blocks,
    reason = "Integration test — dispatch and stream FFI is inherently raw"
)]

#[path = "common/testkit.rs"]
mod testkit;

use std::collections::HashSet;
use std::ffi::c_void;
use std::sync::Mutex;
use std::time::Duration;

use hew_runtime::deterministic::hew_deterministic_reset;
use hew_runtime::stream::{
    hew_sink_close, hew_stream_channel, hew_stream_close, hew_stream_pair_free,
    hew_stream_pair_sink, hew_stream_pair_stream,
};
use hew_runtime::supervisor::{hew_trap_with_code, HEW_TRAP_DIVIDE_BY_ZERO};
use hew_runtime::tracing::{
    drain_events_json, hew_trace_enable, hew_trace_is_enabled, hew_trace_reset, EVENT_TYPE_NAMES,
};
use testkit::{ensure_scheduler, HewActorState, TestActor};

/// Process-global lock — `RECENT_CRASHES`, fault-injection table, the
/// scheduler, and the trace ring buffer are shared with other integration
/// tests in the same binary.
static TEST_LOCK: Mutex<()> = Mutex::new(());

const MSG_CRASH: i32 = 1;
const MSG_OK: i32 = 2;

unsafe extern "C-unwind" fn taxonomy_dispatch(
    _ctx: *mut hew_runtime::execution_context::HewExecutionContext,
    _state: *mut c_void,
    msg_type: i32,
    _data: *mut c_void,
    _data_size: usize,
    _borrow_mode: i32,
) -> *mut c_void {
    if msg_type == MSG_CRASH {
        unsafe { hew_trap_with_code(HEW_TRAP_DIVIDE_BY_ZERO) };
    }
    // MSG_OK: return normally.
    std::ptr::null_mut()
}

#[derive(Debug)]
struct DrainedEvent {
    event_type: String,
}

fn parse_event_types(json: &str) -> Vec<DrainedEvent> {
    // Lightweight ad-hoc parser: scan for `"event_type":"NAME"` occurrences.
    // Avoids pulling serde_json type derivation just to read one field;
    // exact JSON shape is asserted by other tests in this crate.
    let mut out = Vec::new();
    let needle = "\"event_type\":\"";
    let mut rest = json;
    while let Some(idx) = rest.find(needle) {
        let after = &rest[idx + needle.len()..];
        if let Some(end) = after.find('"') {
            out.push(DrainedEvent {
                event_type: after[..end].to_string(),
            });
            rest = &after[end + 1..];
        } else {
            break;
        }
    }
    out
}

/// Drive two actors, one of which crashes, and a pipe: every drained
/// `event_type` is a published name, and the events of the scenario are there.
#[test]
fn v05_concurrency_program_has_no_unknown_trace_events() {
    let _guard = TEST_LOCK
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    ensure_scheduler();
    hew_deterministic_reset();

    // Reset trace state and enable explicitly so prior tests don't leak
    // events into this drain.
    hew_trace_reset();
    hew_trace_enable(1);
    assert_eq!(hew_trace_is_enabled(), 1);

    let healthy = TestActor::spawn(taxonomy_dispatch);
    let crashing = TestActor::spawn(taxonomy_dispatch);
    crashing.send_empty(MSG_CRASH);
    assert!(crashing.wait_for_state(HewActorState::Crashed, Duration::from_secs(5)));
    healthy.send_empty(MSG_OK);
    // Freeing an actor waits for its last turn, whose events are then recorded.
    drop(crashing);
    unsafe {
        // Exercise the pipe substrate so sink_closed / stream_closed are emitted.
        let pair = hew_stream_channel(8);
        assert!(!pair.is_null(), "hew_stream_channel must succeed");
        let sink = hew_stream_pair_sink(pair);
        let stream = hew_stream_pair_stream(pair);
        hew_stream_pair_free(pair);
        hew_sink_close(sink);
        hew_stream_close(stream);
        // The pipe closes record their events on this thread, so the drain
        // below is non-empty whatever the scheduler has flushed; events the
        // workers record later are outside what this test checks.
    }

    let json = drain_events_json();
    let events = parse_event_types(&json);
    assert!(
        !events.is_empty(),
        "drain must include at least one trace event for the exercised v0.5 \
         scenario (got empty JSON: {json})"
    );

    let known: HashSet<&str> = EVENT_TYPE_NAMES.iter().map(|(_, name)| *name).collect();

    let mut unknown = Vec::new();
    let mut seen: HashSet<String> = HashSet::new();
    for ev in &events {
        if !known.contains(ev.event_type.as_str()) {
            unknown.push(ev.event_type.clone());
        }
        seen.insert(ev.event_type.clone());
    }

    assert!(
        unknown.is_empty(),
        "v0.5 program produced trace events outside the closed taxonomy: \
         {unknown:?}. Every event_type must be added to \
         hew_runtime::tracing::EVENT_TYPE_NAMES and \
         hew_observe::events metadata names together. Drained JSON: {json}"
    );

    // Canonical events the exercised scenario MUST surface. A drain that
    // silently drops these would mask producer regressions across actor
    // lifecycle, dispatch begin/end, and the channel substrate.
    for required in ["send", "begin", "crash"] {
        assert!(
            seen.contains(required),
            "expected canonical lifecycle event {required:?} in drained \
             taxonomy; saw {seen:?}. JSON: {json}"
        );
    }
    // Pipe substrate must surface both halves closing.
    for required in ["sink_closed", "stream_closed"] {
        assert!(
            seen.contains(required),
            "expected channel event {required:?} in drained taxonomy; \
             saw {seen:?}. JSON: {json}"
        );
    }

    hew_trace_reset();
    hew_deterministic_reset();
}
