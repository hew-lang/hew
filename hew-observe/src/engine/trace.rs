//! The trace events an observer has read, in one order across producers.

use std::collections::{BTreeMap, VecDeque};
use std::ops::Deref;

use super::client::{TraceBatch, TraceContinuity, TraceEvent, TracePage};

/// Events kept across every producer.
const KEPT_EVENTS: usize = 4_000;

/// A trace event with the producer and clock needed to read its
/// process-local identities and monotonic time.
#[derive(Debug, Clone)]
pub struct ObservedTraceEvent {
    pub endpoint: String,
    pub producer_instance_id: String,
    pub stream_id: String,
    pub correlated_unix_ns: u64,
    pub clock_uncertainty_ns: u64,
    pub event: TraceEvent,
}

impl Deref for ObservedTraceEvent {
    type Target = TraceEvent;

    fn deref(&self) -> &Self::Target {
        &self.event
    }
}

/// The events read so far and what is missing among them.
#[derive(Debug, Clone, Default)]
pub struct TraceLog {
    pub events: Vec<ObservedTraceEvent>,
    /// Some producer holds more events than were read.
    pub has_more: bool,
    /// Events a producer overwrote before they were read.
    pub overrun: u64,
    /// Events dropped here to bound the log.
    pub discarded: u64,
    /// The latest producer's clock at the last reading, on the scale of
    /// `correlated_unix_ns`.
    pub read_unix_ns: u64,
    pub stream_resets: u64,
    pub producer_restarts: u64,
}

impl TraceLog {
    /// Add the pages read from each endpoint.
    pub fn ingest(&mut self, pages: Vec<(String, TracePage)>) {
        let mut backlog = BTreeMap::new();
        for (endpoint, page) in &pages {
            backlog.insert(endpoint.as_str(), page.batch.has_more);
        }
        self.has_more = backlog.values().any(|has_more| *has_more);
        for (endpoint, page) in pages {
            // An event does not name its stream epoch, so joining two epochs
            // would show them as one continuous stream.
            match page.continuity {
                TraceContinuity::Initial | TraceContinuity::Continuous => {}
                TraceContinuity::StreamReset => {
                    self.stream_resets = self.stream_resets.saturating_add(1);
                    self.events.retain(|event| event.endpoint != endpoint);
                }
                TraceContinuity::ProducerRestart => {
                    self.producer_restarts = self.producer_restarts.saturating_add(1);
                    self.events.retain(|event| event.endpoint != endpoint);
                }
            }
            if let Some(overrun) = &page.batch.overrun {
                self.overrun = self.overrun.saturating_add(overrun.count);
            }
            let batch = page.batch;
            let anchor = batch.clock_anchor;
            self.read_unix_ns = self.read_unix_ns.max(correlate(
                batch.batch_source_monotonic_ns,
                anchor.monotonic_ns,
                anchor.unix_epoch_ns,
            ));
            self.events.extend(
                batch
                    .events
                    .into_iter()
                    .filter(TraceEvent::is_actionable)
                    .map(|event| ObservedTraceEvent {
                        endpoint: endpoint.clone(),
                        producer_instance_id: batch.producer_instance_id.clone(),
                        stream_id: batch.stream_id.clone(),
                        correlated_unix_ns: correlate(
                            event.timestamp_ns,
                            anchor.monotonic_ns,
                            anchor.unix_epoch_ns,
                        ),
                        clock_uncertainty_ns: anchor.uncertainty_ns,
                        event,
                    }),
            );
        }
        self.events = merge(std::mem::take(&mut self.events));
        self.discard();
    }

    /// Drop the oldest events past the bound. Sends outnumber all others, so
    /// they go first and a crash stays, until the others fill half the log.
    fn discard(&mut self) {
        let Some(excess) = self.events.len().checked_sub(KEPT_EVENTS) else {
            return;
        };
        self.discarded = self.discarded.saturating_add(excess as u64);
        let is_send = |event: &ObservedTraceEvent| event.event_type == "send";
        let sends = self.events.iter().filter(|event| is_send(event)).count();
        let others = self.events.len() - sends;
        let mut drop_others = excess.min(others.saturating_sub(KEPT_EVENTS / 2));
        let mut drop_sends = excess - drop_others;
        self.events.retain(|event| {
            let left = if is_send(event) {
                &mut drop_sends
            } else {
                &mut drop_others
            };
            let kept = *left == 0;
            *left = left.saturating_sub(1);
            kept
        });
    }

    /// How long before the last reading `event` happened.
    #[must_use]
    pub fn age_ns(&self, event: &ObservedTraceEvent) -> u64 {
        self.read_unix_ns.saturating_sub(event.correlated_unix_ns)
    }

    /// Add the events of a recording that no page brought already.
    pub fn ingest_recorded(&mut self, endpoint: &str, batches: Vec<TraceBatch>) {
        let mut read: BTreeMap<String, u64> = BTreeMap::new();
        for event in self
            .events
            .iter()
            .filter(|event| event.endpoint == endpoint)
        {
            let last = read.entry(event.stream_id.clone()).or_default();
            *last = (*last).max(event.sequence);
        }
        let pages = batches
            .into_iter()
            .map(|mut batch| {
                if let Some(last) = read.get(&batch.stream_id) {
                    batch.events.retain(|event| event.sequence > *last);
                    batch.overrun = None;
                }
                let continuity = TraceContinuity::Continuous;
                (endpoint.to_owned(), TracePage { batch, continuity })
            })
            .collect();
        self.ingest(pages);
    }
}

fn correlate(timestamp_ns: u64, anchor_monotonic_ns: u64, anchor_unix_ns: u64) -> u64 {
    if timestamp_ns >= anchor_monotonic_ns {
        anchor_unix_ns.saturating_add(timestamp_ns - anchor_monotonic_ns)
    } else {
        anchor_unix_ns.saturating_sub(anchor_monotonic_ns - timestamp_ns)
    }
}

/// Order events by estimated wall time while each stream keeps its own
/// sequence, which a pairwise sort on both cannot guarantee.
fn merge(events: Vec<ObservedTraceEvent>) -> Vec<ObservedTraceEvent> {
    let mut streams: BTreeMap<(String, String, String), Vec<ObservedTraceEvent>> = BTreeMap::new();
    for event in events {
        streams
            .entry((
                event.endpoint.clone(),
                event.producer_instance_id.clone(),
                event.stream_id.clone(),
            ))
            .or_default()
            .push(event);
    }
    let mut queues: Vec<VecDeque<ObservedTraceEvent>> = streams
        .into_values()
        .map(|mut events| {
            events.sort_by_key(|event| event.sequence);
            events.dedup_by_key(|event| event.sequence);
            events.into()
        })
        .collect();
    let mut merged = Vec::with_capacity(queues.iter().map(VecDeque::len).sum());
    loop {
        // The first of equals wins, so ties keep the order of the streams.
        let next = queues
            .iter_mut()
            .filter(|queue| !queue.is_empty())
            .min_by_key(|queue| queue.front().map(|event| event.correlated_unix_ns));
        let Some(event) = next.and_then(VecDeque::pop_front) else {
            return merged;
        };
        merged.push(event);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::engine::client::ActorIdentity;
    use crate::engine::client::TraceSubject;

    fn trace_event(
        sequence: u64,
        trace_number: u64,
        actor_id: u64,
        event_type: &str,
        msg_type: i32,
        timestamp_ns: u64,
    ) -> TraceEvent {
        let actor = ActorIdentity {
            actor_id,
            spawn_serial: Some(actor_id & ((1u64 << 48) - 1)),
            actor_type: None,
        };
        let is_send = event_type == "send";
        TraceEvent {
            sequence,
            trace_id: format!("{trace_number:032x}"),
            span_id: sequence,
            parent_span_id: 0,
            subject: (!is_send).then(|| TraceSubject {
                kind: "actor".to_owned(),
                id: actor_id,
                actor: Some(actor.clone()),
            }),
            source_attribution: if is_send {
                "local_actor"
            } else {
                "not_applicable"
            }
            .to_owned(),
            source_actor: is_send.then_some(actor),
            destination_attribution: if is_send {
                "remote_unknown"
            } else {
                "not_applicable"
            }
            .to_owned(),
            destination_actor: None,
            event_type: event_type.to_owned(),
            msg_type,
            timestamp_ns,
            handler_name: None,
            reason: None,
            rc_sweep: None,
            live_execution: None,
        }
    }

    fn trace_response(trace_id: &str, timestamp_ns: u64) -> String {
        let trace_number = trace_id.bytes().fold(0u64, |value, byte| {
            value.wrapping_mul(31).wrapping_add(u64::from(byte))
        });
        serde_json::to_string(&serde_json::json!({
            "producer_instance_id": "00000000000000000000000000000001",
            "stream_id": "00000000000000000000000000000002",
            "oldest_sequence": "1",
            "next_sequence": (timestamp_ns + 1).to_string(),
            "next_cursor": timestamp_ns.to_string(),
            "has_more": false,
            "overrun": null,
            "tracing_enabled": true,
            "sampling_mode": "all",
            "events_recorded_total": timestamp_ns.to_string(),
            "events_overwritten_total": "0",
            "events_sampled_out_total": "0",
            "batch_source_monotonic_ns": timestamp_ns.to_string(),
            "clock_anchor": {
                "monotonic_ns": "0",
                "unix_epoch_ns": "0",
                "uncertainty_ns": "1"
            },
            "events": [{
            "sequence": timestamp_ns.to_string(),
            "trace_id": format!("{trace_number:032x}"),
            "span_id": "0",
            "parent_span_id": "0",
            "subject": null,
            "source_attribution": "local_actor",
            "source_actor": {"actor_id":"42","spawn_serial":"42","actor_type":null},
            "destination_attribution": "remote_unknown",
            "destination_actor": null,
            "event_type": "send",
            "msg_type": 7,
            "timestamp_ns": timestamp_ns.to_string(),
            "handler_name": null,
        }]
        }))
        .expect("serialize trace response")
    }

    fn trace_page(
        trace_id: &str,
        timestamp_ns: u64,
        producer: &str,
        stream: &str,
        continuity: TraceContinuity,
    ) -> TracePage {
        let mut batch: crate::engine::client::TraceBatch =
            serde_json::from_str(&trace_response(trace_id, timestamp_ns))
                .expect("trace batch fixture must parse");
        batch.producer_instance_id = producer.to_owned();
        batch.stream_id = stream.to_owned();
        TracePage { batch, continuity }
    }

    fn observed_event(
        endpoint: &str,
        producer: &str,
        stream: &str,
        sequence: u64,
        correlated_unix_ns: u64,
    ) -> ObservedTraceEvent {
        ObservedTraceEvent {
            endpoint: endpoint.to_owned(),
            producer_instance_id: producer.to_owned(),
            stream_id: stream.to_owned(),
            correlated_unix_ns,
            clock_uncertainty_ns: 1,
            event: trace_event(sequence, sequence, 42, "send", 7, sequence),
        }
    }

    #[test]
    fn a_recording_adds_only_the_events_that_were_not_read() {
        let batch = |sequences: std::ops::RangeInclusive<u64>| TraceBatch {
            stream_id: "a".to_owned(),
            events: sequences
                .map(|at| trace_event(at, 1, 7, "send", 0, at))
                .collect(),
            ..TraceBatch::default()
        };
        let mut log = TraceLog::default();
        log.ingest(vec![(
            "shop".to_owned(),
            TracePage {
                batch: batch(1..=3),
                continuity: TraceContinuity::Initial,
            },
        )]);
        log.ingest_recorded("shop", vec![batch(2..=4), batch(5..=6)]);
        let sequences: Vec<u64> = log.events.iter().map(|event| event.sequence).collect();
        assert_eq!(sequences, [1, 2, 3, 4, 5, 6]);
    }

    fn batch_of(events: Vec<TraceEvent>, read_at: u64) -> Vec<(String, TracePage)> {
        let batch = TraceBatch {
            batch_source_monotonic_ns: read_at,
            events,
            ..TraceBatch::default()
        };
        let continuity = TraceContinuity::Continuous;
        vec![("shop".to_owned(), TracePage { batch, continuity })]
    }

    #[test]
    fn a_crash_outlives_the_sends_that_follow_it() {
        let mut log = TraceLog::default();
        let sends = (2..=KEPT_EVENTS as u64 + 10).map(|at| trace_event(at, 1, 7, "send", 0, at));
        let events = std::iter::once(trace_event(1, 1, 7, "crash", 0, 1)).chain(sends);
        log.ingest(batch_of(events.collect(), 5_000));
        assert_eq!((log.events.len(), log.discarded), (KEPT_EVENTS, 10));
        assert_eq!(log.events[0].event_type, "crash");
        assert_eq!(log.events[1].sequence, 12);

        // Even crashes leave half of the log to the latest sends.
        let crashes = (10_000..20_000).map(|at| trace_event(at, 1, 7, "crash", 0, at));
        log.ingest(batch_of(crashes.collect(), 20_000));
        let sends = log.events.iter().filter(|event| event.event_type == "send");
        assert_eq!(
            (log.events.len(), sends.count()),
            (KEPT_EVENTS, KEPT_EVENTS / 2)
        );
    }

    #[test]
    fn an_event_grows_older_while_nothing_happens() {
        let mut log = TraceLog::default();
        log.ingest(batch_of(vec![trace_event(1, 1, 7, "send", 0, 100)], 150));
        assert_eq!(log.age_ns(&log.events[0]), 50);
        log.ingest(batch_of(Vec::new(), 900));
        assert_eq!(log.age_ns(&log.events[0]), 800);
    }

    #[test]
    fn node_reset_segments_only_that_endpoint() {
        let mut log = TraceLog::default();
        log.ingest(vec![
            (
                "node-a".to_owned(),
                trace_page(
                    "a1",
                    1,
                    "0000000000000000000000000000000a",
                    "000000000000000000000000000000a1",
                    TraceContinuity::Initial,
                ),
            ),
            (
                "node-b".to_owned(),
                trace_page(
                    "b1",
                    2,
                    "0000000000000000000000000000000b",
                    "000000000000000000000000000000b1",
                    TraceContinuity::Initial,
                ),
            ),
        ]);

        log.ingest(vec![(
            "node-a".to_owned(),
            trace_page(
                "a2",
                3,
                "0000000000000000000000000000000a",
                "000000000000000000000000000000a2",
                TraceContinuity::StreamReset,
            ),
        )]);

        assert_eq!(log.stream_resets, 1);
        assert_eq!(log.events.len(), 2);
        assert!(log.events.iter().any(|event| {
            event.endpoint == "node-b" && event.stream_id == "000000000000000000000000000000b1"
        }));
        assert!(log.events.iter().any(|event| {
            event.endpoint == "node-a" && event.stream_id == "000000000000000000000000000000a2"
        }));
    }

    #[test]
    fn cross_producer_order_uses_clock_anchor_not_raw_monotonic_time() {
        let mut log = TraceLog::default();
        let mut later_wall = trace_page(
            "later",
            1,
            "0000000000000000000000000000000b",
            "000000000000000000000000000000b1",
            TraceContinuity::Initial,
        );
        later_wall.batch.clock_anchor.monotonic_ns = 1;
        later_wall.batch.clock_anchor.unix_epoch_ns = 2_000;
        let mut earlier_wall = trace_page(
            "earlier",
            100,
            "0000000000000000000000000000000a",
            "000000000000000000000000000000a1",
            TraceContinuity::Initial,
        );
        earlier_wall.batch.clock_anchor.monotonic_ns = 100;
        earlier_wall.batch.clock_anchor.unix_epoch_ns = 1_000;

        log.ingest(vec![
            ("node-b".to_owned(), later_wall),
            ("node-a".to_owned(), earlier_wall),
        ]);

        assert_eq!(log.events[0].endpoint, "node-a");
        assert_eq!(log.events[0].correlated_unix_ns, 1_000);
        assert_eq!(log.events[1].endpoint, "node-b");
        assert_eq!(log.events[1].correlated_unix_ns, 2_000);
    }

    #[test]
    fn stream_merge_preserves_sequence_across_pairwise_order_cycle() {
        let producer_a = "0000000000000000000000000000000a";
        let producer_b = "0000000000000000000000000000000b";
        let events = vec![
            // Pairwise comparison is cyclic here: A1 < A2 by sequence,
            // A2 < B1 by estimated time, and B1 < A1 by estimated time.
            observed_event("a", producer_a, "a-stream", 1, 30),
            observed_event("a", producer_a, "a-stream", 2, 10),
            observed_event("b", producer_b, "b-stream", 1, 20),
        ];

        let merged = merge(events);
        let order: Vec<(&str, u64)> = merged
            .iter()
            .map(|event| (event.endpoint.as_str(), event.sequence))
            .collect();
        assert_eq!(order, vec![("b", 1), ("a", 1), ("a", 2)]);
    }
}
