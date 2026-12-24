//! Messages counted by sender type, receiver type and handler.
//!
//! An observer reads trace events in samples, so a busy program needs its
//! message edges counted here. Each worker counts into its own shard, and
//! only while something may read the counts.

use std::collections::HashMap;
use std::sync::atomic::{AtomicBool, AtomicI32, AtomicU64, AtomicUsize, Ordering};

use crate::actor_caller::HewCallerStamp;
use crate::lifetime::PoisonSafe;
use crate::observe::{current_shard, SHARD_COUNT};

/// Who sent a message and when, kept in its envelope until it is dispatched.
#[derive(Clone, Copy, Debug, Default)]
pub(crate) struct Sent {
    /// The sending actor's dispatch function; zero when no actor sent.
    dispatch: usize,
    /// On the runtime clock; zero while nothing counts.
    at_ns: u64,
}

impl Sent {
    #[cfg(test)]
    pub(crate) fn at(at_ns: u64) -> Self {
        Self { dispatch: 0, at_ns }
    }

    /// Stamp a message that the current context sends for `caller`. A sender
    /// that waited for room keeps the time of its first try.
    #[inline]
    pub(crate) fn stamp(&mut self, caller: HewCallerStamp) {
        if crate::profiler::consumer_configured() {
            self.stamp_counted(caller);
        }
    }

    #[cold]
    fn stamp_counted(&mut self, caller: HewCallerStamp) {
        if self.at_ns == 0 {
            self.at_ns = crate::clock::runtime_now_ns().max(1);
        }
        // A forked task sends for the actor that owns it.
        let owner = crate::fault::owning_actor();
        self.dispatch = caller
            .actor_serial()
            .filter(|serial| crate::pid::hew_pid_serial(owner.actor_id()) == *serial)
            .and_then(|_| {
                crate::lifetime::live_actors::with_live_incarnation(owner, |pin| {
                    pin.actor().dispatch
                })
            })
            .flatten()
            .map_or(0, |dispatch| dispatch as usize);
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(crate) struct EdgeKey {
    /// The sender's kind, as in [`HewCallerStamp::kind`].
    pub(crate) from_kind: u8,
    /// The sender's dispatch function; zero when it is unknown or no actor.
    pub(crate) from: usize,
    /// The receiver's dispatch function.
    pub(crate) to: usize,
    pub(crate) msg_type: i32,
}

/// The message a turn handles, from its dispatch to its end across parks.
/// Only the worker that owns the turn touches it.
#[derive(Debug, Default)]
pub(crate) struct OpenEdge {
    open: AtomicBool,
    from_kind: AtomicU64,
    from: AtomicUsize,
    to: AtomicUsize,
    msg_type: AtomicI32,
    began_ns: AtomicU64,
}

impl OpenEdge {
    /// The turn takes up `msg_type`, which `caller` sent as `sent`.
    #[inline]
    pub(crate) fn begin(
        &self,
        sent: Sent,
        caller: HewCallerStamp,
        to: usize,
        msg_type: i32,
        began_ns: u64,
    ) {
        if sent.at_ns != 0 && began_ns != 0 {
            self.begin_counted(sent, caller, to, msg_type, began_ns);
        }
    }

    #[cold]
    fn begin_counted(
        &self,
        sent: Sent,
        caller: HewCallerStamp,
        to: usize,
        msg_type: i32,
        began_ns: u64,
    ) {
        let key = EdgeKey {
            from_kind: u8::try_from(caller.kind).unwrap_or(0),
            from: sent.dispatch,
            to,
            msg_type,
        };
        self.from_kind
            .store(u64::from(key.from_kind), Ordering::Relaxed);
        self.from.store(key.from, Ordering::Relaxed);
        self.to.store(key.to, Ordering::Relaxed);
        self.msg_type.store(key.msg_type, Ordering::Relaxed);
        self.began_ns.store(began_ns, Ordering::Relaxed);
        self.open.store(true, Ordering::Relaxed);
        count(key, |edge| {
            edge.started += 1;
            edge.queued.record(began_ns.saturating_sub(sent.at_ns));
        });
    }

    /// The turn ended. A turn that a fault or a stop cut short is not handled.
    #[inline]
    pub(crate) fn end(&self, handled: bool) {
        if self.open.load(Ordering::Relaxed) {
            self.end_open(handled);
        }
    }

    #[cold]
    fn end_open(&self, handled: bool) {
        self.open.store(false, Ordering::Relaxed);
        let key = EdgeKey {
            from_kind: u8::try_from(self.from_kind.load(Ordering::Relaxed)).unwrap_or(0),
            from: self.from.load(Ordering::Relaxed),
            to: self.to.load(Ordering::Relaxed),
            msg_type: self.msg_type.load(Ordering::Relaxed),
        };
        let took =
            crate::clock::runtime_now_ns().saturating_sub(self.began_ns.load(Ordering::Relaxed));
        count(key, |edge| {
            if handled {
                edge.handled.record(took);
            } else {
                edge.failed += 1;
            }
        });
    }
}

/// Durations in four buckets per power of two, so a percentile read from them
/// is at most a quarter too high.
#[derive(Clone, Debug, Default)]
pub(crate) struct Durations {
    buckets: Vec<u64>,
    pub(crate) total_ns: u64,
    pub(crate) max_ns: u64,
}

impl Durations {
    fn record(&mut self, ns: u64) {
        let at = bucket_of(ns);
        if self.buckets.len() <= at {
            self.buckets.resize(at + 1, 0);
        }
        self.buckets[at] += 1;
        self.total_ns = self.total_ns.saturating_add(ns);
        self.max_ns = self.max_ns.max(ns);
    }

    #[cfg(any(test, all(feature = "profiler", not(target_arch = "wasm32"))))]
    fn add(&mut self, other: &Self) {
        if self.buckets.len() < other.buckets.len() {
            self.buckets.resize(other.buckets.len(), 0);
        }
        for (count, more) in self.buckets.iter_mut().zip(&other.buckets) {
            *count += more;
        }
        self.total_ns = self.total_ns.saturating_add(other.total_ns);
        self.max_ns = self.max_ns.max(other.max_ns);
    }

    #[cfg(any(test, all(feature = "profiler", not(target_arch = "wasm32"))))]
    pub(crate) fn count(&self) -> u64 {
        self.buckets.iter().sum()
    }

    /// The longest duration each used bucket holds, and its count.
    #[cfg(any(test, all(feature = "profiler", not(target_arch = "wasm32"))))]
    pub(crate) fn used(&self) -> impl Iterator<Item = (u64, u64)> + '_ {
        self.buckets
            .iter()
            .enumerate()
            .filter(|(_, count)| **count > 0)
            .map(|(at, count)| (bucket_end(at), *count))
    }
}

fn bucket_of(ns: u64) -> usize {
    let Some(power) = ns.checked_ilog2().filter(|power| *power >= 2) else {
        return usize::from(u8::try_from(ns).unwrap_or(0));
    };
    let quarter = (ns >> (power - 2)) & 3;
    (power as usize - 1) * 4 + usize::from(u8::try_from(quarter).unwrap_or(0))
}

#[cfg(any(test, all(feature = "profiler", not(target_arch = "wasm32"))))]
fn bucket_end(at: usize) -> u64 {
    if at < 4 {
        return at as u64;
    }
    let quarter = (at % 4) as u128;
    let end = ((5 + quarter) << (at / 4 - 1)) - 1;
    u64::try_from(end).unwrap_or(u64::MAX)
}

#[derive(Clone, Debug, Default)]
pub(crate) struct EdgeCounts {
    pub(crate) started: u64,
    pub(crate) failed: u64,
    /// From the send to the start of the turn, for every started message.
    pub(crate) queued: Durations,
    /// From the start of the turn to its end, waits included.
    pub(crate) handled: Durations,
}

#[repr(align(128))]
struct Shard(PoisonSafe<Option<HashMap<EdgeKey, EdgeCounts>>>);

static SHARDS: [Shard; SHARD_COUNT] = [const { Shard(PoisonSafe::new(None)) }; SHARD_COUNT];

fn count(key: EdgeKey, update: impl FnOnce(&mut EdgeCounts)) {
    SHARDS[current_shard()].0.access(|edges| {
        update(
            edges
                .get_or_insert_with(HashMap::new)
                .entry(key)
                .or_default(),
        );
    });
}

/// Forget every edge before the names they refer to.
#[cfg(not(target_arch = "wasm32"))]
fn clear() {
    for shard in &SHARDS {
        shard.0.access(|edges| *edges = None);
    }
}

/// Register the session reset that forgets the counts. Once-guarded.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) fn register_reset_hook() {
    static ONCE: std::sync::Once = std::sync::Once::new();
    ONCE.call_once(|| crate::session::register_reset_hook(clear));
}

/// Every edge counted since the program started. Ends are read before starts,
/// so no edge shows more messages ended than started.
#[cfg(any(test, all(feature = "profiler", not(target_arch = "wasm32"))))]
pub(crate) fn snapshot() -> Vec<(EdgeKey, EdgeCounts)> {
    let mut merged: std::collections::BTreeMap<EdgeKey, EdgeCounts> =
        std::collections::BTreeMap::new();
    let mut read = |add: fn(&mut EdgeCounts, &EdgeCounts)| {
        for shard in &SHARDS[..crate::observe::shards_in_use()] {
            shard.0.access(|edges| {
                for (key, counts) in edges.iter().flatten() {
                    add(merged.entry(*key).or_default(), counts);
                }
            });
        }
    };
    read(|sum, counts| {
        sum.failed += counts.failed;
        sum.handled.add(&counts.handled);
    });
    read(|sum, counts| {
        sum.started += counts.started;
        sum.queued.add(&counts.queued);
    });
    merged.into_iter().collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn each_bucket_starts_where_the_last_one_ends() {
        for at in 0..251 {
            let end = bucket_end(at);
            assert_eq!(bucket_of(end), at);
            assert_eq!(bucket_of(end + 1), at + 1);
        }
        assert_eq!(bucket_of(u64::MAX), 251);
        assert_eq!(bucket_end(251), u64::MAX);
    }

    #[test]
    fn a_turn_counts_once_whether_it_ends_or_is_cut_short() {
        let to = std::ptr::from_ref(&SHARDS) as usize;
        let sent = Sent {
            dispatch: 7,
            at_ns: 100,
        };
        let edge = OpenEdge::default();
        for handled in [true, false, true] {
            edge.begin(sent, HewCallerStamp::actor(9), to, 3, 150);
            edge.end(handled);
            edge.end(false);
        }
        edge.begin(sent, HewCallerStamp::actor(9), to, 3, 150);
        let edges = snapshot();
        let (key, counts) = edges.iter().find(|(key, _)| key.to == to).unwrap();
        assert_eq!((key.from_kind, key.from, key.msg_type), (1, 7, 3));
        assert_eq!((counts.started, counts.failed), (4, 1));
        assert_eq!(counts.handled.count(), 2);
        assert_eq!(counts.queued.used().collect::<Vec<_>>(), [(55, 4)]);
        assert_eq!((counts.queued.total_ns, counts.queued.max_ns), (200, 50));
    }

    #[test]
    fn a_reading_never_shows_more_turns_ended_than_started() {
        let to = std::ptr::from_ref(&SHARD_COUNT) as usize;
        let rounds = if cfg!(miri) { 20 } else { 20_000 };
        let (park, resume) = std::sync::mpsc::sync_channel::<OpenEdge>(1);
        let ends = std::thread::spawn(move || {
            crate::observe::set_current_worker_shard(2);
            for edge in resume {
                edge.end(true);
            }
        });
        let starts = std::thread::spawn(move || {
            crate::observe::set_current_worker_shard(1);
            for _ in 0..rounds {
                let edge = OpenEdge::default();
                edge.begin(Sent::at(100), HewCallerStamp::default(), to, 1, 150);
                park.send(edge).unwrap();
            }
        });
        let read = || {
            let edges = snapshot();
            let counts = edges.into_iter().find(|(key, _)| key.to == to);
            counts.map_or((0, 0), |(_, counts)| {
                (counts.started, counts.handled.count())
            })
        };
        while !ends.is_finished() {
            let (started, ended) = read();
            assert!(ended <= started, "{ended} ended of {started}");
        }
        starts.join().unwrap();
        ends.join().unwrap();
        assert_eq!(read(), (rounds, rounds));
    }

    #[test]
    fn a_message_sent_before_counting_began_is_not_counted() {
        let edge = OpenEdge::default();
        edge.begin(Sent::default(), HewCallerStamp::default(), 1, 1, 150);
        assert!(!edge.open.load(Ordering::Relaxed));
    }
}
