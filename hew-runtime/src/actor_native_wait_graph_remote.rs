//! Wait cycles through actors of other nodes.
//!
//! A call to an imported actor waits on a node this graph cannot read. Its
//! edge names a remote target: an incarnation with no local handle, keyed in
//! [`WAITS`] to the request it sent. A walk treats such a target as an escape
//! from the set of stuck turns rather than as a turn it can read.
//!
//! When a continuation pends and its turn's stuck set escapes through exactly
//! one remote wait, the turn starts a probe: a small frame that follows that
//! request to the actor serving it. A node that receives a probe reads the
//! serving actor's turn the same way; if it is stuck behind a single remote
//! wait of its own, the probe moves on along it. A probe that comes back to a
//! set holding the turn that started it has found a cycle: every turn on the
//! way waits on the next, and the last waits on the first. The starting node
//! reads its set again, confirms it is still stuck behind the same remote
//! wait, and faults that wait, as a local cycle faults its closing wait.
//!
//! A set that waits on two remote actors is never probed: either could reply.
//! A probe whose next actor is not stuck ends there. Invalidate that turn's
//! old probe so it can probe again when it parks on the same request. When
//! several turns of one cycle start probes, a turn that meets a probe smaller
//! than its own sends its own round again instead, so the largest closes the
//! cycle and one wait faults.

use super::turn::ClosedSet;
use super::{LiveTurns, Report, CYCLE_CHECK_LOCK};
use crate::envelope::{WaitProbe, WAIT_PROBE_MAX_HOPS};
use crate::lifetime::live_actors::ActorIncarnation;
use crate::lifetime::local_handles::HewLocalPidId;
use crate::util::MutexExt;
use rustc_hash::FxHashMap;
use std::collections::VecDeque;
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, LazyLock, Mutex};

/// Where a remote wait's request went, so that a probe can follow it.
pub(crate) trait Escape: Send + Sync {
    /// Send `probe` after the request, if the peer accepts probes.
    fn forward(&self, probe: WaitProbe);
}

struct RemoteWait {
    escape: Arc<dyn Escape>,
    /// Set once a probe proves the wait closes a cycle.
    cycle: Option<Box<str>>,
}

/// A probe this node started, kept until it returns or its wait ends.
struct Started {
    probe: u64,
    // The reply must walk the live graph again. Retaining its original
    // snapshot here would keep retired tasks alive behind another call.
    origin: ActorIncarnation,
    escape: ActorIncarnation,
}

/// Probes started here; the oldest go first past the bound.
const STARTED_LIMIT: usize = 256;
/// Probes forwarded from here, by probe and actor; each actor forwards a
/// probe once, so a cycle that does not hold the starting turn ends.
pub(crate) const FORWARDED_LIMIT: usize = 1024;

static NEXT_REMOTE: AtomicU64 = AtomicU64::new(1);
// Registering a probe and removing its wait must be serialized. No walk,
// notification or transport call runs under this lock.
#[derive(Default)]
struct RemoteWaits {
    requests: FxHashMap<u64, RemoteWait>,
    started: VecDeque<Started>,
}

static WAITS: LazyLock<Mutex<RemoteWaits>> = LazyLock::new(Mutex::default);
static FORWARDED: Mutex<VecDeque<(u64, ActorIncarnation)>> = Mutex::new(VecDeque::new());

/// Name a wait on another node's actor. The returned target is an edge
/// target until [`unregister`] releases it.
pub(crate) fn register(escape: Arc<dyn Escape>) -> ActorIncarnation {
    let id = NEXT_REMOTE.fetch_add(1, Ordering::Relaxed);
    WAITS.lock_or_recover().requests.insert(
        id,
        RemoteWait {
            escape,
            cycle: None,
        },
    );
    ActorIncarnation::from_parts(id, HewLocalPidId::INVALID)
}

/// Release a remote target, with any probe it started.
pub(crate) fn unregister(target: ActorIncarnation) {
    if target.token() != HewLocalPidId::INVALID || target.is_none() {
        return;
    }
    let mut waits = WAITS.lock_or_recover();
    let removed = waits.requests.remove(&target.actor_id());
    waits.started.retain(|started| started.escape != target);
    drop(waits);
    drop(removed);
}

/// Whether `target` names a wait on another node's actor.
pub(crate) fn is_remote(target: ActorIncarnation) -> bool {
    target.token() == HewLocalPidId::INVALID
        && !target.is_none()
        && WAITS
            .lock_or_recover()
            .requests
            .contains_key(&target.actor_id())
}

/// The diagnostic of a remote wait a probe proved part of a cycle.
pub(crate) fn cycle(target: ActorIncarnation) -> Option<Box<str>> {
    if target.token() != HewLocalPidId::INVALID {
        return None;
    }
    WAITS
        .lock_or_recover()
        .requests
        .get(&target.actor_id())
        .and_then(|wait| wait.cycle.clone())
}

fn escape_of(target: ActorIncarnation) -> Option<Arc<dyn Escape>> {
    WAITS
        .lock_or_recover()
        .requests
        .get(&target.actor_id())
        .map(|wait| Arc::clone(&wait.escape))
}

/// `actor`'s turn just pended. Start a probe if its stuck set waits on one
/// remote actor and this turn has not already probed that wait.
pub(super) fn start(actor: ActorIncarnation) {
    let Some((_, escape)) = ClosedSet::with_escape(actor, &LiveTurns, is_remote) else {
        return;
    };
    let probe = loop {
        let probe = rand::random::<u64>();
        if probe != 0 {
            break probe;
        }
    };
    let forward = {
        let mut waits = WAITS.lock_or_recover();
        let Some(wait) = waits.requests.get(&escape.actor_id()) else {
            return;
        };
        if waits
            .started
            .iter()
            .any(|known| known.escape == escape && known.origin == actor)
        {
            return;
        }
        let forward = Arc::clone(&wait.escape);
        if waits.started.len() == STARTED_LIMIT {
            waits.started.pop_front();
        }
        waits.started.push_back(Started {
            probe,
            origin: actor,
            escape,
        });
        forward
    };
    forward.forward(WaitProbe { probe, hops: 0 });
}

/// A probe followed a request to `target`, a local actor that serves it or
/// holds it queued. Either way the request waits on `target`'s turn.
pub(crate) fn on_probe(target: ActorIncarnation, probe: WaitProbe) {
    let Some((set, escape)) = ClosedSet::with_escape(target, &LiveTurns, is_remote) else {
        // A callback can wake a handler while its task still waits on the
        // same remote request. Its earlier probe may have reached the peer
        // before the callback. If we drop this probe too, neither end will
        // revisit the cycle. Let the target probe again on its next park.
        let retry = {
            let mut waits = WAITS.lock_or_recover();
            let started = &mut waits.started;
            let previous = started.len();
            started.retain(|known| known.origin != target);
            started.len() != previous
        };
        if retry {
            // The target may already have parked between the walk and the
            // invalidation. Recheck outside the lock that start acquires.
            start(target);
        }
        return;
    };
    if close(probe, &set) {
        return;
    }
    if probe.hops >= WAIT_PROBE_MAX_HOPS || !first_forward(probe.probe, target) {
        return;
    }
    // A turn of this set started a larger probe, which may have been dropped
    // before the cycle closed. Send it round again in place of this one.
    let (probe, hops) = match outranking(probe, &set) {
        Some(larger) => (larger, 0),
        None => (probe.probe, probe.hops + 1),
    };
    if let Some(forward) = escape_of(escape) {
        forward.forward(WaitProbe { probe, hops });
    }
}

/// Record that `target` forwards `probe`; false if it already did.
fn first_forward(probe: u64, target: ActorIncarnation) -> bool {
    let mut forwarded = FORWARDED.lock_or_recover();
    if forwarded.contains(&(probe, target)) {
        return false;
    }
    if forwarded.len() == FORWARDED_LIMIT {
        forwarded.pop_front();
    }
    forwarded.push_back((probe, target));
    true
}

/// The largest probe a turn of `reached` started, if it outranks `probe`.
/// Of the probes that the turns of one cycle start, only the largest goes all
/// the way round, so one wait of the cycle faults rather than one per turn.
fn outranking(probe: WaitProbe, reached: &ClosedSet) -> Option<u64> {
    WAITS
        .lock_or_recover()
        .started
        .iter()
        .filter(|known| known.probe > probe.probe && reached.contains(known.origin))
        .map(|known| known.probe)
        .max()
}

/// Fault the wait of a probe this node started, if `reached` holds the turn
/// that started it and the starting set stayed stuck. Returns whether the
/// probe was this node's.
fn close(probe: WaitProbe, reached: &ClosedSet) -> bool {
    let started = {
        let mut waits = WAITS.lock_or_recover();
        let started = &mut waits.started;
        let Some(index) = started
            .iter()
            .position(|known| known.probe == probe.probe && reached.contains(known.origin))
        else {
            return false;
        };
        started.remove(index).expect("indexed probe")
    };
    let report = {
        let _confirming = CYCLE_CHECK_LOCK.lock_or_recover();
        // A message that reaches a waiting turn wakes it to look again, so
        // the set read when the probe started may have re-pended since. Read
        // it afresh: still stuck behind the same remote wait, nothing but
        // that wait's reply can move it, and the probe just showed the reply
        // waits on this set.
        let fresh = ClosedSet::with_escape(started.origin, &LiveTurns, is_remote)
            .filter(|(_, escape)| *escape == started.escape)
            .map(|(set, _)| set);
        let Some(set) = fresh.filter(|set| set.confirm(&LiveTurns, None)) else {
            return true;
        };
        let path = set
            .path(None)
            .iter()
            .map(|actor| {
                if actor.token() == HewLocalPidId::INVALID {
                    "(another node)".to_string()
                } else {
                    crate::pid::hew_pid_serial(actor.actor_id()).to_string()
                }
            })
            .collect::<Vec<_>>()
            .join(" -> ");
        let first = crate::pid::hew_pid_serial(started.origin.actor_id());
        let diagnostic =
            format!("actor wait cycle across nodes at ask: {path}, which waits back on {first}");
        match WAITS
            .lock_or_recover()
            .requests
            .get_mut(&started.escape.actor_id())
        {
            Some(wait) => wait.cycle = Some(diagnostic.into_boxed_str()),
            None => return true,
        }
        set.report_waiting_on(started.escape, &LiveTurns)
    };
    match report {
        Some(Report::Handler(actor)) => crate::actor_native::wake_turn(actor),
        Some(Report::Task(task)) => {
            if let Some(execution) = task.root.get().and_then(super::TaskRoot::upgrade) {
                execution.notify();
            }
        }
        Some(Report::Operation(waker)) => waker.wake(),
        None => {}
    }
    true
}
