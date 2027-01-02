//! Actor gauges and mailbox counters come from the live actors of the
//! running program. Reading them never requires a profiler server.
use std::sync::atomic::Ordering;

use crate::actor::HewActor;
use crate::internal::types::HewActorState;
use crate::lifetime::live_actors;
use crate::mailbox::HewMailbox;
use crate::program_end::{self, Activity, RunningTurn};
use crate::turn_wait::Wait;

/// Count live actors currently in a specific scheduler state.
#[must_use]
pub fn state_count(state: i32) -> u64 {
    let mut count = 0;
    live_actors::for_each_live(|actor| {
        count += u64::from(actor.actor_state.load(Ordering::Relaxed) == state);
    });
    count
}

/// Count runnable actors with a suspended continuation ready to resume.
#[must_use]
pub fn runnable_coroutine_count() -> u64 {
    let mut count = 0;
    live_actors::for_each_live(|actor| {
        count += u64::from(
            actor.actor_state.load(Ordering::Relaxed) == HewActorState::Runnable as i32
                && !actor.suspended_cont.load(Ordering::Relaxed).is_null(),
        );
    });
    count
}

fn mailbox(actor: &HewActor) -> Option<&HewMailbox> {
    // SAFETY: the live slot retains the actor and its mailbox for this
    // visit. An actor with no mailbox has a null pointer.
    unsafe { actor.mailbox.cast::<HewMailbox>().as_ref() }
}

#[derive(Debug, Clone, Copy, Default)]
pub struct MailboxAggregate {
    pub sum_depth: u64,
    pub max_depth: u64,
    pub p99_depth: u64,
}

#[must_use]
pub fn mailbox_aggregate() -> MailboxAggregate {
    let mut depths = Vec::new();
    live_actors::for_each_live(|actor| {
        let depth = mailbox(actor).map_or(0, |mb| {
            mb.count.load(Ordering::Relaxed).max(0).cast_unsigned()
        });
        depths.push(depth);
    });
    if depths.is_empty() {
        return MailboxAggregate::default();
    }
    depths.sort_unstable();
    MailboxAggregate {
        sum_depth: depths.iter().copied().sum(),
        max_depth: *depths.last().unwrap_or(&0),
        p99_depth: depths[(depths.len() * 99).div_ceil(100) - 1],
    }
}

pub(crate) fn mailbox_losses() -> Vec<(u64, [u64; 6])> {
    let mut losses = Vec::new();
    live_actors::for_each_live(|actor| {
        if let Some(mb) = mailbox(actor) {
            losses.push((actor.id, mb.loss_counts()));
        }
    });
    losses.sort_unstable_by_key(|(id, _)| *id);
    losses
}

/// Read the attribution while the exact incarnation is retained. Trace
/// records own the numbers and do not need a type name on the write path.
pub(crate) fn trace_identity(actor_id: u64) -> (Option<u64>, usize) {
    let Some(pin) = live_actors::pin_actor_by_id(actor_id) else {
        return (None, 0);
    };
    trace_identity_of(pin.actor())
}

pub(crate) fn trace_identity_of(actor: &HewActor) -> (Option<u64>, usize) {
    (
        Some(actor.spawn_serial()),
        actor.dispatch.map_or(0, |dispatch| dispatch as usize),
    )
}

/// Resolve an older trace record without a captured dispatch address.
/// Retired actors and actors from another runtime have no entry here.
#[must_use]
pub fn lookup_dispatch_for_actor_id(actor_id: u64) -> Option<usize> {
    let (_, dispatch) = trace_identity(actor_id);
    (dispatch != 0).then_some(dispatch)
}

pub(crate) fn actor_identity(actor: &HewActor) -> hew_observe_protocol::ActorIdentity {
    hew_observe_protocol::ActorIdentity {
        actor_id: actor.id,
        spawn_serial: Some(actor.spawn_serial()),
        actor_type: crate::actor_names::type_of(actor),
    }
}

/// Snapshot of a single actor's stats for the profiler API.
#[derive(Debug, Clone)]
pub struct ActorSnapshot {
    /// Actor ID.
    pub id: u64,
    /// Hew actor type name, e.g. `"Counter"`.  Defaults to `"Actor"` when the
    /// type has not been registered via `hew_actor_register_type`.
    ///
    /// The owned name remains valid after registry reset.
    pub actor_type: String,
    /// Current lifecycle state.
    pub state: &'static str,
    /// Total messages dispatched.
    pub messages_processed: u64,
    /// Cumulative processing time in nanoseconds.
    pub processing_time_ns: u64,
    /// Current mailbox queue depth.
    pub mailbox_depth: i64,
    /// Mailbox high-water mark.
    pub mailbox_hwm: i64,
    pub identity: Option<hew_observe_protocol::ActorIdentity>,
    pub mailbox: Option<hew_observe_protocol::MailboxStats>,
    pub activity: Option<hew_observe_protocol::ActorActivity>,
}

/// What `actor`'s turn is doing, for a reader that lists every actor.
fn activity(
    actor: &HewActor,
    running: &[RunningTurn],
) -> Option<hew_observe_protocol::ActorActivity> {
    let waiting_for = || {
        let targets = actor.turn().waiting_for();
        targets
            .into_iter()
            .filter_map(live_actors::pin_incarnation)
            .map(|pin| actor_identity(pin.actor()))
            .collect()
    };
    let Some(activity) = program_end::turn_activity(actor, Some(running), |_| true) else {
        // The turn has ended, but a reader still holds an item of its stream
        // and no other handler can start.
        return actor.turn().stream_release.is_pending().then(|| {
            hew_observe_protocol::ActorActivity {
                kind: "waiting".to_owned(),
                handler: None,
                wait: Some("stream".to_owned()),
                wakes_in_ns: None,
                elapsed_ns: None,
                waiting_for: waiting_for(),
            }
        });
    };
    let (kind, wait) = match &activity {
        Activity::Running(_) => ("running", None),
        Activity::Runnable => ("runnable", None),
        Activity::Suspended(wait) => ("waiting", *wait),
        Activity::Stopping => ("stopping", None),
    };
    Some(hew_observe_protocol::ActorActivity {
        kind: kind.to_owned(),
        handler: program_end::turn_handler(actor, &activity, running),
        wait: wait.map(|wait| wait.name().to_owned()),
        wakes_in_ns: match wait {
            Some(Wait::Sleep { left }) => Some(u64::try_from(left.as_nanos()).unwrap_or(u64::MAX)),
            _ => None,
        },
        elapsed_ns: actor
            .turn()
            .began_ns()
            .map(|began| crate::clock::runtime_now_ns().saturating_sub(began)),
        waiting_for: if kind == "waiting" {
            waiting_for()
        } else {
            Vec::new()
        },
    })
}

/// The scheduler keeps a turn that waits inside an ordinary function on its
/// stack and calls it running; a reader needs to see that it is not.
fn observed_state(
    raw: i32,
    activity: Option<&hew_observe_protocol::ActorActivity>,
) -> &'static str {
    if raw == HewActorState::Running as i32 {
        match activity.map(|activity| activity.kind.as_str()) {
            Some("waiting") => return "suspended",
            Some("runnable") => return "runnable",
            _ => {}
        }
    }
    state_name(raw)
}

fn state_name(state_int: i32) -> &'static str {
    if state_int == HewActorState::Idle as i32 {
        "idle"
    } else if state_int == HewActorState::Runnable as i32 {
        "runnable"
    } else if state_int == HewActorState::Running as i32 {
        "running"
    } else if state_int == HewActorState::Suspended as i32 {
        "suspended"
    } else if state_int == HewActorState::Stopping as i32 {
        "stopping"
    } else if state_int == HewActorState::Crashing as i32 {
        "crashing"
    } else if state_int == HewActorState::Crashed as i32 {
        "crashed"
    } else if state_int == HewActorState::Stopped as i32 {
        "stopped"
    } else {
        "unknown"
    }
}

/// Copy the selected runtime's live actors in ID order. An incarnation
/// may retire during enumeration. Retain it before reading any fields
/// and release it before moving on to another actor.
#[must_use]
pub fn snapshot_all() -> Vec<ActorSnapshot> {
    let actors = live_actors::snapshot_live_incarnations();
    let running = crate::platform::executor::running_turns();
    let mut result = Vec::with_capacity(actors.len());
    for incarnation in actors {
        let Some(pin) = live_actors::pin_incarnation(incarnation) else {
            continue;
        };
        let actor = pin.actor();
        let mb = mailbox(actor);
        let raw_state = actor.actor_state.load(Ordering::Acquire);
        let activity = activity(actor, &running);
        let identity = actor_identity(actor);
        let actor_type = identity
            .actor_type
            .as_deref()
            .unwrap_or(crate::actor_names::UNNAMED)
            .to_owned();
        result.push(ActorSnapshot {
            id: actor.id,
            actor_type,
            state: observed_state(raw_state, activity.as_ref()),
            messages_processed: actor.prof_messages_processed.load(Ordering::Relaxed),
            processing_time_ns: actor.prof_processing_time_ns.load(Ordering::Relaxed),
            mailbox_depth: mb.map_or(0, |mb| mb.count.load(Ordering::Relaxed)),
            mailbox_hwm: mb.map_or(0, |mb| mb.high_water_mark.load(Ordering::Relaxed)),
            identity: Some(identity),
            mailbox: mb.map(HewMailbox::stats),
            activity,
        });
    }
    result.sort_unstable_by_key(|actor| actor.id);
    result
}

#[cfg(all(test, not(target_arch = "wasm32")))]
mod tests {
    use super::*;

    unsafe extern "C-unwind" fn fake_dispatch_reclaim(
        _ctx: *mut crate::execution_context::HewExecutionContext,
        _s: *mut std::ffi::c_void,
        _m: i32,
        _p: *mut std::ffi::c_void,
        _n: usize,
        _borrow_mode: i32,
    ) -> *mut std::ffi::c_void {
        std::ptr::null_mut()
    }

    /// Profiler snapshots remain valid when scheduler shutdown clears the registry.
    #[test]
    fn snapshots_retain_their_own_names_across_clear_and_retirement() {
        let _guard = crate::runtime_test_guard();
        let entry: crate::internal::types::HewDispatchFn = fake_dispatch_reclaim;
        let _names = crate::actor_names::lock_for_test();
        crate::actor_names::register_dispatch_type(Some(entry), "RetainedActor".to_owned());
        // SAFETY: the guarded runtime owns the actor and its dispatch needs no state.
        let actor = unsafe { crate::actor::hew_actor_spawn(std::ptr::null_mut(), 0, Some(entry)) };
        assert!(!actor.is_null());
        // SAFETY: the actor remains live until this test retires it.
        let id = unsafe { (*actor).id };
        let row = || {
            snapshot_all()
                .into_iter()
                .find(|row| row.id == id)
                .expect("live actor")
        };
        let before = row();
        assert_eq!(before.actor_type, "RetainedActor");
        assert!(before.mailbox.is_some());
        crate::actor_names::clear();
        let after = row();
        // SAFETY: there is no pending work and the snapshots own all their data.
        assert_eq!(unsafe { crate::actor::hew_actor_free(actor) }, 0);
        assert_eq!(after.actor_type, "Actor");
        assert_eq!(before.actor_type, "RetainedActor");
        assert_eq!(
            before.identity.unwrap().actor_type.as_deref(),
            Some("RetainedActor")
        );
        assert!(after.identity.unwrap().actor_type.is_none());
    }

    #[test]
    fn snapshot_state_labels_match_the_scheduler() {
        let states: &[(i32, &str)] = &[
            (HewActorState::Idle as i32, "idle"),
            (HewActorState::Runnable as i32, "runnable"),
            (HewActorState::Running as i32, "running"),
            (HewActorState::Suspended as i32, "suspended"),
            (HewActorState::Stopping as i32, "stopping"),
            (HewActorState::Crashing as i32, "crashing"),
            (HewActorState::Crashed as i32, "crashed"),
            (HewActorState::Stopped as i32, "stopped"),
            // Repurposed discriminant — `3` is now Suspended, never "blocked".
            (3, "suspended"),
            // Out-of-range value — catch-all.
            (999, "unknown"),
        ];

        for &(raw, label) in states {
            assert_eq!(state_name(raw), label);
        }
    }

    #[test]
    fn snapshots_and_trace_lookups_follow_the_selected_runtime() {
        let _guard = crate::runtime_test_guard();
        let entry: crate::internal::types::HewDispatchFn = fake_dispatch_reclaim;
        // SAFETY: the runtime guard owns this actor. Its entry takes no state.
        let actor = unsafe { crate::actor::hew_actor_spawn(std::ptr::null_mut(), 0, Some(entry)) };
        assert!(!actor.is_null());
        // SAFETY: the live actor belongs to this worker-less runtime.
        let id = unsafe { (*actor).id };
        let before = snapshot_all();
        let owner = before
            .iter()
            .find(|row| row.id == id)
            .expect("spawned actor");
        assert_eq!(owner.identity.as_ref().unwrap().actor_id, id);
        let expected = Some(entry as usize);
        assert_eq!(lookup_dispatch_for_actor_id(id), expected);
        let (foreign, dispatch) = {
            let runtime =
                crate::runtime::RuntimeInner::new(crate::scheduler::worker_less_scheduler());
            // SAFETY: the stack-local runtime outlives its guard.
            let _entered = unsafe { crate::runtime::enter(&runtime) };
            (snapshot_all(), lookup_dispatch_for_actor_id(id))
        };
        assert_eq!(lookup_dispatch_for_actor_id(id), expected);
        // SAFETY: the actor is idle in the restored runtime, with no retained pins.
        assert_eq!(unsafe { crate::actor::hew_actor_free(actor) }, 0);
        assert_eq!(lookup_dispatch_for_actor_id(id), None);
        assert!(snapshot_all().iter().all(|row| row.id != id));
        assert!(foreign.is_empty(), "another runtime included this actor");
        assert_eq!(dispatch, None);
    }
}
