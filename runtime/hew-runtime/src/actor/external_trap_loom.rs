//! Loom models of a crash asked for while its actor ends cleanly, compiled
//! from the production slot against Loom's atomics.

mod sync {
    pub(super) use loom::sync::atomic::{AtomicI32, Ordering};
}

#[path = "external_trap.rs"]
#[allow(dead_code, reason = "the models drive a subset of the slot")]
#[expect(
    clippy::duplicate_mod,
    reason = "the models compile the production slot again against Loom's atomics"
)]
mod external_trap;

use crate::internal::types::HewActorState;
use external_trap::{end_cleanly, CleanEnd, ExternalTrap, TrapRequest};
use loom::sync::atomic::{AtomicBool, AtomicI32, Ordering};
use loom::sync::Arc;

struct Actor {
    state: AtomicI32,
    trap: ExternalTrap,
    /// The requester queued an activation, which publishes a waiting crash.
    queued: AtomicBool,
}

/// The requester's side, in the order of `defer_external_trap_until_checked_drain`:
/// take the slot, then wake an idle actor.
fn ask_for_crash(actor: &Actor) -> bool {
    if actor.trap.request(200) != TrapRequest::Accepted {
        return false;
    }
    if actor
        .state
        .compare_exchange(
            HewActorState::Idle as i32,
            HewActorState::Runnable as i32,
            Ordering::AcqRel,
            Ordering::Acquire,
        )
        .is_ok()
    {
        actor.queued.store(true, Ordering::Release);
    }
    true
}

/// A request the slot takes is always published: by the clean end that finds
/// it, or by the activation the requester queues. An actor never ends
/// `Stopped` over it.
fn a_crash_is_published_or_refused(from: HewActorState) {
    loom::model(move || {
        let actor = Arc::new(Actor {
            state: AtomicI32::new(from as i32),
            trap: ExternalTrap::new(),
            queued: AtomicBool::new(false),
        });
        let requester = {
            let actor = Arc::clone(&actor);
            loom::thread::spawn(move || ask_for_crash(&actor))
        };
        let end = end_cleanly(&actor.state, &actor.trap, from);
        let taken = requester.join().unwrap();
        let queued = actor.queued.load(Ordering::Acquire);
        match end {
            CleanEnd::Stopped => assert!(!taken, "a crash was lost under a clean end"),
            CleanEnd::CrashWaits => {
                assert!(taken && !queued);
                assert_eq!(actor.trap.take(), Some(200));
            }
            CleanEnd::Lost => {
                assert!(taken && queued);
                assert_eq!(actor.trap.take(), Some(200));
            }
        }
        let told = if end == CleanEnd::Stopped {
            TrapRequest::Stopped
        } else {
            TrapRequest::Crashing
        };
        assert_eq!(
            actor.trap.request(212),
            told,
            "a late request misread the end"
        );
    });
}

#[test]
fn loom_a_crash_races_an_idle_actors_end() {
    a_crash_is_published_or_refused(HewActorState::Idle);
}

#[test]
fn loom_a_crash_races_a_stopping_actors_end() {
    a_crash_is_published_or_refused(HewActorState::Stopping);
}
