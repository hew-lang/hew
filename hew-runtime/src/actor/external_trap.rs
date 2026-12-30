//! The slot through which another thread crashes an actor, and the one
//! decision between that crash and a clean end.
//!
//! A crash asked for from outside waits here until the actor's activation can
//! publish it. An actor that is ending cleanly must not finish beside such a
//! request: it would be recorded as stopped, and nothing would report the
//! crash or restart the actor. So a clean end closes the slot first, and every
//! path to `Stopped` goes through [`end_cleanly`]. A request finds the slot
//! open and is published, or finds it closed and the actor already ended.
//!
//! A request also learns which end the actor comes to, because its caller
//! may have to be told of a crash.
//!
//! The Loom models below compile this file against Loom's atomics.

use super::sync::{AtomicI32, Ordering};
use crate::internal::types::HewActorState;

const EMPTY: i32 = 0;
/// The actor ended cleanly. No trap code takes this value or the next.
const STOPPED: i32 = i32::MIN;
/// The actor's crash left the slot to be published, or ended it directly.
const CRASHED: i32 = i32::MIN + 1;

/// How a request for a crash came out.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum TrapRequest {
    /// The slot holds the request, and the actor ends with it.
    Accepted,
    /// An earlier crash ends the actor.
    Crashing,
    /// The actor ended cleanly first.
    Stopped,
}

/// At most one crash code, first come first served, until the actor ends.
#[derive(Debug)]
#[repr(transparent)]
pub struct ExternalTrap(AtomicI32);

impl ExternalTrap {
    pub(crate) fn new() -> Self {
        Self(AtomicI32::new(EMPTY))
    }

    /// Ask for a crash with `code`. The requester then reads the actor's state
    /// and wakes an idle one. That read, this exchange, the activation's move
    /// to `Idle` and its look at the slot are all `SeqCst`: either the
    /// requester sees `Idle` or the activation sees the crash.
    pub(crate) fn request(&self, code: i32) -> TrapRequest {
        match self
            .0
            .compare_exchange(EMPTY, code, Ordering::SeqCst, Ordering::Acquire)
        {
            Ok(_) => TrapRequest::Accepted,
            Err(STOPPED) => TrapRequest::Stopped,
            Err(_) => TrapRequest::Crashing,
        }
    }

    /// The crash that waits to be published.
    pub(crate) fn code(&self) -> Option<i32> {
        match self.0.load(Ordering::SeqCst) {
            EMPTY | STOPPED | CRASHED => None,
            code => Some(code),
        }
    }

    /// Whether a requested crash ends the actor, published or not, or a crash
    /// of its own has ended it.
    pub(crate) fn is_crash(&self) -> bool {
        !matches!(self.0.load(Ordering::Acquire), EMPTY | STOPPED)
    }

    /// Close the slot of an actor that reached its terminal state.
    pub(crate) fn close(&self, crashed: bool) {
        let end = if crashed { CRASHED } else { STOPPED };
        self.0.store(end, Ordering::Release);
    }

    /// Take the crash that waits, leaving an empty slot open.
    pub(crate) fn take(&self) -> Option<i32> {
        let code = self.code()?;
        self.0
            .compare_exchange(code, CRASHED, Ordering::AcqRel, Ordering::Acquire)
            .ok()
    }

    /// Close an empty slot. False leaves the waiting crash in it.
    fn close_empty(&self) -> bool {
        match self
            .0
            .compare_exchange(EMPTY, STOPPED, Ordering::AcqRel, Ordering::Acquire)
        {
            Ok(_) => true,
            Err(current) => current == STOPPED,
        }
    }

    /// Drop a request the constructor's own failure answers.
    pub(crate) fn discard(&self) {
        self.0.store(EMPTY, Ordering::Release);
    }
}

/// How an attempt to end an actor cleanly came out.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum CleanEnd {
    /// The caller moved the actor to `Stopped` and owns what follows.
    Stopped,
    /// A crash waits in the slot. The actor is left `Stopping`, which only
    /// the caller or a direct trap moves on.
    CrashWaits,
    /// Another thread moved the actor first.
    Lost,
}

/// Move an actor from `from`, `Idle` or `Stopping`, to `Stopped`, unless a
/// crash was asked for first.
pub(crate) fn end_cleanly(state: &AtomicI32, trap: &ExternalTrap, from: HewActorState) -> CleanEnd {
    let advance = |from: HewActorState, to: HewActorState| {
        state
            .compare_exchange(from as i32, to as i32, Ordering::AcqRel, Ordering::Acquire)
            .is_ok()
    };
    // `Stopping` keeps wakes and frees away while the slot is decided.
    if from != HewActorState::Stopping && !advance(from, HewActorState::Stopping) {
        return CleanEnd::Lost;
    }
    if !trap.close_empty() {
        return CleanEnd::CrashWaits;
    }
    if advance(HewActorState::Stopping, HewActorState::Stopped) {
        CleanEnd::Stopped
    } else {
        CleanEnd::Lost
    }
}
