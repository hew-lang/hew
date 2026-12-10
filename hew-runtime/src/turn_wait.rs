//! What a parked actor turn waits on. Generated code names the wait of each
//! suspension as the turn parks on it; the program-end reports read it back.

use std::sync::atomic::{AtomicBool, AtomicI32, AtomicU64, Ordering};
use std::time::Duration;

use crate::coro_sleep::HewCoroSleep;

/// A wait that generated code names through [`hew_turn_waits`].
#[repr(i32)]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum HewTurnWait {
    /// A wait the reports do not name: a selection, a permit, a generator,
    /// an admission or another actor's start or stop.
    Unnamed = 0,
    /// The reply to a call.
    Reply = 1,
    /// A stream read or write.
    Stream = 2,
    /// An I/O operation or an offloaded call.
    Io = 3,
    /// A task, or every task of a scope.
    Task = 4,
}

/// The tag [`hew_turn_sleeps`] records, beside the [`HewTurnWait`] values.
const SLEEP: i32 = 5;

/// What a parked turn waits on, when its suspension names it.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Wait {
    /// A sleep, and how long it has left when the report is taken.
    Sleep {
        left: Duration,
    },
    Reply,
    Stream,
    Io,
    Task,
}

impl Wait {
    pub(crate) fn text(self) -> String {
        match self {
            Self::Sleep { left } => format!(
                "sleeping, wakes in {}",
                crate::program_end::elapsed_duration(left)
            ),
            Self::Reply => "waiting for a reply".to_owned(),
            Self::Stream => "waiting on a stream".to_owned(),
            Self::Io => "waiting on I/O".to_owned(),
            Self::Task => "waiting for a task".to_owned(),
        }
    }
}

/// The last suspension a native actor's turn parked on: the message it
/// handles and what it waits on. Each park overwrites it.
#[derive(Debug, Default)]
pub(crate) struct TurnRecord {
    message: AtomicI32,
    wait: AtomicI32,
    /// When a sleep ends, on the runtime clock.
    wakes_at_ns: AtomicU64,
    /// The turn parked at a poll and waits to run again: it has yielded, as
    /// a coroutine yields at a safepoint, though its stack stays live.
    yielded: AtomicBool,
}

impl TurnRecord {
    fn park(&self, message: i32, wait: i32, wakes_at_ns: u64) {
        self.message.store(message, Ordering::Relaxed);
        self.wakes_at_ns.store(wakes_at_ns, Ordering::Relaxed);
        self.wait.store(wait, Ordering::Release);
    }

    /// Whether the turn has yielded at a poll and waits to run again.
    pub(crate) fn yielded(&self) -> bool {
        self.yielded.load(Ordering::Acquire)
    }

    /// The message whose turn parked, or `NO_MESSAGE` for a hook.
    pub(crate) fn message(&self) -> i32 {
        self.message.load(Ordering::Relaxed)
    }

    pub(crate) fn wait(&self) -> Option<Wait> {
        Some(match self.wait.load(Ordering::Acquire) {
            SLEEP => Wait::Sleep {
                left: Duration::from_nanos(
                    self.wakes_at_ns
                        .load(Ordering::Relaxed)
                        .saturating_sub(crate::clock::runtime_now_ns()),
                ),
            },
            1 => Wait::Reply,
            2 => Wait::Stream,
            3 => Wait::Io,
            4 => Wait::Task,
            _ => return None,
        })
    }
}

fn record(wait: i32, wakes_at_ns: u64) {
    // SAFETY: a non-null context is the live carrier of the running code.
    let Some(context) = (unsafe { crate::execution_context::current_context().as_ref() }) else {
        return;
    };
    // A task parks on its own; the turn that awaits it records that await.
    if !context.task_wait.is_null() {
        return;
    }
    // SAFETY: the running turn pins its actor; `main` runs on no actor.
    let actor = unsafe { context.actor.as_ref() };
    if let Some(native) = actor.and_then(|actor| actor.native.as_ref()) {
        native
            .turn
            .park(context.actor_message_type, wait, wakes_at_ns);
    }
}

/// Mark the running actor turn as yielded at a poll, or as running again.
pub(crate) fn mark_yielded(yielded: bool) {
    // SAFETY: a non-null context is the live carrier of the running code.
    let Some(context) = (unsafe { crate::execution_context::current_context().as_ref() }) else {
        return;
    };
    // SAFETY: the running turn pins its actor; `main` runs on no actor.
    let actor = unsafe { context.actor.as_ref() };
    if let Some(native) = actor.and_then(|actor| actor.native.as_ref()) {
        native.turn.yielded.store(yielded, Ordering::Release);
    }
}

/// Record the wait of the suspension the running turn is about to park on.
#[no_mangle]
pub extern "C" fn hew_turn_waits(wait: i32) {
    record(wait, 0);
}

/// Record that the running turn is about to park on `sleep`.
///
/// # Safety
/// `sleep` is a live handle from `hew_coro_sleep_new` or
/// `hew_coro_sleep_until_new`.
#[no_mangle]
pub unsafe extern "C" fn hew_turn_sleeps(sleep: *const HewCoroSleep) {
    // SAFETY: the caller lends a live sleep.
    record(SLEEP, unsafe { (*sleep).wakes_at_ns });
}
