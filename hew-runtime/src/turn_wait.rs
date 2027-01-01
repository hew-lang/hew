//! What a parked actor turn waits on. Generated code names the wait of each
//! suspension as the turn parks on it; the program-end reports read it back.

use std::sync::atomic::{AtomicBool, AtomicI32, AtomicPtr, AtomicU64, Ordering};
use std::time::Duration;

use crate::coro_sleep::HewCoroSleep;
use crate::util::MutexExt;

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
    /// Its name in the Observe protocol.
    pub(crate) fn name(self) -> &'static str {
        match self {
            Self::Sleep { .. } => "sleep",
            Self::Reply => "reply",
            Self::Stream => "stream",
            Self::Io => "io",
            Self::Task => "task",
        }
    }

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
    pub(crate) delivery: crate::actor_caller::Delivery,
    message: AtomicI32,
    wait: AtomicI32,
    /// When a sleep ends, on the runtime clock.
    wakes_at_ns: AtomicU64,
    /// The turn parked at a poll and waits to run again: it has yielded, as
    /// a coroutine yields at a safepoint, though its stack stays live.
    yielded: AtomicBool,
    /// The turn waits in an ordinary function, as a coroutine suspends, and
    /// this signal resumes it. An end of the actor wakes it to observe its
    /// cancellation.
    waiting: std::sync::Mutex<Option<std::sync::Arc<crate::turn_poll::WaitSignal>>>,
    /// A wait-graph cycle report raced ahead of `mark_waiting(Some(signal))`;
    /// the next `mark_waiting` consumes this latch and wakes immediately.
    cycle_wake_pending: AtomicBool,
    /// The run whose stack holds the waiting turn, for a debugger.
    run: AtomicPtr<()>,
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

    /// Whether the turn waits in an ordinary function on something to wake
    /// it, as a suspended turn does.
    pub(crate) fn waiting(&self) -> bool {
        self.waiting.lock_or_recover().is_some()
    }

    /// Where the registers of the waiting turn are saved, or null when it
    /// does not wait or waits on its thread's own stack.
    pub(crate) fn parked_stack(&self) -> *const u8 {
        let waiting = self.waiting.lock_or_recover();
        let run = self.run.load(Ordering::Relaxed);
        if waiting.is_none() || run.is_null() {
            return std::ptr::null();
        }
        // SAFETY: a turn clears `waiting` before it goes on, which the lock
        // holds up, so the run it waits in has not finished.
        unsafe { crate::fiber::parked_stack(run) }
    }

    /// Wake the turn if it waits, so that it observes an end of its actor.
    pub(crate) fn wake_waiting(&self) {
        let signal = self.waiting.lock_or_recover().clone();
        if let Some(signal) = signal {
            signal.wake();
        }
    }

    /// Wake a stackful handler turn for a confirmed wait-graph cycle report.
    /// If the report arrives between `hew_actor_wait_edge_pending` and
    /// `mark_waiting(Some(signal))`, latch `cycle_wake_pending` under the
    /// `waiting` lock so `mark_waiting` wakes the signal before parking.
    pub(crate) fn wake_for_cycle_report(&self) {
        let signal = {
            let waiting = self.waiting.lock_or_recover();
            if let Some(signal) = waiting.as_ref() {
                Some(std::sync::Arc::clone(signal))
            } else {
                self.cycle_wake_pending.store(true, Ordering::Release);
                None
            }
        };
        if let Some(signal) = signal {
            signal.wake();
        }
    }

    pub(crate) fn clear_cycle_wake_pending(&self) {
        self.cycle_wake_pending.store(false, Ordering::Relaxed);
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
    // A task parks on its own; the turn that awaits it records that await.
    if let Some(carrier) = turn_carrier() {
        if let Some(native) = carrier_actor(carrier).native.as_ref() {
            native
                .turn
                .park(carrier.actor_message_type, wait, wakes_at_ns);
        }
    }
}

/// Mark the running actor turn as yielded at a poll, or as running again.
pub(crate) fn mark_yielded(yielded: bool) {
    if let Some(native) = turn_actor().and_then(|actor| actor.native.as_ref()) {
        native.turn.yielded.store(yielded, Ordering::Release);
    }
}

/// Mark the running actor turn as waiting on `signal`, or as running again.
/// A task's wait is its own: the turn that awaits it is marked for that.
pub(crate) fn mark_waiting(signal: Option<std::sync::Arc<crate::turn_poll::WaitSignal>>) {
    let Some(actor) = turn_actor() else {
        return;
    };
    if let Some(native) = actor.native.as_ref() {
        let wake_now = {
            let mut waiting = native.turn.waiting.lock_or_recover();
            native
                .turn
                .run
                .store(crate::fiber::current_run(), Ordering::Relaxed);
            let pending = if signal.is_some() {
                native.turn.cycle_wake_pending.swap(false, Ordering::AcqRel)
            } else {
                false
            };
            let wake_target = if pending { signal.clone() } else { None };
            *waiting = signal;
            wake_target
        };
        if let Some(signal) = wake_now {
            signal.wake();
        }
        return;
    }
    // A runtime-driven turn, such as a supervisor's restart running a
    // child's construction, has no turn record of its own.
    let mut waiting = RUNTIME_TURNS_WAITING.lock_or_recover();
    let address = std::ptr::from_ref(actor) as usize;
    if signal.is_some() {
        waiting.insert(address);
    } else {
        waiting.remove(&address);
    }
}

/// Runtime-driven actor turns waiting in generated code they run.
static RUNTIME_TURNS_WAITING: std::sync::Mutex<std::collections::BTreeSet<usize>> =
    std::sync::Mutex::new(std::collections::BTreeSet::new());

/// Whether `actor`'s turn waits in an ordinary function, parked or blocked.
pub(crate) fn turn_waiting(actor: &crate::actor::HewActor) -> bool {
    match actor.native.as_ref() {
        Some(native) => native.turn.waiting(),
        None => RUNTIME_TURNS_WAITING
            .lock_or_recover()
            .contains(&(std::ptr::from_ref(actor) as usize)),
    }
}

/// Clear any latched cycle-report wake on the running actor turn when it ends.
pub(crate) fn clear_cycle_wake_pending() {
    if let Some(native) = turn_actor().and_then(|actor| actor.native.as_ref()) {
        native.turn.clear_cycle_wake_pending();
    }
}

/// The actor whose handler turn runs this code, if any: not a task's.
pub(crate) fn turn_actor<'a>() -> Option<&'a crate::actor::HewActor> {
    turn_carrier().map(carrier_actor)
}

/// The carrier of the actor turn that runs this code, if any: not a task's.
/// A runtime call that runs generated code under a carrier of its own, such
/// as a supervisor's child construction, still belongs to that turn.
fn turn_carrier<'a>() -> Option<&'a crate::execution_context::HewExecutionContext> {
    let mut context = crate::execution_context::current_context();
    // SAFETY: each installed carrier is live and keeps the one it replaced
    // live until it is restored.
    while let Some(carrier) = unsafe { context.as_ref() } {
        if !carrier.task_wait.is_null() {
            return None;
        }
        if !carrier.actor.is_null() {
            return Some(carrier);
        }
        context = carrier.prev_context;
    }
    None
}

fn carrier_actor<'a>(
    carrier: &crate::execution_context::HewExecutionContext,
) -> &'a crate::actor::HewActor {
    // SAFETY: the running turn pins its actor for its whole dispatch, and
    // `turn_carrier` returns only carriers with one.
    unsafe { &*carrier.actor }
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
