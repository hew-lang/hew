//! Operations a `wasm32` library completes from a message its host delivers.
//!
//! The guest has one thread, so nothing completes while its code runs. The
//! driver calls the library's pump when it has nothing ready, and the pump
//! blocks in the host until a message or the driver's next timer is due.

use std::any::Any;
use std::sync::{Arc, Mutex, OnceLock};
use std::time::Duration;

use super::{AsyncIoStatus, HewAsyncIo, IoFailure, IoValue, State};
use crate::util::MutexExt;
use crate::wake::HewWaker;

/// The errno for refused admission or a listener that closed its pending accept.
pub const CANCELLED_ERRNO: i32 = crate::stream_error::CANCELLED_ERRNO;

/// The errno for an operation whose deadline ended it.
pub const TIMED_OUT_ERRNO: i32 = libc::ETIMEDOUT;

/// Waits up to the given time for host messages and delivers them.
pub type Pump = fn(Option<Duration>);

static PUMP: OnceLock<Pump> = OnceLock::new();
static WAITING: Mutex<Vec<(Arc<HewAsyncIo>, OperationKind)>> = Mutex::new(Vec::new());

/// Install the function that receives host messages. Later calls change nothing.
pub fn install_pump(pump: Pump) {
    let _ = PUMP.set(pump);
}

/// Whether the program has used the host's network.
pub(crate) fn has_pump() -> bool {
    PUMP.get().is_some()
}

/// What a shutdown request does to an operation.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum OperationKind {
    /// Works on a connection its caller holds.
    Socket,
    /// Opens a connection.
    Connect,
    /// Admits connections; a request ends its wait and refuses later ones.
    Listener,
}

/// The message of an operation a shutdown request refused.
#[must_use]
pub fn refusal_message(operation: &str) -> String {
    format!("{operation}: cancelled by a shutdown request")
}

/// Whether a shutdown request refuses a new listener.
#[must_use]
pub fn refuses_new_work() -> bool {
    crate::program_end::is_requested()
}

/// An operation the host answers.
pub struct LibraryOperation<T> {
    operation: Arc<HewAsyncIo>,
    result: std::marker::PhantomData<fn(T)>,
}

impl<T> Clone for LibraryOperation<T> {
    fn clone(&self) -> Self {
        Self {
            operation: Arc::clone(&self.operation),
            result: std::marker::PhantomData,
        }
    }
}

impl<T> std::fmt::Debug for LibraryOperation<T> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("LibraryOperation").finish_non_exhaustive()
    }
}

fn is_pending(operation: &HewAsyncIo) -> bool {
    operation.state.lock().status() == AsyncIoStatus::Pending
}

impl<T: Any + Send> LibraryOperation<T> {
    /// Report `value`, unless the operation already ended.
    pub fn complete(&self, value: T) {
        self.operation
            .complete(Ok(IoValue::Library(Box::new(value))));
    }

    /// Whether nothing has ended the operation yet.
    #[must_use]
    pub fn is_pending(&self) -> bool {
        is_pending(&self.operation)
    }
}

fn remaining(operation: &HewAsyncIo) -> Option<Duration> {
    operation
        .cap
        .remaining()
        .map(|ns| Duration::from_nanos(ns.max(0).cast_unsigned()))
}

/// Start an operation that `start` completes at once or hands to the host.
///
/// # Safety
/// `waker` is null or a live borrowed descriptor for this call.
pub unsafe fn start_operation<T: Any + Send>(
    waker: *const HewWaker,
    kind: OperationKind,
    start: impl FnOnce(LibraryOperation<T>),
) -> *const HewAsyncIo {
    // SAFETY: the caller lends the descriptor through submission.
    let operation = unsafe { HewAsyncIo::new(waker) };
    if operation.admit() {
        if kind == OperationKind::Listener {
            crate::program_end::note_main_takes_part();
        }
        if kind == OperationKind::Listener && refuses_new_work() {
            operation.complete(Err(refused("accept")));
        } else {
            start(LibraryOperation {
                operation: Arc::clone(&operation),
                result: std::marker::PhantomData,
            });
            if is_pending(&operation) {
                WAITING
                    .lock_or_recover()
                    .push((Arc::clone(&operation), kind));
            }
        }
    }
    Arc::into_raw(operation)
}

fn refused(operation: &str) -> IoFailure {
    IoFailure {
        kind: crate::stream_error::IO_ERROR_KIND_CANCELLED,
        errno: CANCELLED_ERRNO,
        message: refusal_message(operation),
        trap: None,
    }
}

/// Transfer a library result to its matching resume adapter.
///
/// # Safety
/// `operation` is a live operation submitted with result type `T`.
///
/// # Panics
/// Never: the result type is checked before it is taken.
pub unsafe fn take_library_result<T: Any + Send>(operation: *const HewAsyncIo) -> Option<T> {
    // SAFETY: the caller lends its live operation reference.
    let operation = unsafe { operation.as_ref() }?;
    let result = {
        let mut state = operation.state.lock();
        if !matches!(&*state, State::Ready(Ok(IoValue::Library(value))) if value.is::<T>()) {
            return None;
        }
        std::mem::replace(&mut *state, State::Taken)
    };
    let State::Ready(Ok(IoValue::Library(value))) = result else {
        unreachable!("library result checked under its state lock")
    };
    value.downcast().ok().map(|value| *value)
}

/// End what a deadline or a shutdown request ended. Returns whether the host
/// can still answer anything.
pub(crate) fn host_can_answer() -> bool {
    let mut waiting = std::mem::take(&mut *WAITING.lock_or_recover());
    waiting.retain(|(operation, kind)| {
        if *kind == OperationKind::Listener && refuses_new_work() {
            operation.complete(Err(refused("accept")));
        } else if remaining(operation).is_some_and(|left| left.is_zero()) {
            operation.complete(Err(IoFailure::timed_out()));
        }
        is_pending(operation)
    });
    let mut current = WAITING.lock_or_recover();
    waiting.append(&mut current);
    *current = waiting;
    !current.is_empty()
}

/// Wait in the host until it answers, a deadline passes or `max_wait` is over.
pub(crate) fn wait_for_host(max_wait: Duration) {
    let nearest = WAITING
        .lock_or_recover()
        .iter()
        .filter_map(|(operation, _)| remaining(operation))
        .min();
    if let Some(pump) = PUMP.get() {
        let wait = nearest.map_or(max_wait, |nearest| nearest.min(max_wait));
        pump((wait != Duration::MAX).then_some(wait));
    }
    let _ = host_can_answer();
}
