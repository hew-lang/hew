//! Owned socket jobs supplied by native standard-library crates.

use std::any::Any;
use std::ffi::c_void;
use std::net::{Shutdown, TcpStream};
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex};

use super::{HewAsyncIo, IoFailure, IoProducer, IoValue, State};
use crate::shutdown::HostSource;
use crate::util::MutexExt;
use crate::wake::HewWaker;

pub use crate::program_end::CloseObserver;
pub use crate::reactor::{stop_listening, Listener};

/// Whether a shutdown request refuses new work to the running code: a
/// connection or listener the process root would start.
#[must_use]
pub fn refuses_new_work() -> bool {
    crate::shutdown::refuses_new_root_work()
}

/// Whether a shutdown request stopped listeners admitting connections.
#[must_use]
pub fn listeners_closed() -> bool {
    crate::reactor::listener_admission_closed()
}

/// The errno for refused admission or a listener that closed its pending accept.
pub const CANCELLED_ERRNO: i32 = crate::stream_error::CANCELLED_ERRNO;

/// The native socket timeout code used by operation failures.
pub const TIMED_OUT_ERRNO: i32 = crate::transport::etimedout_errno();

/// The message of an operation a shutdown request refused.
#[must_use]
pub fn refusal_message(operation: &str) -> String {
    crate::shutdown::refusal_message(operation)
}

/// Cancellation shared with a native socket operation. Only an owned
/// connection attempt or a send publishes its socket.
#[derive(Default)]
pub struct SocketCancellation {
    cap: crate::request_deadline::RequestDeadline,
    cancelled: AtomicBool,
    socket: Mutex<Option<TcpStream>>,
    listener: bool,
    /// Runs on caller cancellation. A listener also interrupts at Close.
    interrupt: Mutex<Option<Arc<dyn Fn() + Send + Sync>>>,
}

impl std::fmt::Debug for SocketCancellation {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("SocketCancellation")
            .field("cancelled", &self.cancelled)
            .field("listener", &self.listener)
            .finish_non_exhaustive()
    }
}

impl SocketCancellation {
    pub(super) fn with_cap(cap: crate::request_deadline::RequestDeadline) -> Self {
        Self {
            cap,
            ..Self::default()
        }
    }

    /// The budget still available to the next blocking syscall, even if
    /// timer dispatch has yet to catch up with the runtime clock.
    #[must_use]
    pub fn remaining(&self) -> Option<std::time::Duration> {
        self.cap
            .remaining()
            .map(|ns| std::time::Duration::from_nanos(ns.cast_unsigned()))
    }

    /// Publish an owned connection before starting its TLS handshake.
    /// Borrowed operations observe cancellation without shutting down the socket.
    ///
    /// # Errors
    /// Returns an error if cloning fails or cancellation already won.
    pub fn bind(&self, socket: &TcpStream) -> std::io::Result<()> {
        let socket = socket.try_clone()?;
        let mut current = self.socket.lock_or_recover();
        if self.is_explicitly_cancelled() {
            let _ = socket.shutdown(Shutdown::Both);
            return Err(std::io::Error::new(
                std::io::ErrorKind::Interrupted,
                "socket operation cancelled",
            ));
        }
        if self.is_timed_out() {
            let _ = socket.shutdown(Shutdown::Both);
            return Err(std::io::Error::new(
                std::io::ErrorKind::TimedOut,
                "socket operation timed out",
            ));
        }
        *current = Some(socket);
        Ok(())
    }

    /// Whether the operation's captured deadline has expired.
    #[must_use]
    pub fn is_timed_out(&self) -> bool {
        self.cap.expired()
    }

    /// Whether the caller explicitly cancelled this operation (or listener
    /// admission closed), independent of deadline expiry.
    #[must_use]
    pub fn is_explicitly_cancelled(&self) -> bool {
        self.cancelled.load(Ordering::Acquire)
            || (self.listener && crate::reactor::listener_admission_closed())
    }

    /// Whether the owning native request has been cancelled.
    #[must_use]
    pub fn is_cancelled(&self) -> bool {
        self.is_explicitly_cancelled() || self.cap.expired()
    }

    /// Run `interrupt` on caller cancellation. Listener operations also
    /// interrupt at Close. Run immediately if already interrupted. The callback
    /// must not block.
    pub fn on_interrupt(&self, interrupt: impl Fn() + Send + Sync + 'static) {
        let interrupt: Arc<dyn Fn() + Send + Sync> = Arc::new(interrupt);
        *self.interrupt.lock_or_recover() = Some(Arc::clone(&interrupt));
        if self.is_cancelled() {
            interrupt();
        }
    }

    #[cfg(all(test, unix))]
    pub(super) fn has_interrupt(&self) -> bool {
        self.interrupt.lock_or_recover().is_some()
    }

    fn interrupt(&self) {
        let interrupt = self.interrupt.lock_or_recover().clone();
        if let Some(interrupt) = interrupt {
            interrupt();
        }
    }

    pub(super) fn cancel(&self) {
        self.cancelled.store(true, Ordering::Release);
        let socket = self.socket.lock_or_recover().take();
        if let Some(socket) = socket {
            let _ = socket.shutdown(Shutdown::Both);
        }
        self.interrupt();
    }
}

/// An operation a native library completes from a thread of its own, or from
/// its event loop.
pub struct LibraryOperation<T> {
    shared: Arc<OperationOwner>,
    result: std::marker::PhantomData<fn(T)>,
}

struct OperationOwner {
    operation: IoProducer,
    cancel: Arc<SocketCancellation>,
    /// Completing it wakes its caller.
    _source: HostSource,
}

impl Drop for OperationOwner {
    fn drop(&mut self) {
        // An interrupt installed after expiry can drop the last receipt
        // before the timer callback has published its result.
        let failure = if self.cancel.is_timed_out() {
            IoFailure::timed_out()
        } else {
            IoFailure::invalid("native operation was abandoned")
        };
        self.operation.complete(Err(failure));
        self.release();
    }
}

impl OperationOwner {
    /// Neither its wait nor what interrupts it outlives the operation.
    fn release(&self) {
        self.cancel.interrupt.lock_or_recover().take();
    }
}

impl<T> Clone for LibraryOperation<T> {
    fn clone(&self) -> Self {
        Self {
            shared: Arc::clone(&self.shared),
            result: std::marker::PhantomData,
        }
    }
}

impl<T> std::fmt::Debug for LibraryOperation<T> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("LibraryOperation").finish_non_exhaustive()
    }
}

impl<T: Any + Send> LibraryOperation<T> {
    /// Report `value`, unless the operation already ended.
    pub fn complete(&self, value: T) {
        let owner = &self.shared;
        owner
            .operation
            .complete(Ok(IoValue::Library(Box::new(value))));
        owner.release();
    }

    /// Check the captured deadline again immediately before starting work.
    /// Expiry can invoke interruption callbacks, so callers must release
    /// locks shared with those callbacks first.
    #[must_use]
    pub fn can_start(&self) -> bool {
        self.shared.operation.can_start()
    }

    /// Whether nothing has ended the operation yet.
    #[must_use]
    pub fn is_pending(&self) -> bool {
        self.shared.operation.is_pending()
    }

    /// Run `interrupt` on caller cancellation. Listener operations also
    /// interrupt at Close. Run immediately if already interrupted. The callback
    /// must not block.
    pub fn on_interrupt(&self, interrupt: impl Fn(&Self) + Send + Sync + 'static) {
        let shared = Arc::downgrade(&self.shared);
        self.shared.cancel.on_interrupt(move || {
            if let Some(shared) = shared.upgrade() {
                interrupt(&Self {
                    shared,
                    result: std::marker::PhantomData,
                });
            }
        });
    }
}

/// Start an operation that `start` hands to the library's own threads, which
/// complete it there. It ends by itself when a shutdown request refuses it.
///
/// # Safety
/// `waker` is null or a live borrowed descriptor for this call.
pub unsafe fn start_operation<T: Any + Send>(
    waker: *const HewWaker,
    kind: OperationKind,
    start: impl FnOnce(LibraryOperation<T>),
) -> *const HewAsyncIo {
    // SAFETY: the caller lends the descriptor through submission.
    let (operation, admitted) = unsafe { begin(waker, kind) };
    if let Some(cancel) = admitted {
        start(LibraryOperation {
            shared: Arc::new(OperationOwner {
                operation: IoProducer::new(Arc::clone(&operation)),
                cancel,
                _source: HostSource::register(),
            }),
            result: std::marker::PhantomData,
        });
    }
    Arc::into_raw(operation)
}

/// Submit blocking work that answers a wait to the shared pool. The wait is
/// over once its caller gives up: `run` may see
/// that its operation is no longer pending, and what it returns is dropped.
///
/// # Safety
/// `waker` is null or a live borrowed descriptor for this call.
pub unsafe fn submit_blocking_job<F, T>(
    waker: *const HewWaker,
    kind: OperationKind,
    run: F,
) -> *const HewAsyncIo
where
    F: FnOnce(&LibraryOperation<T>) -> T + Send + 'static,
    T: Any + Send,
{
    // SAFETY: this forwards the caller's borrowed waker and owned inputs.
    unsafe {
        start_operation(waker, kind, |operation: LibraryOperation<T>| {
            let Some(pool) = crate::blocking_pool::shared_blocking_pool_opt() else {
                return;
            };
            let job = Box::new(BlockingJob { operation, run });
            // An operation whose job goes unsubmitted ends as it is dropped.
            let _ = crate::blocking_pool::submit_waiting_owned(pool, run_blocking_job::<F, T>, job);
        })
    }
}

struct BlockingJob<F, T> {
    operation: LibraryOperation<T>,
    run: F,
}

unsafe extern "C" fn run_blocking_job<F, T>(context: *mut c_void)
where
    F: FnOnce(&LibraryOperation<T>) -> T + Send + 'static,
    T: Any + Send,
{
    // SAFETY: successful pool admission transfers this unique job to one call.
    let BlockingJob { operation, run } =
        *unsafe { Box::from_raw(context.cast::<BlockingJob<F, T>>()) };
    if !operation.can_start() {
        return;
    }
    if let Some(detach) = crate::blocking_pool::Detach::current() {
        operation.shared.operation.produced_by(detach);
    }
    match std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| run(&operation))) {
        Ok(value) => {
            crate::blocking_pool::job_finishing();
            operation.complete(value);
        }
        Err(payload) => crate::util::quarantine_panic_payload(payload),
    }
}

struct Job<F> {
    operation: IoProducer,
    cancel: Arc<SocketCancellation>,
    run: F,
}

unsafe extern "C" fn run_job<F, T>(context: *mut c_void)
where
    F: FnOnce(&Arc<SocketCancellation>) -> T + Send + 'static,
    T: Any + Send,
{
    // SAFETY: successful pool admission transfers this unique job to one call.
    let Job {
        operation,
        cancel,
        run,
    } = *unsafe { Box::from_raw(context.cast::<Job<F>>()) };
    if !operation.can_start() {
        return;
    }
    if let Some(detach) = crate::blocking_pool::Detach::current() {
        operation.produced_by(detach);
    }
    let result = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| run(&cancel)))
        .map(|result| IoValue::Library(Box::new(result)))
        .map_err(|payload| {
            crate::util::quarantine_panic_payload(payload);
            IoFailure::invalid("native socket operation panicked")
        });
    crate::blocking_pool::job_finishing();
    if cancel.listener && listeners_closed() {
        operation.complete(Err(IoFailure::shutting_down("accept")));
    }
    operation.complete(result);
}

/// Submit an operation on a socket its caller holds to the shared pool.
///
/// The job owns all inputs and its undelivered result. Cancellation interrupts
/// its published socket and permits the caller to resume without lending any
/// storage to work that remains blocked in address resolution.
///
/// # Safety
/// `waker` is null or a live borrowed descriptor for this call.
///
/// # Panics
/// Panics if a newly created, unpublished operation is already shared.
pub unsafe fn submit_socket_job<F, T>(waker: *const HewWaker, run: F) -> *const HewAsyncIo
where
    F: FnOnce(&Arc<SocketCancellation>) -> T + Send + 'static,
    T: Any + Send,
{
    // SAFETY: this forwards the caller's borrowed waker and owned inputs.
    unsafe { submit_job(waker, run, OperationKind::Socket) }
}

/// Submit a new connection to the shared pool: new work, which a shutdown
/// request refuses to the process root.
///
/// # Safety
/// `waker` is null or a live borrowed descriptor for this call.
///
/// # Panics
/// Panics if a newly created, unpublished operation is already shared.
pub unsafe fn submit_connect_job<F, T>(waker: *const HewWaker, run: F) -> *const HewAsyncIo
where
    F: FnOnce(&Arc<SocketCancellation>) -> T + Send + 'static,
    T: Any + Send,
{
    // SAFETY: this forwards the caller's borrowed waker and owned inputs.
    unsafe { submit_job(waker, run, OperationKind::Connect) }
}

/// Submit a native accept governed by the reactor's listener admission.
/// Closing admission cancels the wait and wakes its caller, including a process
/// root. Existing connections continue using ordinary socket jobs.
///
/// # Safety
/// `waker` is null or a live borrowed descriptor for this call.
///
/// # Panics
/// Panics if a newly created, unpublished operation is already shared.
pub unsafe fn submit_listener_job<F, T>(waker: *const HewWaker, run: F) -> *const HewAsyncIo
where
    F: FnOnce(&Arc<SocketCancellation>) -> T + Send + 'static,
    T: Any + Send,
{
    // SAFETY: this forwards the caller's borrowed waker and owned inputs.
    unsafe { submit_job(waker, run, OperationKind::Listener) }
}

/// What a shutdown request does to a native operation.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum OperationKind {
    /// Works on a connection its caller holds.
    Socket,
    /// Opens a connection; a request refuses it to the process root and lets
    /// one that started finish.
    Connect,
    /// Admits connections; a request ends its wait and refuses later ones.
    Listener,
}

/// A new operation, and its cancellation unless a shutdown request refused it.
///
/// # Safety
/// `waker` is null or a live borrowed descriptor for this call.
unsafe fn begin(
    waker: *const HewWaker,
    kind: OperationKind,
) -> (Arc<HewAsyncIo>, Option<Arc<SocketCancellation>>) {
    // SAFETY: the caller lends the descriptor through submission.
    let mut operation = unsafe { HewAsyncIo::new(waker) };
    let cancel = Arc::new(SocketCancellation {
        cap: operation.cap,
        listener: kind == OperationKind::Listener,
        ..SocketCancellation::default()
    });
    // The operation has not been published or cloned yet.
    Arc::get_mut(&mut operation)
        .expect("unpublished socket operation")
        .native
        .socket_cancel = Some(Arc::clone(&cancel));
    if !operation.admit() {
        return (operation, None);
    }
    if kind == OperationKind::Listener {
        crate::program_end::note_main_takes_part();
    }
    if kind == OperationKind::Listener && (listeners_closed() || refuses_new_work()) {
        operation.complete(Err(IoFailure::shutting_down("accept")));
        return (operation, None);
    }
    if kind == OperationKind::Connect && refuses_new_work() {
        operation.complete(Err(IoFailure::shutting_down("native socket connection")));
        return (operation, None);
    }
    if kind == OperationKind::Listener {
        let weak = Arc::downgrade(&operation);
        let observer = CloseObserver::new(move || {
            if let Some(operation) = weak.upgrade() {
                operation.complete(Err(IoFailure::shutting_down("accept")));
                if let Some(cancel) = &operation.native.socket_cancel {
                    cancel.interrupt();
                }
            }
        });
        operation.cleanup.lock_or_recover().close_observer = Some(observer);
        if !operation.can_start() {
            return (operation, None);
        }
    }
    (operation, Some(cancel))
}

unsafe fn submit_job<F, T>(waker: *const HewWaker, run: F, kind: OperationKind) -> *const HewAsyncIo
where
    F: FnOnce(&Arc<SocketCancellation>) -> T + Send + 'static,
    T: Any + Send,
{
    // SAFETY: the caller lends the descriptor through submission.
    let (operation, admitted) = unsafe { begin(waker, kind) };
    let Some(cancel) = admitted else {
        return Arc::into_raw(operation);
    };
    let Some(pool) = crate::blocking_pool::shared_blocking_pool_opt() else {
        operation.complete(Err(IoFailure::invalid(
            "native socket operation requires an installed runtime",
        )));
        return Arc::into_raw(operation);
    };
    let job = Box::new(Job {
        operation: IoProducer::new(Arc::clone(&operation)),
        cancel,
        run,
    });
    // SAFETY: the job owns all inputs and successful admission transfers it.
    let submission =
        unsafe { crate::blocking_pool::submit_waiting_owned(pool, run_job::<F, T>, job) };
    if let Err(job) = submission {
        drop(job);
        operation.complete(Err(IoFailure::invalid(
            "native socket operation pool could not accept work",
        )));
    }
    Arc::into_raw(operation)
}

/// Transfer a library result to its matching resume adapter.
///
/// # Safety
/// `operation` is a live operation submitted with result type `T`.
pub unsafe fn take_library_result<T: Any + Send>(operation: *const HewAsyncIo) -> Option<T> {
    // SAFETY: the caller lends its live operation reference.
    let operation = unsafe { operation.as_ref() }?;
    let result = {
        let mut state = operation.state.lock_or_recover();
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
