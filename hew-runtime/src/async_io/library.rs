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

/// A wait a native library makes. The shutdown request that takes effect while
/// it is parked ends it; a wait that begins later runs as before.
#[derive(Default)]
pub struct LibraryWait(Option<Arc<ParkedWait>>);

struct ParkedWait {
    ended: AtomicBool,
    /// The process root made it, not an actor or task.
    root: bool,
    wake: Box<dyn Fn() + Send + Sync>,
}

impl std::fmt::Debug for LibraryWait {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_tuple("LibraryWait").field(&self.ended()).finish()
    }
}

static PARKED_WAITS: Mutex<Vec<Arc<ParkedWait>>> = Mutex::new(Vec::new());

std::thread_local! {
    /// What submitted the job this pool thread runs.
    static SUBMITTER: std::cell::Cell<Option<Submitter>> = const { std::cell::Cell::new(None) };
}

/// The code that waits for a pool job. A wait the job makes is its wait, and
/// began when it submitted the job.
#[derive(Clone, Copy, Debug)]
pub(crate) struct Submitter {
    root: bool,
    after_close: bool,
}

impl Submitter {
    /// The running code, or what the running job answers to.
    pub(crate) fn current() -> Self {
        SUBMITTER.get().unwrap_or_else(|| Self {
            root: crate::coro_root::current_context_is_process_root(),
            after_close: crate::program_end::request_took_effect(),
        })
    }

    /// Run a pool job that it submitted.
    pub(crate) fn run<R>(self, job: impl FnOnce() -> R) -> R {
        struct Restore(Option<Submitter>);
        impl Drop for Restore {
            fn drop(&mut self) {
                SUBMITTER.set(self.0);
            }
        }
        let _restore = Restore(SUBMITTER.replace(Some(self)));
        job()
    }
}

impl LibraryWait {
    /// Begin a wait on behalf of the running code. `wake` makes the wait look at
    /// [`Self::ended`] again; it must not block.
    #[must_use]
    pub fn begin(wake: impl Fn() + Send + Sync + 'static) -> Self {
        let mut parked = PARKED_WAITS.lock_or_recover();
        let submitter = Submitter::current();
        if submitter.after_close {
            return Self(None);
        }
        // A request may take effect before the submitter's job runs.
        let ended = crate::program_end::request_took_effect();
        let wait = Arc::new(ParkedWait {
            ended: AtomicBool::new(ended),
            root: submitter.root,
            wake: Box::new(wake),
        });
        if !ended {
            parked.push(Arc::clone(&wait));
        }
        drop(parked);
        if ended {
            (wait.wake)();
        }
        Self(Some(wait))
    }

    /// Whether a shutdown request had taken effect when it began.
    #[must_use]
    pub fn began_after_close(&self) -> bool {
        self.0.is_none()
    }

    /// Whether a shutdown request ended this wait.
    #[must_use]
    pub fn ended(&self) -> bool {
        self.0
            .as_ref()
            .is_some_and(|wait| wait.ended.load(Ordering::Acquire))
    }
}

impl Drop for LibraryWait {
    fn drop(&mut self) {
        if let Some(wait) = &self.0 {
            PARKED_WAITS
                .lock_or_recover()
                .retain(|parked| !Arc::ptr_eq(parked, wait));
        }
    }
}

/// Whether a library wait is parked.
#[cfg(test)]
pub(crate) fn has_parked_waits() -> bool {
    !PARKED_WAITS.lock_or_recover().is_empty()
}

/// End every library wait parked when a shutdown request takes effect. Returns
/// whether the process root was parked on one.
pub(crate) fn end_parked_waits() -> bool {
    let parked = std::mem::take(&mut *PARKED_WAITS.lock_or_recover());
    for wait in &parked {
        wait.ended.store(true, Ordering::Release);
        (wait.wake)();
    }
    parked.iter().any(|wait| wait.root)
}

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

/// The errno of an operation a shutdown request refused or ended.
pub const CANCELLED_ERRNO: i32 = crate::stream_error::CANCELLED_ERRNO;

/// The message of an operation a shutdown request refused.
#[must_use]
pub fn refusal_message(operation: &str) -> String {
    crate::shutdown::refusal_message(operation)
}

/// Cancellation shared with a native socket operation. Only an owned
/// connection attempt or a send publishes its socket.
#[derive(Default)]
pub struct SocketCancellation {
    cancelled: AtomicBool,
    socket: Mutex<Option<TcpStream>>,
    /// The published socket belongs to a send, which waits while its peer has
    /// not taken what was sent.
    sends: AtomicBool,
    listener: bool,
    /// The operation's own wait, for as long as its job runs.
    wait: Mutex<LibraryWait>,
    /// The job stopped waiting because a shutdown request ended the wait.
    stopped_waiting: AtomicBool,
    /// Runs when the caller gives up or a shutdown request takes effect.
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
    /// Publish an owned connection before starting its TLS handshake.
    /// Borrowed operations observe cancellation without shutting down the socket.
    ///
    /// # Errors
    /// Returns an error if cloning fails or cancellation already won.
    pub fn bind(&self, socket: &TcpStream) -> std::io::Result<()> {
        let socket = socket.try_clone()?;
        let mut current = self.socket.lock_or_recover();
        if self.is_cancelled() {
            let _ = socket.shutdown(Shutdown::Both);
            return Err(std::io::Error::new(
                std::io::ErrorKind::Interrupted,
                "socket operation cancelled",
            ));
        }
        *current = Some(socket);
        Ok(())
    }

    /// Publish the connection a send writes to. A shutdown request interrupts
    /// it there if the send waits for the peer.
    ///
    /// # Errors
    /// Returns an error if cloning fails or cancellation already won.
    pub fn bind_send(&self, socket: &TcpStream) -> std::io::Result<()> {
        self.sends.store(true, Ordering::Release);
        self.bind(socket)
    }

    /// Whether the owning native request has been cancelled.
    #[must_use]
    pub fn is_cancelled(&self) -> bool {
        self.cancelled.load(Ordering::Acquire)
            || self.stopped_waiting.load(Ordering::Acquire)
            || (self.listener && crate::reactor::listener_admission_closed())
    }

    /// Whether a shutdown request ended this operation's wait. A job asks
    /// where it would block, so one that can still progress completes; an
    /// answer of true is final.
    #[must_use]
    pub fn wait_ended(&self) -> bool {
        let ended = self.wait.lock_or_recover().ended();
        if ended {
            self.stopped_waiting.store(true, Ordering::Release);
        }
        ended
    }

    /// A shutdown request ended the wait: interrupt a send that its peer holds
    /// up, which cannot look for itself.
    fn interrupt_parked_send(&self) {
        if !self.sends.load(Ordering::Acquire) {
            return;
        }
        let socket = self.socket.lock_or_recover();
        if let Some(socket) = socket.as_ref() {
            if !crate::reactor::socket_writable(socket) {
                self.stopped_waiting.store(true, Ordering::Release);
                let _ = socket.shutdown(Shutdown::Both);
            }
        }
    }

    /// Run `interrupt` when the caller gives up or a shutdown request takes
    /// effect, at once if either has happened. It must not block.
    pub fn on_interrupt(&self, interrupt: impl Fn() + Send + Sync + 'static) {
        let interrupt: Arc<dyn Fn() + Send + Sync> = Arc::new(interrupt);
        *self.interrupt.lock_or_recover() = Some(Arc::clone(&interrupt));
        if self.is_cancelled() || self.wait.lock_or_recover().ended() {
            interrupt();
        }
    }

    fn interrupt(&self) {
        let interrupt = self.interrupt.lock_or_recover().clone();
        if let Some(interrupt) = interrupt {
            interrupt();
        }
    }

    fn describe(&self) -> &'static str {
        if self.listener {
            "native listener"
        } else {
            "native socket"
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
        self.operation
            .complete(Err(IoFailure::invalid("native operation was abandoned")));
        self.release();
    }
}

impl OperationOwner {
    /// Neither its wait nor what interrupts it outlives the operation.
    fn release(&self) {
        let wait = std::mem::take(&mut *self.cancel.wait.lock_or_recover());
        let interrupt = self.cancel.interrupt.lock_or_recover().take();
        drop((wait, interrupt));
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

    /// Report that a shutdown request ended the wait.
    pub fn end_by_shutdown(&self) {
        let owner = &self.shared;
        owner
            .operation
            .complete(Err(IoFailure::ended_by_shutdown(owner.cancel.describe())));
        owner.release();
    }

    /// Whether nothing has ended the operation yet.
    #[must_use]
    pub fn is_pending(&self) -> bool {
        self.shared.operation.is_pending()
    }

    /// Whether a shutdown request took effect while the operation was pending.
    #[must_use]
    pub fn ended_by_request(&self) -> bool {
        self.shared.cancel.wait.lock_or_recover().ended()
    }

    /// Run `interrupt` when the caller gives up or a shutdown request takes
    /// effect, at once if either has happened. It must not block.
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
/// over once its caller gives up or a shutdown request ends it: `run` may see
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
            operation.on_interrupt(|operation| {
                if operation.ended_by_request() {
                    operation.end_by_shutdown();
                }
            });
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
    if !operation.is_pending() {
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
    if !operation.is_pending() {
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
    if cancel.is_cancelled() {
        operation.complete(Err(IoFailure::ended_by_shutdown(cancel.describe())));
    }
    operation.complete(result);
    // The wait is over once its caller is woken.
    drop(std::mem::take(&mut *cancel.wait.lock_or_recover()));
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
    /// Works on a connection its caller holds; a request ends its wait.
    Socket,
    /// Opens a connection; a request refuses it to the process root and lets
    /// one that started finish.
    Connect,
    /// Opens a connection and waits on it; a request refuses it to the process
    /// root and ends its wait.
    Exchange,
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
        listener: kind == OperationKind::Listener,
        ..SocketCancellation::default()
    });
    // The operation has not been published or cloned yet.
    Arc::get_mut(&mut operation)
        .expect("unpublished socket operation")
        .native
        .socket_cancel = Some(Arc::clone(&cancel));
    if cancel.is_cancelled() {
        operation.complete(Err(IoFailure::ended_by_shutdown(cancel.describe())));
        return (operation, None);
    }
    if matches!(kind, OperationKind::Connect | OperationKind::Exchange) && refuses_new_work() {
        operation.complete(Err(IoFailure::shutting_down("native socket connection")));
        return (operation, None);
    }
    if kind != OperationKind::Connect {
        let parked = Arc::downgrade(&cancel);
        let wait = LibraryWait::begin(move || {
            if let Some(cancel) = parked.upgrade() {
                cancel.interrupt_parked_send();
                cancel.interrupt();
            }
        });
        if kind == OperationKind::Listener && wait.began_after_close() {
            operation.complete(Err(IoFailure::ended_by_shutdown(cancel.describe())));
            return (operation, None);
        }
        *cancel.wait.lock_or_recover() = wait;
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
