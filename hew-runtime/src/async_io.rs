//! Owned native I/O operations for suspendable Hew code.
//!
//! On wasm32 standard input and in-memory sink finish complete at submission.
//! WASI regular files also complete at submission through host preopens.
//! All targets check the same cap before work and at completion. Native waits
//! also register a timer to interrupt pending work.
//!
//! A coroutine owns the returned reference and takes a result only on its
//! resume edge. Pool producers own their inputs and one `Arc` until they
//! finish. A readiness operation runs its syscall on the owning task's worker:
//! it tries at submission, and after the reactor reports readiness it tries
//! again from `hew_async_io_status`. Completion and cancellation use one locked
//! state transition; a losing producer drops its result normally. Wakers are
//! retained heap targets and run only after the state lock is released.

use std::io;
use std::sync::{Arc, Mutex};

use crate::bytes::BytesTriple;
use crate::request_deadline::RequestDeadline;
#[cfg(not(target_arch = "wasm32"))]
use crate::shutdown::HostSource;
use crate::util::MutexExt;
use crate::wake::{HewWaker, OwnedWaker};

#[cfg(not(target_arch = "wasm32"))]
mod connect;
pub(crate) mod content;
#[cfg(not(target_arch = "wasm32"))]
mod deadline;
#[cfg(not(target_arch = "wasm32"))]
mod file;
#[cfg(any(test, target_arch = "wasm32"))]
pub(crate) mod file_wasi;
#[cfg(not(target_arch = "wasm32"))]
pub mod library;
#[cfg(not(target_arch = "wasm32"))]
pub(crate) mod net;
pub(crate) mod offload;
#[cfg(any(not(target_arch = "wasm32"), target_os = "wasi"))]
pub mod open;
pub(crate) mod sink;
pub use sink::hew_async_sink_finish;
pub(crate) mod stdin;
#[cfg(not(target_arch = "wasm32"))]
pub use connect::{hew_async_tcp_connect, hew_async_tcp_connect_timeout};
#[cfg(not(target_arch = "wasm32"))]
pub(crate) use file::{start_sink_write, start_stream_read};
#[cfg(target_arch = "wasm32")]
pub(crate) use file_wasi::start_stream_read;
#[cfg(unix)]
pub(crate) use net::start_watched_stream_read;
#[cfg(not(target_arch = "wasm32"))]
pub(crate) use net::{
    accept_now, read_now, start_readiness_watch, start_tcp_stream_read, start_tcp_stream_write,
};
#[cfg(not(target_arch = "wasm32"))]
pub use net::{hew_async_tcp_accept, hew_async_tcp_read, hew_async_tcp_write};
pub use offload::{hew_async_blocking_on, hew_async_offload};
pub use stdin::hew_async_stdin_read_line;

#[cfg(test)]
mod tests;

/// Compiler-private operation states. A successful take returns `Success` and
/// changes the stored state to `Taken`; every other take leaves its out-pointer
/// untouched. The error state is read through the operation's error accessors.
#[repr(i32)]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum AsyncIoStatus {
    Pending = 0,
    Success = 1,
    Error = 2,
    Cancelled = 3,
    Taken = 4,
}

/// Error metadata travels with the operation, never through worker-local errno
/// or the synchronous stream error channel.
pub(crate) struct IoFailure {
    pub(crate) kind: i32,
    pub(crate) errno: i32,
    pub(crate) message: String,
    trap: Option<i32>,
}

impl IoFailure {
    pub(crate) fn read_timeout() -> Self {
        Self {
            kind: crate::stream_error::IO_ERROR_KIND_TIMED_OUT,
            errno: 0,
            message: "reader deadline expired".into(),
            trap: None,
        }
    }

    pub(crate) fn timed_out() -> Self {
        #[cfg(not(target_arch = "wasm32"))]
        let errno = crate::transport::etimedout_errno();
        #[cfg(target_arch = "wasm32")]
        let errno = libc::ETIMEDOUT;
        Self {
            kind: crate::stream_error::IO_ERROR_KIND_TIMED_OUT,
            errno,
            message: "I/O deadline expired".into(),
            trap: None,
        }
    }

    pub(crate) fn from_io(operation: &str, error: &io::Error) -> Self {
        Self {
            kind: crate::stream_error::io_error_kind_tag(error.kind()),
            // Existing source wrappers distinguish failure from EOF/success
            // using nonzero errno, including portable errors without an OS code.
            errno: error.raw_os_error().unwrap_or(libc::EIO),
            message: format!("{operation}: {error}"),
            trap: None,
        }
    }

    #[cfg(any(not(target_arch = "wasm32"), target_os = "wasi"))]
    pub(crate) fn invalid(message: &str) -> Self {
        Self {
            kind: crate::stream_error::IO_ERROR_KIND_UNCLASSIFIED,
            errno: libc::EINVAL,
            message: message.into(),
            trap: None,
        }
    }

    fn managed(status: i32) -> Self {
        Self {
            kind: crate::stream_error::IO_ERROR_KIND_UNCLASSIFIED,
            errno: libc::ENOMEM,
            message: "stream result exceeds managed heap limit".into(),
            trap: Some(if status == hew_cabi::managed::HEAP_EXCEEDED {
                crate::internal::types::HEW_TRAP_HEAP_EXCEEDED
            } else {
                crate::internal::types::HEW_TRAP_USER_PANIC
            }),
        }
    }

    /// The failure a blocking stream backing left in the stream error slot,
    /// keeping its kind so a sink can classify it.
    pub(crate) fn take_recorded() -> Option<Self> {
        let kind = crate::stream_error::take_last_error_kind();
        let errno = crate::stream_error::take_last_errno();
        crate::stream_error::take_last_error().map(|message| Self {
            kind,
            errno: if errno == 0 { libc::EIO } else { errno },
            message,
            trap: None,
        })
    }

    /// New root work that a shutdown request refused.
    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) fn shutting_down(operation: &str) -> Self {
        let message = crate::shutdown::refusal_message(operation);
        Self {
            kind: crate::stream_error::IO_ERROR_KIND_CANCELLED,
            errno: crate::stream_error::CANCELLED_ERRNO,
            message,
            trap: None,
        }
    }
}

pub(crate) enum IoValue {
    #[cfg(any(not(target_arch = "wasm32"), target_os = "wasi"))]
    OpenedFile(std::fs::File),
    ManagedStreamItem(Option<Arc<content::Content>>),
    #[cfg_attr(
        all(target_arch = "wasm32", not(target_os = "wasi")),
        expect(dead_code, reason = "non-WASI wasm32 hosts have no file byte producer")
    )]
    Bytes(Vec<u8>),
    StreamItem(Option<Vec<u8>>),
    Count(i64),
    #[cfg(not(target_arch = "wasm32"))]
    Connection(AcceptedConnection),
    #[cfg(not(target_arch = "wasm32"))]
    TcpConnection(std::net::TcpStream),
    StdinLine(stdin::Line),
    /// An `#[offload]` call's environment holding its result.
    Offload(offload::OffloadEnv),
    #[cfg(not(target_arch = "wasm32"))]
    Library(Box<dyn std::any::Any + Send>),
}

enum State {
    Pending(Option<Arc<OwnedWaker>>),
    Unpublished {
        result: Result<IoValue, IoFailure>,
        waker: Option<Arc<OwnedWaker>>,
    },
    Ready(Result<IoValue, IoFailure>),
    Cancelled,
    Taken,
}

impl State {
    fn status(&self) -> AsyncIoStatus {
        match self {
            Self::Pending(_) | Self::Unpublished { .. } => AsyncIoStatus::Pending,
            Self::Ready(Ok(_)) => AsyncIoStatus::Success,
            Self::Ready(Err(_)) => AsyncIoStatus::Error,
            Self::Cancelled => AsyncIoStatus::Cancelled,
            Self::Taken => AsyncIoStatus::Taken,
        }
    }
}

/// Opaque resource held across a suspended I/O call.
pub struct HewAsyncIo {
    /// Immutable across worker changes and socket inactivity timer restarts.
    cap: RequestDeadline,
    /// Set once the operation leaves `Pending` (completed or cancelled), so
    /// write loops can check settlement without inverting locks with `state`.
    settled: std::sync::atomic::AtomicBool,
    state: Mutex<State>,
    stream_content: Option<Mutex<content::ReadOwnership>>,
    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) native: native::NativeFields,
    cleanup: Mutex<Cleanup>,
    #[cfg(windows)]
    file_cancel: file::FileCancellation,
}

/// No library thread wakes work here.
#[cfg(target_arch = "wasm32")]
struct HostSource;

#[cfg(target_arch = "wasm32")]
impl HostSource {
    fn register() -> Self {
        Self
    }
}

#[derive(Default)]
struct Cleanup {
    /// Set under the state lock when an offload claims its arguments.
    offload_started: bool,
    busy: Option<offload::ResourceLoan>,
    close_observer: Option<crate::program_end::CloseObserver>,
    producers: usize,
    /// Waits for the last producer. That thread will wake it, also when its
    /// caller gave up and the pool no longer counts the job.
    waiter: Option<(OwnedWaker, HostSource)>,
}

impl std::fmt::Debug for HewAsyncIo {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("HewAsyncIo")
            .field("status", &self.state.lock_or_recover().status())
            .finish_non_exhaustive()
    }
}

impl HewAsyncIo {
    /// # Safety
    /// A non-null descriptor obeys the shared `HewWaker` lifetime contract.
    unsafe fn new(waker: *const HewWaker) -> Arc<Self> {
        // SAFETY: the caller lends the descriptor through construction.
        Arc::new(unsafe { Self::pending(waker, None) })
    }

    /// Unconditional waits and predicates have no typed timeout channel.
    unsafe fn unbounded(waker: *const HewWaker) -> Arc<Self> {
        // SAFETY: the caller lends the descriptor through construction.
        let mut operation = unsafe { Self::pending(waker, None) };
        operation.cap = RequestDeadline::default();
        Arc::new(operation)
    }

    /// Called after installing cancellation handles but before publishing work.
    fn admit(self: &Arc<Self>) -> bool {
        let Some(remaining) = self.cap.remaining() else {
            return true;
        };
        if remaining == 0 {
            self.complete(Err(IoFailure::timed_out()));
            return false;
        }
        #[cfg(not(target_arch = "wasm32"))]
        {
            self.set_deadline(
                std::time::Duration::from_nanos(remaining.cast_unsigned()),
                IoFailure::timed_out,
            );
            self.can_start()
        }
        #[cfg(target_arch = "wasm32")]
        true
    }

    unsafe fn pending(waker: *const HewWaker, content: Option<content::ReadOwnership>) -> Self {
        // SAFETY: the caller lends a live descriptor for this call, or null.
        let owned = unsafe {
            waker
                .as_ref()
                .map(|waker| Arc::new(OwnedWaker::retain(waker)))
        };
        Self {
            cap: RequestDeadline::io_cap(),
            settled: std::sync::atomic::AtomicBool::new(false),
            state: Mutex::new(State::Pending(owned)),
            stream_content: content.map(Mutex::new),
            #[cfg(not(target_arch = "wasm32"))]
            native: native::NativeFields::default(),
            cleanup: Mutex::new(Cleanup::default()),
            #[cfg(windows)]
            file_cancel: file::FileCancellation::default(),
        }
    }
}

#[cfg(not(target_arch = "wasm32"))]
impl HewAsyncIo {
    #[allow(
        clippy::option_option,
        reason = "None is a non-stream operation; Some(None) is an unbounded stream read"
    )]
    unsafe fn with_net(
        waker: *const HewWaker,
        net: Option<net::NetOp>,
        stream_owner: Option<Option<crate::owned_value_budget::ValueOwner>>,
    ) -> Arc<Self> {
        // SAFETY: the caller lends the descriptor through construction.
        let mut operation =
            unsafe { Self::pending(waker, stream_owner.map(content::ReadOwnership::new)) };
        operation.native.net = net;
        Arc::new(operation)
    }

    /// Record the reactor's readiness report and wake the owning task, whose
    /// next status poll performs the syscall. Runs on the reactor thread.
    pub(crate) fn signal_ready(&self) {
        use std::sync::atomic::Ordering;
        let Some(net) = &self.native.net else {
            return;
        };
        net.ready.store(true, Ordering::SeqCst);
        let waker = match &*self.state.lock_or_recover() {
            State::Pending(waker) => waker.clone(),
            _ => None,
        };
        if let Some(waker) = waker {
            waker.wake();
        }
    }

    /// Run the pending syscall on this worker if readiness was reported.
    ///
    /// # Safety
    /// `operation` is a live creator-owned reference.
    unsafe fn advance_if_ready(operation: *const Self) {
        use std::sync::atomic::Ordering;
        // SAFETY: the caller lends a live reference.
        let this = unsafe { &*operation };
        this.advance_finish();
        let Some(net) = &this.native.net else {
            return;
        };
        if net.ready.swap(false, Ordering::SeqCst) && this.is_pending() {
            // SAFETY: the creator reference keeps the allocation live; this
            // adds the reference the slot may retain as its waiter.
            let operation = unsafe {
                Arc::increment_strong_count(operation);
                Arc::from_raw(operation)
            };
            net::advance(&operation);
        }
    }

    fn advance_finish(&self) -> bool {
        let (result, drained) = {
            let mut finish = self.native.sink_finish.lock_or_recover();
            let result = finish.as_mut().and_then(sink::Finish::poll);
            if result.is_some() {
                finish.take();
            }
            (result, finish.is_none())
        };
        if let Some(result) = result {
            self.complete(result);
        }
        drained
    }

    /// Register the pool job now producing this result, so a caller that
    /// gives up releases the job's thread from the pool's cap. Runs on the
    /// job's thread.
    pub(crate) fn produced_by(&self, detach: crate::blocking_pool::Detach) {
        let state = self.state.lock_or_recover();
        if matches!(*state, State::Pending(_)) {
            // Cancellation changes the state under this lock, then takes this.
            *self.native.detach.lock_or_recover() = Some(detach);
        } else {
            drop(state);
            detach.detach();
        }
    }

    /// Whether the process root started this wait. The root resumes on its own
    /// thread, so its wait is not work the program's actors hold.
    pub(crate) fn started_by_root(&self) -> bool {
        self.native
            .net
            .as_ref()
            .is_some_and(|net| net.started_by_root)
    }

    /// Whether this operation ended because its socket-configured read timeout
    /// expired; when a selection chooses this arm, mark the slot so the winning
    /// receive reports that timeout immediately instead of starting a new timer.
    pub(crate) fn mark_selected_read_timeout(&self) {
        #[cfg(not(target_arch = "wasm32"))]
        if self
            .native
            .socket_timeout_fired
            .load(std::sync::atomic::Ordering::SeqCst)
        {
            if let Some(net) = &self.native.net {
                let state = self.state.lock_or_recover();
                if matches!(
                    &*state,
                    State::Ready(Err(err))
                        if err.kind == crate::stream_error::IO_ERROR_KIND_TIMED_OUT
                ) {
                    net.slot.mark_read_timed_out();
                }
            }
        }
    }

    pub(crate) fn is_pending(&self) -> bool {
        matches!(*self.state.lock_or_recover(), State::Pending(_))
    }

    /// Lock-free check for whether the operation has already completed or been
    /// cancelled, safe to call while holding an inner action lock.
    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) fn is_settled(&self) -> bool {
        self.settled.load(std::sync::atomic::Ordering::Acquire)
    }

    /// Recheck on the producing thread. A delayed timer tick must never let
    /// a queued operation start work after the deadline.
    pub(crate) fn can_start(&self) -> bool {
        if self.cap.expired() {
            self.complete(Err(IoFailure::timed_out()));
            return false;
        }
        self.is_pending()
    }

    pub(crate) fn cancel_and_wake(&self) -> bool {
        self.cancel_with_notification(true)
    }

    #[inline]
    fn finish_completion_hooks(&self) {
        self.clear_deadline();
    }

    #[inline]
    fn forget_net_slot(&self) {
        if let Some(net) = &self.native.net {
            net.slot.forget(self);
        }
    }

    fn cancel_native_hooks(&self, won: bool) {
        self.clear_deadline();
        if won {
            if let Some(finish) = self.native.sink_finish.lock_or_recover().as_mut() {
                finish.cancel();
            }
            if let Some(cancel) = &self.native.socket_cancel {
                cancel.cancel();
            }
        }
        if let Some(detach) = self.native.detach.lock_or_recover().take() {
            detach.detach();
        }
    }

    fn finish_sink_on_cleanup(&self, ready: i32) {
        if ready == 1 && !self.is_pending() {
            if let Some(failure) = self.native.net.as_ref().and_then(net::NetOp::finish_sink) {
                let mut state = self.state.lock_or_recover();
                if matches!(*state, State::Ready(Ok(_))) {
                    *state = State::Ready(Err(failure));
                }
            }
        }
    }

    fn restore_write_committed(&self, error: &IoFailure) {
        crate::stream_error::set_last_write_committed(
            if error.kind == crate::stream_error::IO_ERROR_KIND_TIMED_OUT {
                committed(self)
            } else {
                0
            },
        );
    }
}

#[cfg(target_arch = "wasm32")]
impl HewAsyncIo {
    #[inline]
    fn finish_completion_hooks(&self) {}

    #[inline]
    fn forget_net_slot(&self) {}

    #[inline]
    unsafe fn advance_if_ready(_operation: *const Self) {}

    #[inline]
    pub(crate) fn mark_selected_read_timeout(&self) {}

    #[inline]
    fn advance_finish(&self) -> bool {
        true
    }

    #[inline]
    fn cancel_native_hooks(&self, _won: bool) {}

    #[inline]
    fn finish_sink_on_cleanup(&self, _ready: i32) {}

    #[inline]
    fn restore_write_committed(&self, _error: &IoFailure) {}
}

impl HewAsyncIo {
    fn release_producer(&self) {
        let waiter = {
            let mut cleanup = self.cleanup.lock_or_recover();
            cleanup.producers -= 1;
            if cleanup.producers == 0 {
                cleanup.waiter.take()
            } else {
                None
            }
        };
        if let Some((waker, _source)) = waiter {
            waker.wake();
        }
    }

    /// Publish the operation's result; one that already ended discards it.
    pub(crate) fn complete(&self, result: Result<IoValue, IoFailure>) {
        self.complete_with_guard::<()>(result, None);
    }

    /// Publish the operation's result while holding an outer serialization
    /// guard across the state transition, releasing that guard before waking.
    pub(crate) fn complete_with_guard<G>(
        &self,
        result: Result<IoValue, IoFailure>,
        guard: Option<G>,
    ) {
        let result = match result {
            Ok(IoValue::Bytes(bytes)) if u32::try_from(bytes.len()).is_err() => {
                Err(IoFailure::from_io(
                    "I/O result exceeds Hew bytes capacity",
                    &io::Error::from_raw_os_error(libc::EFBIG),
                ))
            }
            other => other,
        };
        let (result, managed_publication) = self.prepare_content_publication(result);
        let (waker, discarded, interrupt, returned) = {
            let mut state = self.state.lock_or_recover();
            match (matches!(*state, State::Pending(_)), result) {
                (true, Some(result)) => {
                    let interrupt = matches!(&result, Err(error) if error.kind == crate::stream_error::IO_ERROR_KIND_TIMED_OUT);
                    let returned = matches!(result, Ok(IoValue::Offload(_)));
                    let State::Pending(waker) =
                        std::mem::replace(&mut *state, State::Ready(result))
                    else {
                        unreachable!("pending state was checked under this lock")
                    };
                    self.settled
                        .store(true, std::sync::atomic::Ordering::Release);
                    (waker, None, interrupt, returned)
                }
                (_, result) => {
                    // A late accept closes its connection instead of stranding a table entry.
                    (None, result, false, false)
                }
            }
        };
        drop(guard);
        drop(discarded);
        self.finish_content_publication(managed_publication);
        if interrupt || returned {
            self.finish_loan(interrupt);
        }
        if interrupt {
            self.cancel_native_hooks(true);
            #[cfg(windows)]
            let _ = self.file_cancel.cancel();
        } else {
            self.finish_completion_hooks();
        }
        if let Some(waker) = waker {
            waker.wake();
        }
        // Withdraw after the wake, so shutdown's idle probe never sees neither
        // a waiter nor a runnable task.
        self.forget_net_slot();
    }

    fn cancel(&self) -> bool {
        self.cancel_with_notification(false)
    }

    fn cancel_with_notification(&self, notify: bool) -> bool {
        let (won, waker, discarded) = {
            let mut state = self.state.lock_or_recover();
            match std::mem::replace(&mut *state, State::Cancelled) {
                State::Pending(waker) => {
                    self.settled
                        .store(true, std::sync::atomic::Ordering::Release);
                    (true, waker, None::<Result<IoValue, IoFailure>>)
                }
                State::Unpublished { result, waker } => {
                    self.settled
                        .store(true, std::sync::atomic::Ordering::Release);
                    (true, waker, Some(result))
                }
                previous => {
                    *state = previous;
                    (false, None, None)
                }
            }
        };
        drop(discarded);
        if won {
            self.finish_loan(true);
            self.cleanup.lock_or_recover().close_observer.take();
        }
        self.cancel_native_hooks(won);
        self.forget_net_slot();
        #[cfg(windows)]
        if won && self.file_cancel.cancel() {
            // The worker may be transitioning into the blocking syscall; yield
            // once and retry before leaving cleanup polling to finish it.
            std::thread::yield_now();
            let _ = self.file_cancel.cancel();
        }
        // Releasing a readiness target can call user-supplied runtime callbacks.
        // Never run those callbacks while holding the operation state lock.
        if let Some(waker) = waker {
            if notify {
                waker.wake();
            }
        }
        won
    }

    fn discard_result(&self) {
        let result = {
            let mut state = self.state.lock_or_recover();
            if matches!(*state, State::Ready(_)) {
                Some(std::mem::replace(&mut *state, State::Taken))
            } else {
                None
            }
        };
        // A completed producer may still hold its notification reference. The
        // creator's free nevertheless releases an untaken socket immediately.
        drop(result);
    }
}

/// Inspect readiness without consuming the operation or any result.
///
/// # Safety
/// `operation` must be null or a live creator-owned operation reference.
#[no_mangle]
pub unsafe extern "C" fn hew_async_io_status(operation: *const HewAsyncIo) -> i32 {
    // SAFETY: forwarded from the caller.
    let status = unsafe { request_status(operation) };
    crate::program_end::wait_status(status, AsyncIoStatus::Pending as i32)
}

/// The status of a request that is part of another operation or a cleanup.
///
/// # Safety
/// As [`hew_async_io_status`].
pub(crate) unsafe fn request_status(operation: *const HewAsyncIo) -> i32 {
    if operation.is_null() {
        return AsyncIoStatus::Error as i32;
    }
    // SAFETY: validity is the caller's contract.
    unsafe {
        HewAsyncIo::advance_if_ready(operation);
        (*operation).state.lock_or_recover().status() as i32
    }
}

/// Observe producer quiescence, optionally registering a retained cleanup wake.
/// Returns 1 when every producer has released its inputs and borrowed resources,
/// otherwise 0. A null operation is already drained. Registration and the last
/// producer release share one lock, so callers cannot miss the cleanup wake.
/// Cancel first, then wait for this to return 1 before releasing resources lent
/// to the operation. Logical `Cancelled` readiness alone is insufficient.
///
/// # Safety
/// `operation` is null or a live creator-owned reference. `waker` is null (poll)
/// or a valid borrowed descriptor for the sole cleanup waiter.
#[no_mangle]
pub unsafe extern "C" fn hew_async_io_cleanup_status(
    operation: *const HewAsyncIo,
    waker: *const HewWaker,
) -> i32 {
    // SAFETY: validity of the borrowed reference is the caller's contract.
    let Some(operation) = (unsafe { operation.as_ref() }) else {
        return 1;
    };
    if !operation.advance_finish() {
        return 0;
    }
    // Retain and release callbacks must run outside the cleanup lock.
    // SAFETY: the descriptor is borrowed for this call or null.
    let retained = unsafe { waker.as_ref().map(|waker| OwnedWaker::retain(waker)) }
        .map(|waker| (waker, HostSource::register()));
    let (ready, previous) = {
        let mut cleanup = operation.cleanup.lock_or_recover();
        if cleanup.producers == 0 {
            (1, retained)
        } else if retained.is_some() {
            (0, std::mem::replace(&mut cleanup.waiter, retained))
        } else {
            (0, None)
        }
    };
    drop(previous);
    operation.finish_sink_on_cleanup(ready);
    #[cfg(windows)]
    if ready == 0
        && matches!(
            &*operation.state.lock_or_recover(),
            State::Cancelled
                | State::Ready(Err(IoFailure {
                    kind: crate::stream_error::IO_ERROR_KIND_TIMED_OUT,
                    ..
                }))
        )
        && operation.file_cancel.cancel()
    {
        // A cancellation can precede kernel submission. Yield so the worker can
        // enter the syscall or observe cancellation, then retry before asking
        // the cleanup waiter to poll again.
        std::thread::yield_now();
        if operation.file_cancel.cancel() {
            // SAFETY: cleanup borrows the caller's live notification descriptor.
            if let Some(waker) = unsafe { waker.as_ref() } {
                // SAFETY: the descriptor stays live through this call.
                unsafe { OwnedWaker::retain(waker) }.wake();
            }
        }
    }
    ready
}

/// Cancel a pending operation. Returns 1 if cancellation won, otherwise 0.
/// Cancellation is silent: its caller already owns the coroutine's cancel edge.
/// A running file syscall may finish later, owning only its copied inputs and
/// producer reference; its result is discarded.
///
/// # Safety
/// `operation` must be null or a live creator-owned operation reference.
#[no_mangle]
pub unsafe extern "C" fn hew_async_io_cancel(operation: *const HewAsyncIo) -> i32 {
    // SAFETY: validity is the caller's contract.
    unsafe { operation.as_ref() }.map_or(0, |operation| i32::from(operation.cancel()))
}

/// Cancel and release the creator reference, disposing of an untaken result.
/// Producer references keep queued or in-flight work alive until it finishes.
///
/// # Safety
/// `operation` is null or the owned reference returned by a start operation;
/// it must not be used after this call. A producer never calls this function.
#[no_mangle]
pub unsafe extern "C" fn hew_async_io_free(operation: *const HewAsyncIo) {
    if operation.is_null() {
        return;
    }
    // SAFETY: the caller transfers exactly the Arc reference returned by start.
    let owned = unsafe { Arc::from_raw(operation) };
    owned.cancel();
    owned.discard_result();
    drop(owned);
}

/// Transfer bytes to the resume edge. Empty bytes are a successful value.
/// The output is untouched unless this returns `AsyncIoStatus::Success`.
///
/// # Safety
/// `operation` is a live operation from a bytes-producing start. `out` is null
/// or aligned writable storage for one `BytesTriple`, valid during this call
/// only. Successful output owns one managed bytes reference.
#[no_mangle]
pub unsafe extern "C" fn hew_async_io_take_bytes(
    operation: *const HewAsyncIo,
    out: *mut BytesTriple,
) -> i32 {
    // SAFETY: the caller provides a live operation, or null.
    let Some(operation) = (unsafe { operation.as_ref() }) else {
        return AsyncIoStatus::Error as i32;
    };
    if out.is_null() {
        return AsyncIoStatus::Error as i32;
    }
    let mut state = operation.state.lock_or_recover();
    let bytes = match &*state {
        State::Ready(Ok(IoValue::Bytes(bytes))) => bytes.as_slice(),
        State::Ready(Ok(IoValue::StdinLine(line))) => line.bytes(),
        _ => {
            return if state.status() == AsyncIoStatus::Success {
                AsyncIoStatus::Error as i32
            } else {
                state.status() as i32
            };
        }
    };
    let Ok(len) = u32::try_from(bytes.len()) else {
        return AsyncIoStatus::Error as i32;
    };
    // SAFETY: the region is live under the state lock; the carrier copies it.
    unsafe { out.write(crate::bytes::hew_bytes_from_static(bytes.as_ptr(), len)) };
    if let State::Ready(Ok(IoValue::StdinLine(line))) = &mut *state {
        line.consume();
    }
    *state = State::Taken;
    AsyncIoStatus::Success as i32
}

/// Move one already-accounted content result to its read operation.
/// # Safety
/// The operation is a retained typed stream read and the caller excludes concurrent takes.
pub(crate) unsafe fn take_managed_stream_item(
    operation: *const HewAsyncIo,
) -> (i32, Option<Arc<content::Content>>) {
    // SAFETY: the caller retains this live operation through readiness inspection and result transfer.
    unsafe { HewAsyncIo::advance_if_ready(operation) };
    #[cfg(not(target_arch = "wasm32"))]
    {
        // SAFETY: the caller retains this live operation; bump and drop Arc without freeing it.
        let this = unsafe { &*operation };
        if this.is_pending() {
            // SAFETY: creator retains `operation`; increment refcount for this temporary Arc handle.
            let op_arc = unsafe {
                Arc::increment_strong_count(operation);
                Arc::from_raw(operation)
            };
            op_arc.sync_reader_deadline();
        }
    }
    // SAFETY: the caller retains this live operation through readiness inspection and result transfer.
    let operation = unsafe { &*operation };
    let mut state = operation.state.lock_or_recover();
    match &mut *state {
        State::Pending(_) | State::Unpublished { .. } => (0, None),
        // A process exit watch carries no child output. Both an exit and
        // expiry end this private notification stream. Child.wait checks the
        // budget before it can reap, even if readiness beat the select timer.
        #[cfg(unix)]
        State::Ready(Err(error))
            if error.kind == crate::stream_error::IO_ERROR_KIND_TIMED_OUT
                && operation.native.net.as_ref().is_some_and(|net| {
                    matches!(net.slot.bytes(), Some(crate::reactor::ByteChannel::Exit(_)))
                }) =>
        {
            *state = State::Taken;
            (2, None)
        }
        State::Ready(Ok(IoValue::ManagedStreamItem(item))) => {
            let item = item.take();
            *state = State::Taken;
            (if item.is_some() { 1 } else { 2 }, item)
        }
        State::Ready(Err(error)) if error.trap.is_none() => (4, None),
        _ => (3, None),
    }
}

/// Move a terminal failure only when the consumer takes the winning item.
pub(crate) fn take_read_failure(operation: &HewAsyncIo) -> Option<IoFailure> {
    let mut state = operation.state.lock_or_recover();
    if !matches!(&*state, State::Ready(Err(error)) if error.trap.is_none()) {
        return None;
    }
    let State::Ready(Err(error)) = std::mem::replace(&mut *state, State::Taken) else {
        unreachable!()
    };
    Some(error)
}

/// Retain the authored fault category of a failed managed result publication.
pub(crate) unsafe fn failure_trap(operation: *const HewAsyncIo) -> Option<i32> {
    // SAFETY: the caller retains this live operation through readiness inspection and result transfer.
    let operation = unsafe { &*operation };
    match &*operation.state.lock_or_recover() {
        State::Ready(Err(failure)) => failure.trap,
        _ => None,
    }
}

/// The diagnostic a failed operation carries, for the caller's trap report.
///
/// # Safety
/// `operation` is null or a live operation reference.
pub(crate) unsafe fn failure_message(operation: *const HewAsyncIo) -> Option<String> {
    // SAFETY: the caller lends a live operation reference, or null.
    let operation = unsafe { operation.as_ref() }?;
    match &*operation.state.lock_or_recover() {
        State::Ready(Err(failure)) => Some(failure.message.clone()),
        State::Cancelled => {
            #[cfg(not(target_arch = "wasm32"))]
            if let Some(net) = &operation.native.net {
                return Some(format!("wait on {} cancelled", net.slot.describe()));
            }
            Some("I/O wait cancelled".to_string())
        }
        _ => None,
    }
}

/// Take the result of a stream's accept or readiness wait as a stream poll
/// status: 1 with an item, 2 at end of stream, 3 on failure, 0 while pending.
/// Closing listener admission ends an incoming connection stream.
#[cfg(not(target_arch = "wasm32"))]
mod native {
    use std::sync::{Arc, Mutex};

    use super::{deadline, library, net, sink, HewAsyncIo, IoValue, State};
    use crate::util::MutexExt;

    #[derive(Default)]
    pub(crate) struct NativeFields {
        pub(crate) sink_finish: Mutex<Option<sink::Finish>>,
        /// The socket, action and readiness flag of a readiness operation.
        pub(super) net: Option<net::NetOp>,
        pub(super) socket_cancel: Option<Arc<library::SocketCancellation>>,
        pub(super) deadline: Mutex<Option<deadline::Deadline>>,
        /// Absolute socket-configured timeout deadline, preserved across reader
        /// deadline rebinding.
        pub(super) socket_deadline_ns: Mutex<Option<u64>>,
        /// Set when a socket-configured read timeout (not a reader request
        /// deadline) fired this operation's timer.
        pub(super) socket_timeout_fired: std::sync::atomic::AtomicBool,
        /// Set once a watched file stream has left the reactor and dispatched
        /// its ready read to the blocking pool.
        pub(super) pool_dispatched: std::sync::atomic::AtomicBool,
        /// Monotonic generation checked by timer callbacks so an already-popped
        /// replaced timer cannot expire after a newer inactivity deadline took over.
        pub(super) deadline_generation: std::sync::atomic::AtomicU64,
        /// The running pool job producing the result, told when its caller gives up.
        pub(super) detach: Mutex<Option<crate::blocking_pool::Detach>>,
    }

    /// An accepted socket remains owned by its operation until a successful take.
    /// Cancellation after readiness and completion after cancellation both drop it.
    pub(crate) struct AcceptedConnection(pub(crate) i32);

    impl Drop for AcceptedConnection {
        fn drop(&mut self) {
            if self.0 >= 0 {
                crate::transport::tcp_close_orphan_conn(self.0);
            }
        }
    }

    /// A producer lease covers queued work and every in-flight readiness snapshot.
    /// Its last release proves no producer can still touch borrowed resources.
    pub(crate) struct IoProducer(Arc<HewAsyncIo>);

    impl IoProducer {
        pub(crate) fn new(operation: Arc<HewAsyncIo>) -> Self {
            operation.cleanup.lock_or_recover().producers += 1;
            Self(operation)
        }
    }

    impl Clone for IoProducer {
        fn clone(&self) -> Self {
            Self::new(Arc::clone(&self.0))
        }
    }

    impl std::ops::Deref for IoProducer {
        type Target = HewAsyncIo;

        fn deref(&self) -> &Self::Target {
            &self.0
        }
    }

    impl Drop for IoProducer {
        fn drop(&mut self) {
            self.release_producer();
        }
    }

    /// Poll a readiness operation and take a non-stream item if ready.
    ///
    /// # Safety
    /// `operation` is the live result of an accept or readable submission.
    unsafe fn take_watch_item(
        operation: *const HewAsyncIo,
        item: impl FnOnce(IoValue) -> Option<Vec<u8>>,
    ) -> (i32, Option<Vec<u8>>) {
        if operation.is_null() {
            return (3, None);
        }
        // SAFETY: the caller lends a live operation reference.
        unsafe { HewAsyncIo::advance_if_ready(operation) };
        // SAFETY: as above.
        let operation = unsafe { &*operation };
        let mut state = operation.state.lock_or_recover();
        match &*state {
            State::Pending(_) => return (0, None),
            State::Cancelled => return (2, None),
            State::Ready(Err(failure)) if failure.errno == crate::stream_error::CANCELLED_ERRNO => {
                return (2, None)
            }
            State::Ready(Ok(_)) => {}
            _ => return (3, None),
        }
        let State::Ready(Ok(value)) = std::mem::replace(&mut *state, State::Taken) else {
            unreachable!("checked under the same lock");
        };
        match item(value) {
            Some(item) => (1, Some(item)),
            None => (3, None),
        }
    }

    /// Take an accepted connection as a `size`-byte handle item; the stream's
    /// consumer becomes its owner.
    ///
    /// # Safety
    /// `operation` is the live result of an accept submission.
    pub(crate) unsafe fn take_accepted_item(
        operation: *const HewAsyncIo,
        size: usize,
    ) -> (i32, Option<Vec<u8>>) {
        // SAFETY: forwards the caller's contract.
        unsafe {
            take_watch_item(operation, |value| {
                let IoValue::Connection(mut connection) = value else {
                    return None;
                };
                Some(connection_item(
                    std::mem::replace(&mut connection.0, -1),
                    size,
                ))
            })
        }
    }

    /// A connection handle as a `size`-byte item: the slot image of the
    /// receiver's `Connection`.
    pub(crate) fn connection_item(handle: i32, size: usize) -> Vec<u8> {
        match size {
            4 => handle.to_ne_bytes().to_vec(),
            _ => i64::from(handle).to_ne_bytes().to_vec(),
        }
    }

    /// Take a completed readiness wait as one `()` item.
    ///
    /// # Safety
    /// `operation` is the live result of a readable submission.
    pub(crate) unsafe fn take_readiness_item(
        operation: *const HewAsyncIo,
    ) -> (i32, Option<Vec<u8>>) {
        // SAFETY: forwards the caller's contract.
        unsafe {
            take_watch_item(operation, |value| {
                matches!(value, IoValue::Count(_)).then(Vec::new)
            })
        }
    }

    /// Take one content-backed stream result without conflating an empty item
    /// with EOF. The operation retains an untaken result through cancellation.
    ///
    /// # Safety
    /// `operation` is the live result of a stream-read submission.
    pub(crate) unsafe fn take_stream_item(operation: *const HewAsyncIo) -> (i32, Option<Vec<u8>>) {
        if operation.is_null() {
            return (3, None);
        }
        // SAFETY: the caller lends a live operation reference.
        unsafe { HewAsyncIo::advance_if_ready(operation) };
        // SAFETY: as above.
        let operation = unsafe { &*operation };
        let mut state = operation.state.lock_or_recover();
        if matches!(*state, State::Pending(_)) {
            return (0, None);
        }
        match &*state {
            State::Ready(Ok(IoValue::StreamItem(_) | IoValue::Bytes(_))) => {}
            _ => return (3, None),
        }
        let item = match std::mem::replace(&mut *state, State::Taken) {
            State::Ready(Ok(IoValue::StreamItem(item))) => item,
            State::Ready(Ok(IoValue::Bytes(bytes))) => (!bytes.is_empty()).then_some(bytes),
            _ => unreachable!(),
        };
        (if item.is_some() { 1 } else { 2 }, item)
    }

    /// How a failed socket write ended.
    #[derive(Debug, Clone, Copy, PartialEq, Eq)]
    pub(crate) enum WriteFailure {
        /// The peer reset or closed the connection.
        Closed,
        /// The write deadline passed; this many bytes of the item reached the OS.
        TimedOut(i64),
        /// Any other failure, which traps.
        Other,
    }

    /// Classify a failed write operation for its sink's typed result.
    ///
    /// # Safety
    /// `operation` is a live operation reference whose status is `Error`.
    pub(crate) unsafe fn write_failure(operation: *const HewAsyncIo) -> WriteFailure {
        // SAFETY: the caller lends a live operation reference.
        let operation = unsafe { &*operation };
        let state = operation.state.lock_or_recover();
        let State::Ready(Err(failure)) = &*state else {
            return WriteFailure::Other;
        };
        match failure.kind {
            crate::stream_error::IO_ERROR_KIND_CONNECTION_CLOSED => WriteFailure::Closed,
            crate::stream_error::IO_ERROR_KIND_TIMED_OUT => {
                WriteFailure::TimedOut(committed(operation))
            }
            _ => WriteFailure::Other,
        }
    }

    /// Bytes of a write's item that reached the OS, or 0 for any other operation.
    pub(super) fn committed(operation: &HewAsyncIo) -> i64 {
        let written = operation.native.net.as_ref().map_or(0, net::NetOp::written);
        i64::try_from(written).unwrap_or(i64::MAX)
    }
}

#[cfg(not(target_arch = "wasm32"))]
use native::committed;
#[cfg(not(target_arch = "wasm32"))]
pub(crate) use native::{
    connection_item, take_accepted_item, take_readiness_item, take_stream_item, write_failure,
    AcceptedConnection, IoProducer, WriteFailure,
};

/// Transfer a count from a completed write. The output is untouched on failure.
///
/// # Safety
/// `operation` is live; `out` is null or aligned writable i64 storage.
#[no_mangle]
pub unsafe extern "C" fn hew_async_io_take_count(
    operation: *const HewAsyncIo,
    out: *mut i64,
) -> i32 {
    // SAFETY: the caller provides a live operation, or null.
    let Some(operation) = (unsafe { operation.as_ref() }) else {
        return AsyncIoStatus::Error as i32;
    };
    if out.is_null() {
        return AsyncIoStatus::Error as i32;
    }
    let mut state = operation.state.lock_or_recover();
    let State::Ready(Ok(IoValue::Count(count))) = &*state else {
        return if state.status() == AsyncIoStatus::Success {
            AsyncIoStatus::Error as i32
        } else {
            state.status() as i32
        };
    };
    // SAFETY: out is writable; the lock excludes concurrent take/cancellation.
    unsafe { out.write(*count) };
    *state = State::Taken;
    AsyncIoStatus::Success as i32
}

/// Transfer an accepted connection handle. Until this succeeds the operation
/// owns its close authority, including when readiness preceded cancellation.
///
/// # Safety
/// `operation` is live; `out` is null or aligned writable i64 storage. A
/// successful caller must eventually close the returned transport handle.
#[cfg(not(target_arch = "wasm32"))]
#[no_mangle]
pub unsafe extern "C" fn hew_async_io_take_handle(
    operation: *const HewAsyncIo,
    out: *mut i64,
) -> i32 {
    // SAFETY: the caller provides a live operation, or null.
    let Some(operation) = (unsafe { operation.as_ref() }) else {
        return AsyncIoStatus::Error as i32;
    };
    if out.is_null() {
        return AsyncIoStatus::Error as i32;
    }
    let mut state = operation.state.lock_or_recover();
    if !matches!(
        &*state,
        State::Ready(Ok(IoValue::Connection(_) | IoValue::TcpConnection(_)))
    ) {
        return if state.status() == AsyncIoStatus::Success {
            AsyncIoStatus::Error as i32
        } else {
            state.status() as i32
        };
    }
    let State::Ready(Ok(value)) = std::mem::replace(&mut *state, State::Taken) else {
        unreachable!("checked under the same lock")
    };
    let handle = match value {
        IoValue::Connection(mut handle) => std::mem::replace(&mut handle.0, -1),
        IoValue::TcpConnection(stream) => crate::transport::tcp_adopt_connection(stream),
        _ => {
            return AsyncIoStatus::Error as i32;
        }
    };
    // SAFETY: out is writable; ownership is disarmed under the same lock.
    unsafe { out.write(i64::from(handle)) };
    AsyncIoStatus::Success as i32
}

/// Move an `#[offload]` call's result into `out` and release its arguments.
/// The output is untouched unless this returns `AsyncIoStatus::Success`.
///
/// # Safety
/// `operation` is live and came from `hew_async_offload`; `out` is writable for
/// `size` bytes, and `offset`/`size` locate the result in its environment.
#[no_mangle]
pub unsafe extern "C" fn hew_async_io_take_offload(
    operation: *const HewAsyncIo,
    out: *mut u8,
    offset: usize,
    size: usize,
) -> i32 {
    // SAFETY: the caller provides a live operation, or null.
    let Some(operation) = (unsafe { operation.as_ref() }) else {
        return AsyncIoStatus::Error as i32;
    };
    let taken = {
        let mut state = operation.state.lock_or_recover();
        if !matches!(&*state, State::Ready(Ok(IoValue::Offload(_)))) {
            return if state.status() == AsyncIoStatus::Success {
                AsyncIoStatus::Error as i32
            } else {
                state.status() as i32
            };
        }
        std::mem::replace(&mut *state, State::Taken)
    };
    let State::Ready(Ok(IoValue::Offload(mut env))) = taken else {
        unreachable!("offload result was checked under the state lock")
    };
    // SAFETY: forwarded from this function's contract.
    unsafe { env.take_result(out, offset, size) };
    // Releasing the arguments runs generated destructors: outside the lock.
    drop(env);
    AsyncIoStatus::Success as i32
}

/// Restore ordinary I/O error metadata on the resumed execution thread.
/// Success clears stale errors; pending/cancelled operations leave the channel
/// unchanged. Call immediately before continuing the existing source wrapper,
/// while the operation is still owned; this does not consume its result.
///
/// # Safety
/// `operation` is null or a live operation reference.
#[no_mangle]
pub unsafe extern "C" fn hew_async_io_restore_error(operation: *const HewAsyncIo) -> i32 {
    // SAFETY: the caller owns a live reference through its resume edge.
    let Some(operation) = (unsafe { operation.as_ref() }) else {
        return AsyncIoStatus::Error as i32;
    };
    let state = operation.state.lock_or_recover();
    match &*state {
        State::Ready(Err(error)) => {
            operation.restore_write_committed(error);
            crate::stream_error::restore_operation_error(
                error.message.clone(),
                error.errno,
                error.kind,
                operation.cleanup.lock_or_recover().offload_started,
            );
        }
        State::Ready(Ok(IoValue::Offload(env))) => env.error.restore(),
        State::Ready(Ok(_)) | State::Taken => {
            let _ = crate::stream_error::take_last_error();
        }
        State::Pending(_) | State::Cancelled | State::Unpublished { .. } => {}
    }
    state.status() as i32
}

/// Return the operation's portable stream error-kind tag, without consuming it.
///
/// # Safety
/// `operation` is null or a live operation reference.
pub unsafe extern "C" fn hew_async_io_error_kind(operation: *const HewAsyncIo) -> i32 {
    // SAFETY: the caller provides a live operation, or null.
    unsafe { operation.as_ref() }.map_or(0, |operation| match &*operation.state.lock_or_recover() {
        State::Ready(Err(error)) => error.kind,
        _ => 0,
    })
}

/// Return the operation's OS error code, without consuming it.
///
/// # Safety
/// `operation` is null or a live operation reference.
pub unsafe extern "C" fn hew_async_io_errno(operation: *const HewAsyncIo) -> i32 {
    // SAFETY: the caller provides a live operation, or null.
    unsafe { operation.as_ref() }.map_or(libc::EINVAL, |operation| {
        match &*operation.state.lock_or_recover() {
            State::Ready(Err(error)) => error.errno,
            State::Cancelled => crate::stream_error::CANCELLED_ERRNO,
            _ => 0,
        }
    })
}

/// Suspend until Close. Releasing the operation withdraws its registration.
///
/// # Safety
/// A non-null waker descriptor remains live for this call.
#[no_mangle]
pub unsafe extern "C" fn hew_async_wait_for_shutdown(waker: *const HewWaker) -> *const HewAsyncIo {
    crate::program_end::note_wait_for_shutdown();
    // SAFETY: the caller lends the waker until the operation retains it.
    let operation = unsafe { HewAsyncIo::unbounded(waker) };
    if crate::program_end::cut_before_observing(&operation) {
        return Arc::into_raw(operation);
    }
    let weak = Arc::downgrade(&operation);
    let observer = crate::program_end::observe_close(move || {
        if let Some(operation) = weak.upgrade() {
            operation.complete(Ok(IoValue::Count(0)));
        }
    });
    operation.cleanup.lock_or_recover().close_observer = Some(observer);
    Arc::into_raw(operation)
}
