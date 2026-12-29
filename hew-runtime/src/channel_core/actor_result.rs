//! A failing actor stream publishes one terminal outcome after its buffered
//! values. Only the consumer constructs the Hew value, with its own account
//! and the pipe's retained result descriptor.

use super::ChannelCore;
use crate::failure_snapshot::FailureSnapshot;
use crate::fault::{HewFault, HEW_FAULT_CANCELLED, HEW_FAULT_DEADLINE, HEW_FAULT_REFUSED};
use crate::internal::types::AskError;
use core::ffi::c_void;
use std::sync::Arc;

/// The compiler's shared completion-result thunk. Stream termination uses
/// only its error path, so the reply pointer is always null.
pub type ResultWriter = unsafe extern "C" fn(*mut c_void, i32, *const c_void, *const c_void);

/// A pure tag test for an initialized item with the same descriptor.
pub type ResultIsError = unsafe extern "C" fn(*const c_void) -> i32;

pub(super) enum ActorResult {
    Pending(ResultWriter, ResultIsError),
    /// The last queued slot is the producer's declared failure.
    Declared,
    Ready(Terminal),
    Ended,
}

impl ActorResult {
    pub(super) fn take_ready(&mut self) -> Option<Terminal> {
        if !matches!(self, Self::Ready(_)) {
            return None;
        }
        let Self::Ready(terminal) = std::mem::replace(self, Self::Ended) else {
            unreachable!()
        };
        Some(terminal)
    }
}

pub(super) struct Terminal {
    write: ResultWriter,
    status: AskError,
    snapshot: Option<Arc<FailureSnapshot>>,
}

impl Terminal {
    pub(super) fn refused(write: ResultWriter, status: AskError) -> Self {
        Self {
            write,
            status,
            snapshot: None,
        }
    }

    /// # Safety
    /// The receipt retains the typed core and its code root, and `out` has
    /// uninitialized storage for the item type supplied at construction.
    pub(super) unsafe fn take(self, out: *mut c_void) {
        let snapshot = self
            .snapshot
            .as_ref()
            .map_or(core::ptr::null(), |info| Arc::as_ptr(info).cast());
        // SAFETY: the receipt retains the code and snapshot through this write.
        unsafe { (self.write)(out, self.status as i32, core::ptr::null(), snapshot) };
    }
}

/// Register the exact completion-result writer on a failing actor stream.
///
/// # Panics
/// An invalid sink or a second registration violates the typed pipe protocol.
///
/// # Safety
/// `sink` is the unique hidden sink of a fresh typed actor pipe. The writer
/// and pure tag test have the same result type and code owner as the
/// pipe's element witness. The test reads only the discriminant.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_stream_result(
    sink: *mut crate::stream::HewSink,
    write: ResultWriter,
    is_error: ResultIsError,
) {
    // SAFETY: the generated request still owns the hidden sink.
    let core = unsafe { crate::stream::clone_sink_channel_core(sink) }.expect("actor stream sink");
    let mut inner = core.locked();
    assert!(!inner.actor_stream_bound && inner.actor_result.is_none());
    inner.actor_result = Some(ActorResult::Pending(write, is_error));
}

impl ChannelCore {
    /// Admission has ended without entering the producer. The reader owns
    /// the request until it closes, independently of this publication.
    pub(crate) fn refuse_actor_stream_result(&self, status: AskError) {
        let mut inner = self.locked();
        if let Some(ActorResult::Pending(write, _)) = inner.actor_result {
            inner.actor_result = Some(ActorResult::Ready(Terminal::refused(write, status)));
        }
        drop(inner);
        self.close_sink();
    }

    /// Keep an interceptor's reason until the turn publishes its refusal.
    pub(crate) fn set_actor_stream_refusal(&self, refusal: Arc<FailureSnapshot>) {
        self.locked().actor_refusal = Some(refusal);
    }

    /// Body cleanup can release the sink before the adapter knows the final
    /// fault. Publish EOF only after the adapter has settled that fault.
    pub(crate) fn finish_actor_stream_result(&self, fault: Option<&HewFault>) {
        let Some(fault) = fault else {
            let mut inner = self.locked();
            if !matches!(inner.actor_result, Some(ActorResult::Pending(..))) {
                return;
            }
            inner.actor_result = Some(ActorResult::Ended);
            drop(inner);
            self.close_sink();
            return;
        };
        let (status, snapshot) = match fault.code() {
            HEW_FAULT_CANCELLED => (AskError::ActorStopped, None),
            HEW_FAULT_DEADLINE => (AskError::Timeout, None),
            HEW_FAULT_REFUSED => (AskError::Refused, None),
            // SAFETY: the producer activation retains the fault's image
            // until dispatch has finished copying its source details.
            _ => (AskError::HandlerTrapped, unsafe { fault.snapshot() }),
        };
        self.finish_actor_stream_terminal(status, snapshot);
    }

    pub(crate) fn finish_actor_stream_trapped(
        &self,
        code: i32,
        snapshot: Option<Arc<FailureSnapshot>>,
    ) {
        let (status, snapshot) = match code {
            HEW_FAULT_CANCELLED => (AskError::ActorStopped, None),
            HEW_FAULT_DEADLINE => (AskError::Timeout, None),
            HEW_FAULT_REFUSED => (AskError::Refused, None),
            _ => (AskError::HandlerTrapped, snapshot),
        };
        self.finish_actor_stream_terminal(status, snapshot);
    }

    pub(crate) fn finish_actor_stream_terminal(
        &self,
        status: AskError,
        snapshot: Option<Arc<FailureSnapshot>>,
    ) {
        let mut inner = self.locked();
        let Some(ActorResult::Pending(write, _)) = inner.actor_result else {
            return;
        };
        let snapshot = if status == AskError::Refused {
            inner.actor_refusal.take()
        } else {
            snapshot
        };
        inner.actor_result = Some(ActorResult::Ready(Terminal {
            write,
            status,
            snapshot,
        }));
        drop(inner);
        self.close_sink();
    }
}

/// An incoming request expiry ends a wait without cancelling the caller's
/// turn. Lexical scope cancellation remains the invocation's own outcome.
#[derive(Debug, Default)]
pub(crate) struct WaitDeadline(Option<Box<crate::coro_sleep::HewCoroSleep>>);

impl WaitDeadline {
    /// Arms the deadline lazily, so ordinary pipes own no timers. A select
    /// only observes this readiness. Its winning receive commits the error.
    pub(crate) fn expired(&mut self, core: &ChannelCore, waker: &crate::wake::OwnedWaker) -> bool {
        let deadline = crate::request_deadline::RequestDeadline::current();
        if deadline.raw() < 0
            || !matches!(core.locked().actor_result, Some(ActorResult::Pending(..)))
        {
            return false;
        }
        self.observe(waker)
    }

    pub(crate) fn observe(&mut self, waker: &crate::wake::OwnedWaker) -> bool {
        self.observe_until(waker, crate::request_deadline::RequestDeadline::default())
    }

    pub(crate) fn observe_until(
        &mut self,
        waker: &crate::wake::OwnedWaker,
        cap: crate::request_deadline::RequestDeadline,
    ) -> bool {
        let deadline = crate::request_deadline::RequestDeadline::current().earlier(cap);
        if deadline.raw() < 0 {
            return false;
        }
        if deadline.expired() {
            return true;
        }
        let timer = self.0.get_or_insert_with(|| {
            // SAFETY: the owned waker lends its descriptor. Construction
            // returns a fresh unique timer and retains its own descriptor.
            unsafe {
                Box::from_raw(crate::coro_sleep::hew_coro_sleep_until_new(
                    deadline.raw(),
                    std::ptr::from_ref(waker.descriptor()),
                ))
            }
        });
        // SAFETY: this observation retains its timer until drop.
        unsafe { crate::coro_sleep::hew_coro_sleep_status(&raw const **timer) != 0 }
    }
}

impl ChannelCore {
    /// Commit an expired read unless an item or a completion already won.
    /// The stream keeps its own pending request and buffered owners through
    /// the ordinary consuming close path.
    pub(super) fn expire_actor_read(&self) {
        let mut inner = self.locked();
        let Some(ActorResult::Pending(write, _)) = inner.actor_result else {
            return;
        };
        if !inner.queue.is_empty() || inner.typed.as_ref().is_some_and(|state| state.active) {
            return;
        }
        inner.actor_result = Some(ActorResult::Ready(Terminal::refused(
            write,
            AskError::Timeout,
        )));
        inner.stream_closed = true;
        inner.sink_closed = true;
        // A later select must observe EOF without retrying admission of
        // an unpublished request. The consuming close still owns it.
        if let Some(producer) = inner
            .typed
            .as_mut()
            .and_then(|state| state.producer.as_mut())
        {
            producer.refused = true;
        }
        let cancellation = inner.actor_stream_cancellation.take();
        drop(inner);
        self.cancel_pending_admission();
        if let Some(cancel) = cancellation {
            cancel.close_reader();
        }
    }
}
