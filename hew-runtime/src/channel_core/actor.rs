//! The reader owns the unpublished request. Close, committed EOF or a terminal failure
//! release a successful producer, independently of queue occupancy.
use super::ChannelCore;
use crate::actor_native::wait_graph::{self, StreamRelease};
use crate::coro_state::HewCoroState;
use crate::generator_checked::WakeRelay;
use crate::internal::types::AskError;
use crate::lifetime::{live_actors::ActorIncarnation, local_handles};
use crate::mailbox::{self, native, SendOutcome};
use crate::wake::OwnedWaker;
use std::ptr;
use std::sync::Arc;

#[derive(Debug)]
pub(crate) struct Producer {
    request: Option<Request>,
    target: Option<ActorIncarnation>,
    release: Option<StreamRelease>,
    root: Option<crate::program_end::observer::Owner>,
    root_release: Option<wait_graph::join::Hold>,
    reading: bool,
    acknowledged: bool,
    pub(super) refused: bool,
}

#[derive(Debug)]
struct Request {
    token: local_handles::HewLocalPidId,
    admission: native::HewNativeAsk,
    relay: Arc<WakeRelay>,
}

impl Drop for Request {
    fn drop(&mut self) {
        local_handles::hew_actor_handle_release(self.token);
    }
}

/// Move the message to its reader. Failure leaves fields with the caller.
///
/// # Panics
/// An invalid compiler-supplied sink violates the typed pipe protocol.
///
/// # Safety
/// The sink belongs to this fresh pipe. The unique heap wrapper, its
/// descriptors and stamp satisfy the native mailbox ingress contract.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_stream_request(
    token: local_handles::HewLocalPidId,
    message: i32,
    payload: *mut std::ffi::c_void,
    size: usize,
    drop_payload: mailbox::HewMsgEnvelopeDropFn,
    release: Option<hew_cabi::value::HewValueReleaseStart>,
    caller: *const crate::actor_caller::HewSender,
    layout: *const hew_cabi::value::HewValueLayout,
    sink: *mut crate::stream::HewSink,
) -> i32 {
    // SAFETY: the compiler lends the final field of the unpublished payload.
    let core = unsafe { crate::stream::clone_sink_channel_core(sink) }.expect("actor pipe");
    let relay = Arc::new(WakeRelay::default());
    let wake = WakeRelay::descriptor(&relay);
    // SAFETY: the wrapper has the supplied size and generated drop glue.
    let Ok(envelope) = (unsafe {
        crate::cow_envelope::seal_checked(
            payload,
            size,
            drop_payload,
            release,
            layout,
            &raw const wake,
        )
    }) else {
        // SAFETY: sealing failed before field ownership transferred.
        unsafe { crate::mem::buf_free(payload) };
        return 1;
    };
    // SAFETY: the unpublished envelope retains the relay across reader changes.
    let admission = unsafe {
        // First pull can outlive the lexical scope. Seal the borrowed
        // sender snapshot now, while its owner still exists.
        (*envelope).delivery = crate::call_metadata::DeliveryContext::capture((*caller).metadata);
        native::request_wait_resume(
            token,
            message,
            envelope,
            ptr::null_mut(),
            &raw const wake,
            (*caller).stamp,
            None,
            crate::request_state::RequestAdmission::acknowledged(
                crate::request_state::RequestKind::CallWait,
            ),
        )
    }
    .expect("initialized request");
    let request = Request {
        admission,
        relay,
        token: local_handles::hew_actor_handle_retain(token),
    };
    core.locked().typed.as_mut().expect("actor stream").producer = Some(Box::new(Producer {
        request: Some(request),
        target: None,
        release: None,
        root: None,
        root_release: None,
        reading: false,
        acknowledged: false,
        refused: false,
    }));
    0
}

impl Producer {
    pub(super) fn rebind(&mut self, reader: Option<ActorIncarnation>) -> bool {
        self.release = None;
        self.root_release = None;
        if !self.reading && !self.acknowledged && self.request.is_none() {
            if let Some(target) = self.target {
                if let Some(reader) = reader.filter(|actor| !actor.is_none()) {
                    self.release = StreamRelease::install(target, reader);
                } else if let Some(owner) = self.root {
                    self.root_release = Some(wait_graph::join::Hold::install(target, owner, false));
                }
            }
        }
        self.release.is_some()
    }

    pub(super) fn transfer_owner(&mut self, owner: Option<crate::owned_value_budget::ValueOwner>) {
        if let Some(request) = &mut self.request {
            request.admission.transfer_owner(owner);
        }
    }

    pub(super) unsafe fn visit(
        &self,
        visitor: *const hew_cabi::managed::HewManagedStorageVisitor,
    ) -> i32 {
        // SAFETY: the exclusive Stream visit excludes admission and close.
        unsafe {
            native::visit_managed_request(self.request.as_ref().map(|r| &r.admission), visitor)
        }
    }
}

impl ChannelCore {
    /// Poll admission outside the pipe lock. It can transfer nested
    /// providers and an admitted producer can publish immediately.
    pub(crate) fn start_actor_read(&self, waker: &OwnedWaker) -> Option<ActorIncarnation> {
        let mut request = {
            let mut inner = self.locked();
            let producer = inner.typed.as_mut()?.producer.as_mut()?;
            if producer.refused {
                return None;
            }
            producer.reading = true;
            producer.root = wait_graph::join::root_owner();
            producer.root_release = None;
            producer.release = None;
            let Some(request) = producer.request.take() else {
                return producer.target;
            };
            request
        };
        request.relay.observe(waker);
        // Like a completion call, the first pull waits for mailbox capacity.
        // SAFETY: the sole reader owns this unpublished envelope and poll.
        let status = unsafe { native::poll_request_admission(&mut request.admission, false) };
        let target = request.admission.resolved_target;
        let mut inner = self.locked();
        let producer = inner.typed.as_mut()?.producer.as_mut()?;
        producer.target = target;
        match status {
            Ok(SendOutcome::WouldWait | SendOutcome::TransferPending) => {
                producer.request = Some(request);
            }
            Ok(
                SendOutcome::Enqueued
                | SendOutcome::Coalesced
                | SendOutcome::DroppedOld
                | SendOutcome::Dropped,
            ) => {}
            other => {
                producer.request = Some(request);
                producer.refused = true;
                drop(inner);
                self.refuse_actor_stream_result(match other {
                    Err(error) => error,
                    Ok(SendOutcome::Failed) => AskError::MailboxFull,
                    Ok(SendOutcome::Closed) => AskError::ActorStopped,
                    Ok(SendOutcome::ShuttingDown) => AskError::LocalShutdown,
                    _ => AskError::SendFailed,
                });
                return None;
            }
        }
        target
    }

    pub(crate) fn end_actor_read(&self, eof: bool) {
        let mut inner = self.locked();
        let bound = inner.actor_stream_cancellation.is_some();
        let declared = inner.queue.is_empty()
            && matches!(
                inner.actor_result,
                Some(super::actor_result::ActorResult::Declared)
            );
        let eof = eof || declared;
        let Some(state) = inner.typed.as_mut() else {
            return;
        };
        let Some(producer) = &mut state.producer else {
            return;
        };
        producer.reading = false;
        producer.acknowledged |= eof;
        if bound {
            producer.rebind(state.binding.as_ref().map(|b| b.actor_turn));
        }
        let completion = eof
            .then(|| inner.actor_stream_cancellation.clone())
            .flatten();
        drop(inner);
        if let Some(completion) = completion {
            completion.acknowledge();
        }
        self.cancel_pending_admission();
    }

    /// Withdraw any registered mailbox waiter while no read is polling this
    /// unpublished stream request, keeping the request intact for a later read
    /// or consuming close.
    pub(super) fn cancel_pending_admission(&self) {
        let mut request = {
            let mut inner = self.locked();
            let Some(producer) = inner
                .typed
                .as_mut()
                .and_then(|state| state.producer.as_mut())
            else {
                return;
            };
            let Some(request) = producer.request.take() else {
                return;
            };
            request
        };
        request.admission.cancel_wait();
        let mut inner = self.locked();
        if let Some(producer) = inner
            .typed
            .as_mut()
            .and_then(|state| state.producer.as_mut())
        {
            producer.request = Some(request);
        }
    }

    /// Release unopened or refused messages through the reader's normal
    /// consuming cursor, including any resumable argument destructors.
    pub(crate) fn take_actor_request(&self) -> *mut crate::release_walker::HewReleaseCursor {
        let request = self
            .locked()
            .typed
            .as_mut()
            .and_then(|s| s.producer.as_mut()?.request.take());
        let Some(mut request) = request else {
            return ptr::null_mut();
        };
        // SAFETY: this reader consumes the unique unpublished envelope.
        unsafe { crate::cow_envelope::release_cursor(request.admission.take_request()) }
    }

    pub(crate) fn retire_actor_stream(&self) {
        let producer = self.locked().typed.as_mut().and_then(|s| s.producer.take());
        // Dropping an unsubmitted request closes the same pipe's sink.
        drop(producer);
    }
}

/// Poll acknowledgement after the body releases its locals. A failed
/// or cancelled turn goes straight to normal fault settlement.
///
/// # Panics
/// The adapter must bind its hidden sink before entering the body.
///
/// # Safety
/// The dispatch adapter retains its bound invocation and optional fault.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_stream_poll_release(
    state: *mut HewCoroState,
    fault: *const crate::fault::HewFault,
) -> i32 {
    // SAFETY: the live adapter pins the invocation until finish.
    if !fault.is_null() || unsafe { crate::coro_state::hew_coro_state_is_cancelled(state) } != 0 {
        return 1;
    }
    // SAFETY: the handler bound its sink before entering user code.
    let binding = unsafe { &*state }
        .execution()
        .actor_stream()
        .expect("producer");
    binding.core.finish_actor_stream_result(None);
    let inner = binding.core.locked();
    i32::from(
        inner.stream_closed
            || inner
                .typed
                .as_ref()
                .and_then(|s| s.producer.as_ref())
                .is_none_or(|p| p.acknowledged),
    )
}

/// The current pull belongs to the polling continuation, including when
/// nested in a generator.
#[derive(Debug)]
pub(crate) struct ReadWait {
    parent: *const HewCoroState,
    edge: *mut wait_graph::HewActorWaitEdge,
    target: Option<ActorIncarnation>,
}

impl ReadWait {
    pub(crate) fn new(parent: *const HewCoroState) -> Self {
        Self {
            parent,
            edge: ptr::null_mut(),
            target: None,
        }
    }
    pub(crate) fn prepare(&mut self, target: Option<ActorIncarnation>) {
        if self.parent.is_null() {
            return;
        }
        // SAFETY: the read retains its parent and exclusively owns this edge.
        unsafe {
            if self.target != target {
                wait_graph::hew_actor_wait_edge_free(self.edge);
                self.edge = wait_graph::new_edge(&*self.parent, target, 5);
                self.target = target;
            }
            wait_graph::hew_actor_wait_edge_prepare(self.edge, self.parent);
        }
    }
    pub(crate) fn cycle(&self) -> *mut crate::fault::HewFault {
        // SAFETY: this exclusive poll prepared the edge before testing readiness.
        unsafe {
            if wait_graph::hew_actor_wait_edge_pending(self.edge) != 0 {
                return wait_graph::hew_actor_wait_edge_fault(self.edge);
            }
        }
        ptr::null_mut()
    }
}

impl Drop for ReadWait {
    fn drop(&mut self) {
        // SAFETY: this is the final owner of the registration.
        unsafe { wait_graph::hew_actor_wait_edge_free(self.edge) };
    }
}
