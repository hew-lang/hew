//! One owned completion call, from admission through non-consuming readiness to
//! the selected reply or rejected request. Ordinary calls and select arms use
//! this same operation; a borrowed task observation is a different lifetime.

use crate::actor_native::wait_graph::join;
use crate::coro_sleep::{
    hew_coro_sleep_free, hew_coro_sleep_until_new, timer_status, HewCoroSleep,
};
use crate::internal::types::AskError;
use crate::lifetime::live_actors::ActorIncarnation;
use crate::lifetime::local_handles::HewLocalPidId;
use crate::mailbox::native::{poll_request_admission, request_wait_resume, HewNativeAsk};
use crate::mailbox::{HewMsgEnvelope, HewMsgEnvelopeDropFn};
use crate::release_walker::{HewReleaseCursor, ReleaseDriver};
use crate::reply_channel::native::{
    hew_reply_channel_new_native, hew_reply_channel_poll_native, hew_reply_channel_status_native,
};
use crate::reply_channel::{
    hew_reply_channel_cancel, hew_reply_channel_free, HewReplyChannel, HewReplyDropFn,
};
use crate::request_state::{RequestAdmission, RequestKind, RequestOutcome, RequestState};
use crate::wake::HewWaker;
use hew_cabi::value::HewValueReleaseStart;
use std::sync::Arc;
use std::{ffi::c_void, ptr};

#[derive(Debug)]
enum CallState {
    Admitting,
    Waiting,
    Ready(RequestOutcome),
    Taken,
    /// Reply was cleanly delivered and taken; no pending sender or reply remains.
    TakenClean,
}

#[derive(Debug)]
struct LocalCall {
    joined: Option<join::Call>,
    admission: Option<Box<HewNativeAsk>>,
    channel: *mut HewReplyChannel,
    timer: *mut HewCoroSleep,
    request: Option<Arc<RequestState>>,
    /// The handle the call names: a role token, or an actor's own.
    token: HewLocalPidId,
}

impl LocalCall {
    fn take_request(&mut self) -> *mut HewMsgEnvelope {
        self.admission
            .as_deref_mut()
            .map_or(ptr::null_mut(), HewNativeAsk::take_request)
    }
}

#[derive(Debug)]
enum CallRoute {
    Local(LocalCall),
    Imported(crate::platform::host_io::ImportedActorCall),
}

/// Fixed storage size (in bytes) reserved inside a caller coroutine frame for
/// an in-place [`HewActorCall`] slot.
pub const HEW_ACTOR_CALL_SLOT_BYTES: usize = 144;
/// Required alignment (in bytes) for an in-place [`HewActorCall`] slot.
pub const HEW_ACTOR_CALL_SLOT_ALIGN: u32 = 16;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum CallBacking {
    Boxed,
    InPlace,
}

/// The request and eventual result remain owned here until an explicit take.
/// Its drop withdraws an undispatched request or tombstones a dispatched reply.
#[derive(Debug)]
pub struct HewActorCall {
    route: CallRoute,
    owned_target: Option<HewLocalPidId>,
    expected_size: usize,
    kind: RequestKind,
    state: CallState,
    pub(crate) target: Option<ActorIncarnation>,
    cleanup_started: bool,
    cleanup: Option<Box<ReleaseDriver>>,
    rejected_payload: *mut HewReleaseCursor,
    backing: CallBacking,
}

const _: () = {
    assert!(std::mem::size_of::<HewActorCall>() <= HEW_ACTOR_CALL_SLOT_BYTES);
    assert!(std::mem::align_of::<HewActorCall>() <= HEW_ACTOR_CALL_SLOT_ALIGN as usize);
};

/// Visit typed reply storage currently retained by a scoped actor call.
/// # Safety
/// The slot contains a live call operation outside a concurrent poll or take.
#[no_mangle]
pub unsafe extern "C" fn hew_managed_visit_actor_call(
    slot: *const c_void,
    visitor: *const hew_cabi::managed::HewManagedStorageVisitor,
) -> i32 {
    // SAFETY: the walk retains this slot.
    if unsafe { crate::owned_value_budget::postpone(hew_managed_visit_actor_call, slot, visitor) } {
        return 0;
    }
    // SAFETY: the select/invocation owner retains its affine operation.
    unsafe {
        let pointer = slot.cast::<*mut HewActorCall>().read();
        let Some(call) = pointer.as_mut() else {
            return 0;
        };
        if let Some(driver) = &mut call.cleanup {
            let status = crate::release_walker::hew_managed_visit_release_driver(
                ptr::from_mut(&mut **driver).cast(),
                visitor,
            );
            if status != 0 {
                return status;
            }
        }
        match &call.route {
            CallRoute::Local(local) => {
                let status = crate::mailbox::native::visit_managed_request(
                    local.admission.as_deref(),
                    visitor,
                );
                if status != 0 {
                    return status;
                }
                crate::reply_channel::native::visit_managed_reply(local.channel, visitor)
            }
            // Wire bytes belong to the transport. This route decodes directly
            // into the selected caller result, retaining no typed reply slot.
            CallRoute::Imported(imported) => imported.visit_managed(visitor),
        }
    }
}

impl HewActorCall {
    /// Where an imported call's request went, for a wait-cycle probe.
    pub(crate) fn remote_escape(
        &self,
    ) -> Option<Arc<dyn crate::actor_native::wait_graph::remote::Escape>> {
        match &self.route {
            CallRoute::Local(_) => None,
            CallRoute::Imported(imported) => imported.remote_escape(),
        }
    }

    /// Read the immutable diagnostic while this operation retains its route.
    pub(crate) fn failure_snapshot(&self) -> Option<Arc<crate::failure_snapshot::FailureSnapshot>> {
        match &self.route {
            // SAFETY: the operation retains its waiter-side channel until cleanup.
            CallRoute::Local(local) => {
                local
                    .joined
                    .as_ref()
                    .and_then(join::Call::failure)
                    .or_else(|| {
                        // SAFETY: the call retains the channel until its cleanup.
                        unsafe { crate::reply_channel::published_failure(local.channel) }
                    })
            }
            CallRoute::Imported(imported) => imported.failure_snapshot(),
        }
    }

    unsafe fn prepare_cleanup(&mut self) {
        if self.cleanup_started {
            return;
        }
        self.cleanup_started = true;
        if let CallRoute::Local(local) = &mut self.route {
            local.joined = None;
        }
        if matches!(self.state, CallState::TakenClean) && self.rejected_payload.is_null() {
            return;
        }
        // SAFETY: this operation owns both receiving and unpublished request slots.
        unsafe {
            let (request, reply) = match &mut self.route {
                CallRoute::Local(local) => {
                    if (!matches!(self.state, CallState::Taken | CallState::TakenClean)
                        || self.kind.is_completion())
                        && !crate::program_end::leaves_accepted_requests()
                    {
                        if let Some(request) = &local.request {
                            request.withdraw();
                        } else {
                            crate::reply_channel::withdraw_native_request(local.channel);
                        }
                    }
                    let reply = crate::reply_channel::native::cancel_take_release(local.channel);
                    (local.take_request(), reply)
                }
                CallRoute::Imported(imported) => (imported.prepare_cleanup(), ptr::null_mut()),
            };
            let request = crate::cow_envelope::release_cursor(request);
            let cursor = HewReleaseCursor::join([self.rejected_payload, request, reply]);
            self.rejected_payload = ptr::null_mut();
            if !cursor.is_null() {
                self.cleanup = Some(ReleaseDriver::new(cursor));
            }
        }
    }

    /// Attempt the first local admission using stack-resident `initial_admission`,
    /// boxing it into `LocalCall::admission` only when backpressure, an active
    /// transfer, refusal, or an expired deadline requires keeping it across polls.
    unsafe fn poll_initial(&mut self, mut initial_admission: Option<HewNativeAsk>) -> i32 {
        use crate::mailbox::SendOutcome;
        let deadline = self.poll_deadline();
        if deadline != -1 {
            self.local().admission = initial_admission.map(Box::new);
            return deadline;
        }
        let reject = matches!(self.kind, RequestKind::CallReject | RequestKind::SendReject);
        let (result, resolved_target) = match initial_admission.as_mut() {
            Some(admission) => {
                // SAFETY: this operation exclusively owns the admission.
                let r = unsafe { poll_request_admission(admission, reject) };
                (r, admission.resolved_target)
            }
            None => (Err(AskError::SendFailed), None),
        };
        if resolved_target.is_some() {
            self.target = resolved_target;
        }
        let discarded = match result {
            Ok(SendOutcome::WouldWait | SendOutcome::TransferPending) => {
                self.local().admission = initial_admission.map(Box::new);
                return self.poll_deadline();
            }
            Ok(SendOutcome::Enqueued | SendOutcome::Coalesced | SendOutcome::DroppedOld) => false,
            Ok(SendOutcome::Dropped) => true,
            other => {
                let error = match other {
                    Err(error) => error,
                    Ok(SendOutcome::Failed) => AskError::MailboxFull,
                    Ok(SendOutcome::Closed) => AskError::ActorStopped,
                    Ok(SendOutcome::ShuttingDown) => AskError::LocalShutdown,
                    _ => AskError::SendFailed,
                };
                self.local().admission = initial_admission.map(Box::new);
                self.state = CallState::Ready(RequestOutcome::Refused(error));
                return error as i32;
            }
        };
        if !self.kind.is_completion() {
            self.state = CallState::Ready(RequestOutcome::Submitted { discarded });
            return 0;
        }
        self.state = CallState::Waiting;
        // SAFETY: `self` is now in `Waiting` and owns its reply channel.
        unsafe { self.poll() }
    }

    /// Expiry prevents fresh admission; an already published reply retains its
    /// terminal outcome even when the caller resumes after the deadline.
    pub(crate) unsafe fn poll(&mut self) -> i32 {
        use crate::mailbox::SendOutcome;
        if let CallRoute::Imported(imported) = &self.route {
            return match self.state {
                CallState::Ready(outcome) => outcome.code(),
                CallState::Taken | CallState::TakenClean => -2,
                CallState::Admitting | CallState::Waiting => {
                    // SAFETY: this call exclusively drives the imported operation.
                    let status = unsafe { imported.poll() };
                    if status == 0 {
                        self.state = CallState::Ready(RequestOutcome::Completed(0));
                    }
                    status
                }
            };
        }
        if matches!(self.state, CallState::Waiting | CallState::Admitting)
            && matches!(&self.route, CallRoute::Local(local) if local.joined.as_ref().is_some_and(|call| call.failure().is_some()))
        {
            self.state =
                CallState::Ready(RequestOutcome::Completed(AskError::HandlerTrapped as i32));
        }
        match self.state {
            CallState::Ready(outcome) => return outcome.code(),
            CallState::Taken | CallState::TakenClean => return -2,
            CallState::Admitting => {
                let deadline = self.poll_deadline();
                if deadline != -1 {
                    return deadline;
                }
                let reject = matches!(self.kind, RequestKind::CallReject | RequestKind::SendReject);
                let (result, resolved_target) = match self.local().admission.as_deref_mut() {
                    Some(admission) => {
                        // SAFETY: this operation exclusively owns the admission.
                        let r = unsafe { poll_request_admission(admission, reject) };
                        (r, admission.resolved_target)
                    }
                    None => (Err(AskError::SendFailed), None),
                };
                if resolved_target.is_some() {
                    self.target = resolved_target;
                }
                let discarded = match result {
                    Ok(SendOutcome::WouldWait | SendOutcome::TransferPending) => {
                        return self.poll_deadline();
                    }
                    Ok(
                        SendOutcome::Enqueued | SendOutcome::Coalesced | SendOutcome::DroppedOld,
                    ) => false,
                    Ok(SendOutcome::Dropped) => true,
                    other => {
                        let error = match other {
                            Err(error) => error,
                            Ok(SendOutcome::Failed) => AskError::MailboxFull,
                            Ok(SendOutcome::Closed) => AskError::ActorStopped,
                            Ok(SendOutcome::ShuttingDown) => AskError::LocalShutdown,
                            Ok(SendOutcome::Oom) => AskError::Backpressure,
                            _ => AskError::SendFailed,
                        };
                        self.state = CallState::Ready(RequestOutcome::Refused(error));
                        return error as i32;
                    }
                };
                if !self.kind.is_completion() {
                    self.state = CallState::Ready(RequestOutcome::Submitted { discarded });
                    return 0;
                }
                // Admission transferred its request and sender reference.
                self.local().admission = None;
                self.state = CallState::Waiting;
            }
            CallState::Waiting => {}
        }
        // SAFETY: this operation owns the only receiving reference and knows
        // the exact reply size. Readiness does not take any payload.
        let channel = self.local().channel;
        // SAFETY: this operation owns the live channel with its checked reply size.
        let status = unsafe { hew_reply_channel_status_native(channel, self.expected_size) };
        if status != -1 {
            let status = self.answer_unrun(status);
            self.state = CallState::Ready(RequestOutcome::Completed(status));
            return status;
        }
        self.poll_deadline()
    }

    /// A request its receiver's mailbox freed unrun answers by the ruling of
    /// the role it was called through (spec 5.10.3): `Restarting` while the
    /// role comes back or a later incarnation holds it, since its handler
    /// never ran and the caller may call again. Through an actor's own handle,
    /// a role that is gone, or a turn a stall cancelled on a live
    /// incarnation, it stays orphaned and answers `Dead`.
    fn answer_unrun(&self, status: i32) -> i32 {
        if status != AskError::OrphanedAsk as i32 {
            return status;
        }
        let (CallRoute::Local(local), Some(queued_on)) = (&self.route, self.target) else {
            return status;
        };
        // SAFETY: the operation retains its receiving channel reference.
        if unsafe { crate::reply_channel::native_request_dispatched(local.channel) } {
            return status;
        }
        if crate::supervisor::actor_role_refusal_restarts(local.token, Some(queued_on)) {
            AskError::ActorRestarting as i32
        } else {
            status
        }
    }

    fn poll_deadline(&mut self) -> i32 {
        let unadmitted = matches!(self.state, CallState::Admitting);
        let local = self.local();
        let deadline = local.request.as_ref().map_or_else(
            crate::request_deadline::RequestDeadline::default,
            |request| request.deadline,
        );
        let (timer, channel) = (local.timer, local.channel);
        if timer.is_null() {
            return -1;
        }
        // SAFETY: the operation uniquely owns its optional timer.
        let status = unsafe { timer_status(timer) };
        // SAFETY: this operation retains the immutable channel metadata.
        let expired = deadline.expired();
        if status == 0 && !expired {
            return -1;
        }
        if let Some(admission) = &mut self.local().admission {
            admission.cancel_wait();
        }
        if status > 1 {
            self.state = CallState::Ready(RequestOutcome::Completed(-2));
            return -2;
        }
        if channel.is_null() {
            if let Some(request) = &self.local().request {
                request.withdraw();
            }
            self.state = CallState::Ready(RequestOutcome::Refused(AskError::Timeout));
            return AskError::Timeout as i32;
        }
        // SAFETY: expiry shares the reply publication lock, preserving a reply
        // that already won and withdrawing only an unclaimed request.
        unsafe { crate::reply_channel::native::expire_native_request(channel) };
        // SAFETY: the operation still owns its receiver and exact reply layout.
        let result = unsafe { hew_reply_channel_status_native(channel, self.expected_size) };
        let result = self.answer_unrun(result);
        if result != -1 {
            self.state = CallState::Ready(if unadmitted {
                RequestOutcome::refused(result)
            } else {
                RequestOutcome::Completed(result)
            });
        }
        result
    }

    /// Take a ready result without discarding its admission evidence.
    /// # Safety
    /// This operation is ready and unique; output holds the completion reply.
    pub(crate) unsafe fn take_outcome(&mut self, output: *mut c_void) -> RequestOutcome {
        let mut clean_local = false;
        let outcome = match self.state {
            CallState::Ready(outcome) => match &self.route {
                CallRoute::Local(local) => {
                    if let RequestOutcome::Completed(0) = outcome {
                        // SAFETY: readiness leaves the exact reply owned by this call.
                        let taken = unsafe {
                            hew_reply_channel_poll_native(local.channel, self.expected_size, output)
                        };
                        debug_assert_eq!(taken, 0, "ready reply changes before its unique take");
                        clean_local = local.admission.is_none();
                    } else if matches!(outcome, RequestOutcome::Submitted { .. }) {
                        // A clean one-way submission with no pending admission
                        // wait and no request state has nothing left for
                        // `prepare_cleanup` to withdraw or release.
                        clean_local = local.admission.is_none() && local.request.is_none();
                    }
                    outcome
                }
                // SAFETY: this imported operation and output belong to the caller.
                CallRoute::Imported(imported) => unsafe { imported.take_outcome(output) },
            },
            _ => return RequestOutcome::Completed(-2),
        };
        self.state = if clean_local {
            CallState::TakenClean
        } else {
            CallState::Taken
        };
        outcome
    }

    fn detach_request(&mut self) -> *mut HewMsgEnvelope {
        match &mut self.route {
            CallRoute::Local(local) => local.take_request(),
            CallRoute::Imported(imported) => imported.detach_request(),
        }
    }

    fn local(&mut self) -> &mut LocalCall {
        match &mut self.route {
            CallRoute::Local(local) => local,
            CallRoute::Imported(_) => unreachable!("local admission requires a local route"),
        }
    }
}

#[cfg(not(target_arch = "wasm32"))]
impl HewActorCall {
    /// Keep the dispatch observer. Dropping this call retires the admission
    /// timer, which no longer applies once a one-way submission is accepted.
    pub(crate) fn queued_request(&mut self) -> Arc<RequestState> {
        assert!(matches!(
            self.state,
            CallState::Taken | CallState::TakenClean
        ));
        self.local()
            .request
            .clone()
            .expect("queued inbound request carries RequestState")
    }

    pub(crate) fn unaccepted(&self) -> bool {
        matches!(self.state, CallState::Ready(RequestOutcome::Refused(_)))
    }

    pub(crate) fn is_admitted_one_way(&self) -> bool {
        !self.kind.is_completion()
            && matches!(
                self.state,
                CallState::Ready(RequestOutcome::Submitted { discarded: false })
                    | CallState::Taken
                    | CallState::TakenClean
            )
    }
}

impl Drop for HewActorCall {
    fn drop(&mut self) {
        // SAFETY: all three operations belong to this call. Cancellation wins
        // against dispatch before any sender reference can be released.
        unsafe {
            let clean =
                matches!(self.state, CallState::TakenClean) && self.rejected_payload.is_null();
            if !clean {
                self.prepare_cleanup();
            }
            if let Some(target) = self.owned_target.take() {
                crate::lifetime::local_handles::hew_actor_handle_release(target);
            }
            match &mut self.route {
                CallRoute::Local(local) => {
                    // The graph reads the channel through this entry.
                    local.joined = None;
                    if !clean {
                        hew_reply_channel_cancel(local.channel);
                        local.admission = None;
                    }
                    if !local.timer.is_null() {
                        hew_coro_sleep_free(local.timer);
                    }
                    hew_reply_channel_free(local.channel);
                }
                CallRoute::Imported(_) => {}
            }
        }
    }
}

/// Transfer fresh request fields and start admission without parking the
/// caller, initializing [`HewActorCall`] directly inside caller coroutine
/// frame storage `slot` ([`HEW_ACTOR_CALL_SLOT_BYTES`] bytes, `align 16`).
/// `policy` is zero for Wait and one for Reject. `deadline_ns` is a local
/// monotonic expiry, or -1 for no request deadline.
///
/// # Safety
/// `slot` points to writable 16-byte-aligned storage of at least
/// [`HEW_ACTOR_CALL_SLOT_BYTES`] bytes live until [`hew_actor_call_free`].
/// `caller` points to a live sender with its snapshot borrowed through this call.
/// `payload` is null or an owned malloc wrapper with matching size/destructor.
/// The reply descriptor and retained waker obey their native contracts.
#[no_mangle]
#[allow(
    clippy::too_many_arguments,
    reason = "compiler-private typed operation ABI"
)]
pub unsafe extern "C" fn hew_actor_call_init_in_place(
    slot: *mut HewActorCall,
    token: HewLocalPidId,
    message: i32,
    payload: *mut c_void,
    size: usize,
    drop_payload: HewMsgEnvelopeDropFn,
    reply_size: usize,
    drop_reply: Option<HewReplyDropFn>,
    waker: *const HewWaker,
    deadline_ns: i64,
    policy: i32,
    payload_release: Option<HewValueReleaseStart>,
    reply_release: Option<HewValueReleaseStart>,
    caller: *const crate::actor_caller::HewSender,
    dispatch: *const c_void,
    payload_layout: *const hew_cabi::value::HewValueLayout,
    reply_layout: *const hew_cabi::value::HewValueLayout,
    out_status: *mut i32,
) -> *mut HewActorCall {
    // SAFETY: caller retains `slot` and `payload` fields until sealing succeeds.
    unsafe {
        out_status.write(0);
        let envelope = match crate::cow_envelope::seal_checked(
            payload,
            size,
            drop_payload,
            payload_release,
            payload_layout,
            waker,
        ) {
            Ok(envelope) => envelope,
            Err(status) => {
                out_status.write(status);
                return ptr::null_mut();
            }
        };
        (*envelope).delivery = crate::call_metadata::DeliveryContext::capture((*caller).metadata);
        actor_call_resume_into(
            Some(slot),
            token,
            message,
            envelope,
            reply_size,
            drop_reply,
            waker,
            deadline_ns,
            RequestAdmission::acknowledged(if policy == 0 {
                RequestKind::CallWait
            } else {
                RequestKind::CallReject
            }),
            reply_release,
            (*caller).stamp,
            dispatch,
            crate::platform::host_io::RemoteAdmissionSlot::NONE,
            reply_layout,
        )
    }
}

/// Combined in-place [`HewActorCall`] + inline-SBO envelope constructor.
/// Collapses a `<= 64B` actor `ask` to 1 envelope + 1 reply channel allocation.
///
/// # Safety
/// `slot` satisfies [`hew_actor_call_init_in_place`]; `src` points to `size`
/// initialized wrapper bytes live for this call.
#[no_mangle]
#[allow(
    clippy::too_many_arguments,
    reason = "compiler-private typed operation ABI"
)]
pub unsafe extern "C" fn hew_actor_call_init_inline(
    slot: *mut HewActorCall,
    token: HewLocalPidId,
    message: i32,
    src: *const c_void,
    size: usize,
    drop_payload: HewMsgEnvelopeDropFn,
    reply_size: usize,
    drop_reply: Option<HewReplyDropFn>,
    waker: *const HewWaker,
    deadline_ns: i64,
    policy: i32,
    payload_release: Option<HewValueReleaseStart>,
    reply_release: Option<HewValueReleaseStart>,
    caller: *const crate::actor_caller::HewSender,
    dispatch: *const c_void,
    payload_layout: *const hew_cabi::value::HewValueLayout,
    reply_layout: *const hew_cabi::value::HewValueLayout,
    out_status: *mut i32,
) -> *mut HewActorCall {
    // SAFETY: caller lends `src` for synchronous sealing and retains `slot`.
    unsafe {
        out_status.write(0);
        let envelope = match crate::cow_envelope::seal_checked_inline(
            src,
            size,
            drop_payload,
            payload_release,
            payload_layout,
            waker,
        ) {
            Ok(envelope) => envelope,
            Err(status) => {
                out_status.write(status);
                return ptr::null_mut();
            }
        };
        (*envelope).delivery = crate::call_metadata::DeliveryContext::capture((*caller).metadata);
        actor_call_resume_into(
            Some(slot),
            token,
            message,
            envelope,
            reply_size,
            drop_reply,
            waker,
            deadline_ns,
            RequestAdmission::acknowledged(if policy == 0 {
                RequestKind::CallWait
            } else {
                RequestKind::CallReject
            }),
            reply_release,
            (*caller).stamp,
            dispatch,
            crate::platform::host_io::RemoteAdmissionSlot::NONE,
            reply_layout,
        )
    }
}

/// Start a boxed call for a remote inbound request.
#[cfg(not(target_arch = "wasm32"))]
#[allow(
    clippy::too_many_arguments,
    reason = "the checked request and reply carry one complete admission contract"
)]
pub(crate) unsafe fn actor_call_new(
    token: HewLocalPidId,
    message: i32,
    payload: *mut c_void,
    size: usize,
    drop_payload: HewMsgEnvelopeDropFn,
    reply_size: usize,
    drop_reply: Option<HewReplyDropFn>,
    waker: *const HewWaker,
    deadline_ns: i64,
    kind: RequestKind,
    payload_release: Option<HewValueReleaseStart>,
    reply_release: Option<HewValueReleaseStart>,
    caller: crate::actor_caller::HewCallerStamp,
    dispatch: *const c_void,
    remote_admission: crate::platform::host_io::RemoteAdmissionSlot,
    payload_layout: *const hew_cabi::value::HewValueLayout,
    reply_layout: *const hew_cabi::value::HewValueLayout,
    delivery: crate::call_metadata::DeliveryContext,
) -> *mut HewActorCall {
    let mut rejected_payload = ptr::null_mut();
    let envelope = if payload.is_null() {
        ptr::null_mut()
    } else {
        // SAFETY: this call owns the fresh payload on every outcome.
        let envelope =
            unsafe { crate::mailbox::hew_msg_envelope_new(payload, size, Some(drop_payload)) };
        if envelope.is_null() {
            // SAFETY: no envelope accepted the transferred fields.
            unsafe {
                if let Some(start) = payload_release {
                    rejected_payload = HewReleaseCursor::payload(payload, size, start, true);
                } else {
                    drop_payload(payload);
                    crate::mem::buf_free(payload);
                }
            }
        }
        if !envelope.is_null() {
            // SAFETY: this unpublished envelope belongs to the operation.
            unsafe {
                (*envelope).delivery = delivery;
                (*envelope).release_start = payload_release;
                crate::cow_envelope::set_layout(envelope, payload_layout);
            };
        }
        envelope
    };
    // SAFETY: the sealed constructor takes this envelope and the same protocol.
    unsafe {
        let operation = actor_call_resume_into(
            None,
            token,
            message,
            envelope,
            reply_size,
            drop_reply,
            waker,
            deadline_ns,
            RequestAdmission::acknowledged(kind),
            reply_release,
            caller,
            dispatch,
            remote_admission,
            reply_layout,
        );
        (*operation).rejected_payload = rejected_payload;
        operation
    }
}

/// Start the same operation using a sealed request, preserving its identity,
/// and initialize it directly in `slot`.
///
/// # Safety
/// `slot` satisfies [`hew_actor_call_init_in_place`]. `caller` points to a
/// live stamp copied before this function returns. `envelope` is null or
/// uniquely owns the checked target's request protocol. The reply descriptor
/// and retained waker obey their native contracts.
#[no_mangle]
#[allow(
    clippy::too_many_arguments,
    reason = "compiler-private typed operation ABI"
)]
pub unsafe extern "C" fn hew_actor_call_resume_in_place(
    slot: *mut HewActorCall,
    token: HewLocalPidId,
    message: i32,
    envelope: *mut HewMsgEnvelope,
    reply_size: usize,
    drop_reply: Option<HewReplyDropFn>,
    waker: *const HewWaker,
    deadline_ns: i64,
    policy: i32,
    reply_release: Option<HewValueReleaseStart>,
    caller: *const crate::actor_caller::HewSender,
    dispatch: *const c_void,
    reply_layout: *const hew_cabi::value::HewValueLayout,
) -> *mut HewActorCall {
    // SAFETY: forwards `slot` and the owned request.
    unsafe {
        actor_call_resume_into(
            Some(slot),
            token,
            message,
            envelope,
            reply_size,
            drop_reply,
            waker,
            deadline_ns,
            RequestAdmission::acknowledged(if policy == 0 {
                RequestKind::CallWait
            } else {
                RequestKind::CallReject
            }),
            reply_release,
            (*caller).stamp,
            dispatch,
            crate::platform::host_io::RemoteAdmissionSlot::NONE,
            reply_layout,
        )
    }
}

#[inline]
unsafe fn write_or_box_call(
    slot: Option<*mut HewActorCall>,
    mut value: HewActorCall,
) -> *mut HewActorCall {
    if let Some(slot_ptr) = slot {
        debug_assert!(!slot_ptr.is_null());
        debug_assert_eq!(
            (slot_ptr as usize) % (HEW_ACTOR_CALL_SLOT_ALIGN as usize),
            0
        );
        value.backing = CallBacking::InPlace;
        // SAFETY: `slot_ptr` is uniquely owned, writable, 16B-aligned frame storage.
        unsafe { ptr::write(slot_ptr, value) };
        slot_ptr
    } else {
        value.backing = CallBacking::Boxed;
        Box::into_raw(Box::new(value))
    }
}

#[allow(
    clippy::too_many_arguments,
    clippy::too_many_lines,
    reason = "the checked request and reply carry one complete admission contract"
)]
unsafe fn actor_call_resume_into(
    slot: Option<*mut HewActorCall>,
    token: HewLocalPidId,
    message: i32,
    envelope: *mut HewMsgEnvelope,
    reply_size: usize,
    drop_reply: Option<HewReplyDropFn>,
    waker: *const HewWaker,
    deadline_ns: i64,
    mode: RequestAdmission,
    reply_release: Option<HewValueReleaseStart>,
    caller: crate::actor_caller::HewCallerStamp,
    dispatch: *const c_void,
    remote_admission: crate::platform::host_io::RemoteAdmissionSlot,
    reply_layout: *const hew_cabi::value::HewValueLayout,
) -> *mut HewActorCall {
    let kind = mode.kind;
    // SAFETY: caller transfers `envelope` ownership when `Some` is returned.
    if let Some(imported) = unsafe {
        crate::platform::host_io::try_start_imported_actor_call(
            token,
            dispatch,
            message,
            envelope,
            reply_size,
            deadline_ns,
            waker,
            mode,
        )
    } {
        // SAFETY: `slot` (if present) is writable frame storage.
        let operation = unsafe {
            write_or_box_call(
                slot,
                HewActorCall {
                    route: CallRoute::Imported(imported),
                    owned_target: None,
                    expected_size: reply_size,
                    kind,
                    state: CallState::Waiting,
                    target: None,
                    cleanup_started: false,
                    cleanup: None,
                    rejected_payload: ptr::null_mut(),
                    backing: CallBacking::Boxed,
                },
            )
        };
        // SAFETY: the operation exclusively owns the remote readiness state.
        unsafe { (*operation).poll() };
        return operation;
    }
    let channel = if kind.is_completion() {
        // SAFETY: registration precedes any request publication.
        unsafe { hew_reply_channel_new_native(waker, drop_reply, reply_release, reply_layout) }
    } else {
        ptr::null_mut()
    };
    let deadline = crate::request_deadline::RequestDeadline::from_raw(deadline_ns);
    // A local immediate sender checks expiry at admission and has no wait to
    // wake. An authenticated inbound request still needs its queue observer.
    let timer = if deadline_ns >= 0 && !mode.immediate {
        // SAFETY: the descriptor remains live for construction and is retained.
        unsafe { hew_coro_sleep_until_new(deadline_ns, waker) }
    } else {
        ptr::null_mut()
    };
    let observe_queue = remote_admission.is_some() && channel.is_null();
    let (admission, message) = remote_admission.through_target(token, message);
    // SAFETY: metadata is installed once before either owner publishes it.
    let request = unsafe {
        if channel.is_null() {
            if deadline.raw() >= 0 || admission.is_some() || observe_queue {
                let state = RequestState::new(deadline, admission);
                Some(Arc::new(if observe_queue {
                    state.with_observer(crate::wake::OwnedWaker::retain(&*waker))
                } else {
                    state
                }))
            } else {
                None
            }
        } else if deadline.raw() >= 0 || admission.is_some() {
            crate::reply_channel::configure_native_request(channel, deadline, admission);
            crate::reply_channel::native_request_state(channel)
        } else {
            None
        }
    };
    // SAFETY: the operation transfers its envelope and retains this exact state.
    let admission = unsafe {
        request_wait_resume(
            token,
            message,
            envelope,
            channel.cast(),
            waker,
            caller,
            request.clone(),
            mode,
        )
    };
    // SAFETY: `slot` (if present) is writable frame storage.
    let operation = unsafe {
        write_or_box_call(
            slot,
            HewActorCall {
                route: CallRoute::Local(LocalCall {
                    joined: None,
                    admission: None,
                    channel,
                    timer,
                    request,
                    token,
                }),
                owned_target: None,
                expected_size: reply_size,
                kind,
                state: CallState::Admitting,
                target: None,
                cleanup_started: false,
                cleanup: None,
                rejected_payload: ptr::null_mut(),
                backing: CallBacking::Boxed,
            },
        )
    };
    // SAFETY: the first attempt establishes admission in source evaluation order
    // and captures `operation.target` directly from the pinned receiver.
    unsafe { (*operation).poll_initial(admission) };
    operation
}

/// Seal a mailbox message before transferring its fields and optional actor
/// descriptor, initializing the submission directly in `slot`. A null result
/// leaves those fields with the caller.
/// # Safety
/// `slot` satisfies [`hew_actor_call_init_in_place`]. The wrapper shallowly
/// references the caller's uniquely owned message fields; all descriptors
/// match the selected handler and remain live through this call.
#[no_mangle]
#[allow(
    clippy::too_many_arguments,
    reason = "compiler-private typed submission ABI"
)]
pub unsafe extern "C" fn hew_actor_submit_init_in_place(
    slot: *mut HewActorCall,
    token: HewLocalPidId,
    message: i32,
    payload: *mut c_void,
    size: usize,
    drop_payload: HewMsgEnvelopeDropFn,
    waker: *const HewWaker,
    deadline_ns: i64,
    kind: u8,
    payload_release: Option<HewValueReleaseStart>,
    caller: *const crate::actor_caller::HewSender,
    dispatch: *const c_void,
    owns_target: bool,
    payload_layout: *const hew_cabi::value::HewValueLayout,
    out_status: *mut i32,
) -> *mut HewActorCall {
    // SAFETY: forwards to in-place submission initializer.
    unsafe {
        submit_init(
            Some(slot),
            token,
            message,
            payload,
            false,
            size,
            drop_payload,
            waker,
            deadline_ns,
            kind,
            payload_release,
            caller,
            dispatch,
            owns_target,
            payload_layout,
            out_status,
        )
    }
}

/// Combined in-place [`HewActorCall`] + inline-SBO submission initializer.
///
/// # Safety
/// `slot` satisfies [`hew_actor_call_init_in_place`]; `src` points to `size`
/// initialized wrapper bytes live for this call.
#[no_mangle]
#[allow(
    clippy::too_many_arguments,
    reason = "compiler-private typed submission ABI"
)]
pub unsafe extern "C" fn hew_actor_submit_init_inline(
    slot: *mut HewActorCall,
    token: HewLocalPidId,
    message: i32,
    src: *const c_void,
    size: usize,
    drop_payload: HewMsgEnvelopeDropFn,
    waker: *const HewWaker,
    deadline_ns: i64,
    kind: u8,
    payload_release: Option<HewValueReleaseStart>,
    caller: *const crate::actor_caller::HewSender,
    dispatch: *const c_void,
    owns_target: bool,
    payload_layout: *const hew_cabi::value::HewValueLayout,
    out_status: *mut i32,
) -> *mut HewActorCall {
    // SAFETY: forwards to in-place inline submission initializer.
    unsafe {
        submit_init(
            Some(slot),
            token,
            message,
            src.cast_mut(),
            true,
            size,
            drop_payload,
            waker,
            deadline_ns,
            kind,
            payload_release,
            caller,
            dispatch,
            owns_target,
            payload_layout,
            out_status,
        )
    }
}

#[allow(
    clippy::too_many_arguments,
    reason = "compiler-private typed submission ABI"
)]
unsafe fn submit_init(
    slot: Option<*mut HewActorCall>,
    token: HewLocalPidId,
    message: i32,
    payload_or_src: *mut c_void,
    inline_src: bool,
    size: usize,
    drop_payload: HewMsgEnvelopeDropFn,
    waker: *const HewWaker,
    deadline_ns: i64,
    kind: u8,
    payload_release: Option<HewValueReleaseStart>,
    caller: *const crate::actor_caller::HewSender,
    dispatch: *const c_void,
    owns_target: bool,
    payload_layout: *const hew_cabi::value::HewValueLayout,
    out_status: *mut i32,
) -> *mut HewActorCall {
    let Some(mode) = RequestAdmission::submission(kind) else {
        std::process::abort();
    };
    // SAFETY: sealing only allocates the envelope; the fields still belong to
    // the caller on failure and the shallow wrapper then has no ownership.
    unsafe {
        out_status.write(0);
        let sealed = if inline_src {
            crate::cow_envelope::seal_checked_inline(
                payload_or_src.cast_const(),
                size,
                drop_payload,
                payload_release,
                payload_layout,
                waker,
            )
        } else {
            crate::cow_envelope::seal_checked(
                payload_or_src,
                size,
                drop_payload,
                payload_release,
                payload_layout,
                waker,
            )
        };
        let envelope = match sealed {
            Ok(envelope) => envelope,
            Err(status) => {
                out_status.write(status);
                return ptr::null_mut();
            }
        };
        (*envelope).delivery = crate::call_metadata::DeliveryContext::capture((*caller).metadata);
        let operation = actor_call_resume_into(
            slot,
            token,
            message,
            envelope,
            0,
            None,
            waker,
            deadline_ns,
            mode,
            None,
            (*caller).stamp,
            dispatch,
            crate::platform::host_io::RemoteAdmissionSlot::NONE,
            core::ptr::null(),
        );
        (*operation).owned_target = owns_target.then_some(token);
        operation
    }
}

/// Take admission evidence. Only definite refusal returns ownership to the
/// original source message; uncertainty remains consumed by this operation.
/// # Panics
/// Panics if a refused request has lost its owned envelope.
/// # Safety
/// The call is ready and unique; both outputs are writable boolean slots.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_submit_take(
    operation: *mut HewActorCall,
    refused: *mut bool,
    discarded: *mut bool,
) -> i32 {
    // SAFETY: the caller owns the operation and its admission output slots.
    unsafe {
        let operation = &mut *operation;
        let outcome = operation.take_outcome(ptr::null_mut());
        *refused = matches!(outcome, RequestOutcome::Refused(_));
        *discarded = matches!(outcome, RequestOutcome::Submitted { discarded: true });
        if *refused {
            let envelope = operation.detach_request();
            assert!(
                !envelope.is_null(),
                "refused submission retains its original fields"
            );
            crate::cow_envelope::return_fields(envelope);
            operation.owned_target.take();
        }
        outcome.code()
    }
}

/// Observe a call without taking its reply or rejected request.
///
/// # Safety
/// `operation` is a live, exclusively driven call.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_call_poll(operation: *mut HewActorCall) -> i32 {
    // SAFETY: forwarded from the caller.
    crate::program_end::wait_status(unsafe { poll_call(operation) }, -1)
}

/// # Safety
/// As [`hew_actor_call_poll`].
unsafe fn poll_call(operation: *mut HewActorCall) -> i32 {
    // SAFETY: the caller exclusively drives this live operation.
    let operation = unsafe { &mut *operation };
    // SAFETY: the call retains its request and channel until cleanup.
    let status = unsafe { operation.poll() };
    if status != -1 || crate::actor_native::wait_graph::selecting() {
        return status;
    }
    let (CallRoute::Local(local), Some(target)) = (&mut operation.route, operation.target) else {
        return status;
    };
    if local.joined.is_some() || local.channel.is_null() {
        return status;
    }
    let Some(owner) = join::root_owner() else {
        return status;
    };
    // SAFETY: this call pins the native channel for the borrow.
    let wake = unsafe { crate::reply_channel::native::call_waker(local.channel) };
    let Some(wake) = wake else { return status };
    // SAFETY: the call keeps its channel until after it drops `joined`.
    local.joined = Some(unsafe { join::Call::register(owner, target, local.channel, wake) });
    // SAFETY: registration may have settled this very call.
    unsafe { operation.poll() }
}

/// Transfer the selected reply or the original request on refusal.
/// No operation keeps either output address. Free the operation after taking.
///
/// # Safety
/// The call has a nonnegative ready outcome and has not been taken. `output`
/// has its declared reply size; `request` is one writable envelope pointer.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_call_take(
    operation: *mut HewActorCall,
    output: *mut c_void,
    request: *mut *mut HewMsgEnvelope,
) -> i32 {
    // SAFETY: the selected caller owns the call and its result slots.
    unsafe {
        let operation = &mut *operation;
        *request = ptr::null_mut();
        let outcome = operation.take_outcome(output);
        // Bare calls leave the unadmitted payload with the operation for
        // cleanup. Only a rejecting view can take ownership of the request.
        if operation.kind == RequestKind::CallReject
            && matches!(
                outcome,
                RequestOutcome::Refused(
                    AskError::MailboxFull
                        | AskError::LocalShutdown
                        | AskError::MessageTooLarge
                        | AskError::ActorRestarting
                )
            )
        {
            *request = operation.detach_request();
        }
        outcome.code()
    }
}

/// Borrow the immutable diagnostic behind a selected local actor call.
///
/// # Safety
/// `operation` is a live selected call, retained until the diagnostic has
/// been materialized. The returned pointer is never a wire value.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_call_failure(operation: *const HewActorCall) -> *const c_void {
    // SAFETY: the selected caller retains its operation for this borrow.
    let Some(operation) = (unsafe { operation.as_ref() }) else {
        return ptr::null();
    };
    let snapshot = operation.failure_snapshot();
    snapshot.map_or(ptr::null(), |snapshot| Arc::as_ptr(&snapshot).cast())
}

/// Drain owners abandoned by a completed or cancelled call before freeing it.
/// # Safety
/// The operation and parent invocation remain live until this returns complete.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_call_cleanup_poll(
    operation: *mut HewActorCall,
    parent: *mut crate::coro_state::HewCoroState,
) -> i32 {
    // SAFETY: generated cleanup exclusively owns this optional operation.
    let Some(operation) = (unsafe { operation.as_mut() }) else {
        return 1;
    };
    // SAFETY: the operation exclusively owns its abandoned request and reply.
    unsafe { operation.prepare_cleanup() };
    i32::from(operation.cleanup.as_mut().is_none_or(|driver| {
        // SAFETY: the parent and boxed driver remain live through cleanup.
        unsafe { driver.poll(parent) }
    }))
}

/// Transfer the completed cleanup diagnostic, if any.
/// # Safety
/// The operation's cleanup has completed and this fault is taken at most once.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_call_cleanup_fault(
    operation: *mut HewActorCall,
) -> *mut crate::fault::HewFault {
    // SAFETY: generated cleanup uniquely owns the completed operation.
    unsafe { operation.as_mut() }
        .and_then(|operation| operation.cleanup.as_mut())
        .map_or(ptr::null_mut(), |driver| driver.take_fault())
}

/// Release an owned call, withdrawing a queued loser or tombstoning a late reply.
/// Dispatches automatically between boxed and in-place coroutine-frame slots.
///
/// # Safety
/// `operation` is null or the unique live call, with no active poll or take.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_call_free(operation: *mut HewActorCall) {
    if !operation.is_null() {
        // SAFETY: the caller transfers its one operation owner.
        match unsafe { (*operation).backing } {
            CallBacking::Boxed => {
                // SAFETY: the operation was boxed at construction and is uniquely owned.
                drop(unsafe { Box::from_raw(operation) });
            }
            CallBacking::InPlace => {
                // SAFETY: `operation` was initialized in-place in a live caller slot and is uniquely owned.
                unsafe { ptr::drop_in_place(operation) };
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::reply_channel::hew_reply_channel_retain;
    use crate::wake::blocking::Readiness;
    use std::sync::atomic::{AtomicUsize, Ordering};

    unsafe extern "C" fn drop_counted(payload: *mut c_void) {
        // SAFETY: this payload owns the one raw Arc transferred into its slot.
        let count = unsafe { Arc::from_raw(*payload.cast::<*const AtomicUsize>()) };
        count.fetch_add(1, Ordering::SeqCst);
    }

    struct DispatchState {
        operation: *mut HewActorCall,
        calls: usize,
        reply_drops: Arc<AtomicUsize>,
    }

    unsafe extern "C-unwind" fn drop_counted_reply(slot: *mut c_void) {
        // SAFETY: the reply slot owns the same raw Arc as a request payload.
        unsafe { drop_counted(slot) };
    }

    static COUNTED_REPLY_MANAGED: hew_cabi::managed::HewManagedValueDescriptor =
        hew_cabi::managed::HewManagedValueDescriptor {
            slot_bytes: size_of::<*const AtomicUsize>() as u64,
            visit: None,
        };
    static COUNTED_REPLY: hew_cabi::value::HewValueLayout = hew_cabi::value::HewValueLayout {
        size: size_of::<*const AtomicUsize>(),
        align: align_of::<*const AtomicUsize>(),
        ownership_kind: hew_cabi::value::HewTypeOwnershipKind::Plain,
        release_flags: 0,
        clone_fn: None,
        drop_fn: Some(drop_counted_reply),
        release_start: None,
        managed: &raw const COUNTED_REPLY_MANAGED,
        code_owner: ptr::null(),
    };

    #[test]
    fn only_immediate_submission_returns_the_request_when_transfer_would_wait() {
        for kind in [RequestKind::SendReject, RequestKind::SendDeclared] {
            assert!(RequestKind::from_wire(kind.submission_tag(true)).is_none());
            for immediate in [false, true] {
                exercise_busy_provider(kind, immediate);
            }
        }
    }

    fn exercise_busy_provider(kind: RequestKind, immediate: bool) {
        use std::sync::atomic::AtomicBool;
        static BUSY: AtomicBool = AtomicBool::new(true);
        use hew_cabi::managed::{
            HewManagedStorageVisitor, HewManagedValueDescriptor, HewManagedWalkKind,
            TRANSFER_PENDING,
        };

        unsafe extern "C" fn busy_provider(
            _: *const c_void,
            visitor: *const HewManagedStorageVisitor,
        ) -> i32 {
            // SAFETY: the provider walk lends this visitor until return.
            match unsafe { (*visitor).kind } {
                HewManagedWalkKind::PrepareTransfer if BUSY.load(Ordering::SeqCst) => {
                    TRANSFER_PENDING
                }
                _ => 0,
            }
        }

        let _guard = crate::runtime_test_guard();
        let _scheduler = crate::scheduler::NoWorkerSchedulerForTest::install();
        BUSY.store(true, Ordering::SeqCst);
        let (ready, waker) = Readiness::new();
        let drops = Arc::new(AtomicUsize::new(0));
        let mut source = Arc::into_raw(drops.clone());
        let layout = hew_cabi::value::HewValueLayout {
            managed: &HewManagedValueDescriptor {
                slot_bytes: size_of::<*const AtomicUsize>() as u64,
                visit: Some(busy_provider),
            },
            ..COUNTED_REPLY
        };
        // SAFETY: the test owns the actor, mailbox and an inline wrapper
        // lending the counted owner until admission or final refusal.
        unsafe {
            let mailbox = crate::mailbox::hew_mailbox_new();
            let mut actor = crate::test_actor::stub_actor();
            actor.mailbox = mailbox.cast();
            let actor = crate::test_actor::TrackedTestActor::install(actor);
            let mut status = -1;
            let operation = submit_init(
                None,
                actor.local_pid_id,
                1,
                (&raw mut source).cast(),
                true,
                size_of_val(&source),
                drop_counted,
                waker.descriptor(),
                -1,
                kind.submission_tag(immediate),
                None,
                &crate::actor_caller::HewSender::local(),
                ptr::null(),
                false,
                &raw const layout,
                &raw mut status,
            );
            assert_eq!(status, 0);
            if !immediate {
                assert_eq!(hew_actor_call_poll(operation), -1);
                assert!(crate::mailbox::hew_mailbox_try_recv(mailbox).is_null());
                BUSY.store(false, Ordering::SeqCst);
            }
            let expected = if immediate {
                AskError::Backpressure as i32
            } else {
                0
            };
            assert_eq!(hew_actor_call_poll(operation), expected);
            let mut refused = false;
            let mut discarded = false;
            assert_eq!(
                hew_actor_submit_take(operation, &raw mut refused, &raw mut discarded),
                expected
            );
            assert_eq!(refused, immediate);
            assert!(!discarded);
            hew_actor_call_free(operation);
            assert_eq!(drops.load(Ordering::SeqCst), 0);
            if immediate {
                drop_counted((&raw mut source).cast());
            } else {
                let queued = crate::mailbox::hew_mailbox_try_recv(mailbox);
                assert!(!queued.is_null());
                crate::mailbox::hew_msg_node_free(queued);
            }
            assert!(crate::mailbox::hew_mailbox_try_recv(mailbox).is_null());
            drop(actor);
            crate::mailbox::hew_mailbox_free(mailbox);
            drop(waker);
            assert_eq!(Arc::strong_count(&ready), 1);
            assert_eq!(drops.load(Ordering::SeqCst), 1);
        }
    }

    unsafe extern "C-unwind" fn dispatch_late_reply(
        _: *mut crate::execution_context::HewExecutionContext,
        state: *mut c_void,
        _: i32,
        _: *mut c_void,
        _: usize,
        _: i32,
    ) -> *mut c_void {
        // SAFETY: activation owns this fixture state. Abandon after the dispatch
        // claim, then publish an owned reply through the generated publication
        // sequence on the real scheduler context.
        unsafe {
            let state = &mut *state.cast::<DispatchState>();
            assert_eq!(
                crate::call_metadata::DeliveryContext::incoming(),
                crate::call_metadata::fixture(4)
            );
            state.calls += 1;
            hew_actor_call_free(state.operation);
            state.operation = ptr::null_mut();
            let (_ready, waker) = Readiness::new();
            let parent = crate::coro_state::hew_coro_state_new(waker.descriptor(), ptr::null_mut());
            let mut reply = Arc::into_raw(state.reply_drops.clone());
            let mut status = -1;
            let publication = crate::reply_channel::native::hew_actor_reply_start_native(
                (&raw mut reply).cast(),
                &raw const COUNTED_REPLY,
                parent,
                &raw mut status,
            );
            assert_eq!(status, 0);
            assert_eq!(
                crate::reply_channel::native::hew_actor_reply_poll_native(publication, parent),
                crate::coro_state::CoroStatus::Complete as i32
            );
            // The abandoned call refused the reply, so it returns for cleanup.
            let cleanup =
                crate::reply_channel::native::hew_actor_reply_take_cleanup_native(publication);
            assert!(!cleanup.is_null());
            crate::release_walker::hew_release_sync(cleanup);
            crate::reply_channel::native::hew_actor_reply_free_native(publication);
            crate::coro_state::hew_coro_state_free(parent);
        }
        ptr::null_mut()
    }

    #[test]
    fn queued_loser_never_dispatches_and_dispatched_loser_drops_its_late_reply() {
        let _guard = crate::runtime_test_guard();
        let _scheduler = crate::scheduler::NoWorkerSchedulerForTest::install();
        for (dispatched, expired) in [(false, false), (true, false), (false, true)] {
            let (ready, waker) = Readiness::new();
            let request_drops = Arc::new(AtomicUsize::new(0));
            let reply_drops = Arc::new(AtomicUsize::new(0));
            // SAFETY: the fixture owns the actor/mailbox, request envelope and
            // receiver; successful admission transfers one retained sender debt.
            unsafe {
                let channel = hew_reply_channel_new_native(
                    waker.descriptor(),
                    Some(drop_counted),
                    None,
                    core::ptr::null(),
                );
                crate::reply_channel::configure_native_request(
                    channel,
                    crate::request_deadline::RequestDeadline::from_raw(if expired {
                        0
                    } else {
                        -1
                    }),
                    crate::platform::host_io::RemoteAdmissionSlot::NONE,
                );
                let operation = Box::into_raw(Box::new(HewActorCall {
                    route: CallRoute::Local(LocalCall {
                        joined: None,
                        admission: None,
                        channel,
                        timer: ptr::null_mut(),
                        request: crate::reply_channel::native_request_state(channel),
                        token: HewLocalPidId::INVALID,
                    }),
                    owned_target: None,
                    expected_size: size_of::<*const AtomicUsize>(),
                    kind: RequestKind::CallWait,
                    state: CallState::Waiting,
                    target: None,
                    cleanup_started: false,
                    cleanup: None,
                    rejected_payload: ptr::null_mut(),
                    backing: CallBacking::Boxed,
                }));
                let payload = crate::mem::buf_try_alloc(size_of::<*const AtomicUsize>())
                    .cast::<*const AtomicUsize>();
                payload.write(Arc::into_raw(request_drops.clone()));
                let envelope = crate::mailbox::hew_msg_envelope_new(
                    payload.cast(),
                    size_of::<*const AtomicUsize>(),
                    Some(drop_counted),
                );
                (*envelope).delivery = crate::call_metadata::fixture(4);
                let metadata = (*envelope).delivery.metadata.clone();
                assert_eq!(metadata.strong_count(), 2);
                let mailbox = crate::mailbox::hew_mailbox_new();
                hew_reply_channel_retain(channel);
                assert!(matches!(
                    crate::mailbox::try_admit_native_request(
                        &*mailbox,
                        7,
                        envelope,
                        channel.cast(),
                        true,
                        crate::actor_caller::local_sender()
                    ),
                    crate::mailbox::SendOutcome::Enqueued
                ));
                let mut state = DispatchState {
                    operation,
                    calls: 0,
                    reply_drops: reply_drops.clone(),
                };
                let mut actor = crate::test_actor::stub_actor();
                actor.mailbox = mailbox.cast();
                actor.state = (&raw mut state).cast();
                actor.state_size = size_of_val(&state);
                actor.dispatch = Some(dispatch_late_reply);
                drop(waker);
                if !dispatched && !expired {
                    hew_actor_call_free(operation);
                    state.operation = ptr::null_mut();
                    assert_eq!(Arc::strong_count(&ready), 1);
                }
                crate::scheduler::activate_actor_for_test(&raw mut actor);
                if expired {
                    assert_eq!(hew_actor_call_poll(operation), AskError::Timeout as i32);
                    hew_actor_call_free(operation);
                    state.operation = ptr::null_mut();
                    assert!(ready.take_ready());
                }
                assert_eq!(metadata.strong_count(), 1);
                assert!(state.operation.is_null());
                assert_eq!(state.calls, usize::from(dispatched));
                assert_eq!(request_drops.load(Ordering::SeqCst), 1);
                assert_eq!(reply_drops.load(Ordering::SeqCst), usize::from(dispatched));
                assert_eq!(Arc::strong_count(&ready), 1);
                assert!(!ready.take_ready());
                crate::mailbox::hew_mailbox_free(mailbox);
            }
        }
    }

    #[test]
    fn unanswered_dispatch_releases_the_sender_and_request_once() {
        unsafe extern "C-unwind" fn return_without_reply(
            ctx: *mut crate::execution_context::HewExecutionContext,
            _: *mut c_void,
            release_lock: i32,
            _: *mut c_void,
            _: usize,
            _: i32,
        ) -> *mut c_void {
            if release_lock != 0 {
                // Make the activation's own lock release fail after dispatch.
                // SAFETY: this callback is running with the actor's lock held.
                let result = unsafe { crate::actor::hew_actor_state_lock_release_for_context(ctx) };
                assert_eq!(result, crate::actor::HEW_ACTOR_STATE_LOCK_OK);
            }
            ptr::null_mut()
        }

        let _guard = crate::runtime_test_guard();
        let _scheduler = crate::scheduler::NoWorkerSchedulerForTest::install();
        for (release_lock, expected) in [(0, -1), (1, AskError::HandlerTrapped as i32)] {
            let (ready, waker) = Readiness::new();
            let drops = Arc::new(AtomicUsize::new(0));
            // SAFETY: the test owns the receiver and the only activation. Admission
            // transfers a retained sender and a payload owning one counted Arc.
            unsafe {
                let channel =
                    hew_reply_channel_new_native(waker.descriptor(), None, None, ptr::null());
                crate::reply_channel::configure_native_request(
                    channel,
                    crate::request_deadline::RequestDeadline::default(),
                    crate::platform::host_io::RemoteAdmissionSlot::NONE,
                );
                let request =
                    Arc::downgrade(&crate::reply_channel::native_request_state(channel).unwrap());
                let payload = crate::mem::buf_alloc(size_of::<*const AtomicUsize>())
                    .cast::<*const AtomicUsize>();
                payload.write(Arc::into_raw(drops.clone()));
                let envelope = crate::mailbox::hew_msg_envelope_new(
                    payload.cast(),
                    size_of::<*const AtomicUsize>(),
                    Some(drop_counted),
                );
                let mailbox = crate::mailbox::hew_mailbox_new();
                hew_reply_channel_retain(channel);
                assert!(matches!(
                    crate::mailbox::try_admit_native_request(
                        &*mailbox,
                        release_lock,
                        envelope,
                        channel.cast(),
                        true,
                        crate::actor_caller::local_sender(),
                    ),
                    crate::mailbox::SendOutcome::Enqueued
                ));
                let mut actor = crate::test_actor::stub_actor();
                actor.mailbox = mailbox.cast();
                actor.dispatch = Some(return_without_reply);
                crate::scheduler::activate_actor_for_test(&raw mut actor);
                assert_eq!(drops.load(Ordering::SeqCst), 1);
                assert_eq!(crate::reply_channel::ref_count_for_test(channel), 1);
                assert_eq!(hew_reply_channel_status_native(channel, 0), expected);
                assert_eq!(ready.take_ready(), release_lock != 0);
                hew_reply_channel_cancel(channel);
                hew_reply_channel_free(channel);
                assert!(request.upgrade().is_none());
                crate::mailbox::hew_mailbox_free(mailbox);
            }
        }
    }

    #[test]
    fn ready_owned_reply_is_observed_repeatedly_and_transferred_only_by_take() {
        let _runtime = crate::runtime_test_guard();
        let (ready, waker) = Readiness::new();
        let drops = Arc::new(AtomicUsize::new(0));
        // SAFETY: the call has one receiver and one sender; the typed Arc is
        // transferred to the reply and then to the selected output exactly once.
        unsafe {
            let channel = hew_reply_channel_new_native(
                waker.descriptor(),
                Some(drop_counted),
                None,
                core::ptr::null(),
            );
            crate::reply_channel::configure_native_request(
                channel,
                crate::request_deadline::RequestDeadline::default(),
                crate::platform::host_io::RemoteAdmissionSlot::NONE,
            );
            let operation = Box::into_raw(Box::new(HewActorCall {
                route: CallRoute::Local(LocalCall {
                    joined: None,
                    admission: None,
                    channel,
                    timer: ptr::null_mut(),
                    request: crate::reply_channel::native_request_state(channel),
                    token: HewLocalPidId::INVALID,
                }),
                owned_target: None,
                expected_size: size_of::<*const AtomicUsize>(),
                kind: RequestKind::CallWait,
                state: CallState::Waiting,
                target: None,
                cleanup_started: false,
                cleanup: None,
                rejected_payload: ptr::null_mut(),
                backing: CallBacking::Boxed,
            }));
            hew_reply_channel_retain(channel);
            let mut reply = Arc::into_raw(drops.clone());
            assert!(crate::reply_channel::hew_reply(
                channel,
                (&raw mut reply).cast(),
                size_of_val(&reply)
            ));
            assert!(ready.take_ready());
            crate::reply_channel::native::expire_native_request(channel);
            assert_eq!(hew_actor_call_poll(operation), 0);
            assert_eq!(hew_actor_call_poll(operation), 0);
            assert_eq!(drops.load(Ordering::SeqCst), 0);
            let mut output = ptr::null::<AtomicUsize>();
            let mut request = ptr::null_mut();
            assert_eq!(
                hew_actor_call_take(operation, (&raw mut output).cast(), &raw mut request),
                0
            );
            assert!(request.is_null());
            assert_eq!(hew_actor_call_poll(operation), -2);
            hew_actor_call_free(operation);
            assert_eq!(drops.load(Ordering::SeqCst), 0);
            drop_counted((&raw mut output).cast());
            assert_eq!(drops.load(Ordering::SeqCst), 1);
        }
    }
}
