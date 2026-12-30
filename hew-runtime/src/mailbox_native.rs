//! Native capacity readiness without retaining an actor or its mailbox.

use crate::actor_native::HewSubmitStatus;
use crate::wake::{HewWaker, OwnedWaker};
use std::sync::Arc;

/// Retain readiness directly until a full queue needs a capacity subscription.
#[derive(Debug)]
enum CapacityWake {
    Direct(OwnedWaker),
    Registered(Box<super::CapacityRegistration>),
}

impl CapacityWake {
    fn poll(
        &mut self,
        mut admit: impl FnMut(Option<&mut super::CapacityRegistration>) -> super::SendOutcome,
    ) -> super::SendOutcome {
        match self {
            Self::Registered(registration) => admit(Some(registration)),
            Self::Direct(waker) => {
                let outcome = admit(None);
                if !matches!(
                    outcome,
                    super::SendOutcome::WouldWait | super::SendOutcome::TransferPending
                ) {
                    return outcome;
                }
                // Each retry registers under the current actor pin before admission.
                // A stable role may now select a different incarnation and mailbox.
                let mut registration =
                    Box::new(super::CapacityRegistration::new(Arc::new(waker.clone())));
                let outcome = admit(Some(&mut registration));
                *self = Self::Registered(registration);
                outcome
            }
        }
    }
}

/// The source message keeps its typed fields until admission succeeds. This
/// operation owns only the shallow unpublished wrapper and its readiness target.
#[derive(Debug)]
pub struct HewNativeSend {
    caller: crate::actor_caller::HewCallerStamp,
    obligated: bool,
    token: crate::lifetime::local_handles::HewLocalPidId,
    message: i32,
    envelope: *mut super::HewMsgEnvelope,
    wake: CapacityWake,
}

impl Drop for HewNativeSend {
    fn drop(&mut self) {
        if !self.envelope.is_null() {
            // SAFETY: an unpublished wrapper owns no fields independently of the
            // source message. Admission clears this slot before relinquishing it.
            unsafe {
                crate::cow_envelope::discard_unpublished_shallow(self.envelope);
            }
        }
    }
}

/// Retain readiness without parking a worker or retaining an actor allocation.
/// A full poll registers under the admission pin and retries before parking.
///
/// # Safety
/// `caller` points to a live sender with its snapshot borrowed through this call.
/// The payload is a unique malloc wrapper with shallow fields still owned by
/// the caller's message. The descriptor and destructor are valid for that type.
#[allow(
    clippy::too_many_arguments,
    reason = "the ABI carries payload ownership, readiness and request obligation"
)]
#[no_mangle]
pub unsafe extern "C" fn hew_actor_send_wait_new(
    token: crate::lifetime::local_handles::HewLocalPidId,
    message: i32,
    payload: *mut std::ffi::c_void,
    size: usize,
    drop_payload: super::HewMsgEnvelopeDropFn,
    waker: *const HewWaker,
    payload_release: Option<hew_cabi::value::HewValueReleaseStart>,
    obligated: i32,
    caller: *const crate::actor_caller::HewSender,
    payload_layout: *const hew_cabi::value::HewValueLayout,
) -> *mut HewNativeSend {
    // SAFETY: the caller supplies a unique unpublished wrapper and live waker.
    let (envelope, waker) = unsafe {
        (
            super::hew_msg_envelope_new(payload, size, Some(drop_payload)),
            CapacityWake::Direct(OwnedWaker::retain(&*waker)),
        )
    };
    if envelope.is_null() {
        // SAFETY: allocation failed before any field ownership transferred.
        unsafe { crate::mem::buf_free(payload) };
        return std::ptr::null_mut();
    }
    let (admission, message) =
        crate::platform::host_io::RemoteAdmissionSlot::NONE.through_target(token, message);
    // SAFETY: the unpublished envelope's fields still belong to its source.
    unsafe {
        if admission.is_some() {
            (*envelope).request = Some(Arc::new(crate::request_state::RequestState::new(
                crate::request_deadline::RequestDeadline::default(),
                admission,
            )));
        }
        (*envelope).delivery = crate::call_metadata::DeliveryContext::capture((*caller).metadata);
        (*envelope).release_start = payload_release;
        crate::cow_envelope::set_layout(envelope, payload_layout);
        (*envelope).transfer_waker = Some(match &waker {
            CapacityWake::Direct(waker) => waker.clone(),
            CapacityWake::Registered(waker) => (*waker.waker).clone(),
        });
    };
    Box::into_raw(Box::new(HewNativeSend {
        // SAFETY: the caller retains its explicit stamp through this constructor.
        caller: unsafe { (*caller).stamp },
        obligated: obligated != 0,
        token,
        message,
        envelope,
        wake: waker,
    }))
}

/// Inline-SBO variant of [`hew_actor_send_wait_new`] copying `size` bytes from
/// a caller stack wrapper directly into the envelope's inline buffer.
///
/// # Safety
/// `src` points to `size` initialized wrapper bytes live for this call.
/// `caller`, `waker`, and `payload_layout` satisfy [`hew_actor_send_wait_new`].
#[allow(
    clippy::too_many_arguments,
    reason = "the ABI carries payload ownership, readiness and request obligation"
)]
#[no_mangle]
pub unsafe extern "C" fn hew_actor_send_wait_new_inline(
    token: crate::lifetime::local_handles::HewLocalPidId,
    message: i32,
    src: *const std::ffi::c_void,
    size: usize,
    drop_payload: super::HewMsgEnvelopeDropFn,
    waker: *const HewWaker,
    payload_release: Option<hew_cabi::value::HewValueReleaseStart>,
    obligated: i32,
    caller: *const crate::actor_caller::HewSender,
    payload_layout: *const hew_cabi::value::HewValueLayout,
) -> *mut HewNativeSend {
    // SAFETY: the caller lends `src` for the synchronous copy into `envelope`.
    let (envelope, waker) = unsafe {
        (
            super::hew_msg_envelope_new_inline(src, size, Some(drop_payload)),
            CapacityWake::Direct(OwnedWaker::retain(&*waker)),
        )
    };
    if envelope.is_null() {
        return std::ptr::null_mut();
    }
    let (admission, message) =
        crate::platform::host_io::RemoteAdmissionSlot::NONE.through_target(token, message);
    // SAFETY: the unpublished envelope's fields still belong to its source.
    unsafe {
        if admission.is_some() {
            (*envelope).request = Some(Arc::new(crate::request_state::RequestState::new(
                crate::request_deadline::RequestDeadline::default(),
                admission,
            )));
        }
        (*envelope).delivery = crate::call_metadata::DeliveryContext::capture((*caller).metadata);
        (*envelope).release_start = payload_release;
        crate::cow_envelope::set_layout(envelope, payload_layout);
        (*envelope).transfer_waker = Some(match &waker {
            CapacityWake::Direct(waker) => waker.clone(),
            CapacityWake::Registered(waker) => (*waker.waker).clone(),
        });
    };
    Box::into_raw(Box::new(HewNativeSend {
        // SAFETY: the caller retains its explicit stamp through this constructor.
        caller: unsafe { (*caller).stamp },
        obligated: obligated != 0,
        token,
        message,
        envelope,
        wake: waker,
    }))
}

/// Completion calls and one-way submissions share this unpublished request.
/// Only a completion call carries a reply channel. Abandoning admission
/// releases the fields still owned by the request.
#[derive(Debug)]
pub struct HewNativeAsk {
    caller: crate::actor_caller::HewCallerStamp,
    obligated: bool,
    token: crate::lifetime::local_handles::HewLocalPidId,
    message: i32,
    envelope: *mut super::HewMsgEnvelope,
    channel: *mut std::ffi::c_void,
    wake: Option<CapacityWake>,
    pub(crate) resolved_target: Option<crate::lifetime::live_actors::ActorIncarnation>,
}

/// Walk the actual unpublished request until accepted admission takes it.
/// # Safety
/// The operation is pinned outside its exclusive admission poll or destruction.
pub(crate) unsafe fn visit_managed_request(
    wait: Option<&HewNativeAsk>,
    visitor: *const hew_cabi::managed::HewManagedStorageVisitor,
) -> i32 {
    // SAFETY: the affine admission owner pins its envelope outside concurrent polls.
    unsafe {
        let Some(wait) = wait else {
            return 0;
        };
        if wait.envelope.is_null() {
            return 0;
        }
        crate::cow_envelope::visit_managed(wait.envelope.cast(), visitor)
    }
}

impl Drop for HewNativeAsk {
    fn drop(&mut self) {
        if !self.envelope.is_null() {
            // SAFETY: an unadmitted request owns its transferred fields and one
            // reply-channel reference. Admission clears both slots first.
            unsafe {
                super::hew_msg_envelope_release(self.envelope);
                crate::reply_channel::hew_reply_channel_free(self.channel.cast());
            }
        }
    }
}

/// Tighten only an actual capacity wait, before subscribing for readiness.
/// A transfer in progress needs its own wake even for a rejecting sender.
/// # Safety
/// This wait exclusively owns its unpublished envelope and optional reply.
pub(crate) unsafe fn poll_request_admission(
    wait: &mut HewNativeAsk,
    reject: bool,
) -> Result<super::SendOutcome, crate::internal::types::AskError> {
    use crate::internal::types::AskError;
    // SAFETY: the admission owner retains the envelope through this poll.
    if unsafe { crate::request_state::message_deadline(wait.envelope) }.expired() {
        if wait.channel.is_null() {
            // SAFETY: the unpublished envelope retains its immutable request state.
            if let Some(state) = unsafe { (*wait.envelope).request.as_ref() } {
                state.withdraw();
            }
        } else {
            // SAFETY: expiry and the reply owner settle the same request.
            unsafe { crate::reply_channel::native::expire_native_request(wait.channel.cast()) };
        }
        return Err(AskError::Timeout);
    }
    // SAFETY: the operation retains its unpublished envelope until transfer.
    let mut resolved_target = wait.resolved_target;
    let mut admit = |capacity: Option<&mut super::CapacityRegistration>| {
        // SAFETY: this poll retains its unpublished request through each pinned attempt.
        let outcome = unsafe {
            crate::actor::try_submit_native_request_capturing_target(
                wait.token,
                wait.message,
                wait.envelope,
                wait.channel,
                wait.obligated,
                wait.caller,
                capacity,
                &mut resolved_target,
            )
        };
        if reject && matches!(outcome, super::SendOutcome::WouldWait) {
            super::SendOutcome::Failed
        } else {
            outcome
        }
    };
    let outcome = match &mut wait.wake {
        Some(wake) => wake.poll(admit),
        None => match admit(None) {
            // Immediate sends never publish a pending transfer or park for
            // capacity. A rejecting view has already turned WouldWait into Full.
            super::SendOutcome::TransferPending | super::SendOutcome::WouldWait => {
                return Err(AskError::Backpressure);
            }
            terminal => terminal,
        },
    };
    if matches!(outcome, super::SendOutcome::ShuttingDown)
        && crate::program_end::refusal_ends_main()
    {
        // The cancellation withdraws the request this leaves waiting.
        return Ok(super::SendOutcome::WouldWait);
    }
    if !matches!(
        outcome,
        super::SendOutcome::WouldWait | super::SendOutcome::TransferPending
    ) {
        wait.cancel_wait();
    }
    wait.resolved_target = resolved_target;
    if matches!(
        outcome,
        super::SendOutcome::Enqueued
            | super::SendOutcome::Coalesced
            | super::SendOutcome::DroppedOld
            | super::SendOutcome::Dropped
    ) {
        wait.envelope = std::ptr::null_mut();
        wait.channel = std::ptr::null_mut();
    }
    if matches!(outcome, super::SendOutcome::Closed)
        && crate::supervisor::actor_role_refusal_restarts(wait.token, resolved_target)
    {
        return Err(AskError::ActorRestarting);
    }
    Ok(outcome)
}

/// Detach an unadmitted request without copying or destroying its payload.
/// The returned envelope owns the original wrapper and its typed destructor.
///
/// # Safety
/// `wait` is null or uniquely borrowed before admission. After detaching its
/// request, the caller must release the wait without polling it again.
/// The caller must release or resubmit the returned envelope exactly once.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_ask_wait_take_request(
    wait: *mut HewNativeAsk,
) -> *mut super::HewMsgEnvelope {
    // SAFETY: the caller exclusively owns this admission operation.
    let Some(wait) = (unsafe { wait.as_mut() }) else {
        return std::ptr::null_mut();
    };
    wait.take_request()
}

impl HewNativeAsk {
    /// The unique stream reader has just committed a transfer that
    /// included this unopened request and its managed payload.
    pub(crate) fn transfer_owner(&mut self, owner: Option<crate::owned_value_budget::ValueOwner>) {
        // SAFETY: the reader exclusively owns this unadmitted request.
        if let Some(envelope) = unsafe { self.envelope.as_mut() } {
            envelope.value_owner = owner;
        }
    }

    pub(crate) fn cancel_wait(&mut self) {
        if let Some(CapacityWake::Registered(entry)) = &mut self.wake {
            entry.release();
        }
    }

    /// Detach the unpublished envelope from this admission before resubmission.
    pub(crate) fn take_request(&mut self) -> *mut super::HewMsgEnvelope {
        self.cancel_wait();
        let envelope = std::mem::replace(&mut self.envelope, std::ptr::null_mut());
        if !envelope.is_null() {
            // SAFETY: the unadmitted request owns one channel reference. A later
            // resubmission creates its own channel; the old reply cannot escape.
            unsafe {
                (*envelope).transfer.take();
                (*envelope).transfer_waker = None;
                (*envelope).request = None;
                crate::reply_channel::hew_reply_channel_free(self.channel.cast());
            }
            self.channel = std::ptr::null_mut();
        }
        envelope
    }
}

/// Bind an owned request to the existing capacity driver, with or without a reply.
/// # Safety
/// The envelope is exclusive and the supplied state is complete before publication.
#[expect(
    clippy::too_many_arguments,
    reason = "one owned ingress request and readiness contract"
)]
pub(crate) unsafe fn request_wait_resume(
    token: crate::lifetime::local_handles::HewLocalPidId,
    message: i32,
    envelope: *mut super::HewMsgEnvelope,
    channel: *mut std::ffi::c_void,
    waker: *const HewWaker,
    caller: crate::actor_caller::HewCallerStamp,
    state: Option<Arc<crate::request_state::RequestState>>,
    mode: crate::request_state::RequestAdmission,
) -> Option<HewNativeAsk> {
    if envelope.is_null() {
        return None;
    }
    // A resumed request receives the new invocation's exact immutable state.
    // SAFETY: the unpublished envelope is exclusive.
    unsafe { (*envelope).request = state };
    // Immediate submissions never register with a provider or capacity queue.
    // SAFETY: this operation exclusively owns the envelope and borrows the
    // live descriptor until any required readiness references are retained.
    let wake = unsafe {
        crate::reply_channel::hew_reply_channel_retain(channel.cast());
        if mode.immediate {
            (*envelope).transfer_waker = None;
            None
        } else {
            let waker = (*envelope)
                .transfer_waker
                .get_or_insert_with(|| OwnedWaker::retain(&*waker));
            Some(CapacityWake::Direct(waker.clone()))
        }
    };
    Some(HewNativeAsk {
        caller,
        obligated: mode.kind.is_completion(),
        token,
        message,
        envelope,
        channel,
        wake,
        resolved_target: None,
    })
}

/// Report `Pending` only for a capacity wait or an unfinished transfer.
/// A definite refusal reports `Full` immediately. Terminal failures preserve the caller's
/// typed fields; `Accepted` and `Discarded` both mean the destination owns them.
///
/// # Safety
/// The handle is null or uniquely borrowed until a terminal poll and release.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_send_wait_poll(wait: *mut HewNativeSend) -> i32 {
    // SAFETY: the caller exclusively drives this operation.
    let Some(wait) = (unsafe { wait.as_mut() }) else {
        return HewSubmitStatus::Oom as i32;
    };
    // SAFETY: this operation owns its unpublished envelope until admission.
    let outcome = wait.wake.poll(|capacity| {
        // SAFETY: this poll retains its unpublished request through each pinned attempt.
        unsafe {
            crate::actor::try_submit_native_request(
                wait.token,
                wait.message,
                wait.envelope,
                std::ptr::null_mut(),
                wait.obligated,
                wait.caller,
                capacity,
            )
        }
    });
    let status = match outcome {
        super::SendOutcome::WouldWait | super::SendOutcome::TransferPending => {
            HewSubmitStatus::Pending
        }
        _ => crate::actor_native::submission_status(outcome),
    };
    if matches!(
        status,
        HewSubmitStatus::Accepted | HewSubmitStatus::Discarded
    ) {
        wait.envelope = std::ptr::null_mut();
    }
    status as i32
}

/// Release readiness and any unpublished shallow wrapper.
///
/// # Safety
/// `wait` is null or the unique owner returned by `hew_actor_send_wait_new`.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_send_wait_free(wait: *mut HewNativeSend) {
    if !wait.is_null() {
        // SAFETY: the caller relinquishes its unique handle.
        drop(unsafe { Box::from_raw(wait) });
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::mailbox;
    use crate::wake::blocking::Readiness;
    use std::ptr;
    use std::sync::atomic::{AtomicUsize, Ordering};

    #[test]
    fn native_capacity_dequeue_and_close_wake_live_registrations() {
        for policy in [
            mailbox::OverflowPolicy::Fail,
            mailbox::OverflowPolicy::Block,
        ] {
            let (ready, waker) = Readiness::new();
            let registration = Arc::new(waker);
            // SAFETY: the fixture owns its mailbox and each removed node.
            unsafe {
                let mailbox = mailbox::hew_mailbox_new_with_policy(1, policy);
                let mut filler = 1_i32;
                assert_eq!(
                    mailbox::hew_mailbox_send(
                        mailbox,
                        0,
                        (&raw mut filler).cast(),
                        size_of::<i32>()
                    ),
                    0
                );
                (*mailbox).capacity_readiness().register(&registration);
                assert!(!ready.take_ready());
                let node = mailbox::hew_mailbox_try_recv(mailbox);
                assert!(!node.is_null());
                mailbox::hew_msg_node_free(node);
                assert!(
                    ready.take_ready(),
                    "capacity release must notify a registered sender"
                );
                mailbox::mailbox_close(mailbox);
                assert!(
                    ready.take_ready(),
                    "close must wake a sender without admitting its payload"
                );
                (*mailbox).capacity_readiness().notify();
                assert!(!ready.take_ready(), "close ends the subscription");
                mailbox::hew_mailbox_free(mailbox);

                let mailbox = mailbox::hew_mailbox_new_with_policy(1, policy);
                (*mailbox).capacity_readiness().register(&registration);
                drop(registration);
                assert_eq!(Arc::strong_count(&ready), 1);
                (*mailbox).capacity_readiness().notify();
                assert!(
                    !ready.take_ready(),
                    "cancelled registrations must not retain a wake target"
                );
                mailbox::hew_mailbox_free(mailbox);
            }
        }
    }

    unsafe extern "C" fn drop_owned(payload: *mut std::ffi::c_void) {
        // SAFETY: the wrapper contains one raw Arc reference owned by its source.
        let count = unsafe { Arc::from_raw(*payload.cast::<*const AtomicUsize>()) };
        count.fetch_add(1, Ordering::SeqCst);
    }

    #[test]
    fn capacity_wait_rechecks_a_dequeue_or_close_before_registration() {
        for close in [false, true] {
            let (ready, waker) = Readiness::new();
            let mut wake = CapacityWake::Direct(waker);
            let mut attempts = 0;
            // SAFETY: the fixture exclusively owns the mailbox and envelope;
            // a failed attempt preserves the envelope for the second attempt.
            unsafe {
                let mailbox =
                    mailbox::hew_mailbox_new_with_policy(1, mailbox::OverflowPolicy::Fail);
                assert_eq!(mailbox::hew_mailbox_send(mailbox, 0, ptr::null_mut(), 0), 0);
                let envelope = super::super::hew_msg_envelope_new(ptr::null_mut(), 0, None);
                let outcome = wake.poll(|_capacity| {
                    attempts += 1;
                    let outcome = mailbox::try_admit_native_request(
                        &*mailbox,
                        1,
                        envelope,
                        ptr::null_mut(),
                        true,
                        crate::actor_caller::local_sender(),
                    );
                    if attempts == 1 {
                        assert!(matches!(outcome, mailbox::SendOutcome::WouldWait));
                        let filler = mailbox::hew_mailbox_try_recv(mailbox);
                        assert!(!filler.is_null());
                        mailbox::hew_msg_node_free(filler);
                        if close {
                            mailbox::mailbox_close(mailbox);
                        }
                    }
                    outcome
                });
                assert_eq!(
                    attempts, 2,
                    "the retry must observe a change before registration"
                );
                if close {
                    assert!(matches!(outcome, mailbox::SendOutcome::Closed));
                    super::super::hew_msg_envelope_release(envelope);
                } else {
                    assert!(matches!(outcome, mailbox::SendOutcome::Enqueued));
                    let node = mailbox::hew_mailbox_try_recv(mailbox);
                    assert!(!node.is_null());
                    mailbox::hew_msg_node_free(node);
                }
                mailbox::hew_mailbox_free(mailbox);
            }
            assert!(
                !ready.take_ready(),
                "the state change preceded registration"
            );
        }
    }

    #[test]
    fn native_wait_rejection_and_cancellation_preserve_source_fields() {
        for poll in [false, true] {
            let (ready, waker) = Readiness::new();
            let drops = Arc::new(AtomicUsize::new(0));
            let mut source = Arc::into_raw(drops.clone());
            // SAFETY: the unpublished wrapper shallowly aliases the source's Arc.
            unsafe {
                let payload =
                    crate::mem::buf_try_alloc(size_of_val(&source)).cast::<*const AtomicUsize>();
                payload.write(source);
                let wait = hew_actor_send_wait_new(
                    crate::lifetime::local_handles::HewLocalPidId::INVALID,
                    0,
                    payload.cast(),
                    size_of_val(&source),
                    drop_owned,
                    waker.descriptor(),
                    None,
                    0,
                    &crate::actor_caller::HewSender::local(),
                    core::ptr::null(),
                );
                drop(waker);
                if poll {
                    assert_eq!(hew_actor_send_wait_poll(wait), 2);
                }
                hew_actor_send_wait_free(wait);
                assert_eq!(drops.load(Ordering::SeqCst), 0);
                assert_eq!(Arc::strong_count(&ready), 1);
                assert!(!ready.take_ready());
                drop_owned((&raw mut source).cast());
                assert_eq!(drops.load(Ordering::SeqCst), 1);
                hew_actor_send_wait_free(ptr::null_mut());
            }
        }
    }
}
