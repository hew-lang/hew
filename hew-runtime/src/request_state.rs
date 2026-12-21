//! One immutable request contract and its atomic dispatch claim.
//! An envelope and optional reply owner retain the same state. Reply payloads
//! remain independently owned by the reply channel.

use crate::internal::types::AskError;
use crate::request_deadline::RequestDeadline;
use std::sync::atomic::{AtomicU8, Ordering};

/// The request's admission policy and completion obligation, carried explicitly
/// across the authenticated wire boundary.
#[repr(u8)]
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum RequestKind {
    CallWait = 0,
    CallReject = 1,
    SendDeclared = 2,
    SendReject = 3,
    // Tag 4 (sender-side discard) is retired.
}

impl RequestKind {
    pub(crate) fn from_wire(value: u8) -> Option<Self> {
        match value {
            0 => Some(Self::CallWait),
            1 => Some(Self::CallReject),
            2 => Some(Self::SendDeclared),
            3 => Some(Self::SendReject),
            _ => None,
        }
    }

    /// Compiler-to-runtime submission tag. The caller's permission to park
    /// is local to one attempt and must never travel with a wire request.
    #[must_use]
    pub const fn submission_tag(self, immediate: bool) -> u8 {
        self as u8 | if immediate { IMMEDIATE } else { 0 }
    }

    /// Completion calls and stream starts cannot be discarded. The latter
    /// enter through the separate obligated stream submission operation.
    pub(crate) const fn is_completion(self) -> bool {
        matches!(self, Self::CallWait | Self::CallReject)
    }
}

const IMMEDIATE: u8 = 1 << 7;

#[derive(Clone, Copy)]
pub(crate) struct RequestAdmission {
    pub kind: RequestKind,
    pub immediate: bool,
}

impl RequestAdmission {
    pub(crate) const fn acknowledged(kind: RequestKind) -> Self {
        Self {
            kind,
            immediate: false,
        }
    }

    pub(crate) fn submission(tag: u8) -> Option<Self> {
        let kind = RequestKind::from_wire(tag & !IMMEDIATE)?;
        let immediate = tag & IMMEDIATE != 0;
        match kind {
            RequestKind::SendReject | RequestKind::SendDeclared => Some(Self { kind, immediate }),
            _ => None,
        }
    }
}

/// A request's result preserves proof of refusal separately from an error
/// received after admission or while the request's fate is unknown.
#[derive(Clone, Copy, Debug)]
pub(crate) enum RequestOutcome {
    Completed(i32),
    Refused(AskError),
    Submitted { discarded: bool },
}

impl RequestOutcome {
    pub(crate) const fn code(self) -> i32 {
        match self {
            Self::Completed(code) => code,
            Self::Refused(error) => error as i32,
            Self::Submitted { .. } => 0,
        }
    }

    pub(crate) fn refused(code: i32) -> Self {
        AskError::ALL
            .iter()
            .copied()
            .find(|error| *error as i32 == code)
            .map_or(Self::Completed(code), Self::Refused)
    }
}

#[derive(Debug)]
pub(crate) struct RequestState {
    // 1: withdrawable; 2: dispatched; 3: withdrawn.
    dispatch: AtomicU8,
    observer: Option<crate::wake::OwnedWaker>,
    pub(crate) deadline: RequestDeadline,
    admission: crate::platform::host_io::RemoteAdmissionSlot,
}

impl RequestState {
    pub(crate) fn new(
        deadline: RequestDeadline,
        admission: crate::platform::host_io::RemoteAdmissionSlot,
    ) -> Self {
        Self {
            dispatch: AtomicU8::new(1),
            observer: None,
            deadline,
            admission,
        }
    }

    /// Install the queued-request observer before sharing this state.
    pub(crate) fn with_observer(mut self, observer: crate::wake::OwnedWaker) -> Self {
        self.observer = Some(observer);
        self
    }

    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) fn terminal(&self) -> bool {
        self.dispatch.load(Ordering::Acquire) != 1
    }

    /// Whether a worker claimed this request for its handler.
    pub(crate) fn dispatched(&self) -> bool {
        self.dispatch.load(Ordering::Acquire) == 2
    }

    fn notify(&self) {
        if let Some(observer) = &self.observer {
            observer.wake();
        }
    }

    pub(crate) fn withdraw(&self) {
        self.try_withdraw();
    }

    pub(crate) fn try_withdraw(&self) -> bool {
        if self
            .dispatch
            .compare_exchange(1, 3, Ordering::AcqRel, Ordering::Acquire)
            .is_ok()
        {
            self.notify();
            true
        } else {
            false
        }
    }

    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) fn has_authenticated_admission(&self) -> bool {
        self.admission.authenticated()
    }

    fn claim(&self) -> Result<bool, AskError> {
        let claim = || {
            self.dispatch
                .compare_exchange(1, 2, Ordering::AcqRel, Ordering::Acquire)
        };
        // The CAS stays inside the publication or export lock when present.
        // Notify readiness after the authority releases its lock.
        let claimed = self.admission.claim(claim)?;
        if claimed.is_ok() {
            self.notify();
        }
        Ok(claimed != Err(3))
    }
}

/// Attach the optional reply owner's exact state at an ingress adapter.
/// # Safety
/// The unpublished envelope is exclusive and the optional channel is retained.
pub(crate) unsafe fn bind_reply(
    envelope: *mut crate::mailbox::HewMsgEnvelope,
    channel: *const crate::reply_channel::HewReplyChannel,
) {
    // SAFETY: the ingress adapter retains both owners before publication.
    let state = unsafe { crate::reply_channel::native_request_state(channel) };
    let Some(state) = state else {
        return;
    };
    // SAFETY: the caller exclusively owns the unpublished envelope.
    let envelope = unsafe { &mut *envelope };
    if let Some(existing) = &envelope.request {
        assert!(
            std::sync::Arc::ptr_eq(existing, &state),
            "request owners disagree before publication"
        );
    } else {
        envelope.request = Some(state);
    }
}

/// Claim a dequeued envelope, settling its optional reply on refusal.
/// # Safety
/// The worker owns the envelope and retains its optional sender-side reply.
pub(crate) unsafe fn claim_message(
    envelope: *const crate::mailbox::HewMsgEnvelope,
    channel: *mut crate::reply_channel::HewReplyChannel,
) -> bool {
    // SAFETY: the worker retains the dequeued envelope throughout this borrow.
    let Some(state) = (unsafe { envelope.as_ref() }).and_then(|envelope| envelope.request.as_ref())
    else {
        if !channel.is_null() {
            // SAFETY: the caller retains the reply channel throughout claim.
            return unsafe { crate::reply_channel::claim_inline_dispatch(channel) };
        }
        return true;
    };
    // A one-way send spent its budget on admission. Only a completion
    // request can expire while queued.
    if !channel.is_null() && state.deadline.expired() {
        // SAFETY: the caller retains the reply channel throughout expiry.
        // Preserve reply-versus-expiry ordering under the existing reply lock.
        unsafe { crate::reply_channel::native::expire_native_request(channel) };
    }
    match state.claim() {
        Ok(claimed) => claimed,
        Err(reason) => {
            state.withdraw();
            // SAFETY: a null reply is allowed; otherwise the node retains it.
            unsafe { crate::reply_channel::native::reject_remote_request(channel, reason) };
            false
        }
    }
}

/// The budget for admission. Only a completion call also lends it to the handler.
/// # Safety
/// The envelope is null or retained through the read.
pub(crate) unsafe fn message_deadline(
    envelope: *const crate::mailbox::HewMsgEnvelope,
) -> RequestDeadline {
    // SAFETY: the caller retains the optional envelope.
    unsafe { envelope.as_ref() }
        .and_then(|envelope| envelope.request.as_ref())
        .map_or_else(RequestDeadline::default, |state| state.deadline)
}

#[test]
fn admitted_one_way_send_outlives_its_admission_deadline() {
    use std::ptr;
    use std::sync::Arc;
    let _runtime = crate::runtime_test_guard();
    // SAFETY: the fixture owns this empty envelope through the dispatch claim.
    unsafe {
        let envelope = crate::mailbox::hew_msg_envelope_new(ptr::null_mut(), 0, None);
        assert!(!envelope.is_null());
        (*envelope).request = Some(Arc::new(RequestState::new(
            RequestDeadline::from_raw(0),
            crate::platform::host_io::RemoteAdmissionSlot::NONE,
        )));
        let claimed = claim_message(envelope, ptr::null_mut());
        crate::mailbox::hew_msg_envelope_release(envelope);
        assert!(claimed, "a one-way message was already admitted");
    }
}
