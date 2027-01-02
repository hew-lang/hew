//! Inbound frame routing and retained ask completion.

use super::{
    with_current_node_read, AskError, AskRejectionReasonCode, HewNode, InboundRequest, SendConnMgr,
    SendTransport,
};
use crate::connection;
use crate::envelope::encode_envelope_frame_from_raw_parts;
use crate::set_last_error;
use crate::transport::HEW_CONN_INVALID;
#[cfg(test)]
use crate::util::CondvarExt;
use crate::util::MutexExt;
use std::ffi::c_void;
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::sync::Arc;
#[cfg(test)]
use std::sync::{Condvar, Mutex};
use std::thread;

/// One admitted observation, or a reply not yet written, in this manager's
/// shutdown drain.
pub(super) struct InboundAskGuard(pub(super) Arc<AtomicUsize>);

impl InboundAskGuard {
    fn admit(active: &Arc<AtomicUsize>) -> Self {
        active.fetch_add(1, Ordering::SeqCst);
        Self(Arc::clone(active))
    }
}

impl Drop for InboundAskGuard {
    fn drop(&mut self) {
        self.0.fetch_sub(1, Ordering::SeqCst);
    }
}

#[cfg(test)]
#[derive(Default)]
enum TestGateMode {
    #[default]
    Disabled,
    Notify,
    Blocked,
    Released,
}

#[cfg(test)]
#[derive(Default)]
struct TestGateState {
    mode: TestGateMode,
    entered: bool,
    entries: usize,
}

#[cfg(test)]
#[derive(Default)]
pub(crate) struct TestGate {
    state: Mutex<TestGateState>,
    cond: Condvar,
}

#[cfg(test)]
impl TestGate {
    pub(crate) fn arm(&self, block_on_enter: bool) {
        let mut state = self.state.lock_or_recover();
        *state = TestGateState {
            mode: if block_on_enter {
                TestGateMode::Blocked
            } else {
                TestGateMode::Notify
            },
            entered: false,
            entries: 0,
        };
        self.cond.notify_all();
    }

    pub(crate) fn hit(&self) {
        let mut state = self.state.lock_or_recover();
        if matches!(state.mode, TestGateMode::Disabled) {
            return;
        }
        state.entered = true;
        state.entries += 1;
        self.cond.notify_all();
        while matches!(state.mode, TestGateMode::Blocked) {
            state = self.cond.wait_or_recover(state);
        }
    }

    pub(crate) fn release(&self) {
        let mut state = self.state.lock_or_recover();
        if matches!(state.mode, TestGateMode::Disabled) {
            return;
        }
        state.mode = TestGateMode::Released;
        self.cond.notify_all();
    }

    pub(crate) fn wait_for_enter(&self, timeout: std::time::Duration) -> bool {
        let deadline = std::time::Instant::now() + timeout;
        let mut state = self.state.lock_or_recover();
        while !matches!(state.mode, TestGateMode::Disabled) && !state.entered {
            let remaining = deadline.saturating_duration_since(std::time::Instant::now());
            if remaining.is_zero() {
                return false;
            }
            let (next, wait_result) = self.cond.wait_timeout_or_recover(state, remaining);
            state = next;
            if wait_result.timed_out() && !state.entered {
                return false;
            }
        }
        state.entered
    }

    /// Block until the gate is hit and report whether it was; the test
    /// runner's timeout is the hang guard.
    pub(crate) fn wait_until_entered(&self) -> bool {
        let mut state = self.state.lock_or_recover();
        while !matches!(state.mode, TestGateMode::Disabled) && !state.entered {
            state = self.cond.wait_or_recover(state);
        }
        state.entered
    }

    /// Block until `count` threads have hit the armed gate; the test
    /// runner's timeout is the hang guard.
    pub(crate) fn wait_for_entries(&self, count: usize) {
        let mut state = self.state.lock_or_recover();
        while state.entries < count {
            state = self.cond.wait_or_recover(state);
        }
    }

    pub(crate) fn reset(&self) {
        let mut state = self.state.lock_or_recover();
        *state = TestGateState::default();
        self.cond.notify_all();
    }
}

#[cfg(test)]
pub(super) static INBOUND_ASK_ERROR_REPLY_HOOK: std::sync::LazyLock<TestGate> =
    std::sync::LazyLock::new(TestGate::default);
#[cfg(test)]
pub(super) static NODE_STOP_BEFORE_CONNMGR_FREE_HOOK: std::sync::LazyLock<TestGate> =
    std::sync::LazyLock::new(TestGate::default);
/// Parks a caller's dial after its transport connect, before admission.
#[cfg(test)]
pub(super) static NODE_CONNECT_AFTER_DIAL_HOOK: std::sync::LazyLock<TestGate> =
    std::sync::LazyLock::new(TestGate::default);
/// Parks node stop once it has closed admission, before it drains the
/// requests it accepted.
#[cfg(test)]
pub(super) static NODE_STOP_INBOUND_DRAIN_HOOK: std::sync::LazyLock<TestGate> =
    std::sync::LazyLock::new(TestGate::default);
/// Parks a connection reader that took a reply off the wire, before it hands
/// the reply to its caller.
#[cfg(test)]
pub(crate) static REPLY_RECEIVED_HOOK: std::sync::LazyLock<TestGate> =
    std::sync::LazyLock::new(TestGate::default);
/// Parks node stop once it has announced its leave, while its connections
/// still carry peer replies.
#[cfg(test)]
pub(super) static NODE_STOP_AFTER_LEAVE_HOOK: std::sync::LazyLock<TestGate> =
    std::sync::LazyLock::new(TestGate::default);
/// Parks node stop once it refuses new work, before it cancels I/O.
#[cfg(test)]
pub(super) static NODE_STOP_BEFORE_CANCEL_HOOK: std::sync::LazyLock<TestGate> =
    std::sync::LazyLock::new(TestGate::default);
/// Parks node stop just after it cancels I/O.
#[cfg(test)]
pub(super) static NODE_STOP_AFTER_CANCEL_HOOK: std::sync::LazyLock<TestGate> =
    std::sync::LazyLock::new(TestGate::default);
/// Fires as a manager's free joins each of its workers.
#[cfg(test)]
pub(crate) static CONNMGR_FREE_JOIN_HOOK: std::sync::LazyLock<TestGate> =
    std::sync::LazyLock::new(TestGate::default);
/// Fires once a caller's dial has entered the node's dial gate.
#[cfg(test)]
pub(super) static NODE_CONNECT_ENTERED_HOOK: std::sync::LazyLock<TestGate> =
    std::sync::LazyLock::new(TestGate::default);
/// Fires when node stop starts waiting for a dial still in flight.
#[cfg(test)]
pub(super) static NODE_STOP_DIAL_DRAIN_HOOK: std::sync::LazyLock<TestGate> =
    std::sync::LazyLock::new(TestGate::default);
/// Fires in `node_inbound_router` AFTER the per-manager counter increment and
/// BEFORE the spawn-gate re-check. Lets a test wedge a router exactly in the
/// Dekker window: counter already incremented, gate not yet re-read. A
/// concurrent `hew_node_stop` drain that closes the gate and then loads the
/// counter MUST observe this worker (count ≥ 1) and wait — proving the atomic
/// gate/counter protocol.
#[cfg(test)]
pub(super) static INBOUND_ROUTER_AFTER_INCREMENT_HOOK: std::sync::LazyLock<TestGate> =
    std::sync::LazyLock::new(TestGate::default);
/// Parks a worker before reply admission so shutdown can invalidate its manager.
#[cfg(test)]
pub(super) static INBOUND_ASK_REPLY_ADMISSION_HOOK: std::sync::LazyLock<TestGate> =
    std::sync::LazyLock::new(TestGate::default);

pub(super) unsafe extern "C" fn node_inbound_router(
    destination: crate::node_identity::HewLocation,
    identity: *const std::ffi::c_char,
    data: *mut u8,
    size: usize,
    request_id: u64,
    source_node_id: u16,
    conn_mgr: *mut connection::HewConnMgr,
    peer: crate::node_identity::HewNodeId,
    publication: u64,
    grant: u64,
    deadline_ns: i64,
    kind: u8,
    delivery: *const crate::call_metadata::DeliveryContext,
) {
    let Ok(destination) = crate::node_identity::Location::try_from(destination) else {
        return;
    };
    let Some(kind) = crate::request_state::RequestKind::from_wire(kind) else {
        return;
    };
    if identity.is_null() {
        return;
    }
    // SAFETY: the reader supplies a NUL-terminated UTF-8 declaration for this call.
    let Ok(identity) = (unsafe { std::ffi::CStr::from_ptr(identity) }).to_str() else {
        return;
    };
    let caller = crate::actor_caller::HewCallerStamp::peer(peer);
    if request_id > 0 && source_node_id > 0 {
        // SAFETY: the reader pins its manager and frame throughout this call.
        let Some(shutdown) = (unsafe { connection::hew_connmgr_shutdown_flag(conn_mgr) }) else {
            return;
        };
        let payload = if size > 0 && !data.is_null() {
            // SAFETY: the reader lends the complete frame until routing returns.
            unsafe { std::slice::from_raw_parts(data, size) }
        } else {
            &[]
        };
        let _remote_trace_source = crate::tracing::enter_remote_trace_source();
        handle_inbound_ask(
            destination,
            identity,
            payload,
            request_id,
            source_node_id,
            SendConnMgr(conn_mgr),
            shutdown,
            caller,
            publication,
            grant,
            crate::request_deadline::RequestDeadline::from_raw(deadline_ns),
            kind,
            // SAFETY: the reader retains the decoded frame until this call returns.
            unsafe { delivery.as_ref() }.cloned().unwrap_or_default(),
        );
    }
}

/// Decode and admit an inbound ask without waiting on a reader or OS thread.
#[expect(
    clippy::too_many_arguments,
    reason = "keeps authenticated request and caller metadata together at admission"
)]
#[expect(
    clippy::too_many_lines,
    reason = "each admission check refuses with its own reason, in order"
)]
#[expect(
    clippy::needless_pass_by_value,
    reason = "the retained reply operation owns the shutdown flag clone"
)]
pub(super) fn handle_inbound_ask(
    destination: crate::node_identity::Location,
    identity: &str,
    payload: &[u8],
    request_id: u64,
    source_node_id: u16,
    conn_mgr: SendConnMgr,
    shutdown_started: Arc<AtomicBool>,
    caller: crate::actor_caller::HewCallerStamp,
    publication: u64,
    grant: u64,
    deadline: crate::request_deadline::RequestDeadline,
    kind: crate::request_state::RequestKind,
    delivery: crate::call_metadata::DeliveryContext,
) {
    // Hold a router before it acquires the manager's publication barrier.
    #[cfg(test)]
    INBOUND_ASK_REPLY_ADMISSION_HOOK.hit();

    // Clone ownership only while the reply barrier still pins the manager.
    let admission = with_current_node_read(|guard| {
        if *guard == 0 || conn_mgr.0.is_null() || shutdown_started.load(Ordering::Acquire) {
            return None;
        }
        // SAFETY: the barrier and shutdown flag keep this manager live.
        let manager = unsafe { &*conn_mgr.0 };
        // A peer that leaves its replies unread gets no more work done.
        let backlog = connection::claim_send_to_route(manager, source_node_id, Some(publication))
            .is_some_and(|claim| claim.queue_full());
        Some((
            backlog,
            Arc::clone(&manager.inbound_asks),
            Arc::clone(&manager.inbound_ask_active),
            // SAFETY: the same barrier pins this manager for the flag clone.
            unsafe { connection::hew_connmgr_inbound_spawn_closed_flag(conn_mgr.0) }?,
        ))
    });
    let Some((backlog, pending, active, gate)) = admission else {
        return;
    };
    let guard = InboundAskGuard::admit(&active);
    #[cfg(test)]
    INBOUND_ROUTER_AFTER_INCREMENT_HOOK.hit();
    if gate.load(Ordering::SeqCst) || shutdown_started.load(Ordering::SeqCst) {
        return;
    }
    let reject = |reason: AskError| {
        #[cfg(test)]
        INBOUND_ASK_ERROR_REPLY_HOOK.hit();
        send_refusal_reply(
            source_node_id,
            request_id,
            publication,
            reason,
            conn_mgr.0,
            shutdown_started.as_ref(),
        );
    };
    if deadline.expired() {
        reject(AskError::Timeout);
        return;
    }
    if backlog {
        reject(AskError::WorkerAtCapacity);
        return;
    }
    // Resolve target lifetime before validating its codec: a dead actor is
    // a lifecycle failure, while a missing codec is a decode failure.
    let target = inbound_target(destination);
    let Some((target, token, dispatch)) = target else {
        reject(AskError::StaleRef);
        return;
    };
    // SAFETY: the admission guard pins this manager until the request retires.
    let admission = super::service::RemoteAdmission::new(
        unsafe { &*conn_mgr.0 },
        destination,
        target,
        caller.identity.into(),
        publication,
        grant,
        identity,
    );
    let admission = match admission {
        Ok(admission) => admission,
        Err(reason) => {
            reject(reason);
            return;
        }
    };
    let Some(msg_type) = crate::xnode_serial::local_message(dispatch, identity) else {
        reject(AskError::DecodeFailure);
        return;
    };
    // The codecs are keyed by the target actor type's dispatch pointer, so a
    // frame is decoded, and its reply encoded, only by that actor's member.
    let Some(request_codec) = crate::xnode_serial::lookup_request(dispatch, msg_type) else {
        reject(AskError::DecodeFailure);
        return;
    };
    let reply_codec = crate::xnode_serial::lookup_reply(dispatch, msg_type);
    if kind.is_completion() && reply_codec.is_none() {
        reject(AskError::DecodeFailure);
        return;
    }
    // SAFETY: the registered codec decodes into a fresh owned wrapper.
    let Some(request) = (unsafe { InboundRequest::decode(request_codec, payload, delivery) })
    else {
        reject(AskError::DecodeFailure);
        return;
    };
    let call = super::inbound_call::PendingCall::new(
        token,
        msg_type,
        request,
        reply_codec,
        caller,
        source_node_id,
        request_id,
        conn_mgr,
        Arc::clone(&shutdown_started),
        guard,
        publication,
        deadline,
        admission,
        kind,
    );
    if let Err(reason) = pending.admit(target, call, gate.as_ref()) {
        if reason != AskError::LocalShutdown {
            reject(reason);
        }
    }
}

/// Send a **rejection** reply envelope back to the source node.
///
/// Rejection replies carry explicit [`crate::envelope::EnvelopeMessage::Rejected`]
/// status plus a 1-byte [`AskError`] reason payload. The connection reader on
/// the receiving node recognizes the sentinel and calls
/// [`fail_remote_reply`] instead of [`complete_remote_reply`], preserving the
/// remote rejection reason for the originating granted actor call.
pub(super) fn send_rejection_reply(
    target_node_id: u16,
    request_id: u64,
    publication: u64,
    reason: AskError,
    conn_mgr: *mut connection::HewConnMgr,
    shutdown_started: &AtomicBool,
) {
    send_failure_reply(
        target_node_id,
        request_id,
        publication,
        reason,
        conn_mgr,
        shutdown_started,
        crate::envelope::EnvelopeMessage::Rejected,
        None,
    );
}

/// Report a proved refusal before destination mailbox admission.
pub(super) fn send_refusal_reply(
    target_node_id: u16,
    request_id: u64,
    publication: u64,
    reason: AskError,
    conn_mgr: *mut connection::HewConnMgr,
    shutdown_started: &AtomicBool,
) {
    send_failure_reply(
        target_node_id,
        request_id,
        publication,
        reason,
        conn_mgr,
        shutdown_started,
        crate::envelope::EnvelopeMessage::NotAdmitted,
        None,
    );
}

/// Report an accepted handler trap with its immutable, wire-safe diagnostic,
/// or an interceptor's refusal with its reason.
pub(super) fn send_diagnosed_reply(
    target_node_id: u16,
    request_id: u64,
    publication: u64,
    reason: AskError,
    failure: Option<&crate::failure_snapshot::FailureSnapshot>,
    conn_mgr: *mut connection::HewConnMgr,
    shutdown_started: &AtomicBool,
) {
    send_failure_reply(
        target_node_id,
        request_id,
        publication,
        reason,
        conn_mgr,
        shutdown_started,
        crate::envelope::EnvelopeMessage::Rejected,
        failure,
    );
}

/// A rejection's reason code, then its diagnostic. A peer that does not read
/// refusal reasons would drop the whole reply, so it gets the code alone.
pub(super) fn rejection_payload(
    reason: AskError,
    failure: Option<&crate::failure_snapshot::FailureSnapshot>,
    refusal_reasons: bool,
) -> Vec<u8> {
    let mut payload = vec![
        AskRejectionReasonCode::encode(reason).unwrap_or(AskRejectionReasonCode::Refused as u8)
    ];
    if let Some(detail) = failure
        .filter(|_| reason != AskError::Refused || refusal_reasons)
        .and_then(crate::failure_snapshot::FailureSnapshot::encode_rejection)
    {
        payload.extend_from_slice(&detail);
    }
    payload
}

#[expect(
    clippy::too_many_arguments,
    reason = "a reply carries its routing, status and optional diagnostic"
)]
fn send_failure_reply(
    target_node_id: u16,
    request_id: u64,
    publication: u64,
    reason: AskError,
    conn_mgr: *mut connection::HewConnMgr,
    shutdown_started: &AtomicBool,
    message: crate::envelope::EnvelopeMessage,
    failure: Option<&crate::failure_snapshot::FailureSnapshot>,
) {
    if conn_mgr.is_null() {
        return;
    }
    let refusal = matches!(message, crate::envelope::EnvelopeMessage::NotAdmitted);

    with_current_node_read(|guard| {
        if *guard == 0 {
            return;
        }
        if shutdown_started.load(Ordering::Acquire) {
            return;
        }

        // SAFETY: the current-node guard pins this manager for the reply.
        let Some(send_claim) = (unsafe {
            connection::claim_send_to_route(&*conn_mgr, target_node_id, Some(publication))
        }) else {
            return;
        };

        let reason_payload = rejection_payload(reason, failure, send_claim.refusal_reasons());
        // Encode the rejection envelope: request_id identifies the pending ask;
        // explicit rejection status distinguishes it from a successful reply.
        // SAFETY: `reason_payload` is a stack byte array valid for its length.
        let bytes = match unsafe {
            encode_envelope_frame_from_raw_parts(
                None,
                None,
                message,
                reason_payload.as_ptr(),
                reason_payload.len(),
                request_id,
                None,
                crate::call_metadata::DeliveryContext::default(),
            )
        } {
            Ok(bytes) => bytes,
            Err(err) => {
                set_last_error(format!("send_rejection_reply: {err}"));
                return;
            }
        };
        // SAFETY: the current-node guard pins this manager.
        let owed = InboundAskGuard::admit(unsafe { &(*conn_mgr).inbound_ask_active });
        queue_reply(send_claim, bytes, owed, refusal);
    });
}

/// Queue the answer to a request. A caller that never hears it would wait for
/// nothing, so a connection that cannot carry it is closed. Refusals are
/// bounded apart from the replies of admitted requests.
fn queue_reply(claim: connection::SendClaim, bytes: Vec<u8>, owed: InboundAskGuard, refusal: bool) {
    let connection = claim.clone();
    let size = bytes.len();
    let queued = if refusal {
        claim.submit(size, move || Some(bytes), move |_| drop(owed))
    } else {
        claim
            .submit_admitted(size, move || Some(bytes), move |_, _| drop(owed))
            .map(|_| ())
    };
    if queued.is_err() {
        connection.interrupt();
    }
}

/// Encode and send a reply envelope back to the source node.
///
/// Uses `conn_mgr` directly so the reply is routed via the connection that
/// received the original ask.
pub(super) fn send_reply_envelope(
    target_node_id: u16,
    request_id: u64,
    publication: u64,
    reply_data: &[u8],
    conn_mgr: *mut connection::HewConnMgr,
    shutdown_started: &AtomicBool,
) {
    if conn_mgr.is_null() {
        return;
    }

    // Synchronize with `hew_node_stop` to prevent a use-after-free on
    // `conn_mgr`.  `hew_node_stop` holds the `CURRENT_NODE` write lock while
    // it clears the pointer to zero (and only frees `conn_mgr` afterward), so:
    //
    // * If this thread acquires the read lock first, stop is blocked until we
    //   release it — `conn_mgr` is guaranteed valid for this whole function.
    // * If stop cleared `CURRENT_NODE` first, we see `*guard == 0` here and
    //   return before touching `conn_mgr`.
    //
    // The read lock is held for the entire duration of `conn_mgr` access via
    // the `read_access` closure.
    let oversized = with_current_node_read(|guard| {
        if *guard == 0 {
            return false;
        }
        if shutdown_started.load(Ordering::Acquire) {
            return false;
        }

        // SAFETY: the current-node guard pins this manager for the reply.
        let Some(send_claim) = (unsafe {
            connection::claim_send_to_route(&*conn_mgr, target_node_id, Some(publication))
        }) else {
            return false;
        };

        // Encode the reply envelope with request_id set and source_node_id = 0
        // to mark it as a reply (not a new request).
        // SAFETY: `reply_data.as_ptr()` is valid for `reply_data.len()` bytes.
        let bytes = match unsafe {
            encode_envelope_frame_from_raw_parts(
                None,
                None,
                crate::envelope::EnvelopeMessage::Reply,
                reply_data.as_ptr(),
                reply_data.len(),
                request_id,
                None,
                crate::call_metadata::DeliveryContext::default(),
            )
        } {
            Ok(bytes) => bytes,
            Err(err) => {
                set_last_error(format!("send_reply_envelope: {err}"));
                return false;
            }
        };

        if bytes.len() > crate::transport::MAX_FRAME_SIZE {
            return true;
        }
        // SAFETY: the current-node guard pins this manager.
        let owed = InboundAskGuard::admit(unsafe { &(*conn_mgr).inbound_ask_active });
        queue_reply(send_claim, bytes, owed, false);
        false
    });
    if oversized {
        // The handler has already run. Report a bounded terminal failure, never
        // a nonadmission acknowledgement that could invite replay. The node
        // read guard above is released before this reacquires current authority.
        send_rejection_reply(
            target_node_id,
            request_id,
            publication,
            AskError::MessageTooLarge,
            conn_mgr,
            shutdown_started,
        );
    }
}

pub(super) fn accept_loop(transport: SendTransport, conn_mgr: SendConnMgr, stop: &AtomicBool) {
    while !stop.load(Ordering::Acquire) {
        // SAFETY: pointers are valid for the lifetime of the spawned loop.
        let conn_id = unsafe {
            let t = &*transport.0;
            let Some(ops) = t.ops.as_ref() else { break };
            let Some(accept_fn) = ops.accept else { break };
            accept_fn(t.r#impl, 200)
        };

        if conn_id != HEW_CONN_INVALID {
            // SAFETY: the node frees the manager, joining admission workers,
            // only after this loop has stopped.
            unsafe { connection::spawn_inbound_admission(conn_mgr.0, conn_id) };
        }
    }
}

/// Drain this manager's admitted requests and reverse-link work before teardown.
/// Pending actor observations are cancelled after the existing five-second ceiling.
pub(super) fn drain_inbound_requests(inbound_active: Option<&Arc<AtomicUsize>>) {
    const MAX_DRAIN: std::time::Duration = std::time::Duration::from_secs(5);
    const POLL: std::time::Duration = std::time::Duration::from_millis(1);
    let Some(active) = inbound_active else {
        return;
    };
    let deadline = std::time::Instant::now() + MAX_DRAIN;
    // Pair with the router's increment/re-check after shutdown closes admission.
    while active.load(Ordering::SeqCst) > 0 {
        if std::time::Instant::now() >= deadline {
            break;
        }
        thread::sleep(POLL);
    }
}

pub(super) fn stop_node_accept_thread(node: &HewNode) {
    node.accept_stop.store(true, Ordering::Release);
    let handle = node.accept_thread.lock_or_recover().take();
    if let Some(handle) = handle {
        crate::util::report_join_panic("hew node accept thread", handle.join());
    }
}

fn inbound_target(
    location: crate::node_identity::Location,
) -> Option<(
    crate::lifetime::live_actors::ActorIncarnation,
    crate::lifetime::local_handles::HewLocalPidId,
    *const c_void,
)> {
    crate::lifetime::local_handles::with_current_target_actor(location.target(), |actor| {
        // SAFETY: the send pin keeps the complete actor incarnation live.
        unsafe {
            Some((
                crate::lifetime::live_actors::ActorIncarnation::of(actor),
                (*actor).local_pid_id,
                (*actor).dispatch? as *const c_void,
            ))
        }
    })
    .flatten()
}
