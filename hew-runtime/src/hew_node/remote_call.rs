//! Remote actor call operations.

use super::{
    peer_buried, quarantine_blocks_send, remote_reply_data_to_ptr, reply_table,
    with_current_node_read, AskError, ConnectionKey, HewNode, PendingReply, PendingReplyKind,
    ReplyOutcome, ReplyStatus, NODE_STATE_RUNNING,
};
use crate::actor_native::wait_graph::remote::{Escape, FORWARDED_LIMIT};
use crate::connection;
use crate::envelope::encode_envelope_frame_from_raw_parts;
use crate::envelope::{EnvelopeMessage, WaitProbe};
use crate::node_identity::Location;
use crate::request_deadline::RequestDeadline;
use crate::routing;
use crate::set_last_error;
use crate::util::MutexExt;
use std::collections::VecDeque;
use std::ffi::c_void;
use std::ptr;
use std::sync::atomic::Ordering;
use std::sync::{Arc, Mutex};

/// A call's request, borrowed from the operation that owns it until the frame
/// is encoded.
pub(super) struct Request {
    target: Location,
    source: Option<Location>,
    dispatch: *const c_void,
    msg_type: i32,
    data: *const c_void,
    size: usize,
    deadline: RequestDeadline,
    grant: u64,
    kind: crate::request_state::RequestKind,
    delivery: crate::call_metadata::DeliveryContext,
}

type Registered = (Arc<PendingReply>, Arc<WireEscape>, Option<Box<Request>>);

/// Set up an outbound remote ask: register a pending reply slot woken through
/// `waker`, then serialize the request and queue it on the target's
/// connection. The request comes back when that connection is full; the call
/// then waits for room and tries again with [`resume`].
///
/// # Safety
///
/// - `request.target` and `request.grant` identify an authenticated
///   recipient-bound actor grant.
/// - `request.data` points to at least `request.size` readable bytes, or is
///   null when the size is 0.
unsafe fn setup_remote_ask(
    request: Request,
    waker: crate::wake::OwnedWaker,
) -> Result<Registered, AskError> {
    if request.deadline.expired() {
        return Err(AskError::Timeout);
    }
    let target = request.target;
    with_current_node_read(|guard| {
        // SAFETY: read lock pins CURRENT_NODE.
        let node =
            unsafe { (*guard as *const HewNode).as_ref() }.ok_or(AskError::NodeNotRunning)?;
        if node.state.load(Ordering::Acquire) != NODE_STATE_RUNNING || node.conn_mgr.is_null() {
            return Err(AskError::NodeNotRunning);
        }

        // SAFETY: routing_table is valid while node is running.
        let (conn_id, target_node_id) = match unsafe {
            crate::routing::hew_routing_lookup_location(node.routing_table, target)
        } {
            routing::LocationRoute::Remote {
                route_slot, conn, ..
            } => (conn, route_slot),
            routing::LocationRoute::Partition => return Err(AskError::Partition),
            routing::LocationRoute::StaleRef => return Err(AskError::StaleRef),
            routing::LocationRoute::Local { .. } => return Err(AskError::Unauthorized),
        };

        // Quarantine consult: a peer the failure detector buried and that has not yet rejoined at a strictly higher
        // incarnation fails closed here — before any request bytes are serialized,
        // so nothing is allocated on the blocked path.
        if quarantine_blocks_send(node, target_node_id) || peer_buried(node, target_node_id) {
            return Err(AskError::Partition);
        }

        // SAFETY: the running node owns a live connection manager.
        let manager = unsafe { &*node.conn_mgr };
        // Bind this exact actor location to the authenticated manager claim
        // before encoding or allocating a pending reply slot.
        let claim = connection::claim_send_to_location(manager, conn_id, target)
            .ok_or(AskError::Unauthorized)?;
        let source = {
            let actor = crate::actor::hew_actor_self();
            if actor.is_null() {
                None
            } else {
                // SAFETY: `hew_actor_self` returned a live actor pointer.
                connection::local_location_for_actor(manager, unsafe { (*actor).id })
            }
        };

        let connection = ConnectionKey::new(node.conn_mgr.cast_const(), conn_id);
        let (request_id, pending) = reply_table().register_with_waker(
            connection,
            Some(waker),
            PendingReplyKind::Ask(claim.publication_token),
        );
        let route = WireEscape::new(&pending, target, claim.publication_token);
        let request = Request { source, ..request };
        // SAFETY: the caller keeps the request live through setup.
        match unsafe { queue_request(claim, &request, &pending, &route) } {
            Ok(queued) => Ok((pending, route, (!queued).then(|| Box::new(request)))),
            Err(reason) => {
                reply_table().remove(request_id);
                Err(reason)
            }
        }
    })
}

/// Serialize `request` and queue it for the peer, or return `false` when the
/// connection has no room and `pending` will be woken once it has.
///
/// # Safety
/// `request.data` holds a live value of the message's type.
unsafe fn queue_request(
    claim: connection::SendClaim,
    request: &Request,
    pending: &Arc<PendingReply>,
    route: &Arc<WireEscape>,
) -> Result<bool, AskError> {
    let request_id = pending.request_id;
    if pending
        .waker
        .as_ref()
        .is_some_and(|waker| claim.wait_as(request_id, waker))
    {
        return Ok(false);
    }
    let codec = crate::xnode_serial::lookup_request(request.dispatch, request.msg_type)
        .ok_or(AskError::EncodeFailed)?;
    // The request is the raw in-memory struct, which may hold heap pointers.
    // The codec for `msg_type` encodes its contents and the receiver
    // reconstructs the value. Every request needs a registered descriptor for
    // its declaration identity, including an empty payload.
    let payload = if request.size > 0 {
        let mut length: usize = 0;
        // SAFETY: the caller supplies a live value; `length` is writable.
        // Keyed by `(dispatch, msg_type)`, so a colliding `msg_type` on
        // another actor type cannot select the wrong codec.
        let bytes = unsafe {
            crate::xnode_serial::encode_payload(
                request.dispatch,
                request.msg_type,
                request.data,
                &raw mut length,
            )
        };
        if bytes.is_null() {
            return Err(AskError::EncodeFailed);
        }
        // SAFETY: the encoder returned this live sized-block allocation.
        let payload = unsafe { std::slice::from_raw_parts(bytes, length) }.to_vec();
        // SAFETY: the queue owns the copied bytes, not the sized block.
        unsafe { crate::xnode_serial::hew_ser_free_bytes(bytes) };
        payload
    } else {
        Vec::new()
    };

    let table = Arc::clone(&crate::runtime::rt_current().node.tables().reply_table);
    let completion_table = Arc::clone(&table);
    let outbound = Arc::clone(route);
    let connection = pending.connection;
    let (target, source, grant, kind, deadline) = (
        request.target,
        request.source,
        request.grant,
        request.kind,
        request.deadline,
    );
    let delivery = request.delivery.clone();
    let queued = claim.submit_admitted(
        payload.len(),
        move || {
            let remaining = deadline.remaining();
            if remaining.is_some_and(|budget| budget <= 0) {
                table.refuse(request_id, AskError::Timeout);
                return None;
            }
            // SAFETY: the queued frame owns the serialized request.
            let bytes = match unsafe {
                encode_envelope_frame_from_raw_parts(
                    Some(target),
                    source,
                    crate::envelope::EnvelopeMessage::Service {
                        handler: codec.declaration.to_string(),
                        grant_id: grant,
                        kind,
                    },
                    payload.as_ptr(),
                    payload.len(),
                    request_id,
                    remaining.map(i64::cast_unsigned),
                    delivery,
                )
            } {
                Ok(bytes) => bytes,
                Err(error) => {
                    set_last_error(format!("granted actor call: {error}"));
                    table.refuse(request_id, AskError::EncodeFailed);
                    return None;
                }
            };
            if bytes.len() > crate::transport::MAX_FRAME_SIZE {
                table.refuse(request_id, AskError::MessageTooLarge);
                return None;
            }
            // A cancelled call must not start after waiting in the queue.
            table.begin_send(request_id).then_some(bytes)
        },
        move |claim, result| match result {
            Ok(()) => {
                outbound.request_sent(|bytes| claim.wait_probes() && claim.clone().queue(bytes));
            }
            Err(connection::ChannelError::Preparation) => {}
            Err(_) => completion_table.fail_connection(connection),
        },
    )?;
    *route.queued.lock_or_recover() = Some(queued);
    Ok(true)
}

/// Try again to queue a request that found its connection full.
fn resume(
    blocked: &mut Option<Box<Request>>,
    pending: &Arc<PendingReply>,
    route: &Arc<WireEscape>,
) {
    let Some(request) = blocked else {
        return;
    };
    let result = route.claim().and_then(|claim| {
        // SAFETY: the actor operation retains the request until this call is
        // ready or freed.
        unsafe { queue_request(claim, request, pending, route) }
    });
    match result {
        Ok(false) => {}
        Ok(true) => *blocked = None,
        Err(reason) => {
            *blocked = None;
            reply_table().refuse(pending.request_id, reason);
        }
    }
}

/// Materialize a completed [`ReplyOutcome`] into this node's address space:
/// the void sentinel, or a sized-block value the caller owns.
fn remote_reply_value(
    dispatch: *const c_void,
    msg_type: i32,
    reply_size: usize,
    reply: &ReplyOutcome,
) -> Result<*mut c_void, AskError> {
    if reply.status != ReplyStatus::Success {
        return Err(reply.ask_error);
    }
    // Void ask (reply_size == 0) or empty reply: there is no value to
    // reconstruct.
    if reply_size == 0 || reply.data.is_empty() {
        let result = remote_reply_data_to_ptr(&reply.data, reply_size);
        return if result.is_null() {
            Err(AskError::PayloadSizeMismatch)
        } else {
            Ok(result)
        };
    }
    // `reply.data` holds the serialized reply. `dispatch` is this node's
    // dispatch global for the ask's statically known target actor type, so a
    // colliding `msg_type` on another local actor type cannot select the
    // wrong reply codec.
    // SAFETY: reply.data is a valid slice for its length.
    let (value, struct_size) = unsafe {
        crate::xnode_serial::decode_reply(dispatch, msg_type, reply.data.as_ptr(), reply.data.len())
    };
    if value.is_null() {
        return Err(AskError::DecodeFailure);
    }
    if struct_size != reply_size {
        // A size other than the caller's reply slot is codec or layout drift.
        // SAFETY: value came from decode_reply's sized-block allocation.
        unsafe { crate::mem::buf_free(value) };
        return Err(AskError::PayloadSizeMismatch);
    }
    Ok(value)
}

/// Where a remote call's reply comes from.
pub(super) enum RemoteCallRoute {
    /// A peer owns the target: the pending registration of the encoded ask.
    Wire(
        Arc<PendingReply>,
        Arc<WireEscape>,
        crate::request_state::RequestKind,
    ),
    Offer(Arc<PendingReply>, Option<super::service::ExportLease>),
    Import(
        Arc<PendingReply>,
        std::sync::Weak<super::service::ServiceExports>,
    ),
    Lookup(Box<super::lookup::Lookup>),
    Failed(AskError),
}

/// One coroutine remote ask, from its submission to the reply. The operation
/// owns its route and the deadline until freed.
#[expect(
    missing_debug_implementations,
    reason = "an opaque generated-code operation; its pending reply has no Debug"
)]
pub struct HewRemoteCall {
    pub(super) route: RemoteCallRoute,
    pub(super) timer: *mut crate::coro_sleep::HewCoroSleep,
    pub(super) timed_out: bool,
    pub(super) deadline: RequestDeadline,
    pub(super) dispatch: *const c_void,
    pub(super) msg_type: i32,
    pub(super) reply_size: usize,
    pub(crate) failure: Option<Arc<crate::failure_snapshot::FailureSnapshot>>,
    /// The request of a call whose connection has no room for it yet.
    pub(super) blocked: Option<Box<Request>>,
}

impl HewRemoteCall {
    fn ready(&mut self) -> bool {
        if let RemoteCallRoute::Wire(pending, route, _) = &self.route {
            if !self.deadline.expired() {
                resume(&mut self.blocked, pending, route);
            }
        }
        let pending = match &self.route {
            RemoteCallRoute::Wire(pending, _, _)
            | RemoteCallRoute::Offer(pending, _)
            | RemoteCallRoute::Import(pending, _) => pending,
            RemoteCallRoute::Lookup(lookup) => {
                if lookup.ready() {
                    return true;
                }
                self.timed_out = self.deadline.expired();
                return self.timed_out;
            }
            RemoteCallRoute::Failed(_) => return true,
        };
        if self.timed_out
            || pending
                .outcome
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .is_some()
        {
            // The caller may free the request once this call is ready.
            self.blocked = None;
            return true;
        }
        if self.deadline.raw() < 0 {
            return false;
        }
        // SAFETY: this operation uniquely owns its timer.
        let timer_status = unsafe { crate::coro_sleep::timer_status(self.timer) };
        if !self.deadline.expired() && timer_status == 0 {
            return false;
        }
        // Withdrawing the registration settles the race: a completion that
        // already removed it deposits its outcome and wakes this call again.
        self.timed_out = reply_table().remove(pending.request_id).is_some();
        if self.timed_out {
            self.blocked = None;
            withdraw_remote(&self.route);
        }
        self.timed_out
    }
}

/// Start an authenticated call while its actor operation retains the original
/// request. Encoding borrows its fields, at once or when the connection next
/// has room.
///
/// # Safety
/// The waker remains live through this call, and the request until the call is
/// ready or freed.
#[expect(
    clippy::too_many_arguments,
    reason = "one exact granted request contract"
)]
pub(super) unsafe fn start_granted_call(
    target: Result<(Location, u64), AskError>,
    dispatch: *const c_void,
    message: i32,
    request: *mut c_void,
    request_size: usize,
    reply_size: usize,
    deadline_ns: i64,
    waker: *const crate::wake::HewWaker,
    kind: crate::request_state::RequestKind,
    delivery: crate::call_metadata::DeliveryContext,
) -> *mut HewRemoteCall {
    let deadline = RequestDeadline::from_raw(deadline_ns);
    let setup = match target {
        Ok((target, grant)) => {
            // SAFETY: the caller retains the live descriptor through setup.
            let wake = unsafe { crate::wake::OwnedWaker::retain(&*waker) };
            let request = Request {
                target,
                source: None,
                dispatch,
                msg_type: message,
                data: request.cast_const(),
                size: request_size,
                deadline,
                grant,
                kind,
                delivery,
            };
            // SAFETY: the caller keeps the request live until the call ends.
            unsafe { setup_remote_ask(request, wake) }
        }
        Err(error) => Err(error),
    };
    let (route, blocked) = match setup {
        Ok((pending, route, blocked)) => (RemoteCallRoute::Wire(pending, route, kind), blocked),
        Err(error) => (RemoteCallRoute::Failed(error), None),
    };
    Box::into_raw(Box::new(HewRemoteCall {
        route,
        timer: if deadline_ns >= 0 {
            // SAFETY: the deadline operation retains the caller's live waker.
            unsafe { crate::coro_sleep::hew_coro_sleep_until_new(deadline_ns, waker) }
        } else {
            ptr::null_mut()
        },
        timed_out: false,
        deadline,
        dispatch,
        msg_type: message,
        reply_size,
        failure: None,
        blocked,
    }))
}

impl Drop for HewRemoteCall {
    fn drop(&mut self) {
        match &self.route {
            // A late reply finds no registration and is dropped.
            RemoteCallRoute::Wire(pending, _, _)
            | RemoteCallRoute::Offer(pending, _)
            | RemoteCallRoute::Import(pending, _) => {
                if reply_table().remove(pending.request_id).is_some() {
                    withdraw_remote(&self.route);
                }
            }
            RemoteCallRoute::Lookup(_) | RemoteCallRoute::Failed(_) => {}
        }
        // SAFETY: the operation uniquely owns its timer, released once here.
        unsafe { crate::coro_sleep::hew_coro_sleep_free(self.timer) };
    }
}

/// The request of a call that went over the wire, which a wait-cycle probe
/// follows on the same authenticated connection publication.
pub(super) struct WireEscape {
    connection: ConnectionKey,
    request_id: u64,
    target: Location,
    publication: u64,
    // The receiver can only follow a probe after it has admitted the request,
    // which may still wait for room. Some holds early probes. None means the
    // request is on the wire.
    before_send: Mutex<Option<VecDeque<WaitProbe>>>,
    /// The request while it waits to be written.
    queued: Mutex<Option<connection::Queued>>,
}

impl WireEscape {
    pub(super) fn new(pending: &PendingReply, target: Location, publication: u64) -> Arc<Self> {
        Arc::new(Self {
            connection: pending.connection,
            request_id: pending.request_id,
            target,
            publication,
            before_send: Mutex::new(Some(VecDeque::new())),
            queued: Mutex::new(None),
        })
    }

    fn frame(&self, message: EnvelopeMessage) -> Option<Vec<u8>> {
        // SAFETY: probes and withdrawals carry no payload.
        unsafe {
            encode_envelope_frame_from_raw_parts(
                Some(self.target),
                None,
                message,
                ptr::null(),
                0,
                self.request_id,
                None,
                crate::call_metadata::DeliveryContext::default(),
            )
        }
        .ok()
    }

    /// Queue the probes that came before the request was written.
    pub(super) fn request_sent(&self, mut send: impl FnMut(Vec<u8>) -> bool) {
        let deferred = self.before_send.lock_or_recover().take();
        for probe in deferred.into_iter().flatten() {
            if let Some(bytes) = self.frame(EnvelopeMessage::WaitProbe(probe)) {
                if !send(bytes) {
                    break;
                }
            }
        }
    }

    /// A send claim on the call's own connection publication.
    fn claim(&self) -> Result<connection::SendClaim, AskError> {
        with_current_node_read(|guard| {
            // SAFETY: the read guard pins the optional current node for this closure.
            let node = unsafe { (*guard as *const HewNode).as_ref() }
                .filter(|node| {
                    node.conn_mgr as usize == self.connection.conn_mgr
                        && node.state.load(Ordering::Acquire) == NODE_STATE_RUNNING
                })
                .ok_or(AskError::NodeNotRunning)?;
            // SAFETY: CURRENT_NODE pins the manager until its owned claim is acquired.
            let manager = unsafe { &*node.conn_mgr };
            connection::claim_send(manager, self.connection.conn_id, Some(self.publication))
                .ok_or(AskError::ConnectionDropped)
        })
    }

    fn submit(&self, message: EnvelopeMessage) {
        let Ok(claim) = self.claim() else {
            return;
        };
        if matches!(message, EnvelopeMessage::WaitProbe(_)) && !claim.wait_probes() {
            return;
        }
        if let Some(bytes) = self.frame(message) {
            claim.queue(bytes);
        }
    }
}

impl Escape for WireEscape {
    fn forward(&self, probe: WaitProbe) {
        if let Some(queued) = self.before_send.lock_or_recover().as_mut() {
            // Bound a stalled send by the same window as probe forwarding.
            // A larger local probe can displace several smaller probes.
            if !queued.contains(&probe) {
                if queued.len() == FORWARDED_LIMIT {
                    queued.pop_front();
                }
                queued.push_back(probe);
            }
            return;
        }
        self.submit(EnvelopeMessage::WaitProbe(probe));
    }
}

/// Where `call`'s request went, when it went over the wire.
pub(crate) fn escape(call: &HewRemoteCall) -> Option<Arc<dyn Escape>> {
    let RemoteCallRoute::Wire(_, route, _) = &call.route else {
        return None;
    };
    Some(route.clone())
}

/// End a call whose registration the caller has removed. A request that has not
/// begun to leave drops out of its connection's queue; otherwise the peer is
/// told, on the same publication and after the request.
fn withdraw_remote(route: &RemoteCallRoute) {
    if let RemoteCallRoute::Wire(pending, route, _) = route {
        // Not in the condition, which would keep the lock through the last arm.
        let queued = route.queued.lock_or_recover().take();
        if pending.sent.load(Ordering::Acquire) {
            route.submit(EnvelopeMessage::Withdraw);
        } else if let Some(queued) = queued {
            queued.cancel();
        } else if let Ok(claim) = route.claim() {
            claim.stop_waiting(pending.request_id);
        }
    }
}

/// Observe a remote call without taking its outcome: `-1` while the reply is
/// outstanding and the deadline has not passed, `0` once it can be taken.
///
/// # Safety
/// `operation` is a live call from [`HewRemoteCall`].
#[no_mangle]
pub unsafe extern "C" fn hew_remote_call_poll(operation: *mut HewRemoteCall) -> i32 {
    // SAFETY: the caller exclusively drives this live operation, or supplies null.
    let Some(operation) = (unsafe { operation.as_mut() }) else {
        return 0;
    };
    let status = if operation.ready() { 0 } else { -1 };
    crate::program_end::wait_status(status, -1)
}

/// Take a ready call's outcome. Zero decodes the reply into `output`, which
/// has the member's reply size; any other value is the [`AskError`] tag.
///
/// # Safety
/// `operation` is a ready call taken once; `output` is writable for the reply.
#[no_mangle]
pub unsafe extern "C" fn hew_remote_call_take(
    operation: *mut HewRemoteCall,
    output: *mut c_void,
) -> i32 {
    // SAFETY: the caller exclusively drives this live operation, or supplies null.
    let Some(operation) = (unsafe { operation.as_mut() }) else {
        return AskError::StaleRef as i32;
    };
    if matches!(
        operation.route,
        RemoteCallRoute::Offer(..) | RemoteCallRoute::Import(..)
    ) {
        // SAFETY: the acquisition uses the same ready-once operation contract.
        return unsafe { super::service_api::take_acquisition(operation, output) };
    }
    let pending = match &mut operation.route {
        RemoteCallRoute::Lookup(lookup) => {
            if output.is_null() {
                return AskError::StaleRef as i32;
            }
            if operation.timed_out {
                return AskError::Timeout as i32;
            }
            let token = match lookup.take() {
                Ok(token) => token,
                Err(reason) => return reason as i32,
            };
            // SAFETY: generated code supplies one target word for the actor handle.
            unsafe { output.cast::<usize>().write(token.as_usize()) };
            return AskError::None as i32;
        }
        RemoteCallRoute::Wire(..) if operation.timed_out => return AskError::Timeout as i32,
        RemoteCallRoute::Wire(pending, _, _) => pending,
        RemoteCallRoute::Failed(error) => return *error as i32,
        RemoteCallRoute::Offer(..) | RemoteCallRoute::Import(..) => unreachable!(),
    };
    let Some(reply) = pending
        .outcome
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner)
        .take()
    else {
        return AskError::ConnectionDropped as i32;
    };
    if reply.status == ReplyStatus::Failed && reply.ask_error == AskError::HandlerTrapped {
        operation.failure =
            crate::failure_snapshot::FailureSnapshot::decode_wire(&reply.data).map(Arc::new);
    }
    // SAFETY: the ready operation and output retain the declared reply layout.
    unsafe { write_remote_reply(operation, &reply, output) }
}

unsafe fn write_remote_reply(
    operation: &HewRemoteCall,
    reply: &ReplyOutcome,
    output: *mut c_void,
) -> i32 {
    match remote_reply_value(
        operation.dispatch,
        operation.msg_type,
        operation.reply_size,
        reply,
    ) {
        Ok(value) => {
            if operation.reply_size > 0 {
                if output.is_null() {
                    // SAFETY: `value` was allocated by `remote_reply_value`.
                    unsafe { crate::mem::buf_free(value) };
                    return AskError::Refused as i32;
                }
                // SAFETY: the decoded value and output both hold reply_size
                // bytes; the value's owners move into output.
                unsafe {
                    ptr::copy_nonoverlapping(
                        value.cast::<u8>(),
                        output.cast::<u8>(),
                        operation.reply_size,
                    );
                    crate::mem::buf_free(value);
                }
            }
            AskError::None as i32
        }
        Err(error) => error as i32,
    }
}

/// Consume an imported request's ready outcome, retaining non-admission proof.
/// # Safety
/// The operation is a ready imported request taken once; output holds its reply.
pub(crate) unsafe fn take_imported_request(
    operation: *mut HewRemoteCall,
    output: *mut c_void,
) -> crate::request_state::RequestOutcome {
    use crate::request_state::{RequestKind, RequestOutcome};
    // SAFETY: the caller exclusively owns this ready operation.
    let operation = unsafe { &mut *operation };
    let (pending, kind) = match &operation.route {
        RemoteCallRoute::Failed(error) => return RequestOutcome::Refused(*error),
        RemoteCallRoute::Wire(pending, ..) if operation.timed_out => {
            return if pending.sent.load(Ordering::Acquire) {
                RequestOutcome::Completed(AskError::Timeout as i32)
            } else {
                RequestOutcome::Refused(AskError::Timeout)
            }
        }
        RemoteCallRoute::Wire(pending, _, kind) => (pending, *kind),
        _ => return RequestOutcome::Completed(AskError::DecodeFailure as i32),
    };
    let Some(reply) = pending
        .outcome
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner)
        .take()
    else {
        return RequestOutcome::Completed(AskError::ConnectionDropped as i32);
    };
    if reply.status == ReplyStatus::Failed && reply.ask_error == AskError::HandlerTrapped {
        operation.failure =
            crate::failure_snapshot::FailureSnapshot::decode_wire(&reply.data).map(Arc::new);
    }
    match reply.status {
        ReplyStatus::Refused => RequestOutcome::Refused(reply.ask_error),
        ReplyStatus::Failed => RequestOutcome::Completed(reply.ask_error as i32),
        ReplyStatus::Success => match kind {
            RequestKind::CallWait | RequestKind::CallReject => {
                // SAFETY: the original checked completion protocol owns this output.
                RequestOutcome::Completed(unsafe { write_remote_reply(operation, &reply, output) })
            }
            RequestKind::SendDeclared | RequestKind::SendReject => match reply.data.as_slice() {
                [0] => RequestOutcome::Submitted { discarded: false },
                [1] => RequestOutcome::Submitted { discarded: true },
                _ => RequestOutcome::Completed(AskError::DecodeFailure as i32),
            },
        },
    }
}

/// Borrow a selected remote call's decoded failure until the call is freed.
/// # Safety
/// `operation` remains live and is not concurrently mutated for this borrow.
#[no_mangle]
pub unsafe extern "C" fn hew_remote_call_failure(operation: *const HewRemoteCall) -> *const c_void {
    // SAFETY: the caller retains the selected operation.
    unsafe { operation.as_ref() }
        .and_then(|operation| operation.failure.as_ref())
        .map_or(ptr::null(), |failure| Arc::as_ptr(failure).cast())
}

/// Release a call, withdrawing its registration so a late reply is dropped.
///
/// # Safety
/// `operation` is null or a live call released once.
#[no_mangle]
pub unsafe extern "C" fn hew_remote_call_free(operation: *mut HewRemoteCall) {
    if !operation.is_null() {
        // SAFETY: the caller transfers its one operation owner.
        drop(unsafe { Box::from_raw(operation) });
    }
}
