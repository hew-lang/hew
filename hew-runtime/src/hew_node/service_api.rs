//! Source service handles and acquisition through owned remote operations.

use super::remote_call::{HewRemoteCall, RemoteCallRoute};
use super::service::{ExportLease, ServiceExports};
use super::{
    reply_table, with_current_node_read, AskError, ConnectionKey, HewNode, PendingReplyKind,
    ReplyStatus, NODE_STATE_RUNNING,
};
use crate::connection::{self, HewConnMgr, SendClaim};
use crate::envelope::{NodeSessionIdentity, ServiceOfferPayload};
use crate::node_identity::{HewNodeId, NodeId};
use crate::request_deadline::RequestDeadline;
use crate::util::MutexExt;
use std::ffi::{c_char, c_void, CStr};
use std::ptr;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Weak};

struct PeerSession {
    owner: Weak<ServiceExports>,
    local: NodeSessionIdentity,
    peer: NodeSessionIdentity,
}

pub(crate) struct ImportedService {
    owner: Weak<ServiceExports>,
    offer: ServiceOfferPayload,
    /// `stop` or `terminate` on the imported value: this node gave up the
    /// grant. The issuer still owns the actor's lifetime.
    released: AtomicBool,
}

impl ImportedService {
    pub(super) fn from_offer(owner: Weak<ServiceExports>, offer: ServiceOfferPayload) -> Arc<Self> {
        Arc::new(Self {
            owner,
            offer,
            released: AtomicBool::new(false),
        })
    }

    /// Give up this node's use of the grant. Later calls, submissions and
    /// observations through any copy of the value report a dead actor, and
    /// `stopped` returns at once; the remote actor keeps running.
    pub(crate) fn release(&self) {
        self.released.store(true, Ordering::Release);
    }

    pub(crate) fn is_released(&self) -> bool {
        self.released.load(Ordering::Acquire)
    }

    pub(crate) fn identity(&self) -> crate::node_identity::Location {
        self.offer.target
    }
}

/// Preserve the ordinary local handle's semantic identity in the node session.
pub(crate) fn local_actor_identity(
    token: crate::lifetime::local_handles::HewLocalPidId,
) -> Option<crate::node_identity::Location> {
    with_manager(|manager| {
        if let Some(root) = crate::lifetime::local_handles::current_actor_role_root(token) {
            if !crate::supervisor::actor_role_authority_live(root) {
                return Err(AskError::StaleRef);
            }
            let session = local_session(manager).ok_or(AskError::StaleRef)?;
            return crate::node_identity::Location::role(
                session.node_id,
                token.as_usize() as u64,
                session.session_incarnation,
            )
            .map_err(|_| AskError::StaleRef);
        }
        let actor = crate::lifetime::local_handles::resolve_current_observation_actor(token)
            .ok_or(AskError::StaleRef)?;
        connection::local_location_for_actor(manager, actor.actor_id()).ok_or(AskError::StaleRef)
    })
    .ok()
}

fn local_session(manager: &HewConnMgr) -> Option<NodeSessionIdentity> {
    Some(NodeSessionIdentity {
        node_id: manager.auth.node_identity()?,
        session_incarnation: manager.auth.session_incarnation()?,
    })
}

fn with_manager<T>(run: impl FnOnce(&HewConnMgr) -> Result<T, AskError>) -> Result<T, AskError> {
    with_current_node_read(|guard| {
        // SAFETY: the current-node read guard pins the node and its manager.
        let node =
            unsafe { (*guard as *const HewNode).as_ref() }.ok_or(AskError::NodeNotRunning)?;
        if node.state.load(Ordering::Acquire) != NODE_STATE_RUNNING || node.conn_mgr.is_null() {
            return Err(AskError::NodeNotRunning);
        }
        // SAFETY: a running node owns this manager for the guard's duration.
        run(unsafe { &*node.conn_mgr })
    })
}

fn peer_claim(manager: &HewConnMgr, session: &PeerSession) -> Result<SendClaim, AskError> {
    if local_session(manager) != Some(session.local)
        || !session
            .owner
            .ptr_eq(&Arc::downgrade(&manager.service_exports))
    {
        return Err(AskError::StaleRef);
    }
    let claim = connection::claim_send_by_identity(manager, session.peer.node_id, None)
        .ok_or(AskError::Partition)?;
    if claim.peer_session() != session.peer {
        return Err(AskError::StaleRef);
    }
    Ok(claim)
}

/// Acquire the currently authenticated node session, without connecting.
///
/// # Safety
/// `node` is readable and `output` is writable for one handle.
#[no_mangle]
pub unsafe extern "C" fn hew_node_peer_new(
    node: *const HewNodeId,
    output: *mut *mut c_void,
) -> i32 {
    if output.is_null() {
        crate::set_last_error("Node.peer: output handle slot is null");
        return hew_cabi::node::NodeFailure::Refused as i32;
    }
    // SAFETY: the source passes a live identity for this synchronous borrow.
    let Some(node) = (unsafe { node.as_ref() }) else {
        crate::set_last_error("Node.peer: node identity pointer is null");
        return hew_cabi::node::NodeFailure::Refused as i32;
    };
    let identity = NodeId::from(*node);
    let result = with_manager(|manager| {
        let claim = connection::claim_send_by_identity(manager, identity, None)
            .ok_or(AskError::Partition)?;
        Ok(PeerSession {
            owner: Arc::downgrade(&manager.service_exports),
            local: local_session(manager).ok_or(AskError::Unauthorized)?,
            peer: claim.peer_session(),
        })
    });
    match result {
        Ok(peer) => {
            // SAFETY: the caller supplies its fresh handle slot.
            unsafe { output.write(Box::into_raw(Box::new(peer)).cast()) };
            0
        }
        Err(AskError::NodeNotRunning) => {
            crate::set_last_error("Node.peer: no active node");
            hew_cabi::node::NodeFailure::NotRunning as i32
        }
        Err(AskError::Partition) => {
            crate::set_last_error(format!(
                "Node.peer: peer {identity} has no active authenticated session"
            ));
            hew_cabi::node::NodeFailure::Unreachable as i32
        }
        Err(_) => {
            crate::set_last_error(format!(
                "Node.peer: local node cannot authenticate session for peer {identity}"
            ));
            hew_cabi::node::NodeFailure::Refused as i32
        }
    }
}

/// Release the local authenticated peer handle.
///
/// # Safety
/// `handle` is null or one live peer handle transferred once.
#[no_mangle]
pub unsafe extern "C" fn hew_peer_session_close(handle: *mut c_void) {
    if !handle.is_null() {
        // SAFETY: the resource's consuming close transfers this allocation.
        drop(unsafe { Box::from_raw(handle.cast::<PeerSession>()) });
    }
}

/// Revoke future admission for an exported actor interface.
///
/// # Safety
/// `handle` is null or one live export handle transferred once.
#[no_mangle]
pub unsafe extern "C" fn hew_service_export_close(handle: *mut c_void) {
    if !handle.is_null() {
        // SAFETY: the resource's consuming close transfers this lease.
        drop(unsafe { Box::from_raw(handle.cast::<ExportLease>()) });
    }
}

unsafe fn handler_interface(
    handlers: *const *const c_char,
    count: usize,
) -> Result<Vec<String>, AskError> {
    if count == 0 || count > crate::envelope::MAX_SERVICE_HANDLERS || handlers.is_null() {
        return Err(AskError::Unauthorized);
    }
    // SAFETY: generated code supplies this bounded array of declaration IDs.
    unsafe { std::slice::from_raw_parts(handlers, count) }
        .iter()
        .map(|handler| {
            if handler.is_null() {
                return Err(AskError::Unauthorized);
            }
            // SAFETY: each generated declaration ID is a live C string.
            unsafe { CStr::from_ptr(*handler) }
                .to_str()
                .map(str::to_owned)
                .map_err(|_| AskError::Unauthorized)
        })
        .collect()
}

/// Begin an acknowledged offer or a cancellable wait for an offer.
///
/// # Safety
/// `peer` is borrowed, `actor` is a local actor token for exports, `handlers`
/// contains `count` live declaration-ID C strings and `waker` is live.
#[no_mangle]
pub unsafe extern "C" fn hew_service_acquire_new(
    peer: *const c_void,
    actor: crate::lifetime::local_handles::HewLocalPidId,
    handlers: *const *const c_char,
    count: usize,
    export: bool,
    deadline_ns: i64,
    waker: *const crate::wake::HewWaker,
) -> *mut HewRemoteCall {
    let deadline = RequestDeadline::from_raw(deadline_ns);
    if waker.is_null() {
        return Box::into_raw(Box::new(HewRemoteCall {
            route: RemoteCallRoute::Failed(AskError::Unauthorized),
            timer: ptr::null_mut(),
            timed_out: false,
            deadline,
            dispatch: ptr::null(),
            msg_type: 0,
            reply_size: std::mem::size_of::<*mut c_void>(),
            failure: None,
        }));
    }
    // SAFETY: all three borrows are generated from live source/descriptor values.
    let setup = unsafe { peer.cast::<PeerSession>().as_ref() }
        .ok_or(AskError::StaleRef)
        .and_then(|peer| {
            // SAFETY: forwards the generated declaration array contract.
            let handlers = unsafe { handler_interface(handlers, count) }?;
            with_manager(|manager| {
                if deadline.expired() {
                    return Err(AskError::Timeout);
                }
                let claim = peer_claim(manager, peer)?;
                let connection = ConnectionKey::new(manager, claim.connection_id());
                let kind = match (export, claim.service_sessions()) {
                    (true, true) => PendingReplyKind::SessionOffer,
                    (true, false) => PendingReplyKind::Offer(claim.publication_token),
                    (false, _) => PendingReplyKind::Import,
                };
                // SAFETY: the operation retains the generated readiness target.
                let owned = unsafe { crate::wake::OwnedWaker::retain(&*waker) };
                let (request_id, pending) =
                    reply_table().register_with_waker(connection, Some(owned), kind);
                let result = if export {
                    start_export(manager, peer, actor, handlers, request_id, claim)
                        .map(|lease| RemoteCallRoute::Offer(Arc::clone(&pending), Some(lease)))
                } else {
                    manager
                        .service_exports
                        .receive(peer.peer, handlers, &pending)
                        .map(|()| {
                            RemoteCallRoute::Import(
                                Arc::clone(&pending),
                                Arc::downgrade(&manager.service_exports),
                            )
                        })
                };
                if result.is_err() {
                    reply_table().remove(request_id);
                }
                result
            })
        });
    let route = setup.unwrap_or_else(RemoteCallRoute::Failed);
    Box::into_raw(Box::new(HewRemoteCall {
        route,
        // SAFETY: the timer retains a separate reference to the live descriptor.
        timer: if deadline_ns < 0 {
            ptr::null_mut()
        } else {
            // SAFETY: the timer retains the live descriptor separately.
            unsafe { crate::coro_sleep::hew_coro_sleep_until_new(deadline_ns, waker) }
        },
        timed_out: false,
        deadline,
        dispatch: ptr::null(),
        msg_type: 0,
        reply_size: std::mem::size_of::<*mut c_void>(),
        failure: None,
    }))
}

fn start_export(
    manager: &HewConnMgr,
    peer: &PeerSession,
    actor: crate::lifetime::local_handles::HewLocalPidId,
    handlers: Vec<String>,
    request_id: u64,
    claim: SendClaim,
) -> Result<ExportLease, AskError> {
    let session = local_session(manager).ok_or(AskError::StaleRef)?;
    // An imported value is authority from another node's grant, not an actor
    // this node owns, so it cannot be offered onward.
    if crate::lifetime::local_handles::current_imported_actor(actor).is_some() {
        return Err(AskError::Unauthorized);
    }
    let location = if crate::lifetime::local_handles::current_actor_role_root(actor).is_some() {
        crate::node_identity::Location::role(
            session.node_id,
            actor.as_usize() as u64,
            session.session_incarnation,
        )
        .map_err(|_| AskError::StaleRef)?
    } else {
        let actor = crate::lifetime::local_handles::resolve_current_actor(actor)
            .ok_or(AskError::StaleRef)?;
        connection::local_location_for_actor(manager, actor.actor_id()).ok_or(AskError::StaleRef)?
    };
    let (lease, offer) = manager
        .service_exports
        .export(peer.peer, request_id, location, handlers)?;
    if claim.service_sessions() {
        // The recorded grant is offered on the session's current publication
        // and again on each successor until the recipient acknowledges it.
        manager.service_exports.deliver(offer.grant_id, Some(claim));
        return Ok(lease);
    }
    let payload = crate::envelope::encode_service_offer_payload(&offer)
        .map_err(|_| AskError::EncodeFailed)?;
    let bytes = crate::envelope::encode_control_frame(&crate::envelope::ControlFrame {
        version: crate::envelope::WIRE_VERSION,
        ctrl_kind: crate::envelope::CTRL_SERVICE_OFFER,
        payload,
    })
    .map_err(|_| AskError::EncodeFailed)?;
    let table = Arc::clone(&crate::runtime::rt_current().node.tables().reply_table);
    let completion_table = Arc::clone(&table);
    claim.submit(
        move || {
            table
                .pending
                .lock_or_recover()
                .contains_key(&request_id)
                .then_some(bytes)
        },
        move |result| {
            if let Err(error) = result {
                let reason = match error {
                    connection::ChannelError::FrameTooLarge { .. } => AskError::MessageTooLarge,
                    _ => AskError::ConnectionDropped,
                };
                completion_table.fail(request_id, reason);
            }
        },
    )?;
    Ok(lease)
}

pub(super) unsafe fn take_acquisition(operation: &mut HewRemoteCall, output: *mut c_void) -> i32 {
    if operation.timed_out {
        return AskError::Timeout as i32;
    }
    if output.is_null() {
        return AskError::Refused as i32;
    }
    let (RemoteCallRoute::Offer(pending, _) | RemoteCallRoute::Import(pending, _)) =
        &operation.route
    else {
        unreachable!()
    };
    let Some(reply) = pending.outcome.lock_or_recover().take() else {
        return AskError::ConnectionDropped as i32;
    };
    if reply.status != ReplyStatus::Success {
        return reply.ask_error as i32;
    }
    let value = match &mut operation.route {
        RemoteCallRoute::Offer(_, lease) => {
            let Some(lease) = lease.take() else {
                return AskError::StaleRef as i32;
            };
            Box::into_raw(Box::new(lease)) as usize
        }
        RemoteCallRoute::Import(_, owner) => {
            let Ok(offer) = crate::envelope::decode_service_offer_payload(&reply.data) else {
                return AskError::DecodeFailure as i32;
            };
            let descriptor = ImportedService::from_offer(owner.clone(), offer);
            match crate::lifetime::local_handles::register_current_imported_actor(descriptor) {
                Ok(token) => token.as_usize(),
                Err(_) => return AskError::LocalShutdown as i32,
            }
        }
        _ => unreachable!(),
    };
    // SAFETY: exports and actor values each have one target-word carrier.
    unsafe { output.cast::<usize>().write(value) };
    AskError::None as i32
}

/// Validate the imported value against its original node owner, recipient,
/// peer session before selecting the current authenticated publication for a new operation.
pub(crate) fn with_imported_actor<R>(
    service: &ImportedService,
    run: impl FnOnce(&HewConnMgr, SendClaim, &ServiceOfferPayload) -> Result<R, AskError>,
) -> Result<R, AskError> {
    with_manager(|manager| {
        if service.is_released()
            || !service
                .owner
                .ptr_eq(&Arc::downgrade(&manager.service_exports))
            || local_session(manager) != Some(service.offer.recipient)
        {
            return Err(AskError::StaleRef);
        }
        let claim = connection::claim_send_by_identity(manager, service.offer.target.node(), None)
            .ok_or(AskError::ConnectionDropped)?;
        if claim.peer_session().session_incarnation != service.offer.target.incarnation() {
            return Err(AskError::StaleRef);
        }
        run(manager, claim, &service.offer)
    })
}

fn imported_actor_target(
    service: &ImportedService,
    dispatch: *const c_void,
    message: i32,
) -> Result<(crate::node_identity::Location, u64), AskError> {
    with_manager(|manager| {
        if service.is_released()
            || !service
                .owner
                .ptr_eq(&Arc::downgrade(&manager.service_exports))
            || local_session(manager) != Some(service.offer.recipient)
        {
            return Err(AskError::StaleRef);
        }
        let handler =
            crate::xnode_serial::lookup_request(dispatch, message).ok_or(AskError::Unauthorized)?;
        if service
            .offer
            .handlers
            .binary_search_by(|candidate| candidate.as_str().cmp(handler.identity.as_ref()))
            .is_err()
        {
            return Err(AskError::Unauthorized);
        }
        Ok((service.offer.target, service.offer.grant_id))
    })
}

/// Borrow a prepared actor request during authenticated encoding. Its actor
/// call remains the owner until the request is taken or cleanup completes.
/// # Safety
/// The exact request wrapper and waker remain live throughout this call.
#[expect(
    clippy::too_many_arguments,
    reason = "one exact imported actor request"
)]
pub(crate) unsafe fn start_imported_actor_call(
    service: &ImportedService,
    dispatch: *const c_void,
    message: i32,
    envelope: *mut crate::mailbox::HewMsgEnvelope,
    reply_size: usize,
    deadline_ns: i64,
    waker: *const crate::wake::HewWaker,
    mode: crate::request_state::RequestAdmission,
) -> *mut HewRemoteCall {
    // Only the destination can acknowledge admission. An interceptor must
    // retain the unaccepted request before any bytes can reach the wire.
    let target = imported_actor_target(service, dispatch, message).and_then(|target| {
        if mode.immediate {
            Err(AskError::Backpressure)
        } else {
            Ok(target)
        }
    });
    // SAFETY: encoding is synchronous and the source retains its wrapper.
    unsafe {
        let (request, request_size, delivery) = envelope.as_ref().map_or_else(
            || {
                (
                    std::ptr::null_mut(),
                    0,
                    crate::call_metadata::DeliveryContext::default(),
                )
            },
            |env| (env.payload, env.payload_size, env.delivery.clone()),
        );
        super::remote_call::start_granted_call(
            target,
            dispatch,
            message,
            request,
            request_size,
            reply_size,
            deadline_ns,
            waker,
            mode.kind,
            delivery,
        )
    }
}
