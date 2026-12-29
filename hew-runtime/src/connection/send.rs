//! Authenticated outbound claims and connection queries.

use std::ffi::c_int;
use std::sync::atomic::Ordering;
use std::sync::Arc;

use crate::internal::types::AskError;
use crate::node_identity::{Location, NodeId};
use crate::peer_binding::{ClaimState, LiveClaim};
use crate::set_last_error;
use crate::util::MutexExt;

use super::channel::{ChannelError, ChannelProtection};
use super::outbox::{self, Bound, Queued};
use super::{HewConnMgr, ReaderLifecycleGuard, CONN_STATE_ACTIVE, CONN_STATE_CLOSED};

/// One manager-issued authority for an authenticated peer and transport slot.
/// The lease prevents removal or reuse of the slot until the send returns.
pub(crate) struct SendClaim {
    transport: super::ConnectionTransport,
    conn_id: c_int,
    identity: NodeId,
    route_slot: u16,
    session_incarnation: u32,
    pub(crate) peer_region: Arc<str>,
    peer_feature_flags: u32,
    lease: ReaderLifecycleGuard,
    pub(crate) publication_token: u64,
    publication_removed: Arc<std::sync::atomic::AtomicBool>,
    channel: Arc<ChannelProtection>,
    gossip_out: Arc<std::sync::atomic::AtomicU64>,
}

// SAFETY: the claim's lifecycle lease pins its transport connection until drop.
// Manager removal closes the socket before waiting for all such leases, and the
// channel serializes encryption and transport access across senders.
unsafe impl Send for SendClaim {}

impl Clone for SendClaim {
    fn clone(&self) -> Self {
        Self {
            transport: self.transport.clone(),
            conn_id: self.conn_id,
            identity: self.identity,
            route_slot: self.route_slot,
            session_incarnation: self.session_incarnation,
            peer_region: Arc::clone(&self.peer_region),
            peer_feature_flags: self.peer_feature_flags,
            lease: self.lease.lifecycle.register(),
            publication_token: self.publication_token,
            publication_removed: Arc::clone(&self.publication_removed),
            channel: Arc::clone(&self.channel),
            gossip_out: Arc::clone(&self.gossip_out),
        }
    }
}

impl SendClaim {
    pub(crate) fn connection_id(&self) -> c_int {
        self.conn_id
    }

    /// Finish a departure stream before node stop closes its connection.
    /// QUIC writes initially enter local buffers; stream completion waits for
    /// peer receipt and is cancelled by the node's bounded I/O shutdown.
    #[cfg_attr(
        not(feature = "quic"),
        expect(
            clippy::unused_self,
            reason = "non-QUIC transports finish sends synchronously"
        )
    )]
    pub(crate) fn finish_departure(&self) {
        #[cfg(feature = "quic")]
        // SAFETY: this claim pins its transport through departure completion.
        unsafe {
            let (child, slot) =
                crate::hew_node::listeners::carrier(self.transport.as_ptr(), self.conn_id);
            if let Some(driver) = crate::transport::mesh_driver() {
                (driver.finish)(&*child, slot);
            }
        }
    }

    pub(crate) fn peer_session(&self) -> crate::envelope::NodeSessionIdentity {
        crate::envelope::NodeSessionIdentity {
            node_id: self.identity,
            session_incarnation: self.session_incarnation,
        }
    }

    /// Whether both ends acknowledge service offers per peer session.
    pub(crate) fn service_sessions(&self) -> bool {
        super::supports_service_sessions(self.peer_feature_flags)
    }

    pub(crate) fn supports_lookup(&self) -> bool {
        super::supports_lookup(self.peer_feature_flags)
    }

    pub(crate) fn terminal_fault(&self) -> bool {
        super::supports_terminal_fault(self.peer_feature_flags)
    }

    /// Whether the peer reads the reason after a refused call's status.
    pub(crate) fn refusal_reasons(&self) -> bool {
        super::supports_refusal_reasons(self.peer_feature_flags)
    }

    /// Whether the peer follows wait-cycle probes after requests.
    pub(crate) fn wait_probes(&self) -> bool {
        super::supports_wait_probes(self.peer_feature_flags)
    }

    pub(crate) fn publication_removed(&self) -> Arc<std::sync::atomic::AtomicBool> {
        Arc::clone(&self.publication_removed)
    }

    pub(super) fn channel(&self) -> &Arc<ChannelProtection> {
        &self.channel
    }

    /// Queue a frame that nothing on this node holds back. `size` is about
    /// what it holds until it is written. The caller never waits for the peer.
    ///
    /// # Errors
    /// Refuses before the frame is prepared: [`AskError::ConnectionDropped`]
    /// when the peer left too much unread and lost its connection,
    /// [`AskError::LocalShutdown`] when the runtime's pool is missing or
    /// stopped, and [`AskError::WorkerAtCapacity`] when no pool thread runs and
    /// none can be started.
    pub(crate) fn submit(
        self,
        size: usize,
        prepare: impl FnOnce() -> Option<Vec<u8>> + Send + 'static,
        complete: impl FnOnce(Result<(), ChannelError>) + Send + 'static,
    ) -> Result<(), AskError> {
        outbox::queue(
            self,
            Bound::Peer,
            size,
            Box::new(prepare),
            Box::new(move |_, result| complete(result)),
        )
        .map(|_| ())
    }

    /// Queue an encoded frame whose loss needs no answer.
    pub(crate) fn queue(self, bytes: Vec<u8>) -> bool {
        self.submit(bytes.len(), move || Some(bytes), |_| {})
            .is_ok()
    }

    /// Queue a frame of admitted work, which is bounded where it was admitted.
    /// The completion runs on the writing thread with the publication pinned.
    ///
    /// # Errors
    /// As [`Self::submit`].
    pub(crate) fn submit_admitted(
        self,
        size: usize,
        prepare: impl FnOnce() -> Option<Vec<u8>> + Send + 'static,
        complete: impl FnOnce(&Self, Result<(), ChannelError>) + Send + 'static,
    ) -> Result<Queued, AskError> {
        outbox::queue(
            self,
            Bound::Sender,
            size,
            Box::new(prepare),
            Box::new(complete),
        )
    }

    /// Queue a frame whose loss needs no answer, counted as `bound` says.
    ///
    /// # Errors
    /// As [`Self::submit`].
    pub(super) fn submit_bounded(
        self,
        bound: Bound,
        size: usize,
        prepare: impl FnOnce() -> Option<Vec<u8>> + Send + 'static,
    ) -> Result<(), AskError> {
        outbox::queue(self, bound, size, Box::new(prepare), Box::new(|_, _| {})).map(|_| ())
    }

    /// Queue a failure-detector message ahead of every other frame.
    pub(super) fn queue_probe(self, bytes: Vec<u8>) -> bool {
        outbox::queue_probe(self, bytes)
    }

    /// Send a frame and wait until it is written.
    pub(super) fn send_and_wait(self, bytes: Vec<u8>) -> bool {
        outbox::send_and_wait(self, bytes)
    }

    /// Make the queue look full, or give that room back.
    #[cfg(test)]
    pub(crate) fn fill_queue_for_test(&self, full: bool) {
        if full {
            self.channel.outbox.occupy_for_test(outbox::QUEUE_LIMIT);
        } else {
            self.channel.outbox.vacate_for_test(outbox::QUEUE_LIMIT);
        }
    }

    /// Whether this connection holds as much unsent data as it may.
    pub(crate) fn queue_full(&self) -> bool {
        self.channel.outbox.full()
    }

    /// Whether call `request` must wait for room; `waker` runs once there is.
    pub(crate) fn wait_as(&self, request: u64, waker: &crate::wake::OwnedWaker) -> bool {
        self.channel.outbox.wait_as(request, waker)
    }

    pub(crate) fn stop_waiting(&self, request: u64) {
        self.channel.outbox.stop_waiting(request);
    }

    pub(super) fn wait_for_room(&self, limit: std::time::Duration) -> bool {
        self.channel.outbox.wait_for_room(limit)
    }

    /// Close the connection, which its reader then removes.
    pub(crate) fn interrupt(&self) {
        self.channel.interrupt();
    }

    /// Write one frame. Only the connection's queue calls this.
    pub(super) fn write<B: AsRef<[u8]>>(
        &self,
        prepare: impl FnOnce() -> Option<B>,
        known_gossip: bool,
    ) -> Result<(), ChannelError> {
        if self.publication_removed.load(Ordering::Acquire) {
            return Err(ChannelError::Faulted);
        }
        let mut gossip = false;
        // SAFETY: the manager owns the transport. The claim's lifecycle lease
        // prevents this exact connection slot from being removed or reused.
        let result = unsafe {
            self.channel
                .send_prepared(self.transport.as_ptr(), self.conn_id, || {
                    let frame = prepare()?;
                    if crate::observe::observe_hot_tier_enabled() {
                        gossip = known_gossip || matches!(crate::envelope::decode_wire_frame(frame.as_ref()),
                            Ok(crate::envelope::WireFrame::Control(control))
                            if matches!(control.ctrl_kind, crate::envelope::CTRL_SWIM | crate::envelope::CTRL_REGISTRY_GOSSIP));
                    }
                    Some(frame)
                })
        };
        if result.is_ok() && gossip {
            self.gossip_out.fetch_add(1, Ordering::Relaxed);
        }
        if let Err(error) = result {
            set_last_error(format!("connection send on conn {}: {error}", self.conn_id));
        }
        result
    }
}

pub(crate) fn claim_send(
    manager: &HewConnMgr,
    conn_id: c_int,
    expected_publication: Option<u64>,
) -> Option<SendClaim> {
    claim_send_admitted(manager, conn_id, expected_publication, |state| {
        state == ClaimState::Published
    })
}

/// As [`claim_send`], for a connection whose claim is in any state `admits`
/// accepts.
fn claim_send_admitted(
    manager: &HewConnMgr,
    conn_id: c_int,
    expected_publication: Option<u64>,
    admits: impl Fn(ClaimState) -> bool,
) -> Option<SendClaim> {
    let (claim, publication_token, credential) = manager.connections.access(|connections| {
        let connection = connections.iter().find(|connection| {
            connection.conn_id == conn_id
                && connection.state.load(Ordering::Acquire) == CONN_STATE_ACTIVE
                && connection.peer_node_id != 0
                && connection.peer_session_incarnation != 0
                && expected_publication.is_none_or(|token| token == connection.publication_token)
        })?;
        Some((
            SendClaim {
                transport: connection.transport.clone(),
                conn_id,
                identity: connection.peer_identity?,
                route_slot: connection.peer_node_id,
                session_incarnation: connection.peer_session_incarnation,
                peer_region: Arc::clone(&connection.peer_region),
                peer_feature_flags: connection.peer_feature_flags,
                lease: connection.claimed_send_lifecycle.register(),
                publication_token: connection.publication_token,
                publication_removed: Arc::clone(&connection.publication_removed),
                channel: Arc::clone(&connection.channel),
                gossip_out: Arc::clone(&manager.gossip_out),
            },
            connection.publication_token,
            connection.credential.clone(),
        ))
    })?;
    let published = manager
        .claims
        .0
        .lock_or_recover()
        .get(&claim.identity)
        .is_some_and(|owner| {
            (admits(owner.state)
                && owner.conn_id == conn_id
                && owner.publication_token == publication_token
                || owner.state == ClaimState::Reserved
                    && owner.superseding == Some((conn_id, publication_token)))
                && owner.route_slot == claim.route_slot
                && owner.session_incarnation == claim.session_incarnation
                && owner.credential == credential
        });
    (published && !claim.publication_removed.load(Ordering::Acquire) && claim.channel.valid())
        .then_some(claim)
}

pub(crate) fn claim_send_by_identity(
    manager: &HewConnMgr,
    peer: NodeId,
    publication: Option<u64>,
) -> Option<SendClaim> {
    let (connection, _) = manager.claims.0.lock_or_recover().get(&peer)?.carrier()?;
    let claim = claim_send(manager, connection, publication)?;
    (claim.identity == peer).then_some(claim)
}

pub(crate) fn claim_send_to_location(
    manager: &HewConnMgr,
    conn_id: c_int,
    target: Location,
) -> Option<SendClaim> {
    let claim = claim_send(manager, conn_id, None)?;
    (claim.identity == target.node() && claim.session_incarnation == target.incarnation())
        .then_some(claim)
}

pub(crate) fn claim_send_to_route(
    manager: &HewConnMgr,
    route_slot: u16,
    publication: Option<u64>,
) -> Option<SendClaim> {
    if route_slot == 0 {
        return None;
    }
    // A predecessor may remain active while its successor publishes. Select
    // the authoritative claim, then revalidate it after releasing this lock.
    let (conn_id, _) = manager
        .claims
        .0
        .lock_or_recover()
        .values()
        .filter(|owner| owner.route_slot == route_slot)
        .filter_map(LiveClaim::carrier)
        .find(|&(_, token)| publication.is_none_or(|publication| publication == token))?;
    let claim = claim_send(manager, conn_id, publication)?;
    (claim.route_slot == route_slot).then_some(claim)
}

/// Send `bytes` on `conn_id` while its claim holds the connection, refuting
/// or published: a buried peer's refused requests are answered on it.
pub(super) fn send_on_held_connection(
    manager: &HewConnMgr,
    conn_id: c_int,
    publication_token: u64,
    bytes: Vec<u8>,
) -> c_int {
    claim_send_admitted(
        manager,
        conn_id,
        Some(publication_token),
        ClaimState::holds_connection,
    )
    .map_or(-1, |claim| if claim.queue(bytes) { 0 } else { -1 })
}

/// A send claim for SWIM to `route_slot`. SWIM also reaches a buried peer
/// over its refuting connection, so the peer can learn of its burial.
pub(super) fn claim_swim_send_to_route(manager: &HewConnMgr, route_slot: u16) -> Option<SendClaim> {
    if route_slot == 0 {
        return None;
    }
    let conn_id = manager
        .claims
        .0
        .lock_or_recover()
        .values()
        .filter(|owner| owner.route_slot == route_slot)
        .find_map(|owner| {
            if owner.state.holds_connection() {
                return Some(owner.conn_id);
            }
            // A redial that is still authenticating leaves the old connection
            // in use, and may yet fail.
            owner.carrier().map(|(conn_id, _)| conn_id)
        })?;
    let claim = claim_send_admitted(manager, conn_id, None, ClaimState::holds_connection)?;
    (claim.route_slot == route_slot && super::supports_gossip(claim.peer_feature_flags))
        .then_some(claim)
}

/// Queue an encoded frame only if `conn_id` still names the exact published
/// connection incarnation identified by `publication_token`.
pub(super) fn queue_on_publication(
    manager: &HewConnMgr,
    conn_id: c_int,
    publication_token: u64,
    frame: Vec<u8>,
) -> bool {
    claim_send(manager, conn_id, Some(publication_token)).is_some_and(|claim| claim.queue(frame))
}

/// The live connection to the peer at route slot `node_id`, if any.
pub(crate) fn active_connection_to(mgr: &HewConnMgr, node_id: u16) -> Option<c_int> {
    mgr.connections.access(|conns| {
        conns
            .iter()
            .find(|c| {
                c.state.load(Ordering::Acquire) == CONN_STATE_ACTIVE && c.peer_node_id == node_id
            })
            .map(|c| c.conn_id)
    })
}

/// Inspect the first active physical connection to `node_id` in a test.
/// Returns -1 if no active transport exists; this does not select a route owner.
///
/// # Safety
///
/// `mgr` must be a valid pointer for the duration of the call.
#[cfg(test)]
pub(crate) unsafe fn first_active_connection_for_test(
    mgr: *const HewConnMgr,
    node_id: u16,
) -> c_int {
    if mgr.is_null() {
        return -1;
    }
    // SAFETY: caller guarantees `mgr` is valid.
    let mgr_ref = unsafe { &*mgr };
    mgr_ref.connections.access(|conns| {
        for c in conns.iter() {
            if c.state.load(Ordering::Acquire) == CONN_STATE_ACTIVE && c.peer_node_id == node_id {
                return c.conn_id;
            }
        }
        -1
    })
}

/// Return the number of active connections.
///
/// # Safety
///
/// `mgr` must be a valid pointer returned by [`hew_connmgr_new`](super::manager::hew_connmgr_new).
pub unsafe extern "C" fn hew_connmgr_count(mgr: *mut HewConnMgr) -> c_int {
    if mgr.is_null() {
        set_last_error("hew_connmgr_count: manager is null");
        return -1;
    }
    // SAFETY: caller guarantees `mgr` is valid.
    let mgr = unsafe { &*mgr };
    let count = mgr.connections.access(|conns| conns.len());
    #[expect(
        clippy::cast_possible_truncation,
        clippy::cast_possible_wrap,
        reason = "connection count will not exceed c_int range in practice"
    )]
    {
        count as c_int
    }
}

/// Get the last activity timestamp (ms) for a connection.
///
/// Returns 0 if the connection is not found.
///
/// # Safety
///
/// `mgr` must be a valid pointer returned by [`hew_connmgr_new`](super::manager::hew_connmgr_new).
pub unsafe extern "C" fn hew_connmgr_last_activity(mgr: *mut HewConnMgr, conn_id: c_int) -> u64 {
    cabi_guard!(mgr.is_null(), 0);
    // SAFETY: caller guarantees `mgr` is valid.
    let mgr = unsafe { &*mgr };
    mgr.connections.access(|conns| {
        conns
            .iter()
            .find(|c| c.conn_id == conn_id)
            .map_or(0, |c| c.last_activity_ms.load(Ordering::Acquire))
    })
}

/// Get the state of a connection.
///
/// Returns [`CONN_STATE_CLOSED`] if the connection is not found.
///
/// # Safety
///
/// `mgr` must be a valid pointer returned by [`hew_connmgr_new`](super::manager::hew_connmgr_new).
pub unsafe extern "C" fn hew_connmgr_conn_state(mgr: *mut HewConnMgr, conn_id: c_int) -> c_int {
    cabi_guard!(mgr.is_null(), CONN_STATE_CLOSED);
    // SAFETY: caller guarantees `mgr` is valid.
    let mgr = unsafe { &*mgr };
    mgr.connections.access(|conns| {
        conns
            .iter()
            .find(|c| c.conn_id == conn_id)
            .map_or(CONN_STATE_CLOSED, |c| c.state.load(Ordering::Acquire))
    })
}

/// Managers whose view of a peer lacks the service-session capability, as
/// `(manager, peer)`. Readers hold their peer's handshake flags by value, so a
/// test reaches them here rather than through the connection record.
#[cfg(test)]
static WITHOUT_SERVICE_SESSIONS: std::sync::Mutex<Vec<(usize, NodeId)>> =
    std::sync::Mutex::new(Vec::new());

#[cfg(test)]
pub(crate) struct ServiceSessionsOverride((usize, NodeId));

#[cfg(test)]
impl Drop for ServiceSessionsOverride {
    fn drop(&mut self) {
        WITHOUT_SERVICE_SESSIONS
            .lock_or_recover()
            .retain(|key| *key != self.0);
    }
}

/// Present `peer` to `manager` as a node built without the service-session
/// capability, for both the frames it sends and the frames its readers receive.
/// Keep the returned override until the manager stops. Removing the override
/// never touches the manager, so teardown may already have freed it.
#[cfg(test)]
pub(crate) fn clear_service_sessions_for_test(
    manager: &HewConnMgr,
    peer: NodeId,
) -> ServiceSessionsOverride {
    manager.connections.access(|connections| {
        for connection in connections.iter_mut() {
            if connection.peer_identity == Some(peer) {
                connection.peer_feature_flags &= !super::HEW_FEATURE_SUPPORTS_SERVICE_SESSIONS;
            }
        }
    });
    let key = (std::ptr::from_ref(manager) as usize, peer);
    WITHOUT_SERVICE_SESSIONS.lock_or_recover().push(key);
    ServiceSessionsOverride(key)
}

/// Whether a test presented `peer` to `manager` without service sessions.
#[cfg(test)]
pub(crate) fn lacks_service_sessions_for_test(manager: &HewConnMgr, peer: NodeId) -> bool {
    WITHOUT_SERVICE_SESSIONS
        .lock_or_recover()
        .contains(&(std::ptr::from_ref(manager) as usize, peer))
}
