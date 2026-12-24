//! Authenticated outbound claims and connection queries.

use std::ffi::c_int;
use std::sync::atomic::Ordering;
use std::sync::Arc;

use crate::blocking_pool::PoolUnavailable;
use crate::internal::types::AskError;
use crate::node_identity::{Location, NodeId};
use crate::peer_binding::{ClaimState, LiveClaim};
use crate::set_last_error;
use crate::transport::HEW_CONN_INVALID;
use crate::util::MutexExt;

use super::channel::{ChannelError, ChannelProtection};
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
    _guard: ReaderLifecycleGuard,
    pub(crate) publication_token: u64,
    publication_removed: Arc<std::sync::atomic::AtomicBool>,
    channel: Arc<ChannelProtection>,
    gossip_out: Arc<std::sync::atomic::AtomicU64>,
}

// SAFETY: the claim's lifecycle lease pins its transport connection until drop.
// Manager removal closes the socket before waiting for all such leases, and the
// channel serializes encryption and transport access across senders.
unsafe impl Send for SendClaim {}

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

    /// Whether the peer follows wait-cycle probes after requests.
    pub(crate) fn wait_probes(&self) -> bool {
        super::supports_wait_probes(self.peer_feature_flags)
    }

    pub(crate) fn publication_removed(&self) -> Arc<std::sync::atomic::AtomicBool> {
        Arc::clone(&self.publication_removed)
    }

    /// Transfer this lease to the existing pool. The caller never waits on the
    /// channel's send lock or on a peer accepting the frame.
    ///
    /// # Errors
    /// Refuses before the frame is prepared: [`AskError::LocalShutdown`] when
    /// the runtime's pool is missing or stopped, and
    /// [`AskError::WorkerAtCapacity`] when no pool thread runs and none can be
    /// started. Neither says anything about the destination.
    pub(crate) fn submit(
        self,
        prepare: impl FnOnce() -> Option<Vec<u8>> + Send + 'static,
        complete: impl FnOnce(Result<(), ChannelError>) + Send + 'static,
    ) -> Result<(), AskError> {
        self.submit_with_claim(prepare, move |_, result| complete(result))
    }

    /// Run the completion on the same worker with the original publication
    /// still pinned and the channel's send lock released.
    pub(crate) fn submit_with_claim(
        self,
        prepare: impl FnOnce() -> Option<Vec<u8>> + Send + 'static,
        complete: impl FnOnce(&Self, Result<(), ChannelError>) + Send + 'static,
    ) -> Result<(), AskError> {
        fn enqueue<F: FnOnce() + Send + 'static>(work: F) -> Result<(), AskError> {
            unsafe extern "C" fn run<F: FnOnce()>(context: *mut std::ffi::c_void) {
                // SAFETY: successful submission transfers this box to one callback.
                let work = unsafe { Box::from_raw(context.cast::<F>()) };
                work();
            }
            let Some(pool) = crate::blocking_pool::shared_blocking_pool_opt() else {
                return Err(AskError::LocalShutdown);
            };
            let job = Box::into_raw(Box::new(work));
            // SAFETY: the installed pool receives an owned closure. Its send
            // lease keeps the connection alive until this callback returns.
            unsafe { crate::blocking_pool::submit_on_worker(pool, run::<F>, job.cast()) }.map_err(
                |reason| {
                    // SAFETY: the pool only takes ownership on successful admission.
                    drop(unsafe { Box::from_raw(job) });
                    match reason {
                        PoolUnavailable::Stopped => AskError::LocalShutdown,
                        PoolUnavailable::NoWorker => AskError::WorkerAtCapacity,
                    }
                },
            )
        }
        enqueue(move || {
            let result = self.send_prepared_result(prepare);
            complete(&self, result);
        })
    }

    pub(crate) fn send(&self, frame: &[u8]) -> c_int {
        self.send_prepared(|| Some(frame))
    }

    /// Send a control frame from a local SWIM or registry-gossip encoder.
    pub(super) fn send_gossip<B: AsRef<[u8]>>(&self, prepare: impl FnOnce() -> Option<B>) -> c_int {
        if self.send_prepared_with_kind(prepare, true).is_ok() {
            0
        } else {
            -1
        }
    }

    pub(crate) fn send_prepared<B: AsRef<[u8]>>(
        &self,
        prepare: impl FnOnce() -> Option<B>,
    ) -> c_int {
        if self.send_prepared_result(prepare).is_ok() {
            0
        } else {
            -1
        }
    }

    pub(crate) fn send_prepared_result<B: AsRef<[u8]>>(
        &self,
        prepare: impl FnOnce() -> Option<B>,
    ) -> Result<(), ChannelError> {
        self.send_prepared_with_kind(prepare, false)
    }

    fn send_prepared_with_kind<B: AsRef<[u8]>>(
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
                _guard: connection.claimed_send_lifecycle.register(),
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
    bytes: &[u8],
) -> c_int {
    claim_send_admitted(
        manager,
        conn_id,
        Some(publication_token),
        ClaimState::holds_connection,
    )
    .map_or(-1, |claim| claim.send(bytes))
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

pub(super) unsafe fn send_preencoded_on_manager(
    mgr_ref: &HewConnMgr,
    conn_id: c_int,
    publication_token: u64,
    data: *const u8,
    len: usize,
) -> c_int {
    let Some(claim) = claim_send(mgr_ref, conn_id, Some(publication_token)) else {
        return -1;
    };
    if data.is_null() && len != 0 {
        return -1;
    }
    let frame = if len == 0 {
        &[]
    } else {
        // SAFETY: the caller lends `len` readable bytes for this send.
        unsafe { std::slice::from_raw_parts(data, len) }
    };
    claim.send(frame)
}

/// Send a pre-encoded frame only if `conn_id` still names the exact published
/// connection incarnation identified by `publication_token`.
///
/// # Safety
///
/// `mgr` must be valid and `data` readable for `len` bytes.
pub(crate) unsafe fn hew_connmgr_send_preencoded_claimed(
    mgr: *mut HewConnMgr,
    conn_id: c_int,
    publication_token: u64,
    data: *const u8,
    len: usize,
) -> c_int {
    if mgr.is_null() || conn_id == HEW_CONN_INVALID || (data.is_null() && len > 0) {
        return -1;
    }
    // SAFETY: caller guarantees `mgr` and `data` validity.
    unsafe { send_preencoded_on_manager(&*mgr, conn_id, publication_token, data, len) }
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
