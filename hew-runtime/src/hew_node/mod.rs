//! Unified distributed node runtime.
//!
//! Integrates transport, connection manager, SWIM membership, and
//! name/actor registry wiring.

use crate::lifetime::{PoisonSafe, PoisonSafeRw};
use crate::util::{CondvarExt, MutexExt};
use std::collections::HashMap;
use std::ffi::{c_char, c_int, c_void, CStr, CString};
use std::ptr;
use std::sync::atomic::{AtomicBool, AtomicU16, AtomicU64, AtomicU8, Ordering};
use std::sync::{Arc, Condvar, Mutex};

use crate::set_last_error;
use std::thread::{self, JoinHandle};

use crate::cluster::{self, ClusterConfig, HewCluster};
use crate::connection::{self, HewConnMgr};
use crate::node_identity::{HewLocation, Location, NodeId};
use crate::peer_binding::{PeerAuthSnapshot, TransportSelection as PeerTransport};
use crate::routing::{self, HewRoutingTable};
use crate::transport::{HewTransport, HewTransportOps};

pub(crate) mod admission;
mod api;
mod dist_probes;
mod inbound;
#[cfg(test)]
pub(crate) use inbound::{CONNMGR_FREE_JOIN_HOOK, REPLY_RECEIVED_HOOK};
mod inbound_call;
pub(crate) mod listeners;
pub(crate) mod lookup;
pub(crate) mod monitor_link;
pub(crate) mod names;
pub(crate) mod observation;
mod remote_call;
pub(crate) mod service;
pub(crate) mod service_api;
#[cfg(test)]
mod tests;

pub use self::api::*;
pub use self::dist_probes::*;
#[cfg(test)]
use self::inbound::NODE_STOP_BEFORE_CONNMGR_FREE_HOOK;
use self::inbound::{
    accept_loop, drain_inbound_requests, node_inbound_router, stop_node_accept_thread,
};
pub(crate) use self::inbound_call::InboundAsks;
pub use self::monitor_link::*;
pub(crate) use self::remote_call::escape as remote_call_escape;
pub use self::remote_call::*;

const NODE_STATE_STARTING: u8 = 0;
/// Node is started and serving traffic. `pub(crate)` so the SWIM driver only
/// drives a fully-running node.
pub(crate) const NODE_STATE_RUNNING: u8 = 1;
const NODE_STATE_STOPPING: u8 = 2;
const NODE_STATE_STOPPED: u8 = 3;

/// Lifecycle setup status when the selected peer or exact target is stale.
pub const HEW_ERR_STALE_REF: c_int = -16;
const _: () = assert!(
    std::mem::size_of::<usize>() >= std::mem::size_of::<u64>(),
    "Hew requires 64-bit target for actor ID encoding"
);

/// Read an positive node configuration value from the environment.
///
/// Returns `None` if the variable is unset or does not parse as a non-zero
/// `u32`, so a malformed value falls back to the compiled default rather than
/// silently disabling failure detection.
fn node_env_u32(key: &str) -> Option<u32> {
    let raw = crate::env::ENV_LOCK.read_access(|()| std::env::var(key).ok())?;
    raw.parse::<u32>().ok().filter(|v| *v > 0)
}

/// Build the cluster config for the transitional `local_route_slot`, applying
/// any SWIM-timing
/// overrides from the environment.
///
/// `HEW_SWIM_PROTOCOL_PERIOD_MS`, `HEW_SWIM_PING_TIMEOUT_MS`, and
/// `HEW_SWIM_SUSPECT_TIMEOUT_MS` tune the failure detector's cadence and
/// thresholds — an operator knob for deployments with non-default network
/// characteristics, and the mechanism tests use to drive detection on a short
/// horizon. Each falls back to the [`ClusterConfig`] default when unset.
fn cluster_config_from_env(local_route_slot: u16) -> ClusterConfig {
    let mut cfg = ClusterConfig {
        local_node_id: local_route_slot,
        ..ClusterConfig::default()
    };
    if let Some(v) = node_env_u32("HEW_SWIM_PROTOCOL_PERIOD_MS") {
        cfg.protocol_period_ms = v;
    }
    if let Some(v) = node_env_u32("HEW_SWIM_PING_TIMEOUT_MS") {
        cfg.ping_timeout_ms = v;
    }
    if let Some(v) = node_env_u32("HEW_SWIM_SUSPECT_TIMEOUT_MS") {
        cfg.suspect_timeout_ms = v;
    }
    cfg
}

#[derive(Clone, Copy)]
struct KnownNodePtr(*mut HewNode);

// SAFETY: Node pointers are owned by the runtime and removed from the node
// slot's known-node list before the node allocation is freed.
unsafe impl Send for KnownNodePtr {}

/// Local actors use the route sentinel and publication lock even without
/// networking. Only a distributed operation allocates the peer tables.
pub(crate) struct NodeSlot {
    current: PoisonSafeRw<usize>,
    local_route_slot: AtomicU16,
    // Keep teardown of peer state with its allocator. The local runtime
    // needs only the route sentinel and must not root reply routing code.
    tables: std::sync::OnceLock<Box<dyn std::borrow::Borrow<NodeTables> + Send + Sync>>,
}

struct NodeTables {
    /// Node allocations this runtime knows about, so actor teardown can
    /// unregister distributed names before the owning node is freed.
    known_nodes: PoisonSafe<Vec<KnownNodePtr>>,
    /// Reply routing table correlating this runtime's outbound remote asks with
    /// their replies.
    reply_table: Arc<ReplyRoutingTable>,
    /// Quarantine set: peers the failure detector has declared DEAD, keyed
    /// `node_id -> the incarnation the peer was quarantined at`. A send/ask
    /// to a peer present here fails closed until the peer rejoins at a strictly higher incarnation, which evicts the entry. Per
    /// runtime, isolated like `reply_table`; written from the SWIM-DEAD verdict and
    /// the readmission dispatch, read on the send/ask path.
    quarantine: PoisonSafe<HashMap<u16, QuarantineEntry>>,
}

impl NodeSlot {
    pub(crate) fn new() -> Self {
        Self {
            current: PoisonSafeRw::new(0),
            local_route_slot: AtomicU16::new(0),
            tables: std::sync::OnceLock::new(),
        }
    }

    fn tables(&self) -> &NodeTables {
        self.tables
            .get_or_init(|| {
                Box::new(NodeTables {
                    known_nodes: PoisonSafe::new(Vec::new()),
                    reply_table: Arc::new(ReplyRoutingTable::new()),
                    quarantine: PoisonSafe::new(HashMap::new()),
                })
            })
            .as_ref()
            .borrow()
    }

    fn existing_tables(&self) -> Option<&NodeTables> {
        Some(self.tables.get()?.as_ref().borrow())
    }

    /// Move `other`'s node state (active node, local node id, known-node list,
    /// pending replies, and the request-id counter) into `self`, leaving `other`
    /// empty.
    ///
    /// Test-only. Before de-globalization the active-node pointer, the
    /// known-node list, local node id, and the reply table were process statics
    /// that *survived* a test scheduler swap (`init_real_scheduler_for_test`).
    /// Now that they live in `RuntimeInner`, the swap would otherwise discard a
    /// node already started on the placeholder runtime; this transfer preserves
    /// the prior survival semantics so node-startup ordering in tests is
    /// unchanged. Production never swaps the installed runtime, so this has no
    /// production counterpart.
    #[cfg(test)]
    pub(crate) fn test_transfer_from(&self, other: &NodeSlot) {
        let current = other.current.access(|guard| std::mem::replace(guard, 0));
        self.current.access(|guard| *guard = current);

        if other.tables.get().is_none() {
            self.set_local_route_slot(other.local_route_slot.swap(0, Ordering::AcqRel));
            return;
        }
        let known = other.tables().known_nodes.access(std::mem::take);
        self.tables().known_nodes.access(|dst| *dst = known);

        let quarantine = other.tables().quarantine.access(std::mem::take);
        self.tables().quarantine.access(|dst| *dst = quarantine);

        let pending = {
            let mut map = other
                .tables()
                .reply_table
                .pending
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            std::mem::take(&mut *map)
        };
        let next_id = other
            .tables()
            .reply_table
            .next_id
            .load(std::sync::atomic::Ordering::Relaxed);
        self.tables()
            .reply_table
            .next_id
            .store(next_id, std::sync::atomic::Ordering::Relaxed);
        {
            let mut map = self
                .tables()
                .reply_table
                .pending
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            *map = pending;
        }
        let local_route_slot = other.local_route_slot.swap(0, Ordering::AcqRel);
        self.local_route_slot
            .store(local_route_slot, Ordering::Release);
    }

    /// Whether a node runs: a peer can still deliver to this runtime's actors.
    pub(crate) fn is_active(&self) -> bool {
        self.current.read_access(|node| *node != 0)
    }

    pub(crate) fn local_route_slot(&self) -> u16 {
        self.local_route_slot.load(Ordering::Acquire)
    }

    pub(crate) fn set_local_route_slot(&self, route_slot: u16) {
        self.local_route_slot.store(route_slot, Ordering::Release);
    }
}

#[cfg(debug_assertions)]
thread_local! {
    static NODE_GUARDS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

/// Marks this thread as holding the active-node slot, which it must release
/// before it writes to a peer.
#[cfg(debug_assertions)]
struct HeldNodeGuard;

#[cfg(debug_assertions)]
impl HeldNodeGuard {
    fn enter() -> Self {
        NODE_GUARDS.set(NODE_GUARDS.get() + 1);
        Self
    }
}

#[cfg(debug_assertions)]
impl Drop for HeldNodeGuard {
    fn drop(&mut self) {
        NODE_GUARDS.set(NODE_GUARDS.get() - 1);
    }
}

#[cfg(debug_assertions)]
pub(crate) fn holds_node_guard() -> bool {
    NODE_GUARDS.get() != 0
}

/// Run `f` with read access to the current runtime's active-node slot.
fn with_current_node_read<R>(f: impl FnOnce(&usize) -> R) -> R {
    #[cfg(debug_assertions)]
    let _held = HeldNodeGuard::enter();
    match crate::runtime::rt_current_opt() {
        Some(rt) => rt.node.current.read_access(f),
        None => f(&0),
    }
}

pub(crate) fn with_current_node_snapshot<R>(f: impl FnOnce(Option<&HewNode>) -> R) -> R {
    with_current_node_read(|pointer| {
        // SAFETY: the current-node read guard excludes stop/free until the callback returns.
        f(unsafe { (*pointer as *const HewNode).as_ref() })
    })
}

pub(crate) fn observe_metric(name: &str) -> Option<u64> {
    with_current_node_read(|pointer| {
        // SAFETY: the current-node read guard excludes stop/free for this snapshot.
        let node = unsafe { (*pointer as *const HewNode).as_ref() };
        let value = match name {
            "node.pending_asks" => crate::runtime::rt_current_opt().map_or(0, |rt| {
                let Some(tables) = rt.node.existing_tables() else {
                    return 0;
                };
                tables
                    .reply_table
                    .pending
                    .lock_or_recover()
                    .values()
                    .filter(|pending| matches!(pending.kind, PendingReplyKind::Ask(_)))
                    .count() as u64
            }),
            "swim.quarantined" => crate::runtime::rt_current_opt().map_or(0, |rt| {
                let Some(tables) = rt.node.existing_tables() else {
                    return 0;
                };
                tables
                    .quarantine
                    .access(|quarantine| quarantine.len() as u64)
            }),
            "registry.names" => node.map_or_else(
                || crate::registry::metrics_snapshot().0,
                |node| {
                    // SAFETY: the node owns its registry until the current-node guard releases.
                    unsafe { node.registry.as_ref() }.map_or(0, |registry| {
                        registry.remote_names.lock_or_recover().len() as u64
                    })
                },
            ),
            "node.routes" => node.map_or(0, |node| {
                // SAFETY: the node owns its routing table under this guard.
                unsafe { node.routing_table.as_ref() }
                    .map_or(0, crate::routing::HewRoutingTable::route_count)
            }),
            "node.peers" | "node.gossip_in_total" | "node.gossip_out_total" => {
                let (peers, received, sent) = node.map_or((0, 0, 0), |node| {
                    // SAFETY: the node owns its connection manager under this guard.
                    unsafe { node.conn_mgr.as_ref() }
                        .map_or((0, 0, 0), crate::connection::HewConnMgr::observe_counts)
                });
                match name {
                    "node.peers" => peers,
                    "node.gossip_in_total" => received,
                    _ => sent,
                }
            }
            "swim.alive" | "swim.suspect" | "swim.dead" => node.map_or(0, |node| {
                let state = match name {
                    "swim.alive" => crate::cluster::MEMBER_ALIVE,
                    "swim.suspect" => crate::cluster::MEMBER_SUSPECT,
                    _ => crate::cluster::MEMBER_DEAD,
                };
                // SAFETY: the node owns its cluster under this guard.
                unsafe { node.cluster.as_ref() }.map_or(0, |cluster| cluster.member_count(state))
            }),
            _ => return None,
        };
        Some(value)
    })
}

/// Run `f` with write access to the current runtime's active-node slot.
fn with_current_node<R>(f: impl FnOnce(&mut usize) -> R) -> R {
    #[cfg(debug_assertions)]
    let _held = HeldNodeGuard::enter();
    crate::runtime::rt_current().node.current.access(f)
}

/// Run `f` with mutable access to the current runtime's known-node list.
fn with_known_nodes<R>(f: impl FnOnce(&mut Vec<KnownNodePtr>) -> R) -> R {
    crate::runtime::rt_current()
        .node
        .tables()
        .known_nodes
        .access(f)
}

fn with_known_nodes_opt<R>(f: impl FnOnce(&mut Vec<KnownNodePtr>) -> R) -> Option<R> {
    crate::runtime::rt_current_opt().and_then(|rt| {
        rt.node
            .existing_tables()
            .map(|tables| tables.known_nodes.access(f))
    })
}

/// The current runtime's reply routing table.
fn reply_table() -> crate::runtime::RuntimeSubRef<ReplyRoutingTable> {
    crate::runtime::rt_current().project(|r| r.node.tables().reply_table.as_ref())
}

fn reply_table_opt() -> Option<crate::runtime::RuntimeSubRef<ReplyRoutingTable>> {
    let rt = crate::runtime::rt_current_opt()?;
    rt.node.existing_tables()?;
    Some(rt.project(|r| r.node.tables().reply_table.as_ref()))
}

/// Quarantine a peer at the incarnation it was declared DEAD at.
///
/// Idempotent and monotonic: a later DEAD verdict at a higher incarnation
/// overwrites the recorded incarnation; a lower or equal one never regresses it.
/// Fail-closed on no installed runtime (the SWIM-DEAD verdict runs from the
/// connection-reader / SWIM-driver threads, where a runtime may not be installed)
/// — there is no quarantine set to write, so the call is a no-op.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
struct QuarantineEntry {
    session: Option<u32>,
    incarnation: u64,
}

fn quarantine_insert(node_id: u16, session: Option<u32>, incarnation: u64) {
    if let Some(rt) = crate::runtime::rt_current_opt() {
        rt.node.tables().quarantine.access(|set| {
            let candidate = QuarantineEntry {
                session,
                incarnation,
            };
            match set.get_mut(&node_id) {
                Some(entry) if entry.session > candidate.session => {}
                Some(entry) if entry.session == candidate.session => {
                    if candidate.incarnation > entry.incarnation {
                        *entry = candidate;
                    }
                }
                Some(entry) if entry.session < candidate.session => *entry = candidate,
                Some(_) => {}
                None => {
                    set.insert(node_id, candidate);
                }
            }
        });
    }
}

/// Whether a send/ask to `node_id` at its `live_incarnation` is currently blocked
/// by the quarantine set.
///
/// Blocked iff the set holds an entry for `node_id` AND the peer's live
/// incarnation has not yet exceeded the quarantined one (`live <= quarantined`).
/// A peer whose live incarnation already passed the quarantined one is not blocked
/// — though in practice the readmission dispatch evicts the entry first, so the
/// incarnation compare is the belt to eviction's suspenders. Returns `false` when
/// no runtime is installed (nothing to consult).
fn quarantine_is_blocked(node_id: u16, session: Option<u32>, live_incarnation: u64) -> bool {
    crate::runtime::rt_current_opt().is_some_and(|rt| {
        rt.node.tables().quarantine.access(|set| {
            set.get(&node_id).is_some_and(|entry| {
                entry.session == session && live_incarnation <= entry.incarnation
            })
        })
    })
}

/// Evict a peer from the quarantine set on its strictly-higher-incarnation
/// readmission, so it is sendable again. A no-op if the peer is not quarantined.
/// Fail-closed on no runtime.
fn quarantine_evict(node_id: u16, session: Option<u32>, incarnation: u64) {
    if let Some(rt) = crate::runtime::rt_current_opt() {
        rt.node.tables().quarantine.access(|set| {
            if set.get(&node_id).is_some_and(|entry| {
                entry.session < session
                    || (entry.session == session && entry.incarnation < incarnation)
            }) {
                set.remove(&node_id);
            }
        });
    }
}

/// Drop the quarantine entry of a member the membership table retired, so the
/// route slot carries nothing into its next identity. The retired session is
/// the member's latest, so any entry at or below it is the member's. A no-op
/// when no runtime is installed.
pub(crate) fn retire_member_quarantine(node_id: u16, session: Option<u32>) {
    if let Some(rt) = crate::runtime::rt_current_opt() {
        rt.node.tables().quarantine.access(|set| {
            if set
                .get(&node_id)
                .is_some_and(|entry| entry.session <= session)
            {
                set.remove(&node_id);
            }
        });
    }
}

/// Whether the failure detector has buried `target_node_id` (DEAD or LEFT).
/// A connection to an unresponsive peer can stay open after its burial; a new
/// request on it would wait for a reply that cannot be expected, so it is
/// refused until the member is readmitted.
fn peer_buried(node: &HewNode, target_node_id: u16) -> bool {
    if node.cluster.is_null() {
        return false;
    }
    // SAFETY: node.cluster is valid while the node is installed.
    let state = unsafe { &*node.cluster }.member_state(target_node_id);
    state == crate::cluster::MEMBER_DEAD || state == crate::cluster::MEMBER_LEFT
}

/// Whether a send/ask to `target_node_id` must fail closed because the failure
/// detector ruled the peer dead and it has not rejoined at a strictly higher
/// incarnation. A dead ruling is certain, so it binds every send: the peer's
/// live incarnation is resolved from the cluster membership table so the
/// comparison is exact, and a quarantined peer the table no longer knows is
/// treated as blocked.
fn quarantine_blocks_send(node: &HewNode, target_node_id: u16) -> bool {
    if node.cluster.is_null() {
        // No cluster to resolve a live incarnation: if the set holds the peer at
        // any incarnation, block (fail-closed). Passing 0 as the live incarnation
        // ensures no quarantined entry can ever be considered cleared.
        return crate::runtime::rt_current_opt().is_some_and(|rt| {
            rt.node
                .tables()
                .quarantine
                .access(|set| set.contains_key(&target_node_id))
        });
    }
    // SAFETY: node.cluster is valid while the node is installed.
    let cluster = unsafe { &*node.cluster };
    let live_session = cluster.member_session(target_node_id);
    let incarnation = cluster.member_incarnation(target_node_id);
    let live_incarnation = incarnation.unwrap_or(0);
    quarantine_is_blocked(target_node_id, live_session, live_incarnation)
}

// ---------------------------------------------------------------------------
// Ask-error discriminant
// ---------------------------------------------------------------------------

/// Re-exported from [`crate::internal::types`] so callers that already import
/// from this module keep working. The canonical definition lives in
/// `internal::types` so that WASM targets, which cannot import `hew_node`,
/// can also use the type.
pub use crate::internal::types::AskError;

// ---------------------------------------------------------------------------
// Reply routing table for distributed ask/reply
// ---------------------------------------------------------------------------

/// A single pending remote ask waiting for its reply.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum ReplyStatus {
    Success,
    Failed,
    /// The authenticated destination, or our unpublished send job, refused admission.
    Refused,
}

#[derive(Debug)]
struct ReplyOutcome {
    status: ReplyStatus,
    data: Vec<u8>,
    /// Meaningful for either failure status; carries the
    /// specific ask-error discriminant so callers can distinguish rejection
    /// (e.g. [`AskError::WorkerAtCapacity`]) from a genuine connection drop.
    ask_error: AskError,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) struct ConnectionKey {
    conn_mgr: usize,
    conn_id: c_int,
}

impl ConnectionKey {
    pub(crate) fn new(conn_mgr: *const HewConnMgr, conn_id: c_int) -> Self {
        Self {
            conn_mgr: conn_mgr.cast::<()>() as usize,
            conn_id,
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum RemoteSetupKind {
    Monitor,
    Link,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum PendingReplyKind {
    Ask(u64),
    /// A typed grant must arrive on the authenticated requesting connection.
    Lookup(u64, crate::envelope::NodeSessionIdentity),
    /// An offer to a peer without service sessions, bound to one publication.
    Offer(u64),
    /// An offer its recipient session acknowledges on any publication.
    SessionOffer,
    /// A wait for an offer from one issuer session.
    Import,
    Setup(RemoteSetupKind, u64),
}

impl PendingReplyKind {
    /// Session-scoped waits survive the loss of one connection.
    fn session_scoped(self) -> bool {
        matches!(self, Self::SessionOffer | Self::Import)
    }
}

pub(crate) struct PendingReply {
    connection: ConnectionKey,
    request_id: u64,
    kind: PendingReplyKind,
    /// Whether the request's write has begun. Set under the table's lock, and
    /// only while the entry is registered.
    sent: AtomicBool,
    outcome: Mutex<Option<ReplyOutcome>>,
    cond: Condvar,
    /// The readiness target of a native coroutine call. Completion wakes it
    /// instead of signalling `cond`, which serves blocking callers.
    waker: Option<crate::wake::OwnedWaker>,
}

/// Per-runtime reply routing table for correlating remote ask/reply pairs.
///
/// Each outbound remote ask registers a `PendingReply` keyed by a unique
/// request ID. When the reply envelope arrives, the reader thread deposits
/// the payload and signals the condvar to wake the blocked caller. Owned by
/// the runtime's [`NodeSlot`]; resolved through [`reply_table`].
struct ReplyRoutingTable {
    next_id: AtomicU64,
    pending: Mutex<HashMap<u64, Arc<PendingReply>>>,
}

impl ReplyRoutingTable {
    fn new() -> Self {
        Self {
            next_id: AtomicU64::new(1),
            pending: Mutex::new(HashMap::new()),
        }
    }

    /// Allocate a new request ID and register a pending reply slot. A waker
    /// receives the completion instead of the condvar.
    fn register_with_waker(
        &self,
        connection: ConnectionKey,
        waker: Option<crate::wake::OwnedWaker>,
        kind: PendingReplyKind,
    ) -> (u64, Arc<PendingReply>) {
        let id = self.next_id.fetch_add(1, Ordering::Relaxed);
        let entry = Arc::new(PendingReply {
            connection,
            request_id: id,
            kind,
            sent: AtomicBool::new(!matches!(kind, PendingReplyKind::Ask(_))),
            outcome: Mutex::new(None),
            cond: Condvar::new(),
            waker,
        });
        let mut map = self
            .pending
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        map.insert(id, Arc::clone(&entry));
        (id, entry)
    }

    /// Allocate a new request ID and register a blocking pending ask reply.
    #[cfg(test)]
    fn register(&self, connection: ConnectionKey) -> (u64, Arc<PendingReply>) {
        let registered = self.register_with_waker(connection, None, PendingReplyKind::Ask(0));
        registered.1.sent.store(true, Ordering::Relaxed);
        registered
    }

    #[cfg(test)]
    fn register_setup(
        &self,
        connection: ConnectionKey,
        kind: RemoteSetupKind,
        publication_token: u64,
    ) -> (u64, Arc<PendingReply>) {
        self.register_with_waker(
            connection,
            None,
            PendingReplyKind::Setup(kind, publication_token),
        )
    }

    /// Complete a pending reply by depositing the payload and signalling
    /// the waiting thread. Returns `true` if the request ID was found.
    ///
    /// Test-only helper: the production reply-arrival path completes through
    /// [`ReplyRoutingTable::complete_from_connection`] so a peer cannot resolve
    /// another peer's ask. Tests that don't exercise the
    /// connection binding use this request-id-only shortcut.
    #[cfg(test)]
    fn complete(&self, request_id: u64, payload: Vec<u8>) -> bool {
        self.finish(
            request_id,
            ReplyOutcome {
                status: ReplyStatus::Success,
                data: payload,
                ask_error: AskError::None,
            },
        )
    }

    /// Resolve a pending reply by request id alone (test-only; see
    /// [`ReplyRoutingTable::complete`]).
    #[cfg(test)]
    fn finish(&self, request_id: u64, outcome: ReplyOutcome) -> bool {
        let entry = {
            let mut map = self
                .pending
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            map.remove(&request_id)
        };
        if let Some(pending) = entry {
            Self::complete_pending(&pending, outcome);
            true
        } else {
            false
        }
    }

    /// Deposit `outcome` into `pending` and wake the waiter: a blocking caller
    /// through the condvar, a coroutine call through its waker. The outcome
    /// lock is released before the wake so the woken caller can take it.
    fn complete_pending(pending: &PendingReply, outcome: ReplyOutcome) {
        let mut guard = pending
            .outcome
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        *guard = Some(outcome);
        drop(guard);

        match &pending.waker {
            Some(waker) => waker.wake(),
            None => pending.cond.notify_one(),
        }
    }

    /// Resolve `pending` as failed, or as refused when none of its request
    /// reached the peer.
    fn fail_pending_with_reason(pending: &PendingReply, ask_error: AskError) {
        Self::complete_pending(
            pending,
            ReplyOutcome {
                status: if pending.sent.load(Ordering::Acquire) {
                    ReplyStatus::Failed
                } else {
                    ReplyStatus::Refused
                },
                data: Vec::new(),
                ask_error,
            },
        );
    }

    fn fail_pending(pending: &PendingReply) {
        Self::fail_pending_with_reason(pending, AskError::ConnectionDropped);
    }

    /// Fail every pending reply tied to the given connection with `ask_error`.
    /// Session-scoped offers and imports wait for the peer session instead.
    ///
    /// Drains the matching entries under the table lock (so a second failure
    /// path — e.g. a SWIM-DEAD verdict racing a socket drop — finds nothing and
    /// the ask is resolved exactly once), then fails each outside the lock.
    fn fail_connection_with_reason(&self, connection: ConnectionKey, ask_error: AskError) {
        let pending = {
            let mut map = self
                .pending
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            let request_ids = map
                .iter()
                .filter_map(|(&request_id, pending)| {
                    (pending.connection == connection && !pending.kind.session_scoped())
                        .then_some(request_id)
                })
                .collect::<Vec<_>>();
            request_ids
                .into_iter()
                .filter_map(|request_id| map.remove(&request_id))
                .collect::<Vec<_>>()
        };
        for pending in pending {
            Self::fail_pending_with_reason(&pending, ask_error);
        }
    }

    /// Fail asks owned by one authenticated connection-manager publication.
    /// Publication tokens are unique within a manager and remain attached to
    /// pending entries after their route is replaced, so both values identify
    /// the owner even when another manager has issued the same token.
    fn fail_asks_for_publication(
        &self,
        conn_mgr: *const HewConnMgr,
        publication: u64,
        ask_error: AskError,
    ) {
        let conn_mgr = conn_mgr.cast::<()>() as usize;
        let pending = {
            let mut map = self
                .pending
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            let request_ids = map
                .iter()
                .filter_map(|(&request_id, pending)| {
                    (pending.connection.conn_mgr == conn_mgr
                        && matches!(pending.kind, PendingReplyKind::Ask(token) | PendingReplyKind::Lookup(token, _) if token == publication))
                    .then_some(request_id)
                })
                .collect::<Vec<_>>();
            request_ids
                .into_iter()
                .filter_map(|request_id| map.remove(&request_id))
                .collect::<Vec<_>>()
        };
        for pending in pending {
            Self::fail_pending_with_reason(&pending, ask_error);
        }
    }

    /// Fail every pending reply tied to the given connection with
    /// [`AskError::ConnectionDropped`] (the socket-drop cause).
    fn fail_connection(&self, connection: ConnectionKey) {
        self.fail_connection_with_reason(connection, AskError::ConnectionDropped);
    }

    /// Remove every pending reply of one connection manager, so no later
    /// answer can complete one.
    fn take_for_manager(&self, conn_mgr: *const HewConnMgr) -> Vec<Arc<PendingReply>> {
        let conn_mgr = conn_mgr.cast::<()>() as usize;
        let mut map = self
            .pending
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        map.extract_if(|_, pending| pending.connection.conn_mgr == conn_mgr)
            .map(|(_, pending)| pending)
            .collect()
    }

    /// Fail replies already taken from the table with `ConnectionDropped`.
    fn fail_taken(pending: Vec<Arc<PendingReply>>) {
        for pending in pending {
            Self::fail_pending(&pending);
        }
    }

    /// Fail a single pending reply by request ID. Returns `true` if the
    /// request was found. Used by the owning submission job; peer failures
    /// arrive through the connection-validated paths.
    fn fail(&self, request_id: u64, ask_error: AskError) -> bool {
        self.resolve_failure(request_id, ask_error, ReplyStatus::Failed)
    }

    /// Mark a registered request as leaving this node. A request that is no
    /// longer registered must not be sent.
    fn begin_send(&self, request_id: u64) -> bool {
        self.pending
            .lock_or_recover()
            .get(&request_id)
            .is_some_and(|pending| {
                pending.sent.store(true, Ordering::Release);
                true
            })
    }

    /// Refuse a job whose request bytes have not been published to the peer.
    fn refuse(&self, request_id: u64, ask_error: AskError) -> bool {
        self.resolve_failure(request_id, ask_error, ReplyStatus::Refused)
    }

    fn resolve_failure(&self, request_id: u64, ask_error: AskError, status: ReplyStatus) -> bool {
        let entry = {
            let mut map = self
                .pending
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            map.remove(&request_id)
        };
        if let Some(pending) = entry {
            Self::complete_pending(
                &pending,
                ReplyOutcome {
                    status,
                    data: Vec::new(),
                    ask_error,
                },
            );
            true
        } else {
            false
        }
    }

    /// Remove a pending entry (used on timeout / coroutine abandonment to
    /// prevent leaks). Returns the removed entry, if any.
    fn remove(&self, request_id: u64) -> Option<Arc<PendingReply>> {
        let mut map = self
            .pending
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        map.remove(&request_id)
    }

    /// Remove `request_id` **only if** it was registered against `expected`
    /// connection. A reply that arrives on a different
    /// `(conn_mgr, conn_id)` than the ask was sent on must not resolve it — a
    /// peer cannot complete (or reject) another peer's ask. A mismatch leaves
    /// the pending ask intact (it resolves via its real reply or times out).
    fn remove_if_connection(
        &self,
        request_id: u64,
        expected: ConnectionKey,
        kind: PendingReplyKind,
    ) -> Option<Arc<PendingReply>> {
        let mut map = self
            .pending
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        match map.get(&request_id) {
            Some(pending) if pending.connection == expected && pending.kind == kind => {
                map.remove(&request_id)
            }
            _ => None,
        }
    }

    /// Remove a session-scoped `request_id` registered by the same manager;
    /// its peer session, not its first connection, owns the reply.
    fn remove_if_manager(
        &self,
        request_id: u64,
        expected: ConnectionKey,
        kind: PendingReplyKind,
    ) -> Option<Arc<PendingReply>> {
        let mut map = self
            .pending
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        match map.get(&request_id) {
            Some(pending)
                if pending.connection.conn_mgr == expected.conn_mgr && pending.kind == kind =>
            {
                map.remove(&request_id)
            }
            _ => None,
        }
    }

    /// Connection-validated success completion (D12): resolve `request_id` with
    /// `payload` only when the reply arrived on the originating connection.
    fn complete_from_connection(
        &self,
        request_id: u64,
        expected: ConnectionKey,
        publication: u64,
        payload: Vec<u8>,
    ) -> bool {
        if let Some(pending) =
            self.remove_if_connection(request_id, expected, PendingReplyKind::Ask(publication))
        {
            Self::complete_pending(
                &pending,
                ReplyOutcome {
                    status: ReplyStatus::Success,
                    data: payload,
                    ask_error: AskError::None,
                },
            );
            true
        } else {
            false
        }
    }

    fn complete_setup_from_connection(
        &self,
        request_id: u64,
        expected: ConnectionKey,
        kind: RemoteSetupKind,
        publication_token: u64,
        payload: Vec<u8>,
    ) -> bool {
        if let Some(pending) = self.remove_if_connection(
            request_id,
            expected,
            PendingReplyKind::Setup(kind, publication_token),
        ) {
            Self::complete_pending(
                &pending,
                ReplyOutcome {
                    status: ReplyStatus::Success,
                    data: payload,
                    ask_error: AskError::None,
                },
            );
            true
        } else {
            false
        }
    }

    /// Connection-validated rejection (D12): fail `request_id` with `ask_error`
    /// only when the rejection reply arrived on the originating connection.
    fn fail_from_connection(
        &self,
        request_id: u64,
        expected: ConnectionKey,
        publication: u64,
        ask_error: AskError,
        status: ReplyStatus,
        failure: Vec<u8>,
    ) -> bool {
        if let Some(pending) =
            self.remove_if_connection(request_id, expected, PendingReplyKind::Ask(publication))
        {
            Self::complete_pending(
                &pending,
                ReplyOutcome {
                    status,
                    data: failure,
                    ask_error,
                },
            );
            true
        } else {
            false
        }
    }

    /// Number of registered-but-unresolved pending replies. Test-only: used to
    /// assert the reply slot does not leak on the fail-closed send path.
    #[cfg(test)]
    fn pending_len(&self) -> usize {
        self.pending
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .len()
    }
}

static REMOTE_VOID_REPLY_SENTINEL: u8 = 0;

/// Deposit a reply payload for a pending remote ask.
///
/// Called by the reader thread when a reply envelope arrives. Returns
/// `true` if the request ID was matched **and** the reply arrived on the same
/// `(conn_mgr, conn_id)` the ask was issued on — a peer
/// cannot complete another peer's ask.
pub(crate) fn complete_remote_reply(
    conn_mgr: *const HewConnMgr,
    conn_id: c_int,
    publication: u64,
    request_id: u64,
    payload: &[u8],
) -> bool {
    let expected = ConnectionKey::new(conn_mgr, conn_id);
    reply_table_opt().is_some_and(|table| {
        table.complete_from_connection(request_id, expected, publication, payload.to_vec())
    })
}

pub(crate) fn complete_remote_setup_reply(
    conn_mgr: *const HewConnMgr,
    conn_id: c_int,
    publication_token: u64,
    setup_id: u64,
    kind: RemoteSetupKind,
    payload: &[u8],
) -> bool {
    let expected = ConnectionKey::new(conn_mgr, conn_id);
    reply_table_opt().is_some_and(|table| {
        table.complete_setup_from_connection(
            setup_id,
            expected,
            kind,
            publication_token,
            payload.to_vec(),
        )
    })
}

fn ask_error_from_code(code: i32) -> Option<AskError> {
    match code {
        x if x == AskError::None as i32 => Some(AskError::None),
        x if x == AskError::NodeNotRunning as i32 => Some(AskError::NodeNotRunning),
        x if x == AskError::RoutingFailed as i32 => Some(AskError::RoutingFailed),
        x if x == AskError::EncodeFailed as i32 => Some(AskError::EncodeFailed),
        x if x == AskError::SendFailed as i32 => Some(AskError::SendFailed),
        x if x == AskError::Timeout as i32 => Some(AskError::Timeout),
        x if x == AskError::ConnectionDropped as i32 => Some(AskError::ConnectionDropped),
        x if x == AskError::PayloadSizeMismatch as i32 => Some(AskError::PayloadSizeMismatch),
        x if x == AskError::WorkerAtCapacity as i32 => Some(AskError::WorkerAtCapacity),
        x if x == AskError::ActorStopped as i32 => Some(AskError::ActorStopped),
        x if x == AskError::MailboxFull as i32 => Some(AskError::MailboxFull),
        x if x == AskError::OrphanedAsk as i32 => Some(AskError::OrphanedAsk),
        x if x == AskError::NoRunnableWork as i32 => Some(AskError::NoRunnableWork),
        x if x == AskError::DecodeFailure as i32 => Some(AskError::DecodeFailure),
        x if x == AskError::Partition as i32 => Some(AskError::Partition),
        x if x == AskError::StaleRef as i32 => Some(AskError::StaleRef),
        x if x == AskError::Cancelled as i32 => Some(AskError::Cancelled),
        x if x == AskError::LocalShutdown as i32 => Some(AskError::LocalShutdown),
        x if x == AskError::VersionMismatch as i32 => Some(AskError::VersionMismatch),
        x if x == AskError::Unauthorized as i32 => Some(AskError::Unauthorized),
        x if x == AskError::Backpressure as i32 => Some(AskError::Backpressure),
        x if x == AskError::MonitorLost as i32 => Some(AskError::MonitorLost),
        x if x == AskError::HandlerTrapped as i32 => Some(AskError::HandlerTrapped),
        x if x == AskError::Refused as i32 => Some(AskError::Refused),
        x if x == AskError::MessageTooLarge as i32 => Some(AskError::MessageTooLarge),
        _ => None,
    }
}

/// The wire reason a node gives for a request it refused unread.
pub(crate) fn refusal_reason_code() -> u8 {
    AskRejectionReasonCode::encode(AskError::Refused).expect("Refused has a wire code")
}

#[repr(u8)]
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum AskRejectionReasonCode {
    Timeout = AskError::Timeout as u8,
    EncodeFailed = AskError::EncodeFailed as u8,
    MessageTooLarge = AskError::MessageTooLarge as u8,
    SendFailed = AskError::SendFailed as u8,
    PayloadSizeMismatch = AskError::PayloadSizeMismatch as u8,
    WorkerAtCapacity = AskError::WorkerAtCapacity as u8,
    ActorStopped = AskError::ActorStopped as u8,
    MailboxFull = AskError::MailboxFull as u8,
    OrphanedAsk = AskError::OrphanedAsk as u8,
    NoRunnableWork = AskError::NoRunnableWork as u8,
    DecodeFailure = AskError::DecodeFailure as u8,
    LocalShutdown = AskError::LocalShutdown as u8,
    HandlerTrapped = AskError::HandlerTrapped as u8,
    Refused = AskError::Refused as u8,
    Unauthorized = AskError::Unauthorized as u8,
    StaleRef = AskError::StaleRef as u8,
    ConnectionDropped = AskError::ConnectionDropped as u8,
}

/// Errors returned by [`AskRejectionReasonCode::decode`].
#[derive(Debug, PartialEq)]
enum AskRejectionDecodeError {
    InvalidLength,
    /// The payload's first byte is not a recognized rejection-reason code.
    /// Decoders MUST reject rather than silently substitute a default reason.
    UnknownAskRejectionReason {
        code: u8,
    },
}

impl AskRejectionReasonCode {
    fn encode(reason: AskError) -> Option<u8> {
        let code = match reason {
            AskError::Timeout => Self::Timeout,
            AskError::EncodeFailed => Self::EncodeFailed,
            AskError::MessageTooLarge => Self::MessageTooLarge,
            AskError::SendFailed => Self::SendFailed,
            AskError::PayloadSizeMismatch => Self::PayloadSizeMismatch,
            AskError::WorkerAtCapacity => Self::WorkerAtCapacity,
            AskError::ActorStopped => Self::ActorStopped,
            AskError::MailboxFull => Self::MailboxFull,
            AskError::OrphanedAsk => Self::OrphanedAsk,
            AskError::NoRunnableWork => Self::NoRunnableWork,
            AskError::DecodeFailure => Self::DecodeFailure,
            AskError::LocalShutdown => Self::LocalShutdown,
            AskError::HandlerTrapped => Self::HandlerTrapped,
            AskError::Refused => Self::Refused,
            AskError::Unauthorized => Self::Unauthorized,
            AskError::StaleRef => Self::StaleRef,
            AskError::ConnectionDropped => Self::ConnectionDropped,
            _ => return None,
        };
        Some(code as u8)
    }

    fn decode(reason_payload: &[u8]) -> Result<AskError, AskRejectionDecodeError> {
        if reason_payload.len() != 1 {
            return Err(AskRejectionDecodeError::InvalidLength);
        }
        match reason_payload.first().copied() {
            None => unreachable!("one-byte rejection"),
            Some(x) if x == Self::Timeout as u8 => Ok(AskError::Timeout),
            Some(x) if x == Self::EncodeFailed as u8 => Ok(AskError::EncodeFailed),
            Some(x) if x == Self::MessageTooLarge as u8 => Ok(AskError::MessageTooLarge),
            Some(x) if x == Self::SendFailed as u8 => Ok(AskError::SendFailed),
            Some(x) if x == Self::PayloadSizeMismatch as u8 => Ok(AskError::PayloadSizeMismatch),
            Some(x) if x == Self::WorkerAtCapacity as u8 => Ok(AskError::WorkerAtCapacity),
            Some(x) if x == Self::ActorStopped as u8 => Ok(AskError::ActorStopped),
            Some(x) if x == Self::MailboxFull as u8 => Ok(AskError::MailboxFull),
            Some(x) if x == Self::OrphanedAsk as u8 => Ok(AskError::OrphanedAsk),
            Some(x) if x == Self::NoRunnableWork as u8 => Ok(AskError::NoRunnableWork),
            Some(x) if x == Self::DecodeFailure as u8 => Ok(AskError::DecodeFailure),
            Some(x) if x == Self::LocalShutdown as u8 => Ok(AskError::LocalShutdown),
            Some(x) if x == Self::HandlerTrapped as u8 => Ok(AskError::HandlerTrapped),
            Some(x) if x == Self::Refused as u8 => Ok(AskError::Refused),
            Some(x) if x == Self::Unauthorized as u8 => Ok(AskError::Unauthorized),
            Some(x) if x == Self::StaleRef as u8 => Ok(AskError::StaleRef),
            Some(x) if x == Self::ConnectionDropped as u8 => Ok(AskError::ConnectionDropped),
            Some(code) => Err(AskRejectionDecodeError::UnknownAskRejectionReason { code }),
        }
    }
}

fn decode_rejection_reason(reason_payload: &[u8]) -> Result<AskError, AskRejectionDecodeError> {
    AskRejectionReasonCode::decode(reason_payload)
}

/// Fail a pending remote ask identified by `request_id` with the remote rejection reason.
///
/// Called by the reader thread when a **rejection** reply envelope arrives
/// (one with explicit [`crate::envelope::EnvelopeMessage::Rejected`] status).
/// The rejection resolves the ask only when it arrives on the same
/// `(conn_mgr, conn_id)` the ask was issued on.
pub(crate) fn fail_remote_reply(
    conn_mgr: *const HewConnMgr,
    conn_id: c_int,
    publication: u64,
    request_id: u64,
    reason_payload: &[u8],
) -> bool {
    resolve_remote_failure(
        conn_mgr,
        conn_id,
        publication,
        request_id,
        reason_payload,
        ReplyStatus::Failed,
    )
}

pub(crate) fn refuse_remote_reply(
    conn_mgr: *const HewConnMgr,
    conn_id: c_int,
    publication: u64,
    request_id: u64,
    reason_payload: &[u8],
) -> bool {
    resolve_remote_failure(
        conn_mgr,
        conn_id,
        publication,
        request_id,
        reason_payload,
        ReplyStatus::Refused,
    )
}

fn resolve_remote_failure(
    conn_mgr: *const HewConnMgr,
    conn_id: c_int,
    publication: u64,
    request_id: u64,
    reason_payload: &[u8],
    status: ReplyStatus,
) -> bool {
    // On unknown codes, leave the pending ask unresolved (it will timeout)
    // rather than fabricating a misleading AskError.
    let Some((&reason, detail)) = reason_payload.split_first() else {
        return false;
    };
    match decode_rejection_reason(&[reason]) {
        Ok(reason) => {
            if !detail.is_empty()
                && (status != ReplyStatus::Failed
                    || crate::failure_snapshot::FailureSnapshot::decode_rejection(reason, detail)
                        .is_none())
            {
                return false;
            }
            let expected = ConnectionKey::new(conn_mgr, conn_id);
            reply_table_opt().is_some_and(|table| {
                table.fail_from_connection(
                    request_id,
                    expected,
                    publication,
                    reason,
                    status,
                    detail.to_vec(),
                )
            })
        }
        Err(_) => false,
    }
}

pub(crate) fn fail_remote_replies_for_connection(conn_mgr: *const HewConnMgr, conn_id: c_int) {
    if let Some(table) = reply_table_opt() {
        table.fail_connection(ConnectionKey::new(conn_mgr, conn_id));
    }
}

fn remote_void_reply_sentinel() -> *mut c_void {
    ptr::from_ref(&REMOTE_VOID_REPLY_SENTINEL)
        .cast_mut()
        .cast::<c_void>()
}

fn remote_reply_data_to_ptr(reply_data: &[u8], reply_size: usize) -> *mut c_void {
    if reply_data.is_empty() {
        return if reply_size == 0 {
            remote_void_reply_sentinel()
        } else {
            ptr::null_mut()
        };
    }

    // The reply payload arrives from a remote (possibly malicious or corrupt)
    // peer, while the caller's generated code reads exactly `reply_size` bytes
    // (the static size of the expected `Reply` type). A peer-supplied payload
    // whose length differs from `reply_size` must fail closed — a shorter
    // payload would otherwise be read past its allocation (heap over-read), and
    // a longer one silently truncated. The call site maps null to
    // `AskError::PayloadSizeMismatch`.
    if reply_data.len() != reply_size {
        return ptr::null_mut();
    }

    // SAFETY: malloc for reply buffer.
    let result = crate::mem::buf_try_alloc(reply_data.len());
    if result.is_null() {
        return ptr::null_mut();
    }
    // SAFETY: result was just allocated with reply_data.len() bytes.
    unsafe {
        ptr::copy_nonoverlapping(reply_data.as_ptr(), result.cast::<u8>(), reply_data.len());
    }
    result
}

/// Node-local distributed registry state.
#[repr(C)]
#[derive(Debug, Default)]
pub struct HewRegistry {
    remote_names: Arc<Mutex<HashMap<String, Location>>>,
    observation: Mutex<Arc<observation::NodeObservation>>,
}

impl HewRegistry {
    fn observer(&self) -> Arc<observation::NodeObservation> {
        Arc::clone(&self.observation.lock_or_recover())
    }

    pub(crate) fn local_names(
        &self,
        session: crate::envelope::NodeSessionIdentity,
    ) -> Vec<(String, Location)> {
        self.remote_names
            .lock_or_recover()
            .iter()
            .filter(|(_, location)| {
                location.node() == session.node_id
                    && location.incarnation() == session.session_incarnation
            })
            .map(|(name, location)| (name.clone(), *location))
            .collect()
    }

    /// Capture just the map and the exact session for a deferred send.
    /// The sender needs no reference to a node or its lifetime lock.
    pub(crate) fn local_name_reader(
        &self,
        session: crate::envelope::NodeSessionIdentity,
    ) -> impl Fn(&str) -> Option<Location> + Send + 'static {
        let names = Arc::clone(&self.remote_names);
        move |name| {
            names
                .lock_or_recover()
                .get(name)
                .copied()
                .filter(|location| {
                    location.node() == session.node_id
                        && location.incarnation() == session.session_incarnation
                })
        }
    }

    #[cfg(test)]
    pub(crate) fn current_local_name(
        &self,
        session: crate::envelope::NodeSessionIdentity,
        name: &str,
    ) -> Option<Location> {
        self.local_name_reader(session)(name)
    }

    pub(crate) fn apply_origin_name(&self, name: &str, location: Location, is_add: bool) -> bool {
        let mut names = self.remote_names.lock_or_recover();
        if is_add {
            if names.get(name) == Some(&location) {
                return false;
            }
            names.insert(name.to_owned(), location);
            true
        } else if names.get(name) == Some(&location) {
            names.remove(name);
            true
        } else {
            false
        }
    }

    pub(crate) fn forget_origin_names(&self, identity: NodeId) -> bool {
        let mut names = self.remote_names.lock_or_recover();
        let previous = names.len();
        names.retain(|_, location| location.node() != identity);
        previous != names.len()
    }

    pub(crate) fn notify_names(&self) {
        self.observer().notify();
    }
}

#[derive(Clone, Copy)]
struct SendTransport(*mut HewTransport);
// SAFETY: transport implementations are internally synchronized and used via
// their vtable APIs.
unsafe impl Send for SendTransport {}

#[derive(Clone, Copy)]
struct SendConnMgr(*mut HewConnMgr);
// SAFETY: manager internals are synchronized by mutexes.
unsafe impl Send for SendConnMgr {}

/// Unified distributed node runtime.
/// Integrates transport, connections, cluster membership, and registry.
#[repr(C)]
pub struct HewNode {
    /// Receiver-local route slot used only for internal dispatch and SWIM.
    pub route_slot: u16,
    /// Bind address for incoming connections
    pub bind_addr: *const c_char,
    /// Transport ops vtable
    pub transport_ops: *const HewTransportOps,
    /// Active transport handle
    pub transport: *mut HewTransport,
    /// Connection manager
    pub conn_mgr: *mut HewConnMgr,
    /// Cluster membership state
    pub cluster: *mut HewCluster,
    /// Exact-location routing table for remote node delivery.
    pub routing_table: *mut HewRoutingTable,
    /// Local + remote registry
    pub registry: *mut HewRegistry,
    /// Node state (starting/running/stopping/stopped)
    pub state: AtomicU8,
    /// Only the public API owns the allocation it creates. Low-level callers
    /// retain ownership even when their node occupies the runtime's active slot.
    api_owned: bool,
    bind_addr_owned: *mut c_char,
    accept_stop: Arc<AtomicBool>,
    accept_thread: Mutex<Option<JoinHandle<()>>>,
    /// Dials running on their callers' threads, which stop does not join.
    dials: DialGate,
    /// Frozen before start and shared with this node's connection manager.
    pub(crate) auth: PeerAuthSnapshot,
}

/// Admission for [`hew_node_connect`] calls in flight on a running node.
///
/// A dial runs on its caller's thread and uses the node's transport and
/// connection manager until it returns. Stop closes the gate, cancels blocking
/// I/O so a dial stalled on a peer fails promptly, and waits here before it
/// frees either.
#[derive(Default)]
struct DialGate {
    state: Mutex<DialGateState>,
    idle: Condvar,
}

#[derive(Default)]
struct DialGateState {
    open: bool,
    active: usize,
}

impl DialGate {
    fn open(&self) {
        self.state.lock_or_recover().open = true;
    }

    fn enter(&self) -> Option<DialGuard<'_>> {
        let mut state = self.state.lock_or_recover();
        if !state.open {
            return None;
        }
        state.active += 1;
        Some(DialGuard(self))
    }

    fn close(&self) {
        self.state.lock_or_recover().open = false;
    }

    fn wait_for_idle(&self) {
        let mut state = self.state.lock_or_recover();
        #[cfg(test)]
        if state.active > 0 {
            drop(state);
            self::inbound::NODE_STOP_DIAL_DRAIN_HOOK.hit();
            state = self.state.lock_or_recover();
        }
        while state.active > 0 {
            state = self.idle.wait_or_recover(state);
        }
    }
}

struct DialGuard<'a>(&'a DialGate);

impl Drop for DialGuard<'_> {
    fn drop(&mut self) {
        let mut state = self.0.state.lock_or_recover();
        state.active -= 1;
        if state.active == 0 {
            self.0.idle.notify_all();
        }
    }
}

impl std::fmt::Debug for HewNode {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("HewNode")
            .field("route_slot", &self.route_slot)
            .field("state", &self.state.load(Ordering::Relaxed))
            .finish_non_exhaustive()
    }
}

fn remember_node(node: *mut HewNode) {
    with_known_nodes(|known| {
        if !known.iter().any(|entry| entry.0 == node) {
            known.push(KnownNodePtr(node));
        }
    });
}

fn forget_node(node: *mut HewNode) {
    with_known_nodes(|known| {
        known.retain(|entry| entry.0 != node);
    });
}

fn take_registry_names_if<F>(
    registry: &HewRegistry,
    mut predicate: F,
    retire: impl FnOnce(&[(String, Location)]),
) -> Vec<(String, Location)>
where
    F: FnMut(Location) -> bool,
{
    let mut map = registry.remote_names.lock_or_recover();
    let names: Vec<(String, Location)> = map
        .iter()
        .filter(|(_, location)| predicate(**location))
        .map(|(name, location)| (name.clone(), *location))
        .collect();
    for (name, _) in &names {
        map.remove(name);
    }
    // Keep canonical name removal and bounded gossip enqueue in the same
    // transaction as the exact-location comparison, excluding a racing repoint.
    // This callback must not notify subscribers or perform network I/O.
    retire(&names);
    names
}

unsafe fn enqueue_registry_removals(node: &HewNode, names: &[(String, Location)]) {
    if node.cluster.is_null() {
        return;
    }
    for (name, location) in names {
        let Ok(name) = CString::new(name.as_str()) else {
            continue;
        };
        let location = HewLocation::from(*location);
        // SAFETY: the caller pins the node and its bounded gossip queue.
        unsafe {
            cluster::hew_cluster_registry_remove(node.cluster, name.as_ptr(), &raw const location);
        }
    }
}

unsafe fn unregister_local_names_for_node(node: &HewNode) {
    if node.registry.is_null() {
        return;
    }
    // SAFETY: registry belongs to `node` for the node lifetime.
    let registry = unsafe { &*node.registry };
    take_registry_names_if(
        registry,
        |location| Some(location.node()) == node.auth.node_identity(),
        |_| {},
    );

    registry.remote_names.lock_or_recover().clear();
    registry.observer().notify();
}

/// Retire the current node's exact actor location before terminal completion.
/// This path never takes `KNOWN_NODES`, whose teardown owner may be draining the
/// same actor. Shutdown's `CURRENT_NODE` barrier owns any remaining local names.
pub(crate) fn retire_current_actor_names(actor_id: u64) {
    if let Some(actor) =
        crate::lifetime::live_actors::identity_of_serial(crate::pid::hew_pid_serial(actor_id))
    {
        names::retire_actor(actor.token());
    }
    retire_current_names(|node, registered| {
        local_actor_location(node, actor_id) == Some(registered)
    });
}

/// Retire only names belonging to this exact stable root, never its workers.
pub(crate) fn retire_current_role_names(root: crate::lifetime::local_handles::HewLocalPidId) {
    names::retire_role(root);
    retire_current_names(|node, registered| {
        if Some(registered.node()) != node.auth.node_identity()
            || Some(registered.incarnation()) != node.auth.session_incarnation()
        {
            return false;
        }
        match registered.target() {
            crate::node_identity::Target::Role(token) => {
                crate::lifetime::local_handles::carried_role(token.get())
                    .and_then(crate::lifetime::local_handles::current_actor_role_root)
                    == Some(root)
            }
            crate::node_identity::Target::Direct(_) => false,
        }
    });
}

fn retire_current_names(matches: impl Fn(&HewNode, Location) -> bool) {
    let observer = with_current_node_read(|current| {
        let node = *current as *const HewNode;
        if node.is_null() {
            return None;
        }
        // SAFETY: the read guard pins the current node and its registry/cluster.
        let node = unsafe { &*node };
        if node.registry.is_null() {
            return None;
        }
        // SAFETY: the read guard pins this registry.
        let registry = unsafe { &*node.registry };
        let names = take_registry_names_if(
            registry,
            |registered| matches(node, registered),
            |names| {
                // SAFETY: CURRENT_NODE pins the local registry and bounded
                // gossip queue; these mutations invoke no callback or wakeup.
                unsafe {
                    if node.state.load(Ordering::Acquire) == NODE_STATE_RUNNING {
                        enqueue_registry_removals(node, names);
                    }
                }
            },
        );
        if names.is_empty() {
            return None;
        }
        Some(registry.observer())
    });
    // No node pointer escapes the read guard, and subscriber wakeup occurs only
    // after releasing that guard and all registry/gossip locks.
    if let Some(observer) = observer {
        observer.notify();
    }
}

/// Remove all registered names that still point at `actor_id`.
///
/// Called from actor teardown so long-running runtimes do not retain stale
/// local names after a named actor is freed or restarted.
pub(crate) unsafe fn unregister_actor_names(actor_id: u64) {
    let actor_slot = crate::pid::hew_pid_serial(actor_id);
    let _ = with_known_nodes_opt(|known| {
        for entry in known.iter().copied() {
            if entry.0.is_null() {
                continue;
            }
            // SAFETY: KNOWN_NODES holds node allocations live until `forget_node`.
            let node = unsafe { &*entry.0 };
            if node.registry.is_null() {
                continue;
            }

            // SAFETY: registry belongs to `node` for the node lifetime.
            let registry = unsafe { &*node.registry };
            let names = take_registry_names_if(
                registry,
                |location| {
                    Some(location.node()) == node.auth.node_identity()
                        && location.direct_serial() == Some(actor_slot)
                },
                |names| {
                    let emit = node.state.load(Ordering::Acquire) == NODE_STATE_RUNNING
                        && !node.cluster.is_null();
                    if emit {
                        // SAFETY: KNOWN_NODES pins the node during bounded mutation.
                        unsafe { enqueue_registry_removals(node, names) };
                    }
                },
            );
            if names.is_empty() {
                continue;
            }
            registry.observer().notify();
        }
    });
}

// SAFETY: mutable shared fields are guarded by mutexes/atomics.
unsafe impl Send for HewNode {}
// SAFETY: concurrent access goes through mutexes/atomics.
unsafe impl Sync for HewNode {}

/// Callback invoked by the cluster when a registry gossip event arrives
/// from a remote peer. Updates the node's `remote_names` map.
#[cfg(test)]
extern "C" fn node_registry_gossip_callback(
    name: *const c_char,
    location: *const HewLocation,
    is_add: bool,
    user_data: *mut c_void,
) {
    if name.is_null() || location.is_null() || user_data.is_null() {
        return;
    }
    // SAFETY: user_data is a *mut HewRegistry pointer set during hew_node_start,
    // valid for the node's lifetime.
    let registry = unsafe { &*(user_data.cast::<HewRegistry>()) };
    // SAFETY: caller guarantees name is a valid C string.
    let key = unsafe { CStr::from_ptr(name) }
        .to_string_lossy()
        .into_owned();
    // SAFETY: caller guarantees `location` is readable for the callback.
    let Ok(location) = Location::try_from(unsafe { *location }) else {
        set_last_error("registry gossip callback received an invalid Location");
        return;
    };
    if registry.apply_origin_name(&key, location, is_add) {
        registry.notify_names();
    }
}

pub(crate) unsafe fn free_transport(transport: *mut HewTransport) {
    if transport.is_null() {
        return;
    }
    // SAFETY: valid transport pointer from constructor.
    let transport_ref = unsafe { &*transport };
    // SAFETY: ops pointer is part of valid transport.
    if let Some(ops) = unsafe { transport_ref.ops.as_ref() } {
        if let Some(destroy_fn) = ops.destroy {
            // SAFETY: transport impl belongs to this transport.
            unsafe { destroy_fn(transport_ref.r#impl) };
        }
    }
    // SAFETY: transport was allocated by Box::into_raw.
    let _ = unsafe { Box::from_raw(transport) };
}

#[expect(
    clippy::fn_params_excessive_bools,
    reason = "node configuration flags are independent booleans"
)]
unsafe fn cleanup_start_failure(
    node: *mut HewNode,
    created_transport: bool,
    created_cluster: bool,
    created_routing_table: bool,
    created_conn_mgr: bool,
    joined_cluster: bool,
) {
    // SAFETY: caller owns `node` cleanup after a failed start before publication.
    let cluster = unsafe { (*node).cluster };
    if joined_cluster && !cluster.is_null() {
        // SAFETY: valid cluster pointer.
        unsafe { cluster::hew_cluster_leave(cluster) };
    }
    // SAFETY: `node` remains valid through start failure cleanup.
    let conn_mgr = unsafe { (*node).conn_mgr };
    if created_conn_mgr && !conn_mgr.is_null() {
        // SAFETY: valid manager pointer from hew_connmgr_new.
        unsafe { connection::hew_connmgr_free(conn_mgr) };
        // SAFETY: no shared references to `node` are live during start cleanup.
        unsafe { (*node).conn_mgr = ptr::null_mut() };
    }
    // SAFETY: `node` remains valid through start failure cleanup.
    let routing_table = unsafe { (*node).routing_table };
    if created_routing_table && !routing_table.is_null() {
        // SAFETY: valid routing table pointer from hew_routing_table_new.
        unsafe { routing::hew_routing_table_free(routing_table) };
        // SAFETY: no shared references to `node` are live during start cleanup.
        unsafe { (*node).routing_table = ptr::null_mut() };
    }
    // SAFETY: `node` remains valid through start failure cleanup.
    let cluster = unsafe { (*node).cluster };
    if created_cluster && !cluster.is_null() {
        // SAFETY: valid cluster pointer from hew_cluster_new.
        unsafe { cluster::hew_cluster_free(cluster) };
        // SAFETY: no shared references to `node` are live during start cleanup.
        unsafe { (*node).cluster = ptr::null_mut() };
    }
    // SAFETY: `node` remains valid through start failure cleanup.
    let transport = unsafe { (*node).transport };
    if created_transport && !transport.is_null() {
        // SAFETY: transport was created during this start attempt.
        unsafe { free_transport(transport) };
        // SAFETY: no shared references to `node` are live during start cleanup.
        unsafe {
            (*node).transport = ptr::null_mut();
            (*node).transport_ops = ptr::null();
        }
    }
}

/// Resolve the canonical admitted identity while this node pins its manager.
fn identity_for_route_slot(node: &HewNode, route_slot: u16) -> Option<NodeId> {
    if route_slot == node.route_slot {
        return node.auth.node_identity();
    }
    // SAFETY: the live node owns its manager for this borrow.
    let manager = unsafe { node.conn_mgr.as_ref() };
    manager.and_then(|manager| connection::identity_for_route_slot(manager, route_slot))
}

/// Callback invoked by the cluster when a peer leaves or is declared dead.
/// Drops any cached remote names owned by that departed node.
extern "C" fn node_membership_callback(node_id: u16, event: u8, user_data: *mut c_void) {
    if user_data.is_null() {
        return;
    }
    if event != cluster::HEW_MEMBERSHIP_EVENT_NODE_LEFT
        && event != cluster::HEW_MEMBERSHIP_EVENT_NODE_DEAD
    {
        return;
    }

    // SAFETY: user_data is the owning HewNode installed during hew_node_start.
    let node = unsafe { &*(user_data.cast::<HewNode>()) };
    let Some(dead_identity) = identity_for_route_slot(node, node_id) else {
        return;
    };
    if node.registry.is_null() || node.cluster.is_null() {
        return;
    }
    // SAFETY: the callback-owning node pins its canonical membership state.
    let Some((_, session, state)) = unsafe { &*node.cluster }
        .observation_members()
        .into_iter()
        .find(|(slot, _, _)| *slot == node_id)
    else {
        return;
    };
    if !matches!(state, cluster::MEMBER_DEAD | cluster::MEMBER_LEFT) {
        return;
    }
    // The callback belongs to this node, which can differ from CURRENT_NODE.
    // Fail service waits for its buried peer session through the same owner.
    // SAFETY: membership callback dispatch pins this node and its manager.
    if let Some(manager) = unsafe { node.conn_mgr.as_ref() } {
        let peer = crate::envelope::NodeSessionIdentity {
            node_id: dead_identity,
            session_incarnation: session,
        };
        if state == cluster::MEMBER_LEFT {
            manager.service_exports.end_session(peer);
        } else {
            // A DEAD member can still refute and keep its grants. They go when
            // membership retires it.
            manager.service_exports.retire_session(peer);
        }
    }
    // SAFETY: registry belongs to the live callback-owning node.
    let registry = unsafe { &*node.registry };
    // The member may have returned since the check above and sent its names
    // again. It is readmitted before they are stored, so look once more under
    // the lock that stores them.
    // SAFETY: the callback-owning node pins its cluster.
    let cluster = unsafe { &*node.cluster };
    if !take_registry_names_if(
        registry,
        |location| {
            location.node() == dead_identity
                && location.incarnation() == session
                && matches!(
                    cluster.member_state(node_id),
                    cluster::MEMBER_DEAD | cluster::MEMBER_LEFT
                )
        },
        |_| {},
    )
    .is_empty()
    {
        registry.observer().notify();
    }
}

/// Create a new unified distributed node runtime.
///
/// # Safety
///
/// `bind_addr` must be a valid NUL-terminated C string.
#[must_use]
pub unsafe extern "C" fn hew_node_new(route_slot: u16, bind_addr: *const c_char) -> *mut HewNode {
    cabi_guard!(bind_addr.is_null(), ptr::null_mut());
    crate::node_hooks::install();

    // SAFETY: caller guarantees bind_addr points to a valid C string.
    // Portable strdup: libc::strdup does not link on Windows-MSVC.
    let bind_copy = unsafe { crate::cabi::cstr_strdup(bind_addr) };
    if bind_copy.is_null() {
        return ptr::null_mut();
    }

    let registry = Box::into_raw(Box::new(HewRegistry::default()));
    let node = Box::new(HewNode {
        route_slot,
        bind_addr: bind_copy,
        transport_ops: ptr::null(),
        transport: ptr::null_mut(),
        conn_mgr: ptr::null_mut(),
        cluster: ptr::null_mut(),
        routing_table: ptr::null_mut(),
        registry,
        state: AtomicU8::new(NODE_STATE_STOPPED),
        api_owned: false,
        bind_addr_owned: bind_copy,
        accept_stop: Arc::new(AtomicBool::new(false)),
        accept_thread: Mutex::new(None),
        dials: DialGate::default(),
        auth: PeerAuthSnapshot::unconfigured(),
    });
    let raw = Box::into_raw(node);
    remember_node(raw);
    raw
}

/// Install the per-node [`PeerAuthSnapshot`] before the node starts.
///
/// The public `NodeConfig` start and low-level callers install their snapshot
/// on a stopped node. Its admission policy cannot change once started.
///
/// # Safety
///
/// `node` must be a valid pointer returned by [`hew_node_new`].
pub(crate) unsafe fn hew_node_set_auth_snapshot(
    node: *mut HewNode,
    snapshot: PeerAuthSnapshot,
) -> c_int {
    if node.is_null() {
        set_last_error("hew_node_set_auth_snapshot: node is null");
        return -1;
    }
    // SAFETY: caller guarantees `node` is valid and stopped (unpublished).
    if unsafe { (*node).state.load(Ordering::Acquire) } != NODE_STATE_STOPPED {
        set_last_error("hew_node_set_auth_snapshot: node is not stopped");
        return -1;
    }
    // SAFETY: caller guarantees `node` is valid and unstarted.
    unsafe { (*node).auth = snapshot };
    0
}

/// Start the node runtime: transport listen, accept loop, and cluster init.
/// The first running node owns the runtime's active slot. Other low-level
/// nodes retain their own independent transports and connection managers.
///
/// # Safety
///
/// `node` must be a valid pointer returned by [`hew_node_new`].
#[no_mangle]
pub unsafe extern "C" fn hew_node_start(node: *mut HewNode) -> c_int {
    // Native embedders use the complete installed runtime. A generated
    // executable calls start_node directly, with only its linked factories.
    crate::endpoints::register_all();
    // SAFETY: the caller retains this node through the complete transaction.
    unsafe { start_node(node, None) }
}

#[expect(
    clippy::too_many_lines,
    reason = "startup rolls back each acquired resource in reverse order"
)]
unsafe fn start_node(node: *mut HewNode, plan: Option<(&[(PeerTransport, CString)], u8)>) -> c_int {
    if node.is_null() {
        set_last_error("hew_node_start: node is null");
        return -1;
    }
    let node_ptr = node;
    // SAFETY: caller guarantees node pointer is valid and unstarted.
    let current = unsafe { (*node_ptr).state.load(Ordering::Acquire) };
    if current == NODE_STATE_RUNNING {
        return 0;
    }
    if current != NODE_STATE_STOPPED {
        set_last_error("hew_node_start: node is not stopped");
        return -1;
    }

    // SAFETY: caller guarantees node pointer is valid.
    unsafe {
        (*node_ptr)
            .state
            .store(NODE_STATE_STARTING, Ordering::Release);
    }
    let mut created_transport = false;
    let mut created_cluster = false;
    let mut created_routing_table = false;
    let mut created_conn_mgr = false;
    let mut joined_cluster = false;
    let public_start = plan.is_some();
    macro_rules! fail_start {
        ($code:expr, $msg:expr) => {{
            // SAFETY: pointers belong to this node; flags track what was created in this start call.
            unsafe {
                cleanup_start_failure(
                    node_ptr,
                    created_transport,
                    created_cluster,
                    created_routing_table,
                    created_conn_mgr,
                    joined_cluster,
                )
            };
            // SAFETY: node_ptr remains live until after cleanup completes.
            unsafe { (*node_ptr).state.store(NODE_STATE_STOPPED, Ordering::Release) };
            set_last_error($msg);
            return $code;
        }};
        ($msg:expr) => {{
            let code = if public_start {
                hew_cabi::node::NodeFailure::Refused as c_int
            } else {
                -1
            };
            fail_start!(code, $msg);
        }};
    }

    // ── NodeId authority — before any allocation/listen ──
    // The per-node `PeerAuthSnapshot` is authoritative for the receiver-local
    // route slot. Reject a self-inconsistent snapshot, then reconcile the slot.
    // SAFETY: node_ptr is valid and unstarted before publication.
    let auth_validation = unsafe { (*node_ptr).auth.validate() };
    if let Err(reason) = auth_validation {
        fail_start!(reason);
    }
    // SAFETY: node_ptr is valid and unstarted before publication.
    if let Some(snapshot_route_slot) = unsafe { (*node_ptr).auth.local_route_slot() } {
        let snapshot_route_slot = snapshot_route_slot.get();
        // SAFETY: node_ptr is valid and unstarted before publication.
        let current_slot = unsafe { (*node_ptr).route_slot };
        if current_slot == 0 {
            // A low-level caller deferred the route slot to its snapshot.
            // SAFETY: unstarted node field setup before publication.
            unsafe { (*node_ptr).route_slot = snapshot_route_slot };
        } else if current_slot != snapshot_route_slot {
            // Refuse before the listener binds and before cluster/routing/connmgr
            // are created.
            fail_start!(format!(
                "hew_node_start: explicit route slot {current_slot} conflicts with the frozen local route slot \
                 {snapshot_route_slot} — refusing to listen (fail-closed)"
            ));
        }
    }

    // SAFETY: node_ptr and its frozen snapshot remain live through startup.
    let auth = unsafe { &(*node_ptr).auth };
    if let Some((addresses, allowed)) = plan {
        let transport = match listeners::bind(addresses, allowed, auth) {
            Ok(transport) => transport,
            Err(detail) => fail_start!(
                hew_cabi::node::NodeFailure::BindFailed as c_int,
                format!("Node.start: {detail}")
            ),
        };
        // SAFETY: the API owns a newly allocated node with no previous transport.
        unsafe {
            (*node_ptr).transport = transport;
            (*node_ptr).transport_ops = (*transport).ops;
        }
        created_transport = true;
    } else {
        // SAFETY: a low-level caller may have supplied a transport before start.
        let supplied = unsafe { (*node_ptr).transport };
        let kind = if supplied.is_null() {
            auth.transport()
        } else {
            // SAFETY: the caller owns this live, unstarted transport.
            let Some(kind) = (unsafe { listeners::configure(supplied, auth) }) else {
                fail_start!("hew_node_start: cannot configure supplied transport");
            };
            kind
        };
        if crate::endpoints::allowed() & crate::endpoints::bit(kind) == 0 {
            fail_start!("hew_node_start: node support disabled for requested transport");
        }
        if supplied.is_null() {
            // SAFETY: the constructor returns an owned transport pointer or null.
            let created = unsafe { crate::endpoints::create(kind, auth) };
            if created.is_null() {
                fail_start!("hew_node_start: failed to create transport");
            }
            // SAFETY: the node owns the returned allocation until stop or rollback.
            unsafe { (*node_ptr).transport = created };
            created_transport = true;
        }
        // SAFETY: the low-level caller or the factory supplied a live transport.
        let t = unsafe { &*(*node_ptr).transport };
        // SAFETY: the node is unpublished throughout setup.
        unsafe { (*node_ptr).transport_ops = t.ops };
        // SAFETY: the transport owns its operations table.
        let Some(listen) = (unsafe { t.ops.as_ref() }).and_then(|ops| ops.listen) else {
            fail_start!("hew_node_start: transport listen op missing");
        };
        // SAFETY: the transport implementation and bind_addr are valid.
        if unsafe { listen(t.r#impl, (*node_ptr).bind_addr) } < 0 {
            fail_start!("hew_node_start: transport listen failed");
        }
    }

    // SAFETY: node_ptr is valid and unstarted.
    let route_slot = unsafe { (*node_ptr).route_slot };
    // SAFETY: node_ptr is valid and unstarted.
    if unsafe { (*node_ptr).cluster }.is_null() {
        let cfg = cluster_config_from_env(route_slot);
        // SAFETY: config pointer is valid for this call.
        let new_cluster = unsafe { cluster::hew_cluster_new(&raw const cfg) };
        // SAFETY: unstarted node field setup before publication.
        unsafe { (*node_ptr).cluster = new_cluster };
        if new_cluster.is_null() {
            fail_start!("hew_node_start: failed to create cluster");
        }
        created_cluster = true;
    }

    // SAFETY: node_ptr is valid and unstarted.
    if unsafe { (*node_ptr).routing_table }.is_null() {
        // SAFETY: node_ptr is valid and unstarted.
        let (configured_routes, node_identity, session_incarnation) = unsafe {
            (
                (*node_ptr).auth.configured_node_routes(),
                (*node_ptr).auth.node_identity(),
                (*node_ptr).auth.session_incarnation(),
            )
        };
        let new_routing_table = routing::hew_routing_table_new(
            route_slot,
            node_identity,
            session_incarnation,
            &configured_routes,
        );
        // SAFETY: unstarted node field setup before publication.
        unsafe { (*node_ptr).routing_table = new_routing_table };
        if new_routing_table.is_null() {
            fail_start!("hew_node_start: failed to create routing table");
        }
        created_routing_table = true;
    }

    // SAFETY: node_ptr is valid and unstarted.
    if unsafe { (*node_ptr).conn_mgr }.is_null() {
        // SAFETY: pointers are valid for manager lifetime. The manager receives
        // this node's immutable snapshot. Cloning shares the same identity.
        let new_conn_mgr = unsafe {
            connection::connmgr_new(
                (*node_ptr).transport,
                Some(node_inbound_router),
                (*node_ptr).routing_table,
                (*node_ptr).cluster,
                route_slot,
                (*node_ptr).auth.clone(),
            )
        };
        // SAFETY: unstarted node field setup before publication.
        unsafe { (*node_ptr).conn_mgr = new_conn_mgr };
        if new_conn_mgr.is_null() {
            fail_start!("hew_node_start: failed to create connection manager");
        }
        created_conn_mgr = true;
    }

    // SAFETY: after all startup pointer initialization, read-only borrow `node` spans no `&mut`.
    let node = unsafe { &*node_ptr };

    // SAFETY: cluster pointer valid; bind_addr points to a stable strdup buffer.
    let _ = unsafe { cluster::hew_cluster_join(node.cluster, node.route_slot, node.bind_addr) };
    joined_cluster = true;

    // A restarted low-level node receives a fresh observation instance. Old
    // subscriptions retain only the closed predecessor hub.
    if !node.registry.is_null() {
        // SAFETY: this node owns its registry throughout startup.
        let registry = unsafe { &*node.registry };
        let observer = Arc::new(observation::NodeObservation::default());
        *registry.observation.lock_or_recover() = Arc::clone(&observer);
        // SAFETY: cluster was created above and belongs to the starting node.
        unsafe { &*node.cluster }.set_observer(Arc::downgrade(&observer));
    }

    // Wire the registry gossip callback so remote name events update our
    // remote_names map.
    if !node.registry.is_null() {
        // SAFETY: cluster and registry pointers are valid for the node lifetime.
        unsafe {
            cluster::hew_cluster_set_membership_callback(
                node.cluster,
                node_membership_callback,
                node_ptr.cast::<c_void>(),
            );
            // The manager borrows this canonical map until its readers, sends
            // and admission workers have joined, before node registry teardown.
            (*node.conn_mgr).registry = node.registry;
        }
    }

    if plan.is_none_or(|(addresses, _)| !addresses.is_empty()) {
        node.accept_stop.store(false, Ordering::Release);
        let stop = Arc::clone(&node.accept_stop);
        let transport = SendTransport(node.transport);
        let conn_mgr = SendConnMgr(node.conn_mgr);
        let thread_name = format!("hew-node-accept-{}", node.route_slot);
        let handle = thread::Builder::new()
            .name(thread_name)
            .spawn(move || accept_loop(transport, conn_mgr, stop.as_ref()));
        if let Ok(h) = handle {
            let mut guard = node.accept_thread.lock_or_recover();
            *guard = Some(h);
        } else {
            fail_start!("hew_node_start: failed to spawn accept thread");
        }
    }

    node.dials.open();
    node.state.store(NODE_STATE_RUNNING, Ordering::Release);
    // Atomically check-and-set CURRENT_NODE under write lock to avoid
    // the TOCTOU race where two threads both read 0 and both try to set.
    with_current_node(|guard| {
        if *guard == 0 {
            *guard = node_ptr as usize;
            crate::pid::hew_pid_set_local_node(node.route_slot);
        }
    });
    // Announce pre-start publications only after releasing the node write lock.
    names::publish_all();

    // Drive the SWIM failure detector: a periodic ticker that calls
    // hew_cluster_tick every protocol period, issuing PING/PING_REQ probes and
    // escalating ALIVE→SUSPECT→DEAD. Without it, failure detection is inert.
    // The ticker is stopped and joined in hew_node_stop before the cluster /
    // conn_mgr it touches are freed (see the teardown ordering below).
    // SAFETY: node is RUNNING with a live cluster + conn_mgr at this point.
    if !unsafe { crate::swim_driver::start_swim_driver(node_ptr) } {
        // A failed ticker spawn is not fatal to the node (gossip + the
        // connection-event SUSPECT path still work), but it means active
        // failure detection is degraded. Record it; do not fail the start.
        set_last_error("hew_node_start: SWIM failure-detector ticker failed to start");
    }

    0
}

/// How long node stop waits for departure sends before it cancels peer IO.
/// A peer that stopped reading may exhaust the transport's buffers; the
/// cancellation then ends a blocked send without waiting for that peer.
const LEAVE_ANNOUNCE_WAIT: std::time::Duration = std::time::Duration::from_millis(250);

/// Mark this node LEFT and send that state to every connected peer.
///
/// The sends run on their own thread because each may block on a peer that
/// stopped reading. Stop waits at most [`LEAVE_ANNOUNCE_WAIT`] here, then
/// cancels peer IO and joins the returned thread before freeing the manager.
fn announce_leave(node: &HewNode) -> Option<JoinHandle<()>> {
    if node.cluster.is_null() {
        return None;
    }
    // SAFETY: the stopping node owns its cluster until teardown frees it.
    unsafe { cluster::hew_cluster_leave(node.cluster) };
    if node.conn_mgr.is_null() {
        return None;
    }
    let manager = node.conn_mgr as usize;
    let (sent, done) = std::sync::mpsc::channel();
    let announcer = thread::Builder::new()
        .name("hew-node-leave".into())
        .spawn(move || {
            // SAFETY: node stop joins this thread before it frees the manager.
            unsafe { connection::hew_connmgr_announce_leave(manager as *mut HewConnMgr) };
            let _ = sent.send(());
        })
        .ok()?;
    let _ = done.recv_timeout(LEAVE_ANNOUNCE_WAIT);
    Some(announcer)
}

/// Take a stopping node's pending calls under the current-node lock, which
/// call setup holds while it checks that the node runs and registers, and
/// fail them once the lock is released, so no waker runs under it. `retire`
/// runs under the same lock.
fn sweep_pending_calls(node: *mut HewNode, retire: impl FnOnce(&mut usize)) {
    let stranded = with_current_node(|guard| {
        let taken = (*guard == node as usize)
            .then(reply_table_opt)
            .flatten()
            // SAFETY: the caller owns the node until its stop returns.
            .map(|table| table.take_for_manager(unsafe { (*node).conn_mgr }));
        retire(guard);
        taken
    });
    if let Some(stranded) = stranded {
        ReplyRoutingTable::fail_taken(stranded);
    }
}

/// Stop the node runtime.
///
/// # Safety
///
/// `node` must be a valid pointer returned by [`hew_node_new`].
pub unsafe extern "C" fn hew_node_stop(node: *mut HewNode) -> c_int {
    if node.is_null() {
        set_last_error("hew_node_stop: node is null");
        return -1;
    }
    let node_ptr = node;
    // Hold the node registry list across teardown so actor-free cleanup cannot
    // race with cluster deallocation. The `.access()` closure spans the
    // entire teardown body; `unregister_actor_names` (called from actor-free
    // paths) also acquires KNOWN_NODES and will block here until teardown
    // completes.
    with_known_nodes(|_known_nodes| {
        {
            // SAFETY: caller guarantees `node_ptr` is valid; worker threads are
            // still running until the joins below complete, so borrow shared only.
            let node = unsafe { &*node_ptr };
            if node.state.load(Ordering::Acquire) == NODE_STATE_STOPPED {
                return 0;
            }

            node.state.store(NODE_STATE_STOPPING, Ordering::Release);
            if let Some(rt) = crate::runtime::rt_current_opt() {
                rt.monitors.drain_remote_observations_for_shutdown();
            }

            // Close admission before draining completed replies. Pending calls retain
            // their observations until completion or the existing drain ceiling.
            let inbound_active_arc = if node.conn_mgr.is_null() {
                None
            } else {
                // SAFETY: node owns this connection manager until teardown completes.
                unsafe { connection::hew_connmgr_close_inbound_spawn(node.conn_mgr) };
                // SAFETY: conn_mgr is valid here and remains live until after the drain.
                unsafe { connection::hew_connmgr_inbound_ask_active(node.conn_mgr) }
            };
            #[cfg(test)]
            inbound::NODE_STOP_INBOUND_DRAIN_HOOK.hit();
            drain_inbound_requests(inbound_active_arc.as_ref());
            if !node.conn_mgr.is_null() {
                // SAFETY: the node still owns its manager. Admission is closed, and
                // cancellation drops pending request/reply owners without a worker.
                unsafe { (*node.conn_mgr).inbound_asks.cancel_all() };
            }
            // The drain let accepted requests finish, and the calls they waited
            // on take their answers. A peer that learns of the leave refuses
            // what it has not yet served, so settle this node's pending calls
            // first: whatever a peer answers from here, the caller sees the
            // dropped connection. Calls start only while the node runs and
            // register under the current-node lock, so none registers after the sweep.
            sweep_pending_calls(node_ptr, |_| {});
            // Replies are flushed; tell peers this node is leaving while their
            // connections still carry frames, so they record LEFT, not a crash.
            let leave = announce_leave(node);
            #[cfg(test)]
            inbound::NODE_STOP_AFTER_LEAVE_HOOK.hit();

            {
                // A router still preparing a rejection may outlive the drain
                // ceiling. This barrier finishes publication before freeing its
                // manager; later replies observe shutdown without dereferencing it.
                // Setups that a reconnect resumes or an accepted link request
                // opens do not wait for the node to run; fail any that
                // registered since the sweep above.
                sweep_pending_calls(node_ptr, |guard| {
                    if !node.conn_mgr.is_null() {
                        // SAFETY: node owns this connection manager until teardown completes.
                        unsafe { connection::hew_connmgr_mark_stopping(node.conn_mgr) };
                    }
                    if *guard == node_ptr as usize {
                        *guard = 0;
                    }
                });
            }
            // Admission is closed: wake every thread still blocked on a peer (the
            // accept thread mid-handshake, a seed dial, a caller's dial, a probe
            // send) so the waits below wait only on local work.
            #[cfg(test)]
            inbound::NODE_STOP_BEFORE_CANCEL_HOOK.hit();
            node.dials.close();
            // SAFETY: the node still owns its manager; it is freed below.
            unsafe { connection::hew_connmgr_cancel_io(node.conn_mgr) };
            #[cfg(test)]
            inbound::NODE_STOP_AFTER_CANCEL_HOOK.hit();
            // A caller's dial uses the transport and manager until it returns.
            node.dials.wait_for_idle();
            if let Some(leave) = leave {
                crate::util::report_join_panic("hew node leave announcement", leave.join());
            }
            stop_node_accept_thread(node);

            // Stop and JOIN the SWIM ticker before freeing the cluster / conn_mgr
            // it dereferences each period. The join is the lifetime barrier: once
            // it returns, the ticker thread has fully exited and cannot race the
            // teardown of node resources below.
            crate::swim_driver::stop_swim_driver(node_ptr);

            // Remove this node's published names from the local registry before the
            // cluster state is torn down. Remote nodes drop cached names when the
            // membership callback observes this node leaving or dying.
            // SAFETY: `node` is valid for the duration of hew_node_stop, and KNOWN_NODES
            // serialization above prevents concurrent actor cleanup from racing this teardown.
            unsafe { unregister_local_names_for_node(node) };
        }

        // All worker threads (leave announcer, accept thread, SWIM ticker) have joined.
        // SAFETY: `node_ptr` is valid, worker threads have joined, and no `&HewNode` borrow lives here.
        unsafe {
            if !(*node_ptr).conn_mgr.is_null() {
                #[cfg(test)]
                NODE_STOP_BEFORE_CONNMGR_FREE_HOOK.hit();
                connection::hew_connmgr_free((*node_ptr).conn_mgr);
                (*node_ptr).conn_mgr = ptr::null_mut();
            }

            if !(*node_ptr).routing_table.is_null() {
                routing::hew_routing_table_free((*node_ptr).routing_table);
                (*node_ptr).routing_table = ptr::null_mut();
            }

            if !(*node_ptr).cluster.is_null() {
                cluster::hew_cluster_free((*node_ptr).cluster);
                (*node_ptr).cluster = ptr::null_mut();
            }

            if !(*node_ptr).transport.is_null() {
                let transport = &*(*node_ptr).transport;
                if let Some(ops) = transport.ops.as_ref() {
                    if let Some(destroy_fn) = ops.destroy {
                        destroy_fn(transport.r#impl);
                    }
                }
                let _ = Box::from_raw((*node_ptr).transport);
                (*node_ptr).transport = ptr::null_mut();
                (*node_ptr).transport_ops = ptr::null();
            }

            (*node_ptr)
                .state
                .store(NODE_STATE_STOPPED, Ordering::Release);
            if !(*node_ptr).registry.is_null() {
                (&*(*node_ptr).registry).observer().finish();
            }
        }
        0
    }) // KNOWN_NODES.access
}

/// Free a node runtime and all owned resources.
///
/// # Safety
///
/// `node` must be a valid pointer returned by [`hew_node_new`].
pub unsafe extern "C" fn hew_node_free(node: *mut HewNode) {
    cabi_guard!(node.is_null());

    // SAFETY: same pointer validity contract as this function.
    let _ = unsafe { hew_node_stop(node) };
    forget_node(node);
    // SAFETY: caller surrenders ownership of node pointer.
    let mut node = unsafe { Box::from_raw(node) };

    if !node.registry.is_null() {
        // SAFETY: registry was created with Box::into_raw.
        let _ = unsafe { Box::from_raw(node.registry) };
        node.registry = ptr::null_mut();
    }

    if !node.bind_addr_owned.is_null() {
        // SAFETY: bind_addr_owned was allocated via cstr_strdup's sized-block allocation.
        unsafe { crate::mem::buf_free(node.bind_addr_owned.cast::<c_void>()) };
        node.bind_addr_owned = ptr::null_mut();
        node.bind_addr = ptr::null();
    }
}

unsafe fn register_location(
    node: &HewNode,
    name: *const c_char,
    location: Location,
) -> Option<Arc<observation::NodeObservation>> {
    if node.registry.is_null() {
        return None;
    }
    // SAFETY: the caller lends a valid C name and pins this node.
    let key = unsafe { CStr::from_ptr(name) }
        .to_string_lossy()
        .into_owned();
    // SAFETY: the node owns its canonical registry.
    let reg = unsafe { &*node.registry };
    let mut names = reg.remote_names.lock_or_recover();
    // Terminal cleanup takes this same map after publishing terminal state.
    // Checking liveness under it prevents a completed actor/control from
    // acquiring a name after its exact retirement pass.
    let live = match location.target() {
        crate::node_identity::Target::Direct(serial) => {
            crate::lifetime::live_actors::identity_of_serial(serial.get())
                .is_some_and(|actor| names::live(actor.token()))
        }
        crate::node_identity::Target::Role(token) => {
            crate::lifetime::local_handles::carried_role(token.get()).is_some_and(names::live)
        }
    };
    if !live {
        return None;
    }

    if names.get(&key) == Some(&location) {
        return None;
    }
    let displaced = names.insert(key.clone(), location).filter(|previous| {
        previous.node() == location.node() && previous.incarnation() == location.incarnation()
    });

    // Propagate to cluster gossip so remote nodes learn about this actor.
    if !node.cluster.is_null() {
        let abi_location = HewLocation::from(location);
        // SAFETY: cluster pointer is valid while the node is alive.
        unsafe { cluster::hew_cluster_registry_add(node.cluster, name, &raw const abi_location) };
    }
    drop(names);
    if !node.conn_mgr.is_null() {
        // SAFETY: connection manager pointer is valid while the node is alive.
        unsafe {
            connection::hew_connmgr_broadcast_registry_gossip_displaced(
                node.conn_mgr,
                &key,
                location,
                displaced,
                true,
            );
        }
    }

    Some(reg.observer())
}

unsafe fn remove_location(
    node: &HewNode,
    name: *const c_char,
    expected: Location,
) -> Option<Arc<observation::NodeObservation>> {
    if node.registry.is_null() {
        return None;
    }

    // SAFETY: name was checked non-null and is a valid C string by caller contract.
    let key = unsafe { CStr::from_ptr(name) }
        .to_string_lossy()
        .into_owned();
    // SAFETY: registry pointer was allocated in hew_node_new and freed in hew_node_free.
    let reg = unsafe { &*node.registry };
    let mut names = reg.remote_names.lock_or_recover();
    // The native registry may also have learned this name from another
    // origin. Closing a local publication cannot withdraw that location.
    if names.get(&key) != Some(&expected) {
        return None;
    }
    let removed_location = names.remove(&key)?;
    // Propagate removal to cluster gossip.
    if !node.cluster.is_null() {
        let abi_location = HewLocation::from(removed_location);
        // SAFETY: cluster pointer is valid while the node is alive.
        unsafe {
            cluster::hew_cluster_registry_remove(node.cluster, name, &raw const abi_location);
        };
    }
    drop(names);
    if !node.conn_mgr.is_null() {
        // SAFETY: connection manager pointer is valid while the node is alive.
        unsafe {
            connection::hew_connmgr_broadcast_registry_gossip(
                node.conn_mgr,
                &key,
                removed_location,
                false,
            );
        }
    }

    Some(reg.observer())
}

/// Look up an exact actor location by name.
///
/// # Safety
///
/// - `node` must be valid.
/// - `name` must be a valid NUL-terminated C string.
/// - `out` must be writable when non-null. It is written only on success.
pub unsafe extern "C" fn hew_node_lookup_location(
    node: *mut HewNode,
    name: *const c_char,
    out: *mut HewLocation,
) -> c_int {
    cabi_guard!(node.is_null() || name.is_null() || out.is_null(), -1);
    // SAFETY: caller guarantees node pointer validity.
    let node = unsafe { &*node };
    if node.registry.is_null() {
        return -1;
    }
    // SAFETY: name is non-null and valid by caller contract.
    let key = unsafe { CStr::from_ptr(name) }
        .to_string_lossy()
        .into_owned();
    // SAFETY: registry pointer was allocated in hew_node_new and freed in hew_node_free.
    let reg = unsafe { &*node.registry };
    let map = reg.remote_names.lock_or_recover();
    let Some(location) = map.get(&key).copied() else {
        return -1;
    };
    // SAFETY: caller guarantees `out` is writable.
    unsafe { out.write(HewLocation::from(location)) };
    0
}

/// A decoded inbound request wrapper this node owns until an actor accepts
/// it. Every path that does not deliver it releases its fields.
struct InboundRequest {
    delivery: crate::call_metadata::DeliveryContext,
    wrapper: *mut c_void,
    size: usize,
    drop: crate::xnode_serial::DropThunk,
    codec: crate::xnode_serial::ThunkPair,
}

impl InboundRequest {
    /// # Safety
    /// `codec` is a registered request codec for the frame's target member.
    unsafe fn decode(
        codec: crate::xnode_serial::ThunkPair,
        payload: &[u8],
        delivery: crate::call_metadata::DeliveryContext,
    ) -> Option<Self> {
        if !delivery.metadata.compatible() {
            return None;
        }
        let drop = codec.drop?;
        let mut size = 0;
        // SAFETY: the codec borrows the frame bytes for this synchronous decode.
        let wrapper =
            unsafe { (codec.deserialize)(payload.as_ptr(), payload.len(), &raw mut size) };
        (!wrapper.is_null()).then_some(Self {
            delivery,
            wrapper,
            size,
            drop,
            codec,
        })
    }

    /// Start an owned request through the same non-blocking admission as local calls.
    #[expect(
        clippy::too_many_arguments,
        reason = "the decoded request retains its exact remote admission"
    )]
    fn ask_start(
        mut self,
        token: crate::lifetime::local_handles::HewLocalPidId,
        msg_type: i32,
        reply: Option<&crate::xnode_serial::ThunkPair>,
        caller: crate::actor_caller::HewCallerStamp,
        waker: &crate::wake::HewWaker,
        deadline: crate::request_deadline::RequestDeadline,
        admission: service::RemoteAdmission,
        kind: crate::request_state::RequestKind,
    ) -> *mut crate::actor_call_native::HewActorCall {
        let wrapper = std::mem::replace(&mut self.wrapper, ptr::null_mut());
        let (size, drop) = (self.size, self.drop);
        // SAFETY: the operation owns the fields on every outcome and retains the waker.
        unsafe {
            crate::actor_call_native::actor_call_new(
                token,
                msg_type,
                wrapper,
                size,
                drop,
                reply.map_or(0, |reply| reply.size),
                reply.and_then(|reply| reply.drop),
                waker,
                deadline.raw(),
                kind,
                None,
                None,
                caller,
                ptr::null(),
                crate::platform::host_io::RemoteAdmissionSlot::from_native(Some(admission)),
                self.codec.layout,
                reply.map_or(ptr::null(), |reply| reply.layout),
                std::mem::take(&mut self.delivery),
            )
        }
    }

    /// Take and encode a ready reply, consuming the operation and its owned fields.
    unsafe fn ask_take(
        operation: *mut crate::actor_call_native::HewActorCall,
        reply: &crate::xnode_serial::ThunkPair,
        status: i32,
    ) -> Result<Vec<u8>, AskError> {
        let mut value = vec![0_u8; reply.size];
        let mut rejected = ptr::null_mut();
        let status = if status < 0 {
            AskError::ActorStopped as i32
        } else {
            // SAFETY: the operation is ready and the output holds its reply size.
            unsafe {
                crate::actor_call_native::hew_actor_call_take(
                    operation,
                    value.as_mut_ptr().cast(),
                    &raw mut rejected,
                )
            }
        };
        // SAFETY: the operation is released once after its take; a refused
        // request comes back as its envelope, whose release drops its fields.
        unsafe {
            crate::actor_call_native::hew_actor_call_free(operation);
            if !rejected.is_null() {
                crate::mailbox::hew_msg_envelope_release(rejected);
            }
        }
        if status != AskError::None as i32 {
            return Err(ask_error_from_code(status).unwrap_or(AskError::ActorStopped));
        }
        if reply.size == 0 {
            return Ok(Vec::new());
        }
        let mut len = 0;
        // SAFETY: `value` holds the member's reply, read by its codec.
        let bytes = unsafe { (reply.serialize)(value.as_ptr().cast(), &raw mut len) };
        if let Some(drop) = reply.drop {
            // SAFETY: the reply's owned fields are released exactly once.
            unsafe { drop(value.as_mut_ptr().cast()) };
        }
        if bytes.is_null() {
            return Err(AskError::EncodeFailed);
        }
        // SAFETY: the codec returned `len` bytes it transfers to this caller.
        let encoded = unsafe { std::slice::from_raw_parts(bytes, len) }.to_vec();
        // SAFETY: bytes came from the codec's serializer allocation.
        unsafe { crate::xnode_serial::hew_ser_free_bytes(bytes) };
        Ok(encoded)
    }
}

impl Drop for InboundRequest {
    fn drop(&mut self) {
        // SAFETY: an undelivered wrapper still owns its fields and bytes.
        unsafe {
            if !self.wrapper.is_null() {
                (self.drop)(self.wrapper);
                crate::mem::buf_free(self.wrapper);
            }
        }
    }
}
