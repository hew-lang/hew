// native-only: reader thread model requires OS threads; not available on WASM
//! Per-connection transport actors for the Hew runtime.
//!
//! Each connection actor owns a transport connection handle and runs a
//! dedicated reader thread for inbound messages.
//!
//! # Architecture
//!
//! ```text
//! ConnectionManager
//!   ├── ConnectionActor[0] ─── reader thread ─── transport recv
//!   ├── ConnectionActor[1] ─── reader thread ─── transport recv
//!   └── ConnectionActor[N] ─── reader thread ─── transport recv
//! ```
//!
//! Each `ConnectionActor` has:
//! - A transport connection ID
//! - A reader thread that calls `recv` and routes to local actors
//! - Heartbeat tracking (last activity timestamp)
//! - Connection state (connecting, active, draining, closed)
//!
//! # C ABI
//!
//! - [`hew_connmgr_new`] — Create a connection manager.
//! - [`hew_connmgr_free`] — Destroy a connection manager.
//! - [`hew_connmgr_add`] — Add a connection (spawns reader thread).
//! - [`hew_connmgr_remove`] — Remove and close a connection.
//! - [`hew_connmgr_count`] — Number of active connections.

use std::collections::HashMap;
use std::ffi::c_int;
use std::sync::atomic::{AtomicBool, AtomicI32, AtomicU32, AtomicU64, AtomicUsize, Ordering};
use std::sync::{Arc, Condvar, Mutex};
use std::thread::{self, JoinHandle};

use crate::cluster::HewCluster;
use crate::lifetime::poison_safe::PoisonSafe;
use crate::node_identity::NodeId;
use crate::node_signer::PublicKey;
use crate::peer_binding::{LiveClaim, PeerAuthSnapshot, PeerCredential};
use crate::routing::HewRoutingTable;
use crate::transport::HewTransport;
use crate::util::{CondvarExt, MutexExt};

pub(crate) use channel::expire_workload_channels;
pub(crate) use channel::ChannelError;
use channel::ChannelProtection;

mod admission;
mod channel;
#[cfg(feature = "quic")]
pub(crate) use channel::register_mesh_evidence;
mod control;
#[cfg(feature = "fuzzing")]
pub(crate) mod fuzz_fixture;
mod gossip;
mod handshake;
mod identity_claim;
pub(crate) use identity_claim::expire_refuting_claims;
#[cfg(test)]
pub(crate) use identity_claim::install_published_peer_for_test;
mod manager;
mod outbox;
pub(crate) use outbox::Queued;
mod peer;
mod reader;
mod reconnect;
mod relay;
pub(crate) use reconnect::{add_dialled_connection, start_seed};
#[cfg(test)]
pub(crate) use reconnect::{
    install_stand_in_for_test, reconnect_successor_for_test, reconnect_targets_for_test,
};
#[cfg(test)]
pub(crate) use relay::{
    OpenEnd as RelayOpenEnd, OpenPoint as RelayOpenPoint, OpenProbe as RelayOpenProbe,
    OPEN_PROBE as RELAY_OPEN_PROBE,
};
mod send;
mod swim;
mod transport;
use transport::ConnectionTransport;

#[cfg(test)]
pub(crate) use admission::admission_script;
pub use admission::*;
#[cfg(test)]
pub(crate) use channel::ChannelRefusal;
pub(crate) use gossip::*;
pub(crate) use handshake::*;
#[cfg(test)]
pub(crate) use identity_claim::{commit_order_for_test, peer_connection_view, PeerConnectionView};
pub use manager::*;
pub(crate) use peer::*;
pub use send::*;
pub(crate) use swim::*;

// ── Connection states ──────────────────────────────────────────────────

/// Connection is being established.
pub const CONN_STATE_CONNECTING: i32 = 0;
/// Connection is active and ready for I/O.
pub const CONN_STATE_ACTIVE: i32 = 1;
/// Connection is draining (no new sends, waiting for in-flight messages).
/// Currently recognized by the state machine but not automatically entered
/// during shutdown — callers must set this state explicitly.
pub const CONN_STATE_DRAINING: i32 = 2;
/// Connection is closed.
pub const CONN_STATE_CLOSED: i32 = 3;

/// A signer, its proof and the largest enrolment, with room for the framing.
const MAX_HANDSHAKE_BYTES: usize = 16 * 1024;
const HANDSHAKE_CONTEXT: &[u8] = b"hew-node-admission-v2";
const HEW_FEATURE_SUPPORTS_GOSSIP: u32 = 1 << 1;
// Bit 2 (HEW_FEATURE_SUPPORTS_REMOTE_SPAWN) is reserved; not advertised until a
// bootstrap-based remote-spawn path is implemented.
// Bit 3 was the v2 ask-rejection capability and is retired, not reused;
// replies now always carry status.
// Required cluster protocol bit: both ends must advertise it to settle
// admission through the responder's commit (`handshake::send_commit`); peers
// lacking it are refused with no fallback.
pub(crate) const HEW_FEATURE_RESPONDER_COMMIT: u32 = 1 << 4;
// Service offers are acknowledged per peer session and closed grants are
// retracted with `CTRL_SERVICE_RETRACT`. Both ends must set this bit.
const HEW_FEATURE_SUPPORTS_SERVICE_SESSIONS: u32 = 1 << 5;
// Both ends use the extended DOWN payload when this bit is advertised.
const HEW_FEATURE_SUPPORTS_TERMINAL_FAULT: u32 = 1 << 6;
// The peer follows wait-cycle probes (`wait-probe` envelopes) after requests.
const HEW_FEATURE_SUPPORTS_WAIT_PROBES: u32 = 1 << 7;
// Service grants carry a length-delimited structural contract.
pub(crate) const HEW_FEATURE_STRUCTURAL_CONTRACTS: u32 = 1 << 8;
// The peer can acquire and release named grants directly.
pub(crate) const HEW_FEATURE_LOOKUP: u32 = 1 << 9;
// The peer reads the reason text after a refused call's status.
const HEW_FEATURE_REFUSAL_REASONS: u32 = 1 << 10;
const MAX_REGISTRY_GOSSIP_FLUSH_EVENTS: usize = 64;

/// Ceiling on retry ATTEMPTS for a parked registry-gossip flush (finding:
/// unbounded retries). After this many failed drains the parked frames are
/// dropped with a loud diagnostic — fail-closed name loss on a connection
/// whose sends persistently fail (it is about to be torn down anyway) beats
/// an unbounded retry stream.
const MAX_REGISTRY_FLUSH_RETRY_ATTEMPTS: u32 = 8;
const FNV1A32_OFFSET_BASIS: u32 = 2_166_136_261;
const FNV1A32_PRIME: u32 = 16_777_619;

const RECONNECT_DEFAULT_MAX_RETRIES: u32 = 5;
const RECONNECT_INITIAL_BACKOFF_MS: u64 = 1_000;
const RECONNECT_MAX_BACKOFF_MS: u64 = 30_000;
/// A seed is configured to be there, so its worker never gives up and never
/// waits longer than this between attempts: the wait is what a cluster spends
/// apart after its seed is back.
const SEED_MAX_BACKOFF_MS: u64 = 2_000;
const RECONNECT_SLEEP_SLICE_MS: u64 = 100;
const RECONNECT_JITTER_MIN_PERCENT: u64 = 90;
const RECONNECT_JITTER_MAX_PERCENT: u64 = 110;

// ── Connection actor ───────────────────────────────────────────────────

/// Checked protocol handshake exchanged before actor traffic.
#[derive(Debug, Clone, PartialEq, Eq)]
struct HewHandshake {
    protocol_version: u16,
    schema_hash: u32,
    feature_flags: u32,
    node_id: NodeId,
    session_incarnation: u32,
    /// The key as the peer sent it: `authenticate` returns it checked.
    signer: Vec<u8>,
    proof: Vec<u8>,
    enrollment: Vec<u8>,
}

impl HewHandshake {
    /// This connection's TLS exporter and the canonical public record, whose
    /// proof is empty while it is signed or checked.
    fn signing_input(&self, exporter: &[u8; 32]) -> Vec<u8> {
        let mut unsigned = self.clone();
        unsigned.proof.clear();
        let mut message = exporter.to_vec();
        message.extend_from_slice(&unsigned.serialize());
        message
    }

    fn sign(
        &mut self,
        signer: &crate::node_signer::NodeSigner,
        exporter: &[u8; 32],
    ) -> std::io::Result<()> {
        self.signer = signer.public().as_bytes().to_vec();
        self.proof = signer.sign(HANDSHAKE_CONTEXT, &self.signing_input(exporter))?;
        Ok(())
    }

    /// The peer's key, once its identity follows from the key and the key
    /// signed this record on this connection.
    fn authenticate(&self, exporter: &[u8; 32]) -> Option<PublicKey> {
        let key = PublicKey::try_from(self.signer.as_slice()).ok()?;
        (self.node_id == NodeId::from_signer(&key)
            && key.verify(
                HANDSHAKE_CONTEXT,
                &self.signing_input(exporter),
                &self.proof,
            ))
        .then_some(key)
    }

    fn serialize(&self) -> Vec<u8> {
        crate::node_protocol_generated::NodeHandshake {
            protocol_version: self.protocol_version,
            schema_hash: self.schema_hash,
            feature_flags: self.feature_flags,
            node: self.node_id.to_bytes().to_vec(),
            incarnation: self.session_incarnation,
            signer: self.signer.clone(),
            proof: self.proof.clone(),
            enrollment: self.enrollment.clone(),
        }
        .encode(hew_codec::Format::Cbor)
    }

    fn deserialize(buf: &[u8]) -> Result<Self, HandshakeRefusal> {
        use HandshakeRefusal::Malformed;
        if buf.len() > MAX_HANDSHAKE_BYTES {
            return Err(Malformed);
        }
        let wire =
            crate::node_protocol_generated::NodeHandshake::decode(hew_codec::Format::Cbor, buf)
                .map_err(|_| Malformed)?;
        // Name the version before judging fields another version may size
        // differently.
        if wire.protocol_version != u16::from(crate::envelope::WIRE_VERSION) {
            return Err(HandshakeRefusal::Version(wire.protocol_version));
        }
        let node: [u8; 16] = wire.node.try_into().map_err(|_| Malformed)?;
        if node == [0; 16]
            || wire.incarnation == 0
            || wire.signer.len() != hew_signature::PUBLIC_KEY_LEN
            || wire.proof.len() != hew_signature::SIGNATURE_LEN
            || wire.enrollment.len() > crate::cluster_admission::MAX_ENROLLMENT_BYTES
        {
            return Err(Malformed);
        }
        Ok(Self {
            protocol_version: wire.protocol_version,
            schema_hash: wire.schema_hash,
            feature_flags: wire.feature_flags,
            node_id: NodeId::from_bytes(node),
            session_incarnation: wire.incarnation,
            signer: wire.signer,
            proof: wire.proof,
            enrollment: wire.enrollment,
        })
    }
}

/// Why a peer's handshake record was refused before authentication.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum HandshakeRefusal {
    Malformed,
    /// The peer speaks this protocol version instead.
    Version(u16),
}

/// Per-connection actor state.
///
/// Each connection actor owns a transport connection handle and tracks
/// connection health via heartbeat timestamps.
struct ConnectionActor {
    /// Transport connection ID (index into transport's internal array).
    conn_id: c_int,
    /// Monotonic token used to suppress stale connection-lifecycle callbacks.
    publication_token: u64,
    /// Serializes establish/remove publication for this specific connection.
    publication_sync: Arc<Mutex<()>>,
    /// Set once removal begins so delayed establish publication can abort.
    publication_removed: Arc<AtomicBool>,
    /// Pins this transport slot against manager removal/reuse while a deferred
    /// setup result is being sent. Teardown closes first, then waits for idle.
    claimed_send_lifecycle: Arc<ReaderLifecycle>,
    /// Remote node identity from handshake.
    peer_node_id: u16,
    /// Authenticated key-derived identity from the signed handshake.
    peer_identity: Option<NodeId>,
    /// Authenticated durable peer session from the signed handshake.
    peer_session_incarnation: u32,
    /// Signed by the cluster authority. Empty for unsigned region metadata.
    peer_region: Arc<str>,
    /// Remote capability bitfield from handshake.
    peer_feature_flags: u32,
    /// The authenticated credential this connection presented.
    /// `Some` once admission binds it to the claimed `NodeId`; `None` before
    /// then. Used as part of the exact-owner key
    /// `(credential, conn_id, publication_token)` for claim publish/retire.
    credential: Option<PeerCredential>,
    /// Current connection state.
    state: AtomicI32,
    /// Monotonic timestamp (ms) of last successful send or recv.
    last_activity_ms: Arc<AtomicU64>,
    /// The channel every frame on this connection passes through; fixed at
    /// admission and shared with the reader and claimed senders.
    channel: Arc<ChannelProtection>,
    /// Handle to the reader thread (if running).
    reader_handle: Option<JoinHandle<()>>,
    /// Signal to stop the reader thread.
    reader_stop: Arc<AtomicI32>,
    /// The same-credential `Published` claim this admission superseded at
    /// reserve time, if any. Stashed here (in addition to
    /// the admission thread's local copy) so `hew_connmgr_remove` can restore
    /// it when it aborts a still-`Reserved` reservation — the
    /// remove-before-publication path, where `publish_connection_established`
    /// early-returns on `publication_removed` and would otherwise leave the
    /// reservation dangling and the reader parked in the admission wait until
    /// the `CLAIM_RESERVE_WAIT_MS` backstop. Consumed at most once: the
    /// remove-side abort is guarded by the exact `(conn_id, token, Reserved)`
    /// owner check, so a published or superseded claim never restores from it.
    superseded_claim: Mutex<Option<LiveClaim>>,
    /// The highest local incarnation at which this connection's peer was
    /// answered for burying this node (see `swim::claim_burial_answer`).
    burial_answered: AtomicU64,
    /// Optional reconnect settings for this connection.
    reconnect: Option<ReconnectSettings>,
    /// Transport pointer for defense-in-depth close in `Drop`.
    ///
    /// Null for test-only actors created without a manager; [`close_transport_conn`]
    /// is null-safe so drop is unconditionally safe.
    transport: ConnectionTransport,
    /// Accept-span context captured at admission for `SPAN_IO_RECV` parenting.
    accept_span: Option<crate::tracing::IoAcceptSpan>,
    /// Exactly-once close ownership for this connection's transport handle.
    ///
    /// Shared by `Arc` so a caller that loses the claim can still wait for the
    /// winner's close to land after the actor has been unlinked and dropped.
    transport_close: Arc<TransportClose>,
}

// ── Connection manager ─────────────────────────────────────────────────

/// Manages a dynamic set of connection actors.
///
/// Replaces the fixed `[c_int; 64]` array in [`crate::node::HewNode`]
/// with a growable `Vec` of per-connection actors.
#[derive(Debug)]
pub struct HewConnMgr {
    // native-only: ConnectionActor reader threads do not exist on WASM
    /// Active connections (protected by [`PoisonSafe`] for concurrent add/remove).
    connections: PoisonSafe<Vec<ConnectionActor>>,
    /// Transport used for I/O operations.
    pub(crate) transport: *mut HewTransport,
    /// Callback for routing inbound messages to local actors.
    /// The callback receives the complete carried semantic destination.
    inbound_router: Option<InboundRouter>,
    /// Optional shared routing table for node-id -> connection routes.
    routing_table: *mut HewRoutingTable,
    /// Optional cluster handle for SWIM connection notifications.
    cluster: *mut HewCluster,
    /// Whether automatic reconnect attempts are enabled.
    reconnect_enabled: AtomicBool,
    /// Default maximum retries for newly configured reconnecting connections.
    reconnect_max_retries: AtomicU32,
    /// Global shutdown signal shared with reconnect workers and stop-time
    /// ask-reply teardown guards.
    reconnect_shutdown: Arc<AtomicBool>,
    /// Close admission before draining inbound asks and reverse-link setup.
    /// `SeqCst` pairs this gate with the active counter's increment/re-check so
    /// every admitted owner is visible to node shutdown. Reply publication
    /// remains open until the drain completes and `reconnect_shutdown` is set.
    inbound_spawn_closed: Arc<AtomicBool>,
    /// Admitted inbound asks and reverse-link setup owners for this manager.
    pub(crate) inbound_ask_active: Arc<AtomicUsize>,
    pub(crate) inbound_asks: Arc<crate::hew_node::InboundAsks>,
    pub(crate) service_exports: Arc<crate::hew_node::service::ServiceExports>,
    /// Background reconnect worker handles.
    reconnect_workers: PoisonSafe<Vec<JoinHandle<()>>>,
    relay: relay::RelayHub,
    /// Canonical node name map, borrowed until every connection owner joins.
    pub(crate) registry: *const crate::hew_node::HewRegistry,
    /// Configured seed targets have one manager-lifetime supervisor each.
    seed_targets: PoisonSafe<Vec<String>>,
    /// Identities supervised by configured seeds cannot also arm transient retries.
    seed_identities: PoisonSafe<Vec<NodeId>>,
    /// Counts every spawned reader until its thread function fully returns.
    ///
    /// A reader can remove and drop its own [`ConnectionActor`] on an unexpected
    /// peer close. That self-drop cannot join the current thread, so the actor
    /// disappearing from `connections` is not a sufficient teardown barrier.
    /// `hew_connmgr_free` waits on this lifecycle before the manager's owner
    /// frees routing/cluster state that reader cleanup may still touch.
    reader_lifecycle: Arc<ReaderLifecycle>,
    /// Counts inbound admissions still authenticating on their own workers.
    inbound_admissions: Arc<ReaderLifecycle>,
    /// Inbound admissions in progress per source network, so one source
    /// cannot hold every admission slot.
    inbound_sources: Arc<admission::InboundSources>,
    /// Monotonic token generator for connection-lifecycle publications.
    next_publication_token: AtomicU64,
    gossip_in: AtomicU64,
    gossip_out: Arc<AtomicU64>,
    /// The node ID advertised in the handshake for this manager's node.
    /// Stored explicitly so multi-node tests (two nodes in one process) get the
    /// correct ID in their outgoing handshake even when `LOCAL_NODE_ID` refers
    /// to a different (`CURRENT_NODE`) node.
    pub(crate) local_node_id: u16,
    /// The frozen per-node peer-authentication authority this manager admits
    /// connections against. Installed from the owning node's `PeerAuthSnapshot`
    /// at construction; never the process-global `ACTIVE_*` credential statics.
    /// Concurrent managers hold independent snapshots, so there is no shared
    /// admission authority across nodes.
    pub(crate) auth: PeerAuthSnapshot,
    /// Key-derived local identity advertised by the signed handshake.
    local_identity: Option<NodeId>,
    /// Durable local session incarnation advertised by the signed handshake.
    local_session_incarnation: Option<u32>,
    /// Live `NodeId` claim table. The single serializing guard
    /// for the reserve → publish → retire window: exactly one connection may own
    /// a `NodeId`'s route + cluster token at a time. The condvar coordinates the
    /// reserve/publish handoff so a concurrent admission for the same `NodeId`
    /// waits rather than racing. Per-manager, so two concurrent nodes hold
    /// independent claim tables (a `NodeId` on node1 never collides with node2).
    pub(crate) claims: (Mutex<HashMap<NodeId, LiveClaim>>, Condvar),
    /// Encoded registry-gossip flush frames whose initial send failed, parked
    /// for retry, keyed by connection and bound to that admission's
    /// publication token. The connection-establish flush is one-shot — the
    /// drained events age out of the cluster queue after eight disseminations
    /// — so a transiently failed send would otherwise leave an
    /// already-connected peer permanently without the cluster's registered
    /// names (a lookup-unresolved loss). The connection's reader retries on
    /// its next inbound frame (SWIM keeps frames flowing, so retry latency is
    /// bounded by the protocol period); entries are dropped when the
    /// connection is removed or superseded (fail-closed: a successor's own
    /// flush carries current state). Bounded per connection at
    /// `MAX_REGISTRY_GOSSIP_FLUSH_EVENTS` frames.
    pending_registry_flush: PoisonSafe<HashMap<c_int, PendingRegistryFlush>>,
    /// Fast-path mirror of `pending_registry_flush.len()` so the per-frame
    /// reader check is one atomic load when nothing is parked.
    pending_registry_flush_count: AtomicUsize,
}

impl HewConnMgr {
    /// Wait for accepted connections to finish their publication tails, rather
    /// than merely exposing an authenticated carrier during admission.
    #[cfg(test)]
    pub(crate) fn wait_for_inbound_admissions_for_test(
        &self,
        timeout: std::time::Duration,
    ) -> bool {
        let deadline = std::time::Instant::now() + timeout;
        let mut active = self.inbound_admissions.active.lock_or_recover();
        while *active != 0 {
            let remaining = deadline.saturating_duration_since(std::time::Instant::now());
            if remaining.is_zero() {
                return false;
            }
            (active, _) = self
                .inbound_admissions
                .idle
                .wait_timeout_or_recover(active, remaining);
        }
        true
    }

    pub(crate) fn observe_counts(&self) -> (u64, u64, u64) {
        let peers = self
            .claims
            .0
            .lock_or_recover()
            .values()
            .filter(|claim| {
                claim.state == crate::peer_binding::ClaimState::Published
                    && claim.credential.is_some()
            })
            .count() as u64;
        (
            peers,
            self.gossip_in.load(Ordering::Relaxed),
            self.gossip_out.load(Ordering::Relaxed),
        )
    }

    fn record_gossip_received(&self) {
        if crate::observe::observe_hot_tier_enabled() {
            self.gossip_in.fetch_add(1, Ordering::Relaxed);
        }
    }
}

/// A parked registry-gossip flush awaiting retry (see
/// [`HewConnMgr::pending_registry_flush`]).
#[derive(Debug)]
struct PendingRegistryFlush {
    /// Publication token of the admission that parked these intents; a stale
    /// entry (token mismatch) is never consumed by a successor connection
    /// reusing the transport `conn_id`.
    token: u64,
    /// Local name intents, in original flush/broadcast order (per-
    /// connection FIFO: later registry events park BEHIND earlier unsent ones,
    /// so an ADD can never be replayed after a newer REMOVE for the same name
    /// — ordering is preserved end to end).
    intents: Vec<gossip::RegistryGossipIntent>,
    /// Failed drain attempts so far (bounded by
    /// [`MAX_REGISTRY_FLUSH_RETRY_ATTEMPTS`]).
    attempts: u32,
}

#[derive(Debug, Default)]
struct ReaderLifecycle {
    active: Mutex<usize>,
    idle: Condvar,
}

impl ReaderLifecycle {
    fn register(self: &Arc<Self>) -> ReaderLifecycleGuard {
        let mut active = self.active.lock_or_recover();
        *active = active
            .checked_add(1)
            .expect("reader lifecycle active count overflow");
        ReaderLifecycleGuard {
            lifecycle: Arc::clone(self),
        }
    }

    fn wait_for_idle(&self) {
        self.wait_below(1);
    }

    fn wait_below(&self, limit: usize) {
        let mut active = self.active.lock_or_recover();
        while *active >= limit {
            active = self.idle.wait_or_recover(active);
        }
    }
}

struct ReaderLifecycleGuard {
    lifecycle: Arc<ReaderLifecycle>,
}

impl Drop for ReaderLifecycleGuard {
    fn drop(&mut self) {
        let mut active = self.lifecycle.active.lock_or_recover();
        *active = active
            .checked_sub(1)
            .expect("reader lifecycle active count underflow");
        self.lifecycle.idle.notify_all();
    }
}

/// Which stage of its one and only close a connection's transport handle is in.
#[derive(Debug, Default, Clone, Copy, PartialEq, Eq)]
enum TransportCloseState {
    /// Nobody owns the close yet.
    #[default]
    Open,
    /// Exactly one caller has claimed the close and is inside it.
    Claimed,
    /// The claiming caller's `close_transport_conn` has returned.
    Closed,
}

/// Exactly-once close ownership for one connection's transport handle.
///
/// The handle is one-shot: closing it twice frees a freed connection. Several
/// teardown paths can reach the same connection concurrently (`remove_connection`
/// from an explicit removal, from a refusal and from a woken reader;
/// `hew_connmgr_free`; the actor's own `Drop`), so the close cannot be a flag
/// that each of them stores and then acts on — it has to be *acquired*.
///
/// [`TransportClose::claim`] is that acquisition: it succeeds for exactly one
/// caller across all of them. Every other caller must NOT close. It must,
/// however, call [`TransportClose::wait_closed`] before it drops the actor,
/// because dropping joins the reader thread and only the real close wakes a
/// reader parked in `recv()`.
#[derive(Debug, Default)]
struct TransportClose {
    state: Mutex<TransportCloseState>,
    closed: Condvar,
    /// Callers currently parked in [`TransportClose::wait_closed`] behind the
    /// owner's close. Observability only — the teardown-race tests use it to
    /// tell "the racing teardown is blocked behind the claim" apart from "the
    /// racing teardown has not arrived yet" without guessing at a sleep.
    waiters: AtomicUsize,
}

impl TransportClose {
    /// Acquire the right to close this transport handle.
    ///
    /// Returns `true` for exactly one caller, ever. A `false` return means
    /// another caller owns the close and this caller must leave the handle
    /// alone — fail closed rather than close a handle we do not own.
    fn claim(&self) -> bool {
        let mut state = self.state.lock_or_recover();
        if *state == TransportCloseState::Open {
            *state = TransportCloseState::Claimed;
            true
        } else {
            false
        }
    }

    /// Publish that the claimed close has returned, releasing every waiter.
    fn finish(&self) {
        let mut state = self.state.lock_or_recover();
        *state = TransportCloseState::Closed;
        drop(state);
        self.closed.notify_all();
    }

    /// Block until the owner's close has returned.
    ///
    /// Returns immediately when the handle was never claimed (nothing will
    /// close it) or when the close already landed.
    fn wait_closed(&self) {
        let mut state = self.state.lock_or_recover();
        self.waiters.fetch_add(1, Ordering::Release);
        while *state == TransportCloseState::Claimed {
            state = self.closed.wait_or_recover(state);
        }
        self.waiters.fetch_sub(1, Ordering::Release);
    }

    #[cfg(test)]
    fn waiters(&self) -> usize {
        self.waiters.load(Ordering::Acquire)
    }
}

#[derive(Clone, Debug)]
struct ReconnectSettings {
    target_addr: String,
    max_retries: u32,
}

#[derive(Clone, Debug)]
struct ReconnectOwner {
    node_id: NodeId,
    session_incarnation: u32,
    publication_token: u64,
}

impl ReconnectOwner {
    fn matches(&self, claim: &LiveClaim) -> bool {
        claim.state == crate::peer_binding::ClaimState::Retired
            && claim.session_incarnation == self.session_incarnation
            && claim.publication_token == self.publication_token
    }
}

#[derive(Clone, Debug)]
struct ReconnectPlan {
    predecessor: ReconnectOwner,
    target_addr: String,
    max_retries: u32,
}

/// Inbound message routing callback.
///
/// Carries the authenticated peer identity separately from reply routing.
/// `request_id` > 0 with `source_node_id` > 0 means this is an ask that expects
/// a reply. `request_id` == 0 is fire-and-forget.
/// `conn_mgr` is the manager that received the message; the callback must
/// use it to route replies so they go out on the correct connection regardless
/// of which node is stored in the process-global `CURRENT_NODE`.
type InboundRouter = unsafe extern "C" fn(
    crate::node_identity::HewLocation,
    *const std::ffi::c_char,
    *mut u8,
    usize,
    u64,
    u16,
    *mut HewConnMgr,
    crate::node_identity::HewNodeId,
    u64, // authenticated connection publication
    u64, // service grant id, zero for ordinary location requests
    i64, // absolute local request deadline, -1 when absent
    u8,  // validated request kind and admission policy
    *const crate::call_metadata::DeliveryContext,
);

// SAFETY: HewConnMgr is only accessed through C ABI functions that
// serialize access via the internal Mutex. The transport pointer is
// valid for the lifetime of the manager (caller guarantees this).
unsafe impl Send for HewConnMgr {}
// SAFETY: Access to connections is serialized by the internal Mutex.
// The transport pointer is only read through function pointer calls.
unsafe impl Sync for HewConnMgr {}

// SAFETY: ConnectionActor contains a JoinHandle (Send but not Sync)
// and AtomicI32/AtomicU64 (both Sync). Access is serialized by the
// parent HewConnMgr's Mutex.
unsafe impl Send for ConnectionActor {}

impl std::fmt::Debug for ConnectionActor {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("ConnectionActor")
            .field("conn_id", &self.conn_id)
            .field("peer_node_id", &self.peer_node_id)
            .field("peer_feature_flags", &self.peer_feature_flags)
            .field("state", &self.state.load(Ordering::Relaxed))
            .field(
                "last_activity_ms",
                &self.last_activity_ms.load(Ordering::Relaxed),
            )
            .finish_non_exhaustive()
    }
}

impl ConnectionActor {
    fn new(conn_id: c_int, channel: Arc<ChannelProtection>) -> Self {
        Self {
            conn_id,
            publication_token: 0,
            publication_sync: Arc::new(Mutex::new(())),
            publication_removed: Arc::new(AtomicBool::new(false)),
            claimed_send_lifecycle: Arc::new(ReaderLifecycle::default()),
            peer_node_id: 0,
            peer_identity: None,
            peer_session_incarnation: 0,
            peer_region: Arc::default(),
            peer_feature_flags: 0,
            credential: None,
            state: AtomicI32::new(CONN_STATE_CONNECTING),
            last_activity_ms: Arc::new(AtomicU64::new(0)),
            channel,
            reader_handle: None,
            reader_stop: Arc::new(AtomicI32::new(0)),
            superseded_claim: Mutex::new(None),
            burial_answered: AtomicU64::new(0),
            reconnect: None,
            transport: ConnectionTransport::borrowed(std::ptr::null_mut()),
            accept_span: None,
            transport_close: Arc::new(TransportClose::default()),
        }
    }

    /// Close this actor's transport connection if — and only if — this call
    /// wins the close claim.
    ///
    /// A caller that loses waits for the winner's close to land instead of
    /// closing a handle it does not own, so it is safe for it to go on and
    /// join the reader.
    ///
    /// # Safety
    ///
    /// `self.transport` must be valid (or null).
    unsafe fn close_transport(&self) {
        if self.transport_close.claim() {
            // SAFETY: caller guarantees transport pointer is valid or null.
            unsafe { close_transport_conn(self.transport.as_ptr(), self.conn_id) };
            self.transport_close.finish();
        } else {
            self.transport_close.wait_closed();
        }
    }
}

impl Drop for ConnectionActor {
    fn drop(&mut self) {
        // Signal the reader to stop first so that when the transport close
        // unblocks a blocked recv(), the reader exits via the expected-stop
        // path rather than the unexpected-drop / reconnect path.
        self.reader_stop.store(1, Ordering::Release);
        // Defense-in-depth: close the transport before joining so a reader
        // blocked inside recv() unblocks rather than hanging indefinitely.
        // Closes only if this drop wins the close claim; otherwise it waits for
        // the owner's close to land, because the join below cannot complete
        // until some close has woken the reader.
        //
        // SAFETY: self.transport is valid for the connection lifetime (set in
        // hew_connmgr_add) or null for test-only actors created without a manager.
        unsafe { self.close_transport() };
        // Wait for reader thread (best-effort).
        if let Some(handle) = self.reader_handle.take() {
            if handle.thread().id() != thread::current().id() {
                crate::util::report_join_panic("connection reader thread", handle.join());
            }
        }
    }
}

struct ConnectionInstallPublication {
    token: u64,
    sync: Arc<Mutex<()>>,
    removed: Arc<AtomicBool>,
}

enum ConnectionInstallError {
    Shutdown,
    Duplicate,
}

// ── Send wrappers for raw pointers ─────────────────────────────────────

/// Wrapper to send a `*mut HewTransport` across threads.
///
/// # Safety
///
/// The transport must be valid for the entire duration it is used
/// by the reader thread.
#[derive(Clone, Copy, Debug)]
struct SendTransport(*mut HewTransport);
// SAFETY: Transport implementations use Mutex or fd-based I/O,
// which are inherently thread-safe.
unsafe impl Send for SendTransport {}

/// Wrapper to send a `*mut HewConnMgr` across threads.
///
/// # Safety
///
/// The manager must remain valid for the lifetime of spawned reader threads.
struct SendConnMgr(*mut HewConnMgr);
// SAFETY: manager internals are synchronized and pointer validity is
// guaranteed by the manager lifecycle contract.
unsafe impl Send for SendConnMgr {}

// ── Profiler snapshot ───────────────────────────────────────────────────

/// Build a JSON array of active connections for the profiler HTTP API.
///
/// Each element: `{"conn_id":N,"peer_route_slot":N,"state":"S","last_activity_ms":"N"}`
#[cfg(feature = "profiler")]
pub fn snapshot_connections_json(mgr: &HewConnMgr) -> String {
    use std::fmt::Write as _;

    mgr.connections.access(|connections| {
        crate::util::json_array(connections.iter(), |json, c| {
            let state_val = c.state.load(Ordering::Acquire);
            let state_str = match state_val {
                CONN_STATE_CONNECTING => "connecting",
                CONN_STATE_ACTIVE => "active",
                CONN_STATE_DRAINING => "draining",
                CONN_STATE_CLOSED => "closed",
                _ => "unknown",
            };
            let last_activity = c.last_activity_ms.load(Ordering::Acquire);
            let _ = write!(
                json,
                r#"{{"conn_id":{},"peer_route_slot":{},"state":"{}","last_activity_ms":"{}"}}"#,
                c.conn_id, c.peer_node_id, state_str, last_activity,
            );
        })
    })
}

#[cfg(test)]
mod tests;

#[cfg(test)]
mod admission_proof_tests {
    use super::handshake::local_handshake;
    use crate::node_signer::NodeSigner;

    #[test]
    fn signer_proves_the_exact_record_on_one_connection() {
        let signer = NodeSigner::ephemeral().unwrap();
        let mut record = local_handshake(signer.node_id(), 1);
        record.enrollment = vec![1, 2, 3];
        record.sign(&signer, &[11; 32]).unwrap();
        assert_eq!(record.authenticate(&[11; 32]), Some(signer.public()));
        assert!(record.authenticate(&[12; 32]).is_none());
        let alterations: [fn(&mut super::HewHandshake); 9] = [
            |r| r.feature_flags ^= 1,
            |r| r.schema_hash ^= 1,
            |r| r.protocol_version ^= 1,
            |r| r.session_incarnation += 1,
            |r| r.enrollment.push(0),
            |r| r.proof.clear(),
            |r| r.signer[0] ^= 1,
            |r| r.proof[0] ^= 1,
            |r| *r.proof.last_mut().unwrap() ^= 1,
        ];
        for alter in alterations {
            let mut altered = record.clone();
            alter(&mut altered);
            assert!(altered.authenticate(&[11; 32]).is_none());
        }
        record
            .sign(&NodeSigner::ephemeral().unwrap(), &[11; 32])
            .unwrap();
        assert!(record.authenticate(&[11; 32]).is_none());
    }
}
