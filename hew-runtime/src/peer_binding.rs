//! Per-node frozen transport identity and cluster admission facts.
//!
//! Enrolment authenticates a signing key under the installed root.
//! Canonical connection claims assign receiver-local aliases and bind the
//! proved credential to its key-derived [`NodeId`] and durable session.
//!
//! # Two authorities (never one process-global that governs all nodes)
//!
//! * [`PeerAuthSnapshot`] — the **per-node** frozen authority the connection
//!   manager and transport consume. Each [`crate::hew_node::HewNode`] /
//!   [`crate::connection::HewConnMgr`] owns its own; concurrent low-level nodes
//!   never share one. Its identity material lives behind [`std::sync::Arc`], so
//!   cloning is cheap and never duplicates secret bytes.
//! * [`ConfigState`] (in [`PEER_AUTH_STATE`]) — the **public-API-only** staging
//!   area where the singleton `Node::*` builtins accumulate config before a
//!   public node exists, plus an owner-scoped lifecycle guard. No low-level
//!   `hew_node_*` path consults it.
//!
//! This module is native-only (the distributed runtime requires OS threads) and
//! feature-agnostic: it stores identity material as opaque bytes so it compiles
//! under every native feature combination, including `--no-default-features`.

use std::collections::HashMap;
use std::num::NonZeroU16;
use std::os::raw::c_int;
use std::path::PathBuf;
use std::sync::{Arc, Mutex};

use zeroize::Zeroizing;

use crate::node_identity::{NodeId, NodeSessionLease};

/// Which transport a node's credentials are interpreted for.
///
/// Self-contained (mirrors the private `hew_node::TransportSelection`) so this
/// module compiles regardless of the `quic` feature; the runtime rejects an
/// unsupported selection at start.
#[derive(Clone, Copy, Debug, Eq, PartialEq, Hash)]
pub enum TransportSelection {
    /// TCP with mutually authenticated hybrid TLS.
    Tcp,
    /// QUIC mesh with mutual SPKI-pinned TLS.
    QuicMesh,
}

/// The exact authenticated node principal held by a route claim.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum PeerCredential {
    /// A node signer admitted by the local cluster root.
    Signer([u8; 32]),
    /// A signer presented by an authenticated, allowed workload.
    Workload { signer: [u8; 32], id: String },
}

impl PeerCredential {
    /// The stable node identifier survives TLS key rotation.
    #[must_use]
    pub fn node_id(&self) -> NodeId {
        let (Self::Signer(key) | Self::Workload { signer: key, .. }) = self;
        NodeId::from_signer(key)
    }
}

/// Compact receiver-local routing alias. Slot zero is reserved for local
/// dispatch and is never a peer pin.
pub type RouteSlot = u16;

/// Exact one-to-one route-slot/credential configuration.
pub type PeerBindings = HashMap<RouteSlot, PeerCredential>;

/// Result of installing a peer pin.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum PinOutcome {
    /// A new one-to-one pin was installed.
    Inserted,
    /// The same slot/credential pair was already installed.
    Unchanged,
}

/// Invalid or conflicting peer pin.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum PeerBindingError {
    /// Route slot zero is reserved for local dispatch.
    ReservedRouteSlot,
    /// The route slot is already pinned to a different credential.
    RouteSlotAlreadyBound {
        /// Conflicting slot.
        route_slot: RouteSlot,
    },
    /// The credential is already pinned under a different route slot.
    CredentialAlreadyBound {
        /// Existing slot.
        route_slot: RouteSlot,
    },
    /// Distinct canonical credentials derived the same truncated identity.
    NodeIdCollision {
        /// Colliding identity.
        node_id: NodeId,
        /// Existing slot whose credential already derives this identity.
        route_slot: RouteSlot,
    },
}

impl std::fmt::Display for PeerBindingError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::ReservedRouteSlot => {
                formatter.write_str("route slot 0 is reserved for local dispatch")
            }
            Self::RouteSlotAlreadyBound { route_slot } => {
                write!(
                    formatter,
                    "route slot {route_slot} is already bound to another credential"
                )
            }
            Self::CredentialAlreadyBound { route_slot } => {
                write!(
                    formatter,
                    "credential is already bound to route slot {route_slot}"
                )
            }
            Self::NodeIdCollision {
                node_id,
                route_slot,
            } => write!(
                formatter,
                "credential NodeId collision with route slot {route_slot}: {node_id}"
            ),
        }
    }
}

impl std::error::Error for PeerBindingError {}

/// Structured authorization verdict — never a bare bool. Every non-`Authorized`
/// variant maps to a distinct diagnostic at the call site.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum PeerAuthz {
    /// Strict: the presented credential is bound to the selected route slot.
    Authorized(RouteSlot),
    /// The route slot has no configured credential.
    NoBindingForRoute,
    /// The presented credential is bound to a *different* route slot.
    CredentialBoundElsewhere {
        /// The route slot the credential is actually bound to.
        route_slot: RouteSlot,
    },
    /// The route slot is configured, but its credential does not match.
    CredentialMismatch,
    /// Route slot zero is reserved for local dispatch.
    InvalidRouteSlot,
    /// No credential was presented.
    MissingCredential,
}

/// Whether a `LiveClaim` is mid-admission (reserved) or established (published).
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ClaimState {
    /// An admission is in flight for this `NodeId`; a concurrent admission waits.
    Reserved,
    /// The peer reconnected at the session this node buried. Its connection
    /// carries SWIM alone, so the peer can learn of its burial and refute it;
    /// no route, membership, name or service is published for it. A
    /// refutation readmits the member and publishes the claim; otherwise the
    /// connection closes at `expires_ms` (manager clock).
    Refuting {
        /// When the connection closes if the peer has not refuted.
        expires_ms: u64,
    },
    /// The connection is established and owns this `NodeId`'s routes/tokens.
    Published,
    /// The last live connection retired; the durable session remains as a replay
    /// fence for later admissions.
    Retired,
}

impl ClaimState {
    /// Whether the claim holds a live connection to its peer: a published
    /// claim, or a buried peer's claim awaiting its refutation, whose
    /// connection carries SWIM alone.
    #[must_use]
    pub fn holds_connection(self) -> bool {
        matches!(self, Self::Published | Self::Refuting { .. })
    }
}

/// The live owner of a `NodeId` on one connection manager.
#[derive(Clone, Debug)]
pub struct LiveClaim {
    /// The authenticated credential owning this `NodeId`; `None` only under
    /// `Unverified` posture.
    pub credential: Option<PeerCredential>,
    /// Receiver-local route slot resolved from the authenticated credential.
    pub route_slot: RouteSlot,
    /// Durable session incarnation advertised by the peer.
    pub session_incarnation: u32,
    /// The transport connection id that holds this claim.
    pub conn_id: c_int,
    /// The publication token uniquely identifying this admission.
    pub publication_token: u64,
    /// Reserved (mid-admission) vs Published (established).
    pub state: ClaimState,
    /// Which end opened the connection; decides crossing dials.
    pub origin: ConnectionOrigin,
    /// The manager's admission order when this claim published; zero until it
    /// does. Admissions that began at or before it overlapped this one.
    pub published_at: u64,
    /// The order the responder committed this connection in, under the
    /// responder-commit step; zero when the pair did not negotiate it.
    pub commit_order: u64,
    /// While `Reserved`, the published connection this admission is replacing,
    /// as `(conn_id, publication_token)`: it carries the peer's traffic until
    /// the reservation publishes or aborts.
    pub superseding: Option<(c_int, u64)>,
}

impl LiveClaim {
    /// The connection the peer's traffic takes under this claim, as
    /// `(conn_id, publication_token)`: the published one, or the one a
    /// reservation is replacing.
    #[must_use]
    pub fn carrier(&self) -> Option<(c_int, u64)> {
        match self.state {
            ClaimState::Published => Some((self.conn_id, self.publication_token)),
            ClaimState::Reserved => self.superseding,
            ClaimState::Refuting { .. } | ClaimState::Retired => None,
        }
    }
}

/// Which end opened a claimed connection.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ConnectionOrigin {
    /// This node dialled the peer.
    Dialled,
    /// The peer dialled this node.
    Accepted,
    /// A relayed circuit: neither end dialled the other directly.
    Relayed,
}

/// A node’s transient TLS identity material.
///
/// Stored as opaque DER bytes behind an [`Arc`]; the `quic_mesh` layer converts
/// them to a rustls certificate/key pair at listener construction.
#[derive(Clone)]
pub struct MeshIdentityMaterial {
    inner: Arc<MeshIdentityBytes>,
}

struct MeshIdentityBytes {
    /// DER-encoded certificate chain (leaf first).
    cert_chain_der: Vec<Vec<u8>>,
    /// DER-encoded PKCS#8 private key.
    private_key_der: Arc<Zeroizing<Vec<u8>>>,
    /// The local leaf certificate's `SubjectPublicKeyInfo` (the bindable id).
    spki: Vec<u8>,
}

impl MeshIdentityMaterial {
    /// Construct from DER material and the precomputed local leaf SPKI.
    #[must_use]
    pub fn from_der(cert_chain_der: Vec<Vec<u8>>, private_key_der: Vec<u8>, spki: Vec<u8>) -> Self {
        Self::from_shared_der(
            cert_chain_der,
            Arc::new(Zeroizing::new(private_key_der)),
            spki,
        )
    }

    pub(crate) fn from_shared_der(
        cert_chain_der: Vec<Vec<u8>>,
        private_key_der: Arc<Zeroizing<Vec<u8>>>,
        spki: Vec<u8>,
    ) -> Self {
        Self {
            inner: Arc::new(MeshIdentityBytes {
                cert_chain_der,
                private_key_der,
                spki,
            }),
        }
    }

    /// DER-encoded certificate chain (leaf first).
    #[must_use]
    pub fn cert_chain_der(&self) -> &[Vec<u8>] {
        &self.inner.cert_chain_der
    }

    /// DER-encoded PKCS#8 private key.
    #[must_use]
    pub fn private_key_der(&self) -> &[u8] {
        &self.inner.private_key_der
    }

    pub(crate) fn shared_private_key(&self) -> Arc<Zeroizing<Vec<u8>>> {
        Arc::clone(&self.inner.private_key_der)
    }

    /// The local leaf certificate's `SubjectPublicKeyInfo`.
    #[must_use]
    pub fn spki(&self) -> &[u8] {
        &self.inner.spki
    }
}

impl std::fmt::Debug for MeshIdentityMaterial {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("MeshIdentityMaterial")
            .field("spki", &hex_lower(&self.inner.spki))
            .field("cert_chain_len", &self.inner.cert_chain_der.len())
            .finish_non_exhaustive()
    }
}

/// Lowercase-hex encode a byte slice.
#[must_use]
pub fn hex_lower(bytes: &[u8]) -> String {
    use std::fmt::Write as _;
    let mut s = String::with_capacity(bytes.len() * 2);
    for b in bytes {
        let _ = write!(s, "{b:02x}");
    }
    s
}

/// Staged node identity and admission facts before a public node exists.
///
/// Frozen into a [`PeerAuthSnapshot`] via [`PeerAuthConfig::snapshot`] at start.
#[derive(Clone, Debug, Default)]
pub struct PeerAuthConfig {
    /// Installed cluster-root enrollment for this transport identity.
    pub admission: Option<Arc<crate::cluster_admission::Admission>>,
    /// Receiver-local route slot advertised by this node.
    pub local_route_slot: Option<NonZeroU16>,
    /// Pinned transport selection (pinned at the first transport-sensitive op).
    pub transport: Option<TransportSelection>,
    /// Exact receiver-local route-slot/credential bindings.
    bindings: PeerBindings,
    /// Stable node signer or a fresh signer for an ephemeral replica.
    pub signer: Option<Arc<crate::node_signer::NodeSigner>>,
    /// Workload identity and peer policy, mutually exclusive with signed enrolment.
    pub workload: Option<Arc<crate::workload::Workload>>,
    /// Short-lived TLS material for locally enrolled nodes.
    pub mesh_identity: Option<MeshIdentityMaterial>,
    /// Key-derived identity for the staged stable credential.
    pub node_identity: Option<NodeId>,
    /// Stable identity path whose sibling journal owns the session counter.
    pub identity_path: Option<PathBuf>,
    /// Sticky fail-closed setup poison (a failed `load_keys` / `allow_peer`).
    pub setup_error: Option<String>,
}

impl PeerAuthConfig {
    /// Read-only access to the exact peer pins.
    #[must_use]
    pub(crate) fn bindings(&self) -> &PeerBindings {
        &self.bindings
    }

    /// Install one exact non-zero route-slot/credential pin.
    ///
    /// Repeating the same pair is idempotent. A distinct credential on the same
    /// slot, the same credential on another slot, or a derived `NodeId` collision
    /// is rejected without changing the configuration.
    ///
    /// # Errors
    ///
    /// Returns the exact one-to-one or collision violation.
    pub fn pin_peer(
        &mut self,
        route_slot: RouteSlot,
        credential: PeerCredential,
    ) -> Result<PinOutcome, PeerBindingError> {
        self.pin_peer_with_deriver(route_slot, credential, PeerCredential::node_id)
    }

    fn pin_peer_with_deriver(
        &mut self,
        route_slot: RouteSlot,
        credential: PeerCredential,
        derive: impl Fn(&PeerCredential) -> NodeId,
    ) -> Result<PinOutcome, PeerBindingError> {
        if route_slot == 0 {
            return Err(PeerBindingError::ReservedRouteSlot);
        }
        if let Some(existing) = self.bindings.get(&route_slot) {
            return if *existing == credential {
                Ok(PinOutcome::Unchanged)
            } else {
                Err(PeerBindingError::RouteSlotAlreadyBound { route_slot })
            };
        }
        if let Some((&bound_slot, _)) = self
            .bindings
            .iter()
            .find(|(_, existing)| **existing == credential)
        {
            return Err(PeerBindingError::CredentialAlreadyBound {
                route_slot: bound_slot,
            });
        }
        let node_id = derive(&credential);
        if let Some((&bound_slot, _)) = self
            .bindings
            .iter()
            .find(|(_, existing)| derive(existing) == node_id)
        {
            return Err(PeerBindingError::NodeIdCollision {
                node_id,
                route_slot: bound_slot,
            });
        }
        self.bindings.insert(route_slot, credential);
        Ok(PinOutcome::Inserted)
    }

    /// Public signing key independent of transport.
    #[must_use]
    pub fn identity_export_string(&self) -> String {
        self.signer
            .as_ref()
            .map(|s| hex_lower(&s.public()))
            .unwrap_or_default()
    }

    /// Whether the staged credentials already belong to a start transaction.
    #[must_use]
    pub fn has_staged_credentials(&self) -> bool {
        !self.bindings.is_empty() || self.signer.is_some() || self.mesh_identity.is_some()
    }

    /// Validate the *public* config before listen/allocation (D109 pre-listen).
    ///
    /// * strict-bound (`bindings` non-empty) requires a stable local credential.
    ///
    /// # Errors
    ///
    /// Returns a typed message on an invalid posture combination.
    pub fn validate_public(&self) -> Result<(), String> {
        let signer = self
            .signer
            .as_ref()
            .ok_or("Node::start: missing node signer")?;
        if Some(signer.node_id()) != self.node_identity {
            return Err("Node::start: signing identity mismatch".into());
        }
        if self.workload.is_some() {
            if self.admission.is_some() {
                return Err("Node::start: conflicting membership authorities".into());
            }
        } else {
            if self.identity_path.is_none() || self.mesh_identity.is_none() {
                return Err(
                    "Node::start: native admission requires a persistent key and TLS identity"
                        .into(),
                );
            }
            if self
                .admission
                .as_ref()
                .is_some_and(|a| a.signer() != &signer.public())
            {
                return Err(
                    "Node::start: cluster enrollment does not bind the loaded node signer".into(),
                );
            }
        }
        Ok(())
    }

    /// Freeze this staging config into a per-node [`PeerAuthSnapshot`].
    ///
    /// The `transport` defaults to TCP when unpinned (mirrors
    /// `transport_selection_from_env`'s default).
    #[must_use]
    pub fn snapshot(&self) -> PeerAuthSnapshot {
        self.snapshot_with_session(None)
    }

    /// Freeze this staging config for one public node start.
    ///
    /// When a stable credential has been loaded, this acquires and advances its
    /// exclusive session journal before any listener or claim can be published.
    ///
    /// # Errors
    ///
    /// Returns an error for inconsistent identity staging or journal failure.
    pub fn snapshot_for_start(&self) -> Result<PeerAuthSnapshot, String> {
        let session = match (self.node_identity, self.identity_path.as_deref()) {
            (Some(node_id), None) if self.workload.is_some() && self.signer.is_some() => {
                let signer = self.signer.as_ref().ok_or_else(|| {
                    "Node::start: ephemeral workload identity is missing its signer".to_string()
                })?;
                debug_assert_eq!(signer.node_id(), node_id);
                Some(Arc::new(
                    signer
                        .claim_ephemeral_session()
                        .map_err(|error| format!("Node::start: {error}"))?,
                ))
            }
            (None, None) => None,
            (Some(node_id), Some(path)) => Some(Arc::new(
                NodeSessionLease::acquire(path, node_id)
                    .map_err(|error| format!("Node::start: {error}"))?,
            )),
            _ => {
                return Err(
                    "Node::start: loaded identity is missing its identity path (fail-closed)"
                        .to_string(),
                );
            }
        };
        Ok(self.snapshot_with_session(session))
    }

    fn snapshot_with_session(
        &self,
        session_lease: Option<Arc<NodeSessionLease>>,
    ) -> PeerAuthSnapshot {
        PeerAuthSnapshot {
            inner: Arc::new(SnapshotInner {
                admission: self.admission.clone(),
                local_route_slot: self.local_route_slot,
                transport: self.transport.unwrap_or(TransportSelection::Tcp),
                bindings: self.bindings.clone(),
                signer: self.signer.clone(),
                workload: self.workload.clone(),
                mesh_identity: self.mesh_identity.clone(),
                node_identity: self.node_identity,
                session_lease,
                #[cfg(test)]
                _test_dir: None,
                setup_error: self.setup_error.clone(),
            }),
        }
    }
}

/// The frozen, per-node authority the manager and transport consume.
///
/// Immutable once installed on a node; cloning shares the inner state (identity
/// material behind [`Arc`]) so it is cheap and never duplicates secret bytes.
#[derive(Clone)]
pub struct PeerAuthSnapshot {
    inner: Arc<SnapshotInner>,
}

struct SnapshotInner {
    admission: Option<Arc<crate::cluster_admission::Admission>>,
    local_route_slot: Option<NonZeroU16>,
    transport: TransportSelection,
    bindings: PeerBindings,
    signer: Option<Arc<crate::node_signer::NodeSigner>>,
    workload: Option<Arc<crate::workload::Workload>>,
    mesh_identity: Option<MeshIdentityMaterial>,
    node_identity: Option<NodeId>,
    session_lease: Option<Arc<NodeSessionLease>>,
    /// Owns a test lease's journal directory; declared after the lease so it
    /// is removed once the lease's file lock is released.
    #[cfg(test)]
    _test_dir: Option<tempfile::TempDir>,
    setup_error: Option<String>,
}

impl PeerAuthSnapshot {
    /// The installed cluster root and local transport enrollment.
    #[must_use]
    pub fn admission(&self) -> Option<&crate::cluster_admission::Admission> {
        self.inner.admission.as_deref()
    }

    #[cfg(test)]
    pub(crate) fn for_test(
        node_identity: NodeId,
        peer_bindings: impl IntoIterator<Item = (RouteSlot, PeerCredential)>,
    ) -> Self {
        let test_dir = tempfile::Builder::new()
            .prefix("hew-peer-auth-test-")
            .tempdir()
            .expect("test lease directory should be created");
        let session_lease = NodeSessionLease::acquire(&test_dir.path().join("node"), node_identity)
            .expect("test node session lease should be acquired");
        Self {
            inner: Arc::new(SnapshotInner {
                admission: None,
                local_route_slot: None,
                transport: TransportSelection::Tcp,
                bindings: peer_bindings.into_iter().collect(),
                signer: None,
                workload: None,
                mesh_identity: None,
                node_identity: Some(node_identity),
                session_lease: Some(Arc::new(session_lease)),
                #[cfg(test)]
                _test_dir: Some(test_dir),
                setup_error: None,
            }),
        }
    }

    /// The low-level default posture: an *unconfigured* node.
    ///
    /// No enrolment, bindings or identity: such a node admits no peer.
    #[must_use]
    pub fn unconfigured() -> Self {
        Self {
            inner: Arc::new(SnapshotInner {
                admission: None,
                local_route_slot: None,
                transport: TransportSelection::Tcp,
                bindings: PeerBindings::new(),
                signer: None,
                workload: None,
                mesh_identity: None,
                node_identity: None,
                session_lease: None,
                #[cfg(test)]
                _test_dir: None,
                setup_error: None,
            }),
        }
    }

    /// Receiver-local route slot advertised by the handshake.
    #[must_use]
    pub fn local_route_slot(&self) -> Option<NonZeroU16> {
        self.inner.local_route_slot
    }

    /// The pinned transport selection.
    #[must_use]
    pub fn transport(&self) -> TransportSelection {
        self.inner.transport
    }

    pub(crate) fn signer(&self) -> Option<&crate::node_signer::NodeSigner> {
        self.inner.signer.as_deref()
    }

    pub(crate) fn workload(&self) -> Option<&crate::workload::Workload> {
        self.inner.workload.as_deref()
    }

    pub(crate) fn has_authority(&self) -> bool {
        self.admission().is_some() || self.workload().is_some()
    }

    /// The stable mesh identity, if loaded.
    #[must_use]
    pub fn mesh_identity(&self) -> Option<&MeshIdentityMaterial> {
        self.inner.mesh_identity.as_ref()
    }

    /// Key-derived identity for this frozen node snapshot.
    #[must_use]
    pub fn node_identity(&self) -> Option<NodeId> {
        self.inner.node_identity
    }

    /// Durable session incarnation held by this frozen node snapshot.
    #[must_use]
    pub fn session_incarnation(&self) -> Option<u32> {
        self.inner
            .session_lease
            .as_ref()
            .map(|lease| lease.incarnation())
    }

    /// The sticky fail-closed setup poison, if any.
    #[must_use]
    pub fn setup_error(&self) -> Option<&str> {
        self.inner.setup_error.as_deref()
    }

    /// Whether any credential bindings are configured (strict-bound node).
    #[must_use]
    pub fn has_bindings(&self) -> bool {
        !self.inner.bindings.is_empty()
    }

    /// Resolve an authenticated credential to its receiver-local route slot.
    ///
    /// Admission uses this after transport authentication: the v2 handshake
    /// carries a key-derived [`NodeId`], never the receiver's compact route slot.
    #[must_use]
    pub fn route_slot_for_credential(&self, credential: &PeerCredential) -> Option<RouteSlot> {
        self.inner
            .bindings
            .iter()
            .find(|(_, bound)| *bound == credential)
            .map(|(route_slot, _)| *route_slot)
    }

    /// Resolve a configured key-derived identity to its receiver-local route slot.
    #[must_use]
    pub fn route_slot_for_node_id(&self, node_id: NodeId) -> Option<RouteSlot> {
        self.inner
            .bindings
            .iter()
            .find(|(_, credential)| credential.node_id() == node_id)
            .map(|(route_slot, _)| *route_slot)
    }

    /// Resolve a configured route slot to the peer's key-derived identity.
    #[must_use]
    pub fn node_id_for_route_slot(&self, route_slot: RouteSlot) -> Option<NodeId> {
        self.inner
            .bindings
            .get(&route_slot)
            .map(PeerCredential::node_id)
    }

    /// Snapshot the configured receiver-local route aliases and identities.
    #[must_use]
    pub fn configured_node_routes(&self) -> Vec<(RouteSlot, NodeId)> {
        self.inner
            .bindings
            .iter()
            .map(|(route_slot, credential)| (*route_slot, credential.node_id()))
            .collect()
    }

    /// Validate the snapshot is self-consistent (defence-in-depth at the shared
    /// `hew_node_start`, applies to low-level callers too).
    ///
    /// * strict (`bindings` non-empty) requires a local route slot;
    /// * `unconfigured` (empty bindings) is legal;
    /// * no peer may be bound to the local route slot.
    ///
    /// The last rule is an identity rule, not a tidiness rule. The local route
    /// slot is the high half of every locally-minted actor id, so a peer sharing
    /// it produces remote actor ids that `pid::hew_pid_is_local` reports as
    /// LOCAL, and `routing::hew_routing_conn_for_route_slot` refuses to route to
    /// it — the peer would be both mislabelled and unreachable. Slot `0` is
    /// already reserved for local dispatch by [`PeerAuthConfig::pin_peer`].
    /// `Node::start`'s own slot selection avoids bound slots
    /// (`hew_node::select_local_route_slot`); this is the check that holds when
    /// the slot is supplied rather than selected.
    ///
    /// # Errors
    ///
    /// Returns a typed message on a malformed snapshot.
    pub fn validate(&self) -> Result<(), String> {
        if !self.inner.bindings.is_empty() && self.inner.local_route_slot.is_none() {
            return Err(
                "hew_node_start: strict binding snapshot requires a nonzero local route slot \
                 (fail-closed)"
                    .to_string(),
            );
        }
        if let Some(local) = self.inner.local_route_slot {
            if self.inner.bindings.contains_key(&local.get()) {
                return Err(format!(
                    "hew_node_start: peer binding occupies the local route slot {} — a peer \
                     cannot share this node's route slot (fail-closed)",
                    local.get()
                ));
            }
        }
        Ok(())
    }

    /// The structured authorization verdict for a connection: the credential
    /// resolved against the exact route-slot/credential bindings.
    #[must_use]
    pub fn authorize(&self, route_slot: RouteSlot, cred: Option<&PeerCredential>) -> PeerAuthz {
        if route_slot == 0 {
            return PeerAuthz::InvalidRouteSlot;
        }
        let Some(cred) = cred else {
            return PeerAuthz::MissingCredential;
        };
        match self.inner.bindings.get(&route_slot) {
            Some(bound) if *bound == *cred => PeerAuthz::Authorized(route_slot),
            Some(_) => {
                if let Some(bound) = self.credential_bound_route_slot(cred) {
                    PeerAuthz::CredentialBoundElsewhere { route_slot: bound }
                } else {
                    PeerAuthz::CredentialMismatch
                }
            }
            None => {
                if let Some(bound) = self.credential_bound_route_slot(cred) {
                    PeerAuthz::CredentialBoundElsewhere { route_slot: bound }
                } else {
                    PeerAuthz::NoBindingForRoute
                }
            }
        }
    }

    /// The route slot this credential is bound to, if any.
    fn credential_bound_route_slot(&self, cred: &PeerCredential) -> Option<RouteSlot> {
        self.route_slot_for_credential(cred)
    }
}

impl std::fmt::Debug for PeerAuthSnapshot {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("PeerAuthSnapshot")
            .field("local_route_slot", &self.inner.local_route_slot)
            .field("transport", &self.inner.transport)
            .field("binding_node_count", &self.inner.bindings.len())
            .field("has_signer", &self.inner.signer.is_some())
            .field("has_mesh_identity", &self.inner.mesh_identity.is_some())
            .field("node_identity", &self.inner.node_identity)
            .field("session_incarnation", &self.session_incarnation())
            .field("setup_error", &self.inner.setup_error)
            .finish()
    }
}

/// The public-API-only staging + owner-scoped lifecycle guard.
///
/// Governs *only* the singleton public `Node::*` API. `owner` is the owning
/// `HewNode*` as a `usize` (mirroring `CURRENT_NODE`'s representation) — used
/// only for lifecycle matching (who may transition/reset), **never**
/// dereferenced. `identity_export` and `node_identity` in `Running` are cloned
/// values so public identity access never reads a raw node pointer.
#[derive(Debug)]
pub enum ConfigState {
    /// Pre-start public staging; `allow_peer` / `load_keys` / `set_transport`
    /// mutate the held config here.
    Building(PeerAuthConfig),
    /// The public node was created and its snapshot installed; the consumed
    /// config is retained for `identity_key` and `fail_start`.
    Starting {
        /// The lifecycle generation this transition owns.
        generation: u64,
        /// The owning `HewNode*` as a `usize` (never dereferenced).
        owner: usize,
        /// The consumed staging config (retained for restore/read).
        config: PeerAuthConfig,
    },
    /// The public node is live; `identity_export` is a standalone clone.
    Running {
        /// The lifecycle generation this transition owns.
        generation: u64,
        /// The owning `HewNode*` as a `usize` (never dereferenced).
        owner: usize,
        /// The cloned identity string `identity_key` returns while running.
        identity_export: String,
        /// The stable key-derived node identity, when configured.
        node_identity: Option<NodeId>,
    },
}

impl Default for ConfigState {
    fn default() -> Self {
        ConfigState::Building(PeerAuthConfig::default())
    }
}

/// The public-API staging state paired with a monotonic generation counter.
///
/// The generation is bumped on every owner-scoped reset so a stale `fail_start`
/// cannot clobber a concurrently-staged config.
pub static PEER_AUTH_STATE: std::sync::LazyLock<Mutex<PeerAuthStateCell>> =
    std::sync::LazyLock::new(|| Mutex::new(PeerAuthStateCell::new()));

/// The mutex-protected public staging cell.
#[derive(Debug)]
pub struct PeerAuthStateCell {
    /// The current public-API config lifecycle state.
    pub state: ConfigState,
    /// Monotonic generation for the next `Starting` transition.
    pub next_generation: u64,
}

impl PeerAuthStateCell {
    fn new() -> Self {
        Self {
            state: ConfigState::default(),
            next_generation: 1,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn signer(byte: u8) -> PeerCredential {
        PeerCredential::Signer([byte; 32])
    }

    fn nz(v: u16) -> Option<NonZeroU16> {
        NonZeroU16::new(v)
    }

    fn bound_config(bindings: &[(RouteSlot, PeerCredential)]) -> PeerAuthConfig {
        let mut cfg = PeerAuthConfig {
            local_route_slot: nz(7),
            ..PeerAuthConfig::default()
        };
        for (route_slot, credential) in bindings {
            assert_eq!(
                cfg.pin_peer(*route_slot, credential.clone()),
                Ok(PinOutcome::Inserted)
            );
        }
        cfg
    }

    #[test]
    fn authorize_binds_credential_to_route_slot() {
        let snap = bound_config(&[(42, signer(0xBB))]).snapshot();
        assert_eq!(
            snap.authorize(42, Some(&signer(0xBB))),
            PeerAuthz::Authorized(42)
        );
        assert_eq!(
            snap.authorize(42, Some(&signer(0xCC))),
            PeerAuthz::CredentialMismatch
        );
    }

    #[test]
    fn credential_lookup_resolves_route_slot_and_derived_node_id() {
        let credential = signer(0xBB);
        let snap = bound_config(&[(42, credential.clone())]).snapshot();
        let node_id = credential.node_id();

        assert_eq!(snap.route_slot_for_credential(&credential), Some(42));
        assert_eq!(snap.route_slot_for_node_id(node_id), Some(42));
        assert_eq!(snap.node_id_for_route_slot(42), Some(node_id));
    }

    #[test]
    fn authorize_reports_credential_bound_elsewhere() {
        let snap = bound_config(&[(42, signer(0xBB)), (43, signer(0xCC))]).snapshot();
        assert_eq!(
            snap.authorize(42, Some(&signer(0xCC))),
            PeerAuthz::CredentialBoundElsewhere { route_slot: 43 }
        );
    }

    #[test]
    fn authorize_rejects_missing_credential_and_no_binding_and_zero() {
        let snap = bound_config(&[(42, signer(0xBB))]).snapshot();
        assert_eq!(snap.authorize(42, None), PeerAuthz::MissingCredential);
        assert_eq!(
            snap.authorize(99, Some(&signer(0xDD))),
            PeerAuthz::NoBindingForRoute
        );
        assert_eq!(
            snap.authorize(0, Some(&signer(0xBB))),
            PeerAuthz::InvalidRouteSlot
        );
    }

    #[test]
    fn route_slot_zero_is_rejected() {
        let mut cfg = PeerAuthConfig::default();
        assert_eq!(
            cfg.pin_peer(0, signer(0x01)),
            Err(PeerBindingError::ReservedRouteSlot)
        );
        assert!(cfg.bindings.is_empty());
    }

    #[test]
    fn same_slot_different_key_is_rejected() {
        let mut cfg = PeerAuthConfig::default();
        assert_eq!(cfg.pin_peer(42, signer(0x01)), Ok(PinOutcome::Inserted));
        assert_eq!(
            cfg.pin_peer(42, signer(0x02)),
            Err(PeerBindingError::RouteSlotAlreadyBound { route_slot: 42 })
        );
        assert_eq!(cfg.bindings.len(), 1);
    }

    #[test]
    fn same_key_different_slot_is_rejected() {
        let mut cfg = PeerAuthConfig::default();
        assert_eq!(cfg.pin_peer(42, signer(0x01)), Ok(PinOutcome::Inserted));
        assert_eq!(
            cfg.pin_peer(43, signer(0x01)),
            Err(PeerBindingError::CredentialAlreadyBound { route_slot: 42 })
        );
        assert_eq!(cfg.bindings.len(), 1);
    }

    #[test]
    fn repeated_identical_pin_is_idempotent() {
        let mut cfg = PeerAuthConfig::default();
        assert_eq!(cfg.pin_peer(42, signer(0x01)), Ok(PinOutcome::Inserted));
        assert_eq!(cfg.pin_peer(42, signer(0x01)), Ok(PinOutcome::Unchanged));
        assert_eq!(cfg.bindings.len(), 1);
    }

    #[test]
    fn injected_node_id_collision_is_rejected() {
        let collision = NodeId::from_bytes([0xCC; 16]);
        let mut cfg = PeerAuthConfig::default();
        assert_eq!(
            cfg.pin_peer_with_deriver(42, signer(0x01), |_| collision),
            Ok(PinOutcome::Inserted)
        );
        assert_eq!(
            cfg.pin_peer_with_deriver(43, signer(0x02), |_| collision),
            Err(PeerBindingError::NodeIdCollision {
                node_id: collision,
                route_slot: 42,
            })
        );
        assert_eq!(cfg.bindings.len(), 1);
    }

    #[test]
    fn validate_public_rejects_bindings_without_loaded_identity() {
        let cfg = bound_config(&[(42, signer(0xBB))]);
        assert!(cfg.validate_public().is_err());
    }

    #[test]
    fn validate_snapshot_accepts_unconfigured() {
        assert!(PeerAuthSnapshot::unconfigured().validate().is_ok());
    }

    /// A peer bound to the local route slot would share the high half of every
    /// locally-minted actor id, so its remote actors would answer
    /// `pid::hew_pid_is_local` as local. The node refuses to start instead.
    #[test]
    fn validate_snapshot_rejects_peer_on_the_local_route_slot() {
        let mut cfg = bound_config(&[(42, signer(0xBB))]);
        cfg.local_route_slot = nz(42);
        let err = cfg
            .snapshot()
            .validate()
            .expect_err("a peer on the local route slot must be refused");
        assert!(
            err.contains("local route slot 42"),
            "the refusal must name the colliding slot, got: {err}"
        );
    }

    /// The refusal is exact: a distinct local slot alongside the same binding
    /// stays valid, so the rule cannot degrade into "strict configs never start".
    #[test]
    fn validate_snapshot_accepts_local_route_slot_beside_a_peer_slot() {
        let mut cfg = bound_config(&[(42, signer(0xBB))]);
        cfg.local_route_slot = nz(43);
        assert!(cfg.snapshot().validate().is_ok());
    }

    #[test]
    fn identity_export_string_is_empty_without_identity() {
        assert_eq!(PeerAuthConfig::default().identity_export_string(), "");
    }

    #[test]
    fn signing_identity_survives_transport_selection() {
        let signer = Arc::new(crate::node_signer::NodeSigner::ephemeral().unwrap());
        for transport in [TransportSelection::Tcp, TransportSelection::QuicMesh] {
            let cfg = PeerAuthConfig {
                transport: Some(transport),
                signer: Some(signer.clone()),
                ..PeerAuthConfig::default()
            };
            assert_eq!(cfg.identity_export_string(), hex_lower(&signer.public()));
        }
    }

    #[test]
    fn start_snapshot_holds_and_advances_session_lease() {
        let temp = tempfile::tempdir().unwrap();
        let identity_path = temp.path().join("node.key");
        let cfg = PeerAuthConfig {
            node_identity: Some(NodeId::from_bytes([0x44; 16])),
            identity_path: Some(identity_path),
            ..PeerAuthConfig::default()
        };

        let first = cfg.snapshot_for_start().unwrap();
        assert_eq!(first.node_identity(), cfg.node_identity);
        assert_eq!(first.session_incarnation(), Some(1));
        assert!(cfg.snapshot_for_start().is_err());
        drop(first);

        let second = cfg.snapshot_for_start().unwrap();
        assert_eq!(second.session_incarnation(), Some(2));
    }
}
