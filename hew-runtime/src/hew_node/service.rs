//! Node-session service offers and semantic-target export admission.

use super::{
    ConnectionKey, PendingReply, PendingReplyKind, ReplyOutcome, ReplyRoutingTable, ReplyStatus,
};
use crate::envelope::{NodeSessionIdentity, ServiceOfferPayload};
use crate::internal::types::AskError;
use crate::lifetime::live_actors::{self, ActorIncarnation};
use crate::lifetime::local_handles::{self, HewLocalPidId, PublicationAuthority};
use crate::node_identity::{Location, NodeId, Target};
use crate::util::MutexExt;
use hew_codec::contract::{Comparison, Contract};
use std::collections::{HashMap, VecDeque};
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex, Weak};

const SERVICE_EXPORT_LIMIT: usize = 256;
const SERVICE_OFFER_LIMIT: usize = 256;
/// Closed session-scoped grants whose retraction each successor publication of
/// the recipient session repeats. A conforming recipient that misses more than
/// this many retractions keeps the oldest ones until the issuer session ends;
/// the issuer still refuses every call on them.
const SERVICE_RETRACT_LIMIT: usize = SERVICE_EXPORT_LIMIT;
/// Session-scoped grants this recipient already imported, so a re-sent offer is
/// acknowledged without importing the grant twice. New session-scoped imports
/// are refused at capacity until a retraction or session replacement frees an
/// entry; losing a retraction must not make a live grant importable again.
const SERVICE_IMPORTED_LIMIT: usize = SERVICE_EXPORT_LIMIT;
/// High bit distinguishing publication lookup grants from explicit session
/// exports so reclaimed lookup grants can be authenticated statelessly.
const LOOKUP_GRANT_BIT: u64 = 1 << 63;

fn lookup_grant_tag(
    key: &[u8; 32],
    seq: u32,
    recipient: NodeSessionIdentity,
    location: Location,
) -> u32 {
    use sha2::{Digest, Sha256};
    let mut hasher = Sha256::new();
    hasher.update(b"hew-lookup-grant-v1\0");
    hasher.update(key);
    hasher.update(seq.to_le_bytes());
    hasher.update(recipient.node_id.to_bytes());
    hasher.update(recipient.session_incarnation.to_le_bytes());
    hasher.update(location.node().to_bytes());
    hasher.update(location.incarnation().to_le_bytes());
    match location.target() {
        Target::Direct(serial) => {
            hasher.update([0_u8]);
            hasher.update(serial.get().to_le_bytes());
        }
        Target::Role(token) => {
            hasher.update([1_u8]);
            hasher.update(token.get().to_le_bytes());
        }
    }
    let digest = hasher.finalize();
    u32::from_le_bytes([digest[0], digest[1], digest[2], digest[3]])
}

#[derive(Debug)]
struct ExportRecord {
    authority: ExportAuthority,
    /// Retain publication admission for both direct lookups and explicit
    /// session exports of handles which were themselves acquired by lookup.
    publication: Option<PublicationAuthority>,
    lookup: bool,
    dispatch: usize,
    offer: ServiceOfferPayload,
    /// The recipient session acknowledges this offer on any of its
    /// publications, and closing the grant retracts it.
    session_scoped: bool,
    acknowledged: bool,
    delivery: Arc<OfferDelivery>,
}

struct OfferDelivery {
    live: AtomicBool,
    #[cfg(test)]
    before_send: Arc<super::inbound::TestGate>,
}

impl std::fmt::Debug for OfferDelivery {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("OfferDelivery")
            .field("live", &self.live)
            .finish_non_exhaustive()
    }
}

impl Drop for ExportRecord {
    fn drop(&mut self) {
        self.delivery.live.store(false, Ordering::Release);
    }
}

impl ExportRecord {
    fn claim<R>(&self, claim: impl FnOnce() -> R) -> Result<R, AskError> {
        if let Some(publication) = &self.publication {
            publication.claim(claim).ok_or(AskError::StaleRef)
        } else {
            Ok(claim())
        }
    }

    fn awaiting_acknowledgement(&self) -> bool {
        self.session_scoped && !self.acknowledged
    }

    /// Whether the actor's own end closed the name this grant came from. The
    /// grant then serves only to observe that end.
    fn ended(&self) -> bool {
        matches!(self.authority, ExportAuthority::Direct(_))
            && self
                .publication
                .as_ref()
                .is_some_and(PublicationAuthority::ended)
    }

    fn revoked_lookup(&self) -> bool {
        self.lookup
            && self
                .publication
                .as_ref()
                .is_some_and(|publication| !publication.is_live())
    }
}

/// An offer queued at the recipient until a receive takes it.
struct QueuedOffer {
    offer: ServiceOfferPayload,
    session_scoped: bool,
}

/// A closed grant whose retraction the recipient may not have read yet.
struct Retraction {
    recipient: NodeSessionIdentity,
    grant_id: u64,
    target: Location,
}

// The owner selects a queue within the authenticated session. An exact
// graph wins over a compatible projection regardless of arrival order.
fn select_contract<'a>(
    candidates: impl Iterator<Item = (usize, &'a Contract, &'a Contract)>,
) -> Option<(usize, bool)> {
    let mut compatible = None;
    let mut mismatch = None;
    for (index, offered, required) in candidates {
        if offered.owner != required.owner {
            continue;
        }
        if offered == required {
            return Some((index, true));
        }
        if compatible.is_none() && offered.compare(required, Comparison::Admission).is_ok() {
            compatible = Some(index);
        }
        mismatch.get_or_insert(index);
    }
    compatible
        .map(|index| (index, true))
        .or_else(|| mismatch.map(|index| (index, false)))
}

fn issuer_session(offer: &ServiceOfferPayload) -> NodeSessionIdentity {
    NodeSessionIdentity {
        node_id: offer.target.node(),
        session_incarnation: offer.target.incarnation(),
    }
}

fn superseded_by(session: NodeSessionIdentity, current: NodeSessionIdentity) -> bool {
    session.node_id == current.node_id && session.session_incarnation < current.session_incarnation
}

/// A direct grant names its target's identity as a handle value does, so a
/// remote observer still reads the actor's terminal result after the
/// allocation is freed; removing the grant releases it.
#[derive(Debug)]
struct ExportedActor(ActorIncarnation);

impl ExportedActor {
    fn retain(target: ActorIncarnation) -> Option<Self> {
        live_actors::retain_identity(target).then_some(Self(target))
    }
}

impl Drop for ExportedActor {
    fn drop(&mut self) {
        live_actors::release_identity(self.0);
    }
}

/// A role grant owns the declared role authority, independently of its worker.
#[derive(Debug)]
enum ExportAuthority {
    Direct(ExportedActor),
    Role(HewLocalPidId),
}

impl ExportAuthority {
    fn accepts(&self, selected: ActorIncarnation) -> bool {
        match self {
            Self::Direct(target) => target.0 == selected,
            Self::Role(_) => true,
        }
    }

    /// Whether requests can reach the grant's target.
    fn live(&self) -> bool {
        match self {
            Self::Direct(target) => live_actors::with_live_incarnation(target.0, |_| ()).is_some(),
            Self::Role(root) => crate::supervisor::actor_role_authority_live(*root),
        }
    }

    /// Whether the grant's target can still be observed: a direct target's
    /// retained identity always can.
    fn observable(&self) -> bool {
        match self {
            Self::Direct(_) => true,
            Self::Role(root) => crate::supervisor::actor_role_authority_live(*root),
        }
    }
}

fn export_metadata(location: Location) -> Result<(ExportAuthority, usize), AskError> {
    match location.target() {
        Target::Direct(_) => {
            local_handles::with_current_target_actor(location.target(), |actor| {
                // SAFETY: the target helper pins this exact actor during the borrow.
                let dispatch = unsafe { (*actor).dispatch }.ok_or(AskError::Unauthorized)? as usize;
                // SAFETY: the same send pin retains this incarnation.
                let target = unsafe { ActorIncarnation::of(actor) };
                let target = ExportedActor::retain(target).ok_or(AskError::StaleRef)?;
                Ok((ExportAuthority::Direct(target), dispatch))
            })
            .ok_or(AskError::StaleRef)?
        }
        Target::Role(id) => {
            let token = local_handles::carried_role(id.get()).ok_or(AskError::StaleRef)?;
            let (root, dispatch) =
                crate::supervisor::actor_role_export_metadata(token).ok_or(AskError::StaleRef)?;
            Ok((ExportAuthority::Role(root), dispatch))
        }
    }
}

struct ImportWaiter {
    issuer: NodeSessionIdentity,
    contract: Contract,
    pending: Weak<PendingReply>,
}

/// The latest session seen of a node.
#[derive(Default)]
struct PeerSession {
    incarnation: u32,
    /// It left the cluster and has not published since.
    left: bool,
}

struct ServiceState {
    closed: bool,
    /// The connection manager that owns these exports. It is used only under
    /// this lock while `closed` is false: manager free closes the exports
    /// before releasing the manager.
    manager: *const crate::connection::HewConnMgr,
    next_grant: u64,
    next_lookup_seq: u32,
    revocation_key: [u8; 32],
    retired_revocation_keys: Vec<[u8; 32]>,
    pending: HashMap<(NodeSessionIdentity, u64), Arc<AtomicBool>>,
    exports: HashMap<u64, ExportRecord>,
    retractions: VecDeque<Retraction>,
    latest_peer_session: HashMap<crate::node_identity::NodeId, PeerSession>,
    lookup_releases: HashMap<NodeSessionIdentity, SessionLookupReleases>,
    offers: VecDeque<QueuedOffer>,
    imported: VecDeque<ServiceOfferPayload>,
    waiters: Vec<ImportWaiter>,
}

/// Per-issuer lookup release tracking.
///
/// Releases that could not be transmitted (disconnected or failed write) stay in
/// `unsent` with no eviction until a live connection actually transmits them.
/// Transmitted releases remain in bounded replay rings (separate for acquired
/// handles vs. cancelled in-flight lookups) so a sudden post-write disconnect
/// still replays them without an in-flight burst evicting an acquired handle.
#[derive(Default)]
struct SessionLookupReleases {
    unsent: HashMap<u64, bool>,
    recent_acquired: VecDeque<u64>,
    recent_pending: VecDeque<u64>,
}

impl SessionLookupReleases {
    fn record_unsent(&mut self, request_id: u64, acquired: bool) {
        self.recent_acquired.retain(|&id| id != request_id);
        self.recent_pending.retain(|&id| id != request_id);
        self.unsent
            .entry(request_id)
            .and_modify(|was_acquired| *was_acquired |= acquired)
            .or_insert(acquired);
    }

    fn record_recent(&mut self, request_id: u64, acquired: bool) {
        let queue = if acquired {
            &mut self.recent_acquired
        } else {
            &mut self.recent_pending
        };
        if let Some(pos) = queue.iter().position(|&id| id == request_id) {
            queue.remove(pos);
        } else if queue.len() >= SERVICE_EXPORT_LIMIT {
            queue.pop_front();
        }
        queue.push_back(request_id);
    }

    fn take_replay(&mut self) -> Vec<(u64, bool)> {
        let mut out = Vec::with_capacity(
            self.recent_acquired.len() + self.recent_pending.len() + self.unsent.len(),
        );
        // Replay existing recent rings first so newly transmitted `unsent`
        // releases append at the newest tail rather than being evicted by older
        // entries already in the ring.
        for &id in &self.recent_acquired {
            if !self.unsent.contains_key(&id) {
                out.push((id, true));
            }
        }
        for &id in &self.recent_pending {
            if !self.unsent.contains_key(&id) && !out.iter().any(|&(existing, _)| existing == id) {
                out.push((id, false));
            }
        }
        let mut unsent: Vec<(u64, bool)> = self.unsent.drain().collect();
        unsent.sort_unstable_by_key(|&(id, _)| id);
        out.extend(unsent);
        out
    }
}

// SAFETY: the manager pointer is dereferenced only under the state lock while
// the owning manager is open; see `ServiceState::manager`.
unsafe impl Send for ServiceState {}

impl ServiceState {
    /// Send one control frame to `recipient` on its current publication when
    /// that publication negotiated service sessions. A missing or failed send
    /// is repeated by the recipient session's next publication.
    fn send_to_session(
        &self,
        recipient: NodeSessionIdentity,
        ctrl_kind: u64,
        payload: Vec<u8>,
        fallback: Option<crate::connection::SendClaim>,
        delivery: Option<Arc<OfferDelivery>>,
    ) {
        if self.closed || self.manager.is_null() {
            return;
        }
        // SAFETY: an open state's manager outlives this lock; see `manager`.
        let manager = unsafe { &*self.manager };
        let Some(claim) =
            crate::connection::claim_send_by_identity(manager, recipient.node_id, None)
                .or(fallback)
        else {
            return;
        };
        if claim.peer_session() != recipient
            || (ctrl_kind != crate::envelope::CTRL_LOOKUP_RELEASE && !claim.service_sessions())
        {
            return;
        }
        let Ok(bytes) = crate::envelope::encode_control_frame(&crate::envelope::ControlFrame {
            version: crate::envelope::WIRE_VERSION,
            ctrl_kind,
            payload,
        }) else {
            return;
        };
        let _ = claim.submit(
            bytes.len(),
            move || {
                if let Some(delivery) = delivery {
                    #[cfg(test)]
                    delivery.before_send.hit();
                    // Closing a grant before this point must not publish its
                    // offer after the retraction.
                    if !delivery.live.load(Ordering::Acquire) {
                        return None;
                    }
                }
                Some(bytes)
            },
            |_| {},
        );
    }

    fn send_offer(
        &self,
        offer: &ServiceOfferPayload,
        fallback: Option<crate::connection::SendClaim>,
        delivery: Arc<OfferDelivery>,
    ) {
        if let Ok(payload) = crate::envelope::encode_service_offer_payload(offer) {
            self.send_to_session(
                offer.recipient,
                crate::envelope::CTRL_SERVICE_OFFER,
                payload,
                fallback,
                Some(delivery),
            );
        }
    }

    fn send_retraction(&self, retraction: &Retraction) {
        self.send_to_session(
            retraction.recipient,
            crate::envelope::CTRL_SERVICE_RETRACT,
            crate::envelope::encode_service_retract_payload(
                &crate::envelope::ServiceRetractPayload {
                    grant_id: retraction.grant_id,
                    target: retraction.target,
                },
            ),
            None,
            None,
        );
    }

    /// Whether `peer` is over, so nothing sent to it can arrive.
    fn session_over(&self, peer: NodeSessionIdentity) -> bool {
        self.latest_peer_session
            .get(&peer.node_id)
            .is_some_and(|latest| {
                peer.session_incarnation < latest.incarnation
                    || latest.left && peer.session_incarnation == latest.incarnation
            })
    }

    /// Record that `peer` published here or left, and drop the releases owed
    /// to sessions that are now over.
    fn note_peer_session(&mut self, peer: NodeSessionIdentity, left: bool) {
        let latest = self.latest_peer_session.entry(peer.node_id).or_default();
        if peer.session_incarnation >= latest.incarnation {
            *latest = PeerSession {
                incarnation: peer.session_incarnation,
                left,
            };
        }
        let mut releases = std::mem::take(&mut self.lookup_releases);
        releases.retain(|issuer, _| !self.session_over(*issuer));
        self.lookup_releases = releases;
    }

    /// Send a lookup release and return `true` if it was handed to a live
    /// connection's send pool. If the asynchronous write later fails, the
    /// completion callback re-parks `(issuer, request_id)` as unsent.
    fn try_send_lookup_release(
        &self,
        owner: &Arc<ServiceExports>,
        issuer: NodeSessionIdentity,
        request_id: u64,
        acquired: bool,
    ) -> bool {
        if self.closed || self.manager.is_null() {
            return false;
        }
        // SAFETY: an open state's manager outlives this lock; see `manager`.
        let manager = unsafe { &*self.manager };
        let Some(claim) = crate::connection::claim_send_by_identity(manager, issuer.node_id, None)
        else {
            return false;
        };
        if claim.peer_session() != issuer {
            return false;
        }
        let payload = crate::node_protocol_generated::LookupRelease { request_id }
            .encode(hew_codec::Format::Cbor);
        let Ok(bytes) = crate::envelope::encode_control_frame(&crate::envelope::ControlFrame {
            version: crate::envelope::WIRE_VERSION,
            ctrl_kind: crate::envelope::CTRL_LOOKUP_RELEASE,
            payload,
        }) else {
            return false;
        };
        let owner = Arc::downgrade(owner);
        claim
            .submit(
                bytes.len(),
                move || Some(bytes),
                move |result| {
                    if result.is_err() {
                        if let Some(owner) = owner.upgrade() {
                            let mut state = owner.state.lock_or_recover();
                            if !state.closed && !state.session_over(issuer) {
                                state
                                    .lookup_releases
                                    .entry(issuer)
                                    .or_default()
                                    .record_unsent(request_id, acquired);
                            }
                        }
                    }
                },
            )
            .is_ok()
    }

    /// Whether `peer` has a current publication on this node.
    fn publishes(&self, peer: NodeSessionIdentity) -> bool {
        if self.closed || self.manager.is_null() {
            return false;
        }
        // SAFETY: an open state's manager outlives this lock; see `manager`.
        let manager = unsafe { &*self.manager };
        crate::connection::claim_send_by_identity(manager, peer.node_id, None)
            .is_some_and(|claim| claim.peer_session() == peer)
    }

    /// Free what is held for `peer`, a session that ended, and for any earlier
    /// session of that node. Releases owed to it as an issuer stay: a peer
    /// that retires this node later still counts those grants, and may return
    /// before it does.
    fn forget_session(&mut self, peer: NodeSessionIdentity) {
        let kept = |session: NodeSessionIdentity| {
            session.node_id != peer.node_id
                || session.session_incarnation > peer.session_incarnation
        };
        self.pending.retain(|(session, _), cancelled| {
            let keep = kept(*session);
            if !keep {
                cancelled.store(true, Ordering::Release);
            }
            keep
        });
        self.exports
            .retain(|_, record| kept(record.offer.recipient));
        self.retractions
            .retain(|retraction| kept(retraction.recipient));
        self.offers
            .retain(|queued| kept(issuer_session(&queued.offer)));
        self.imported.retain(|offer| kept(issuer_session(offer)));
    }

    /// Free the lookup grants whose name was closed. An actor that ended
    /// closed its names itself, and its grants stay until their recipients
    /// return them: a peer that observes the actor may be out of reach and
    /// learns the end when it registers again (HEW-DIST-SPEC §9.1).
    fn reclaim_revoked_lookups(&mut self) {
        self.exports
            .retain(|_, record| !record.revoked_lookup() || record.ended());
    }

    fn full_for(&self, recipient: NodeId, limit: usize) -> bool {
        self.exports
            .values()
            .filter(|record| record.offer.recipient.node_id == recipient)
            .count()
            >= limit
    }

    /// Drop the oldest grant that only observes an actor's end, of one
    /// recipient or of any.
    fn evict_ended(&mut self, recipient: Option<NodeId>) {
        let oldest = self
            .exports
            .iter()
            .filter(|(_, record)| {
                record.lookup
                    && record.ended()
                    && recipient.is_none_or(|node| record.offer.recipient.node_id == node)
            })
            .map(|(&grant, _)| grant)
            .min();
        if let Some(grant) = oldest {
            self.exports.remove(&grant);
        }
    }

    /// Whether one more grant fits. A new grant is worth more than the end of
    /// an actor the recipient may no longer observe, so one of those gives way.
    fn make_room(&mut self, recipient: NodeId, limit: usize) -> bool {
        self.reclaim_revoked_lookups();
        if self.full_for(recipient, limit) {
            self.evict_ended(Some(recipient));
            if self.full_for(recipient, limit) {
                return false;
            }
        }
        if self.exports.len() >= SERVICE_EXPORT_LIMIT {
            self.evict_ended(None);
        }
        self.exports.len() < SERVICE_EXPORT_LIMIT
    }

    fn allocate_lookup_grant_id(
        &mut self,
        recipient: NodeSessionIdentity,
        location: Location,
    ) -> u64 {
        loop {
            if self.next_lookup_seq == 0 || self.next_lookup_seq > 0x7fff_ffff {
                self.retired_revocation_keys.push(self.revocation_key);
                self.revocation_key = rand::random();
                self.next_lookup_seq = 1;
            }
            let seq = self.next_lookup_seq;
            self.next_lookup_seq += 1;
            let tag = lookup_grant_tag(&self.revocation_key, seq, recipient, location);
            let grant_id = LOOKUP_GRANT_BIT | (u64::from(seq) << 32) | u64::from(tag);
            if !self.exports.contains_key(&grant_id) {
                return grant_id;
            }
        }
    }

    fn is_issued_lookup_grant(
        &self,
        grant: u64,
        peer: NodeSessionIdentity,
        location: Location,
    ) -> bool {
        if grant & LOOKUP_GRANT_BIT == 0 {
            return false;
        }
        let seq = ((grant >> 32) & 0x7fff_ffff) as u32;
        if seq == 0 {
            return false;
        }
        #[expect(
            clippy::cast_possible_truncation,
            reason = "low 32 bits of lookup grant_id carry the authentication tag"
        )]
        let tag = grant as u32;
        if seq < self.next_lookup_seq
            && tag == lookup_grant_tag(&self.revocation_key, seq, peer, location)
        {
            return true;
        }
        self.retired_revocation_keys
            .iter()
            .any(|key| tag == lookup_grant_tag(key, seq, peer, location))
    }

    fn replay_peer_session(&mut self, owner: &Arc<ServiceExports>, peer: NodeSessionIdentity) {
        if self.session_over(peer) {
            return;
        }
        for retraction in self.retractions.iter().filter(|r| r.recipient == peer) {
            self.send_retraction(retraction);
        }
        let releases = self
            .lookup_releases
            .get_mut(&peer)
            .map(SessionLookupReleases::take_replay)
            .unwrap_or_default();
        for (request_id, acquired) in releases {
            if self.try_send_lookup_release(owner, peer, request_id, acquired) {
                self.lookup_releases
                    .entry(peer)
                    .or_default()
                    .record_recent(request_id, acquired);
            } else {
                self.lookup_releases
                    .entry(peer)
                    .or_default()
                    .record_unsent(request_id, acquired);
            }
        }
        for record in self
            .exports
            .values()
            .filter(|record| record.offer.recipient == peer && record.awaiting_acknowledgement())
        {
            self.send_offer(&record.offer, None, Arc::clone(&record.delivery));
        }
    }

    fn complete_import(
        &mut self,
        pending: &PendingReply,
        offer: &ServiceOfferPayload,
        required: &Contract,
        session_scoped: bool,
    ) -> Result<bool, AskError> {
        if session_scoped && self.imported.len() >= SERVICE_IMPORTED_LIMIT {
            return Err(AskError::WorkerAtCapacity);
        }
        // Keep the original offer for replay checks. The handle carries only
        // provider declarations authorized by this particular receive.
        let selected = ServiceOfferPayload {
            contract: offer.contract.projection(required),
            ..*offer
        };
        let data = crate::envelope::encode_service_offer_payload(&selected)
            .map_err(|_| AskError::EncodeFailed)?;
        if super::reply_table()
            .remove_if_connection(pending.request_id, pending.connection, pending.kind)
            .is_none()
        {
            return Ok(false);
        }
        // Capacity acceptance and history recording precede publication. A
        // woken receiver can never observe a value without its replay fence.
        if session_scoped {
            self.imported.push_back(offer.clone());
        }
        ReplyRoutingTable::complete_pending(
            pending,
            ReplyOutcome {
                status: ReplyStatus::Success,
                data,
                ask_error: AskError::None,
            },
        );
        Ok(true)
    }
}

pub(crate) struct ServiceExports {
    state: Mutex<ServiceState>,
    recipient_limit: usize,
    pub(super) admission: super::admission::Pool,
    #[cfg(test)]
    pub(super) lookup_issued: Arc<super::inbound::TestGate>,
    #[cfg(test)]
    pub(super) lookup_released: Arc<super::inbound::TestGate>,
}

impl std::fmt::Debug for ServiceExports {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("ServiceExports").finish_non_exhaustive()
    }
}

impl Default for ServiceExports {
    fn default() -> Self {
        Self {
            #[cfg(test)]
            lookup_issued: Arc::default(),
            #[cfg(test)]
            lookup_released: Arc::default(),
            recipient_limit: super::node_env_u32("HEW_NODE_GRANT_LIMIT")
                .map_or(64, |value| value as usize)
                .min(SERVICE_EXPORT_LIMIT - 1),
            admission: super::admission::Pool::default(),
            state: Mutex::new(ServiceState {
                closed: false,
                manager: std::ptr::null(),
                next_grant: 1,
                next_lookup_seq: 1,
                revocation_key: rand::random(),
                retired_revocation_keys: Vec::new(),
                pending: HashMap::new(),
                exports: HashMap::new(),
                retractions: VecDeque::new(),
                latest_peer_session: HashMap::new(),
                lookup_releases: HashMap::new(),
                offers: VecDeque::new(),
                imported: VecDeque::new(),
                waiters: Vec::new(),
            }),
        }
    }
}

impl ServiceExports {
    /// Bind the manager that sends this node's offers and retractions.
    pub(crate) fn bind(&self, manager: *const crate::connection::HewConnMgr) {
        self.state.lock_or_recover().manager = manager;
    }

    /// A publication of `peer` is current. Grants and offers bound to an older
    /// session of that node retire; offers and retractions for this session
    /// that it may not have read are sent again on the new publication.
    pub(crate) fn observe_session(self: &Arc<Self>, peer: NodeSessionIdentity) {
        let mut failed = Vec::new();
        {
            let mut state = self.state.lock_or_recover();
            state.note_peer_session(peer, false);
            state
                .pending
                .retain(|(session, _), _| !superseded_by(*session, peer));
            state.exports.retain(|_, record| {
                let current = !superseded_by(record.offer.recipient, peer);
                if !current && record.awaiting_acknowledgement() {
                    failed.push(record.offer.request_id);
                }
                current
            });
            state
                .retractions
                .retain(|retraction| !superseded_by(retraction.recipient, peer));
            state
                .offers
                .retain(|queued| !superseded_by(issuer_session(&queued.offer), peer));
            state
                .imported
                .retain(|offer| !superseded_by(issuer_session(offer), peer));
            state.waiters.retain(|waiter| {
                let current = !superseded_by(waiter.issuer, peer);
                if !current {
                    failed.extend(waiter.pending.upgrade().map(|pending| pending.request_id));
                }
                current
            });
            state.replay_peer_session(self, peer);
        }
        if let Some(table) = super::reply_table_opt() {
            for request_id in failed {
                table.fail(request_id, AskError::StaleRef);
            }
        }
    }

    /// Re-send session retractions, pending lookup releases and unacknowledged
    /// offers after a SWIM refutation readmits this node on `peer`.
    pub(crate) fn replay_session(self: &Arc<Self>, peer: NodeSessionIdentity) {
        let mut state = self.state.lock_or_recover();
        if !state.closed {
            state.replay_peer_session(self, peer);
        }
    }

    /// Membership buried `peer`: an offer to it or a receive from it cannot
    /// complete on a later publication of that session, so it fails now.
    pub(crate) fn retire_session(&self, peer: NodeSessionIdentity) {
        let failed = {
            let state = self.state.lock_or_recover();
            state
                .exports
                .values()
                .filter(|record| {
                    record.offer.recipient == peer && record.awaiting_acknowledgement()
                })
                .map(|record| record.offer.request_id)
                .chain(
                    state
                        .waiters
                        .iter()
                        .filter(|waiter| waiter.issuer == peer)
                        .filter_map(|waiter| waiter.pending.upgrade())
                        .map(|pending| pending.request_id),
                )
                .collect::<Vec<_>>()
        };
        if let Some(table) = super::reply_table_opt() {
            for request_id in failed {
                table.fail(request_id, AskError::Partition);
            }
        }
    }

    /// `peer` left the cluster: free every grant, offer, release and history
    /// entry held for its session, after failing the waits on it. A handle
    /// from it that is dropped later owes no release.
    pub(crate) fn end_session(&self, peer: NodeSessionIdentity) {
        self.retire_session(peer);
        let mut state = self.state.lock_or_recover();
        if state.closed {
            return;
        }
        state.forget_session(peer);
        state.note_peer_session(peer, true);
    }

    /// Membership retired the buried `peer`. A session that has published a
    /// connection since then was admitted as a new member and keeps what it
    /// holds.
    pub(crate) fn end_retired_session(&self, peer: NodeSessionIdentity) {
        self.retire_session(peer);
        let mut state = self.state.lock_or_recover();
        if !state.publishes(peer) {
            state.forget_session(peer);
        }
    }

    /// Settle the lookups of connections already marked removed, releasing the
    /// claims their removal waits for.
    pub(crate) fn withdraw_lookups(&self) {
        self.admission.withdraw();
    }

    /// Settle every filtered lookup before the node waits for its claims.
    pub(crate) fn close_lookups(&self) {
        self.admission.close();
    }

    pub(crate) fn close(&self) {
        let failed = {
            let mut state = self.state.lock_or_recover();
            state.closed = true;
            state.pending.clear();
            // Own every pending export, including one allocated before its
            // first send marks it session-scoped. Accepted offers already left
            // the reply table, so failing their request ID is harmless.
            let failed = state
                .exports
                .values()
                .filter(|record| !record.lookup)
                .map(|record| record.offer.request_id)
                .chain(state.waiters.iter().filter_map(|waiter| {
                    waiter.pending.upgrade().map(|pending| pending.request_id)
                }))
                .collect::<Vec<_>>();
            state.exports.clear();
            state.retractions.clear();
            state.latest_peer_session.clear();
            state.lookup_releases.clear();
            state.offers.clear();
            state.imported.clear();
            state.waiters.clear();
            failed
        };
        for request_id in failed {
            super::reply_table().fail(request_id, AskError::LocalShutdown);
        }
    }

    #[cfg(test)]
    pub(crate) fn export(
        self: &Arc<Self>,
        recipient: NodeSessionIdentity,
        request_id: u64,
        location: Location,
        contract: Contract,
    ) -> Result<(ExportLease, ServiceOfferPayload), AskError> {
        let offer = self.grant(recipient, request_id, location, contract, None, None)?;
        Ok((
            ExportLease {
                owner: Arc::downgrade(self),
                grant_id: offer.grant_id,
            },
            offer,
        ))
    }

    // Register before dispatch. A release can now overtake evaluation, so
    // only this exact request may consume the pending slot and issue a grant.
    pub(super) fn begin_lookup(
        &self,
        peer: NodeSessionIdentity,
        request: u64,
    ) -> Option<Arc<AtomicBool>> {
        let mut state = self.state.lock_or_recover();
        if state.closed
            || state.pending.contains_key(&(peer, request))
            || state.exports.values().any(|record| {
                record.lookup
                    && record.offer.request_id == request
                    && record.offer.recipient == peer
            })
        {
            return None;
        }
        let token = Arc::new(AtomicBool::new(false));
        state.pending.insert((peer, request), Arc::clone(&token));
        Some(token)
    }

    pub(super) fn finish_lookup(
        &self,
        peer: NodeSessionIdentity,
        request: u64,
        token: &Arc<AtomicBool>,
    ) {
        let mut state = self.state.lock_or_recover();
        if state
            .pending
            .get(&(peer, request))
            .is_some_and(|pending| Arc::ptr_eq(token, pending))
        {
            state.pending.remove(&(peer, request));
        }
    }

    pub(super) fn grant(
        &self,
        recipient: NodeSessionIdentity,
        request_id: u64,
        location: Location,
        contract: Contract,
        publication: Option<PublicationAuthority>,
        pending: Option<&Arc<AtomicBool>>,
    ) -> Result<ServiceOfferPayload, AskError> {
        let (authority, dispatch) = export_metadata(location)?;
        let contract =
            crate::xnode_serial::local_contract(dispatch as *const std::ffi::c_void, contract)
                .ok_or(AskError::Refused)?;
        let mut state = self.state.lock_or_recover();
        if state.closed {
            return Err(AskError::LocalShutdown);
        }
        let lookup = pending.is_some();
        if let Some(token) = pending {
            let key = (recipient, request_id);
            if !state
                .pending
                .get(&key)
                .is_some_and(|current| Arc::ptr_eq(current, token))
            {
                return Err(AskError::Cancelled);
            }
            state.pending.remove(&key);
        }
        if !authority.live() || publication.as_ref().is_some_and(|owner| !owner.is_live()) {
            return Err(AskError::StaleRef);
        }
        if !state.make_room(recipient.node_id, self.recipient_limit) {
            return Err(AskError::WorkerAtCapacity);
        }
        let grant_id = if lookup {
            state.allocate_lookup_grant_id(recipient, location)
        } else {
            if state.next_grant >= LOOKUP_GRANT_BIT {
                return Err(AskError::WorkerAtCapacity);
            }
            state.next_grant
        };

        let offer = ServiceOfferPayload {
            request_id,
            grant_id,
            target: location,
            recipient,
            contract,
        };
        crate::envelope::encode_service_offer_payload(&offer)
            .map_err(|_| AskError::EncodeFailed)?;
        if !lookup {
            state.next_grant = grant_id.checked_add(1).ok_or(AskError::WorkerAtCapacity)?;
        }
        state.exports.insert(
            grant_id,
            ExportRecord {
                authority,
                publication,
                lookup,
                dispatch,
                offer: offer.clone(),
                session_scoped: false,
                acknowledged: false,
                delivery: Arc::new(OfferDelivery {
                    live: AtomicBool::new(true),
                    #[cfg(test)]
                    before_send: Arc::default(),
                }),
            },
        );
        Ok(offer)
    }

    /// Reclaim lookup grants whose name was closed, so their slots return to
    /// the capacity budget immediately.
    pub(super) fn reclaim_revoked_lookups(&self) {
        self.state.lock_or_recover().reclaim_revoked_lookups();
    }

    /// A release can race the reply. Match the recipient's request, never
    /// a locally issued export ID or a different session of that peer.
    pub(super) fn release_lookup(&self, peer: NodeSessionIdentity, request: u64) {
        let mut state = self.state.lock_or_recover();
        if let Some(token) = state.pending.remove(&(peer, request)) {
            token.store(true, Ordering::Release);
        }
        state.exports.retain(|_, record| {
            !(record.lookup && record.offer.recipient == peer && record.offer.request_id == request)
        });
        drop(state);
        #[cfg(test)]
        self.lookup_released.hit();
    }

    pub(super) fn relinquish(
        self: &Arc<Self>,
        issuer: NodeSessionIdentity,
        request: u64,
        acquired: bool,
    ) {
        let mut state = self.state.lock_or_recover();
        if state.closed || state.session_over(issuer) {
            return;
        }
        if state.try_send_lookup_release(self, issuer, request, acquired) {
            state
                .lookup_releases
                .entry(issuer)
                .or_default()
                .record_recent(request, acquired);
        } else {
            state
                .lookup_releases
                .entry(issuer)
                .or_default()
                .record_unsent(request, acquired);
        }
    }

    #[cfg(test)]
    pub(super) fn lookup_release_sessions_for_test(&self) -> usize {
        self.state.lock_or_recover().lookup_releases.len()
    }

    #[cfg(test)]
    pub(super) fn has_recent_acquired_release_for_test(
        &self,
        issuer: NodeSessionIdentity,
        request: u64,
    ) -> bool {
        self.state
            .lock_or_recover()
            .lookup_releases
            .get(&issuer)
            .is_some_and(|session| session.recent_acquired.contains(&request))
    }

    #[cfg(test)]
    pub(super) fn set_next_lookup_seq_for_test(&self, seq: u32) {
        self.state.lock_or_recover().next_lookup_seq = seq;
    }

    #[cfg(test)]
    pub(super) fn lookup_count_for_test(&self) -> usize {
        let mut state = self.state.lock_or_recover();
        state.reclaim_revoked_lookups();
        state
            .exports
            .values()
            .filter(|record| record.lookup)
            .count()
    }

    #[cfg(test)]
    pub(super) fn holds_grants_for_test(&self, peer: NodeSessionIdentity) -> bool {
        self.state
            .lock_or_recover()
            .exports
            .values()
            .any(|record| record.offer.recipient == peer)
    }

    /// Send an exported grant's offer and repeat it on each publication of the
    /// recipient session until that session acknowledges it. The offer goes
    /// on the session's current publication; `acquired`, the publication the
    /// export was requested on, carries it while a successor is still being
    /// admitted, since that successor's publication repeats it.
    pub(super) fn deliver(&self, grant_id: u64, acquired: Option<crate::connection::SendClaim>) {
        let mut state = self.state.lock_or_recover();
        let Some(record) = state.exports.get_mut(&grant_id) else {
            return;
        };
        record.session_scoped = true;
        let offer = record.offer.clone();
        let delivery = Arc::clone(&record.delivery);
        state.send_offer(&offer, acquired, delivery);
    }

    #[cfg(test)]
    pub(super) fn offer_send_gate_for_test(&self, grant_id: u64) -> Arc<super::inbound::TestGate> {
        Arc::clone(
            &self.state.lock_or_recover().exports[&grant_id]
                .delivery
                .before_send,
        )
    }

    /// Record that this grant's offer reached its session-scoped recipient
    /// without sending it, as if the acknowledgement were lost in transit.
    #[cfg(test)]
    pub(super) fn mark_delivered_for_test(&self, grant_id: u64) {
        if let Some(record) = self.state.lock_or_recover().exports.get_mut(&grant_id) {
            record.session_scoped = true;
        }
    }

    /// Whether an offer for `grant_id` from `issuer` is queued for a receive.
    #[cfg(test)]
    pub(super) fn holds_offer(&self, issuer: NodeSessionIdentity, grant_id: u64) -> bool {
        self.state.lock_or_recover().offers.iter().any(|queued| {
            issuer_session(&queued.offer) == issuer && queued.offer.grant_id == grant_id
        })
    }

    /// Admit an authenticated offer. A session-scoped offer this node already
    /// holds or imported is acknowledged again without a second import.
    pub(crate) fn offer(
        &self,
        offer: ServiceOfferPayload,
        session_scoped: bool,
    ) -> Result<(), AskError> {
        crate::envelope::encode_service_offer_payload(&offer).map_err(|_| AskError::Refused)?;
        let mut state = self.state.lock_or_recover();
        if state.closed {
            return Err(AskError::LocalShutdown);
        }
        let issuer = issuer_session(&offer);
        let same_grant = |held: &ServiceOfferPayload| {
            issuer_session(held) == issuer && held.grant_id == offer.grant_id
        };
        if let Some(held) = state
            .offers
            .iter()
            .map(|queued| &queued.offer)
            .chain(state.imported.iter())
            .find(|held| same_grant(held))
        {
            return if *held == offer {
                Ok(())
            } else {
                Err(AskError::Unauthorized)
            };
        }
        state
            .waiters
            .retain(|waiter| waiter.pending.strong_count() != 0);
        while let Some((index, compatible)) = select_contract(
            state
                .waiters
                .iter()
                .enumerate()
                .filter(|(_, waiter)| waiter.issuer == issuer)
                .map(|(index, waiter)| (index, &offer.contract, &waiter.contract)),
        ) {
            let pending = state.waiters[index].pending.upgrade();
            if let Some(pending) = pending {
                if compatible {
                    let required = state.waiters[index].contract.clone();
                    if state.complete_import(&pending, &offer, &required, session_scoped)? {
                        state.waiters.remove(index);
                        return Ok(());
                    }
                } else {
                    super::reply_table().fail(pending.request_id, AskError::Refused);
                }
            }
            state.waiters.remove(index);
        }
        if state.offers.len() >= SERVICE_OFFER_LIMIT {
            return Err(AskError::WorkerAtCapacity);
        }
        state.offers.push_back(QueuedOffer {
            offer,
            session_scoped,
        });
        Ok(())
    }

    /// The issuer closed `grant_id`: an offer still queued for it is no longer
    /// receivable, and the grant needs no further de-duplication.
    pub(crate) fn retract(&self, issuer: NodeSessionIdentity, grant_id: u64) {
        let mut state = self.state.lock_or_recover();
        let other_grant = |held: &ServiceOfferPayload| {
            issuer_session(held) != issuer || held.grant_id != grant_id
        };
        state.offers.retain(|queued| other_grant(&queued.offer));
        state.imported.retain(|offer| other_grant(offer));
    }

    pub(super) fn receive(
        &self,
        issuer: NodeSessionIdentity,
        contract: Contract,
        pending: &Arc<PendingReply>,
    ) -> Result<(), AskError> {
        let mut state = self.state.lock_or_recover();
        if state.closed {
            return Err(AskError::LocalShutdown);
        }
        if let Some((index, compatible)) = select_contract(
            state
                .offers
                .iter()
                .enumerate()
                .filter(|(_, queued)| issuer_session(&queued.offer) == issuer)
                .map(|(index, queued)| (index, &queued.offer.contract, &contract)),
        ) {
            if !compatible {
                return Err(AskError::Refused);
            }
            let offer = state.offers[index].offer.clone();
            let session_scoped = state.offers[index].session_scoped;
            if state.complete_import(pending, &offer, &contract, session_scoped)? {
                state.offers.remove(index);
            }
            return Ok(());
        }
        state
            .waiters
            .retain(|waiter| waiter.pending.strong_count() != 0);
        if state.waiters.len() >= SERVICE_OFFER_LIMIT {
            return Err(AskError::WorkerAtCapacity);
        }
        state.waiters.push(ImportWaiter {
            issuer,
            contract,
            pending: Arc::downgrade(pending),
        });
        Ok(())
    }

    pub(crate) fn acknowledge(
        &self,
        connection: ConnectionKey,
        peer: NodeSessionIdentity,
        publication: u64,
        result: &crate::envelope::SetupResultPayload,
    ) -> bool {
        let mut state = self.state.lock_or_recover();
        let Some(record) = state.exports.get_mut(&result.ref_id) else {
            return false;
        };
        if record.lookup
            || record.offer.request_id != result.setup_id
            || record.offer.target != result.target
            || record.offer.recipient != peer
        {
            return false;
        }
        let accepted = result.status == crate::envelope::SETUP_STATUS_ACCEPTED;
        let pending = if record.session_scoped {
            record.acknowledged |= accepted;
            super::reply_table().remove_if_manager(
                result.setup_id,
                connection,
                PendingReplyKind::SessionOffer,
            )
        } else {
            super::reply_table().remove_if_connection(
                result.setup_id,
                connection,
                PendingReplyKind::Offer(publication),
            )
        };
        drop(state);
        let Some(pending) = pending else {
            return false;
        };
        if accepted {
            ReplyRoutingTable::complete_pending(
                &pending,
                ReplyOutcome {
                    status: ReplyStatus::Success,
                    data: Vec::new(),
                    ask_error: AskError::None,
                },
            );
        } else {
            let reason = if result.status == crate::envelope::SETUP_STATUS_RESOURCE_EXHAUSTED {
                AskError::WorkerAtCapacity
            } else {
                AskError::Unauthorized
            };
            ReplyRoutingTable::fail_pending_with_reason(&pending, reason);
        }
        true
    }

    /// Lifecycle rights share the export's recipient and semantic target; each
    /// setup must also retain its currently authenticated publication.
    pub(crate) fn claim_observation<R>(
        &self,
        location: Location,
        peer: NodeSessionIdentity,
        grant: u64,
        publication_removed: &AtomicBool,
        claim: impl FnOnce() -> R,
    ) -> Result<R, AskError> {
        let state = self.state.lock_or_recover();
        if state.closed {
            return Err(AskError::LocalShutdown);
        }
        let Some(record) = state.exports.get(&grant) else {
            if grant != 0
                && !publication_removed.load(Ordering::Acquire)
                && state.is_issued_lookup_grant(grant, peer, location)
            {
                return Err(AskError::StaleRef);
            }
            return Err(AskError::Unauthorized);
        };
        if grant == 0
            || record.offer.target != location
            || record.offer.recipient != peer
            || publication_removed.load(Ordering::Acquire)
        {
            return Err(AskError::Unauthorized);
        }
        if !record.authority.observable() {
            return Err(AskError::StaleRef);
        }
        match (&record.authority, &record.publication) {
            (ExportAuthority::Direct(_), Some(publication)) => {
                publication.claim_end(claim).ok_or(AskError::StaleRef)
            }
            _ => record.claim(claim),
        }
    }

    fn claim<R>(
        &self,
        admission: &RemoteAdmission,
        claim: impl FnOnce(Option<&PublicationAuthority>) -> R,
    ) -> Result<R, AskError> {
        let state = self.state.lock_or_recover();
        if state.closed {
            return Err(AskError::LocalShutdown);
        }
        let dispatch = live_actors::with_live_incarnation(admission.target, |pin| {
            pin.actor().dispatch.map(|dispatch| dispatch as usize)
        })
        .flatten()
        .ok_or(AskError::StaleRef)?;
        if admission.publication_removed.load(Ordering::Acquire) {
            return Err(AskError::ConnectionDropped);
        }
        // Returning a lookup handle relinquishes future requests. It must
        // not cancel a submission already admitted to the mailbox. Keep the
        // publisher's authority through dispatch, even after that release.
        if let Some(publication) = &admission.lookup {
            return publication
                .claim(|| claim(Some(publication)))
                .ok_or(AskError::StaleRef);
        }
        let Some(record) = state.exports.get(&admission.grant) else {
            if admission.grant != 0
                && state.is_issued_lookup_grant(admission.grant, admission.peer, admission.location)
            {
                return Err(AskError::StaleRef);
            }
            return Err(AskError::Unauthorized);
        };
        if admission.grant == 0
            || record.offer.target != admission.location
            || !record.authority.accepts(admission.target)
            || record.dispatch != dispatch
            || record.offer.recipient != admission.peer
            || !record
                .offer
                .contract
                .operations
                .contains_key(&admission.handler)
        {
            return Err(AskError::Unauthorized);
        }
        if !record.authority.live() {
            return Err(AskError::StaleRef);
        }
        record.claim(|| claim(record.publication.as_ref().filter(|_| record.lookup)))
    }
}

pub(crate) struct ExportLease {
    pub(super) owner: Weak<ServiceExports>,
    pub(super) grant_id: u64,
}

impl Drop for ExportLease {
    /// Closing the export revokes the grant; a session-scoped recipient is
    /// told so that an offer it has not yet received stays unreceivable.
    fn drop(&mut self) {
        let Some(owner) = self.owner.upgrade() else {
            return;
        };
        let mut state = owner.state.lock_or_recover();
        let Some(record) = state.exports.remove(&self.grant_id) else {
            return;
        };
        if !record.session_scoped || state.closed {
            return;
        }
        if state.retractions.len() >= SERVICE_RETRACT_LIMIT {
            state.retractions.pop_front();
        }
        let retraction = Retraction {
            recipient: record.offer.recipient,
            grant_id: record.offer.grant_id,
            target: record.offer.target,
        };
        // Revoke queued offers before a worker can send the retraction.
        drop(record);
        state.send_retraction(&retraction);
        state.retractions.push_back(retraction);
    }
}

#[derive(Debug)]
pub(crate) struct RemoteAdmission {
    lookup: Option<PublicationAuthority>,
    pub(crate) owner: Arc<ServiceExports>,
    pub(crate) location: Location,
    pub(crate) target: ActorIncarnation,
    pub(crate) peer: NodeSessionIdentity,
    pub(crate) grant: u64,
    pub(crate) handler: String,
    pub(crate) publication_removed: Arc<AtomicBool>,
}

impl RemoteAdmission {
    #[allow(
        clippy::too_many_arguments,
        reason = "admission binds a semantic destination, selected incarnation and authenticated publication"
    )]
    pub(crate) fn new(
        manager: &crate::connection::HewConnMgr,
        location: Location,
        target: ActorIncarnation,
        peer: crate::node_identity::NodeId,
        publication: u64,
        grant: u64,
        handler: &str,
    ) -> Result<Self, AskError> {
        let connection =
            crate::connection::claim_send_by_identity(manager, peer, Some(publication))
                .ok_or(AskError::Unauthorized)?;
        let mut admission = Self {
            lookup: None,
            owner: Arc::clone(&manager.service_exports),
            location,
            target,
            peer: connection.peer_session(),
            grant,
            handler: handler.to_owned(),
            publication_removed: connection.publication_removed(),
        };
        let mut lookup = None;
        admission.owner.claim(&admission, |authority| {
            lookup = authority.cloned();
        })?;
        admission.lookup = lookup;
        Ok(admission)
    }

    pub(crate) fn claim<R>(&self, claim: impl FnOnce() -> R) -> Result<R, AskError> {
        self.owner.claim(self, |_| claim())
    }
}

#[cfg(test)]
mod lookup_release_tests {
    use super::*;

    #[test]
    fn retried_unsent_release_promotes_to_tail_past_older_entries() {
        for acquired in [true, false] {
            let mut state = SessionLookupReleases::default();
            for id in 1..=256_u64 {
                state.record_recent(id, acquired);
            }
            state.record_unsent(1, acquired);
            state.record_unsent(257, acquired);
            let replay = state.take_replay();
            assert_eq!(&replay[255..], &[(1, acquired), (257, acquired)]);
            for (id, kind) in replay {
                state.record_recent(id, kind);
            }
            let next = state.take_replay();
            assert!(next.contains(&(1, acquired)));
            assert!(next.contains(&(257, acquired)));
            assert!(!next.contains(&(2, acquired)));
        }
    }
}
