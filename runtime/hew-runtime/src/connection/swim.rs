//! SWIM failure-detection transport.

use std::ffi::c_int;
use std::sync::atomic::Ordering;

use crate::cluster::HewCluster;
use crate::envelope::{
    decode_swim_payload, encode_control_frame, encode_swim_payload, ControlFrame,
    SwimControlPayload, SwimGossipEntry, CTRL_SWIM, WIRE_VERSION,
};
use crate::node_identity::NodeId;
use crate::set_last_error;
use crate::util::MutexExt;

use super::control::admitted_peer_identity;
use super::gossip::reannounce_local_names;
use super::handshake::supports_gossip;
use super::identity_claim::publish_refuted_claim;
use super::peer::active_gossip_peers;
use super::send::claim_swim_send_to_route;
use super::HewConnMgr;
use crate::peer_binding::ClaimState;

/// Encode a SWIM control frame from a payload.
pub(super) fn encode_swim_control(payload: &SwimControlPayload) -> Option<Vec<u8>> {
    let payload_bytes = match encode_swim_payload(payload) {
        Ok(bytes) => bytes,
        Err(err) => {
            set_last_error(format!("SWIM control payload encode failure: {err}"));
            return None;
        }
    };
    let frame = ControlFrame {
        version: WIRE_VERSION,
        ctrl_kind: CTRL_SWIM,
        payload: payload_bytes,
    };
    match encode_control_frame(&frame) {
        Ok(bytes) => Some(bytes),
        Err(err) => {
            set_last_error(format!("SWIM control frame encode failure: {err}"));
            None
        }
    }
}

/// Drain the cluster's pending membership gossip as wire entries for
/// piggybacking on an outbound SWIM frame (C6).
fn node_session_for_route(
    mgr: &HewConnMgr,
    cluster: &HewCluster,
    route_slot: u16,
) -> Option<crate::envelope::NodeSessionIdentity> {
    if route_slot == mgr.local_node_id {
        return Some(crate::envelope::NodeSessionIdentity {
            node_id: mgr.local_identity?,
            session_incarnation: mgr.local_session_incarnation?,
        });
    }
    Some(crate::envelope::NodeSessionIdentity {
        node_id: super::peer::identity_for_route_slot(mgr, route_slot)?,
        session_incarnation: cluster.member_session(route_slot)?,
    })
}

#[allow(
    clippy::unnecessary_lazy_evaluations,
    reason = "cfg(test) block inside closure may return Some; not lazy-evaluable"
)]
fn route_slot_for_identity(mgr: &HewConnMgr, node_id: NodeId) -> Option<u16> {
    if Some(node_id) == mgr.local_identity {
        Some(mgr.local_node_id)
    } else {
        mgr.claims
            .0
            .lock_or_recover()
            .get(&node_id)
            .map(|claim| claim.route_slot)
            .or_else(|| mgr.auth.route_slot_for_node_id(node_id))
            .or_else(|| {
                #[cfg(test)]
                {
                    let bytes = node_id.to_bytes();
                    if bytes[..14].iter().all(|byte| *byte == 0) {
                        return Some(u16::from_be_bytes([bytes[14], bytes[15]]));
                    }
                }
                None
            })
    }
}

fn collect_swim_gossip(
    mgr: &HewConnMgr,
    cluster: &HewCluster,
    peer_node: u16,
) -> Vec<SwimGossipEntry> {
    let mut gossip: Vec<SwimGossipEntry> = cluster
        .take_swim_gossip(peer_node, cluster.max_gossip_per_msg())
        .into_iter()
        .filter_map(|(route_slot, session, state, incarnation)| {
            Some(SwimGossipEntry {
                // A membership event keeps the durable session that was
                // current when it was staged. Never stamp it with a later
                // remote session from the route table. Local self-refutation
                // events have no remote session and use this manager's own
                // authenticated identity.
                member: if route_slot == mgr.local_node_id {
                    node_session_for_route(mgr, cluster, route_slot)?
                } else {
                    crate::envelope::NodeSessionIdentity {
                        node_id: super::peer::identity_for_route_slot(mgr, route_slot)?,
                        session_incarnation: session?,
                    }
                },
                state,
                incarnation,
            })
        })
        .collect();
    // Current admitted origins remain discoverable after transition gossip
    // ages out. These records are hints; the receiver authenticates each origin.
    let mut origins = mgr
        .claims
        .0
        .lock_or_recover()
        .iter()
        .filter(|(_, claim)| {
            claim.state == crate::peer_binding::ClaimState::Published && claim.credential.is_some()
        })
        .map(|(identity, claim)| crate::envelope::NodeSessionIdentity {
            node_id: *identity,
            session_incarnation: claim.session_incarnation,
        })
        .collect::<Vec<_>>();
    origins.sort_by_key(|origin| origin.node_id.to_bytes());
    let room = cluster.max_gossip_per_msg().saturating_sub(gossip.len());
    if !origins.is_empty() && room > 0 {
        let start = mgr.relay.hint_cursor.fetch_add(room, Ordering::Relaxed) % origins.len();
        for index in 0..room.min(origins.len()) {
            let origin = origins[(start + index) % origins.len()];
            if !gossip.iter().any(|entry| entry.member == origin) {
                gossip.push(SwimGossipEntry {
                    member: origin,
                    state: crate::cluster::MEMBER_ALIVE,
                    incarnation: 0,
                });
            }
        }
    }
    gossip
}

/// Build a SWIM frame of `msg_type` for `peer_node` naming `target_node`,
/// stamped with the local node's identity and incarnation, carrying a fresh
/// piggybacked gossip batch.
fn build_swim_frame(
    mgr: &HewConnMgr,
    cluster: &HewCluster,
    peer_node: u16,
    msg_type: i32,
    target_node: u16,
) -> Option<Vec<u8>> {
    let payload = SwimControlPayload {
        msg_type,
        from: node_session_for_route(mgr, cluster, mgr.local_node_id)?,
        incarnation: cluster.local_incarnation(),
        target: if target_node == 0 {
            None
        } else {
            Some(node_session_for_route(mgr, cluster, target_node)?)
        },
        gossip: collect_swim_gossip(mgr, cluster, peer_node),
    };
    encode_swim_control(&payload)
}

/// Send a single SWIM protocol message to a specific peer node.
///
/// Used by the SWIM driver to issue direct PINGs and `PING_REQ`s, and by the
/// receiver to send the replies [`HewCluster::receive_swim`] returns.
/// `target_node` is the probed member a `PING_REQ` asks for or a forwarded
/// `ACK` vouches for; `0` for a direct PING / ACK.
///
/// Returns `0` once the message is queued ahead of the connection's other
/// frames, `-1` if no active gossip-capable connection to `peer_node_id`
/// exists or nothing can write to it.
///
/// # Safety
///
/// `mgr` must be a valid connection manager pointer for the duration of the
/// call when non-null.
pub(crate) unsafe fn hew_connmgr_send_swim(
    mgr: *mut HewConnMgr,
    peer_node_id: u16,
    msg_type: i32,
    target_node: u16,
) -> c_int {
    if mgr.is_null() {
        return -1;
    }
    // SAFETY: caller guarantees manager pointer validity for this call.
    let mgr_ref = unsafe { &*mgr };
    if mgr_ref.cluster.is_null() {
        return -1;
    }

    let Some(send_claim) = claim_swim_send_to_route(mgr_ref, peer_node_id) else {
        return -1;
    };

    // SAFETY: cluster pointer is owned by the live manager.
    let cluster = unsafe { &*mgr_ref.cluster };
    let Some(bytes) = build_swim_frame(mgr_ref, cluster, peer_node_id, msg_type, target_node)
    else {
        return -1;
    };
    if !send_claim.queue_probe(bytes) {
        return -1;
    }
    if msg_type == crate::cluster::SWIM_MSG_PING_REQ {
        cluster.note_ping_req_sent(peer_node_id, target_node);
    }
    0
}

/// Announce this node's graceful departure to every connected SWIM peer.
///
/// Node stop marks the local member LEFT and then calls this while peer IO
/// still works, so peers record a departure instead of suspecting a crash.
/// The frame carries the LEFT entry itself rather than waiting in the gossip
/// queue, which caps each batch and may hold older events ahead of it. It
/// follows every frame already queued for the peer, so replies arrive first.
/// This waits until each peer's frame is written; node stop bounds its wait
/// for this call and then cancels peer IO, which ends the writes.
///
/// # Safety
///
/// `mgr` must be null or a valid manager pointer for the duration of the call.
pub(crate) unsafe fn hew_connmgr_announce_leave(mgr: *mut HewConnMgr) {
    // SAFETY: caller guarantees `mgr` is null or valid for the call.
    let Some(mgr_ref) = (unsafe { mgr.as_ref() }) else {
        return;
    };
    // SAFETY: the cluster pointer is owned by the live manager.
    let Some(cluster) = (unsafe { mgr_ref.cluster.as_ref() }) else {
        return;
    };
    let Some(local) = node_session_for_route(mgr_ref, cluster, mgr_ref.local_node_id) else {
        return;
    };
    let incarnation = cluster.local_incarnation();
    let payload = SwimControlPayload {
        msg_type: crate::cluster::SWIM_MSG_GOSSIP,
        from: local,
        incarnation,
        target: None,
        gossip: vec![SwimGossipEntry {
            member: local,
            state: crate::cluster::MEMBER_LEFT,
            incarnation,
        }],
    };
    let Some(frame) = encode_swim_control(&payload) else {
        return;
    };
    // Queue every peer's frame before waiting for any, so that one that stopped
    // reading does not keep the others from hearing.
    // SAFETY: caller guarantees manager pointer validity for this call.
    let peers = unsafe { hew_connmgr_active_swim_peers(mgr) };
    let sends = peers
        .into_iter()
        .filter_map(|peer| {
            let claim = claim_swim_send_to_route(mgr_ref, peer)?;
            let (written, done) = std::sync::mpsc::channel();
            let sent = claim.clone().submit(
                frame.len(),
                {
                    let frame = frame.clone();
                    move || Some(frame)
                },
                move |result| {
                    let _ = written.send(result.is_ok());
                },
            );
            sent.is_ok().then_some((claim, done))
        })
        .collect::<Vec<_>>();
    for (claim, done) in sends {
        if done.recv() == Ok(true) {
            claim.finish_departure();
        }
    }
}

/// Return the node IDs of all active gossip-capable peer connections.
///
/// The SWIM driver uses this to choose indirect-probe relays (K random peers
/// excluding the probe target).
///
/// # Safety
///
/// `mgr` must be a valid pointer for the duration of the call.
pub(crate) unsafe fn hew_connmgr_active_swim_peers(mgr: *const HewConnMgr) -> Vec<u16> {
    if mgr.is_null() {
        return Vec::new();
    }
    // SAFETY: caller guarantees `mgr` is valid.
    let mgr_ref = unsafe { &*mgr };
    active_gossip_peers(mgr_ref)
        .into_iter()
        .map(|peer| peer.route_slot)
        .collect()
}

/// Handle an inbound SWIM control frame.
///
/// 1. Decode + bound the payload (fail-closed).
/// 2. Reject cross-attribution: the claimed `from_node` MUST match the
///    handshake-authenticated identity of the connection it arrived on.
/// 3. Apply piggybacked membership gossip (C6 import) and run incarnation
///    self-refutation (C5).
/// 4. Run the SWIM state machine via [`HewCluster::receive_swim`] and send the
///    replies it returns: PING -> ACK; `PING_REQ` -> PING to the probed member
///    (C4); the probed member's ACK -> ACK naming it to each requester.
/// 5. Publish a buried peer's refuting connection once its refutation has
///    readmitted it, and answer a burial of this node over this connection.
#[expect(
    clippy::too_many_lines,
    reason = "one authenticated SWIM frame runs gossip import, replies, readmission and the burial answer in order"
)]
pub(super) fn handle_swim_control_frame(
    mgr: *mut HewConnMgr,
    peer_feature_flags: u32,
    conn_id: c_int,
    claim_token: u64,
    control: &ControlFrame,
) {
    if !supports_gossip(peer_feature_flags) {
        set_last_error("connection reader rejected SWIM frame from non-gossip peer");
        return;
    }
    let payload = match decode_swim_payload(&control.payload) {
        Ok(payload) => payload,
        Err(err) => {
            set_last_error(format!(
                "connection reader SWIM payload decode failure: {err}"
            ));
            return;
        }
    };
    if mgr.is_null() {
        set_last_error("connection reader SWIM frame missing manager");
        return;
    }
    // SAFETY: reader_loop owns a live manager pointer for this connection.
    let mgr_ref = unsafe { &*mgr };
    if mgr_ref.cluster.is_null() {
        set_last_error("connection reader SWIM frame missing cluster");
        return;
    }

    // Cross-attribution defence and control-plane gate: the frame's
    // claimed sender must equal the *authenticated* (`Strict`) handshake
    // identity of the connection it arrived on. An `Unverified` (delivery-only)
    // connection resolves to 0 here and is rejected — it cannot inject SWIM
    // membership state. Waiting variant: the first inbound SWIM frame can race
    // this connection's own Reserved → Published publication. A buried peer's
    // refuting connection carries SWIM too, so the peer can refute its burial.
    let Some((authenticated, peer_identity)) = admitted_peer_identity(
        mgr,
        conn_id,
        claim_token,
        "SWIM",
        ClaimState::holds_connection,
    ) else {
        return;
    };
    let refuting = holds_refuting_claim(mgr_ref, peer_identity.node_id, conn_id, claim_token);
    if payload.from != peer_identity {
        set_last_error("connection reader SWIM sender does not match authenticated peer");
        return;
    }
    // SAFETY: cluster pointer is owned by the live node/manager.
    let cluster = unsafe { &*mgr_ref.cluster };

    let mut gossip = Vec::with_capacity(payload.gossip.len());
    for entry in &payload.gossip {
        let route_slot = route_slot_for_identity(mgr_ref, entry.member.node_id);
        let admitted_session = admitted_gossip_session(mgr_ref, entry.member.node_id);
        if admitted_session != Some(entry.member.session_incarnation) {
            // A buried peer carries no relay authority until readmitted.
            if entry.state == crate::cluster::MEMBER_ALIVE && !refuting {
                super::relay::observe_hint(
                    mgr,
                    super::relay::Carrier {
                        conn: conn_id,
                        publication: claim_token,
                    },
                    entry.member,
                );
            }
            continue;
        }
        let Some(route_slot) = route_slot else {
            continue;
        };
        gossip.push((
            route_slot,
            entry.member.session_incarnation,
            entry.state,
            entry.incarnation,
        ));
    }
    let target_node = match payload.target {
        Some(target) => {
            let Some(route_slot) = route_slot_for_identity(mgr_ref, target.node_id) else {
                set_last_error("connection reader SWIM target contains unknown NodeId");
                return;
            };
            let expected_session = admitted_gossip_session(mgr_ref, target.node_id);
            if expected_session != Some(target.session_incarnation) {
                set_last_error("connection reader SWIM target session mismatch");
                return;
            }
            route_slot
        }
        None => 0,
    };

    // SAFETY: cluster pointer is owned by the live node/manager and remains
    // valid while the reader thread is running. All driven methods
    // (apply_swim_gossip / refute_if_suspected / receive_swim) take &self
    // and synchronize internally via Mutex/Atomic, so a shared reference is
    // sound even with the SWIM driver thread concurrently calling tick().
    // C6: fold piggybacked membership gossip into our view.
    mgr_ref.record_gossip_received();
    cluster.apply_swim_gossip(&gossip);
    // C5: if any gossip suspects us, refute by bumping our incarnation. The
    // refutation rides out on our next PING/ACK as an ALIVE-about-self event.
    cluster.refute_if_suspected(&gossip);

    let mut answered_sender = false;
    for reply in cluster.receive_swim(
        payload.msg_type,
        authenticated,
        payload.incarnation,
        target_node,
    ) {
        answered_sender |= reply.to == authenticated;
        // SAFETY: manager is live for this call. A reply with no active
        // connection to its peer is dropped like any lost frame.
        let _ = unsafe { hew_connmgr_send_swim(mgr, reply.to, reply.msg_type, reply.target) };
    }

    for member in cluster.take_readmitted() {
        tell_burial(mgr_ref, cluster, member);
    }

    // A buried peer that refuted at a higher incarnation has been readmitted
    // by the frame just processed: publish its connection.
    // The names it sent before that frame were dropped, and it may never have
    // heard why: its refutation can answer another node, or outlast the
    // obituary's retention here.
    if refuting && publish_refuted_claim(mgr_ref, conn_id, claim_token) {
        let member = crate::cluster::ReadmittedMember {
            route_slot: authenticated,
            session: peer_identity.session_incarnation,
            incarnation: payload.incarnation,
        };
        tell_burial(mgr_ref, cluster, member);
    }

    // SAFETY: manager is live for this call.
    unsafe {
        answer_burial(
            mgr,
            &gossip,
            conn_id,
            claim_token,
            authenticated,
            answered_sender,
            payload.msg_type == crate::cluster::SWIM_MSG_GOSSIP,
        );
    }
}

/// Tell a readmitted member that this node had buried it, so it announces its
/// names again (see [`answer_burial`]). It answers even if it has answered an
/// obituary at this incarnation: those names may have come before this node
/// accepted them.
fn tell_burial(mgr: &HewConnMgr, cluster: &HewCluster, member: crate::cluster::ReadmittedMember) {
    let (Some(from), Some(node_id)) = (
        node_session_for_route(mgr, cluster, mgr.local_node_id),
        super::peer::identity_for_route_slot(mgr, member.route_slot),
    ) else {
        return;
    };
    let payload = SwimControlPayload {
        msg_type: crate::cluster::SWIM_MSG_GOSSIP,
        from,
        incarnation: cluster.local_incarnation(),
        target: None,
        gossip: vec![SwimGossipEntry {
            member: crate::envelope::NodeSessionIdentity {
                node_id,
                session_incarnation: member.session,
            },
            state: crate::cluster::MEMBER_DEAD,
            // Already refuted: the member must not advance past the
            // incarnation that readmitted it.
            incarnation: member.incarnation.saturating_sub(1),
        }],
    };
    let Some(claim) = claim_swim_send_to_route(mgr, member.route_slot) else {
        return;
    };
    // A connection that fails here is replaced, and its successor carries a
    // fresh snapshot of the names.
    if let Some(bytes) = encode_swim_control(&payload) {
        claim.queue(bytes);
    }
}

/// Answer a peer whose `gossip` tells this node it is DEAD. The peer dropped
/// this node's names, and readmitting this session repeats no admission
/// flush, so they are sent again over this connection, once per local
/// incarnation. The refutation goes first, unless a reply already carried it:
/// the peer readmits this node on it, so the names reach a published claim.
/// A `notice` comes from a peer that has readmitted this node and sends it
/// once, so it is always answered.
///
/// # Safety
///
/// `mgr` must be the live manager that owns this connection.
unsafe fn answer_burial(
    mgr: *mut HewConnMgr,
    gossip: &[(u16, u32, i32, u64)],
    conn_id: c_int,
    claim_token: u64,
    peer_route: u16,
    refutation_sent: bool,
    notice: bool,
) {
    // SAFETY: caller guarantees manager pointer validity.
    let mgr_ref = unsafe { &*mgr };
    if !gossip.iter().any(|&(slot, _, state, _)| {
        slot == mgr_ref.local_node_id && state == crate::cluster::MEMBER_DEAD
    }) {
        return;
    }
    // SAFETY: the manager pins its cluster.
    let incarnation = unsafe { &*mgr_ref.cluster }.local_incarnation();
    let first = claim_burial_answer(mgr_ref, conn_id, claim_token, incarnation);
    if !first && !notice {
        return;
    }
    if !refutation_sent {
        // SAFETY: caller guarantees manager pointer validity.
        let _ = unsafe { hew_connmgr_send_swim(mgr, peer_route, crate::cluster::SWIM_MSG_PING, 0) };
    }
    reannounce_local_names(mgr_ref, conn_id, claim_token);
    if let Some(claim) = super::send::claim_send(mgr_ref, conn_id, Some(claim_token)) {
        mgr_ref.service_exports.replay_session(claim.peer_session());
    }
}

/// Whether this connection's admission holds `peer`'s claim as a buried peer
/// refuting its burial.
fn holds_refuting_claim(mgr: &HewConnMgr, peer: NodeId, conn_id: c_int, claim_token: u64) -> bool {
    mgr.claims
        .0
        .lock_or_recover()
        .get(&peer)
        .is_some_and(|claim| {
            claim.conn_id == conn_id
                && claim.publication_token == claim_token
                && matches!(claim.state, ClaimState::Refuting { .. })
        })
}

/// Whether this connection has yet to answer a burial of this node at its
/// current `incarnation`, claiming the answer if so. The obituary leads every
/// frame from a burying peer until it readmits this node, so one answer per
/// connection and incarnation bounds the cost.
fn claim_burial_answer(
    mgr: &HewConnMgr,
    conn_id: c_int,
    claim_token: u64,
    incarnation: u64,
) -> bool {
    mgr.connections.access(|connections| {
        connections
            .iter()
            .find(|connection| {
                connection.conn_id == conn_id && connection.publication_token == claim_token
            })
            .is_some_and(|connection| {
                connection
                    .burial_answered
                    .fetch_max(incarnation, Ordering::SeqCst)
                    < incarnation
            })
    })
}

fn admitted_gossip_session(
    manager: &HewConnMgr,
    identity: crate::node_identity::NodeId,
) -> Option<u32> {
    if Some(identity) == manager.local_identity {
        manager.local_session_incarnation
    } else {
        manager
            .claims
            .0
            .lock_or_recover()
            .get(&identity)
            .filter(|claim| claim.state == crate::peer_binding::ClaimState::Published)
            .map(|claim| claim.session_incarnation)
    }
}
