//! Authenticated peer identity queries and inbound reply deposit.

use std::ffi::c_int;
use std::sync::atomic::Ordering;
use std::time::Duration;

use crate::envelope::EnvelopeFrame;
use crate::node_identity::{Location, NodeId};
use crate::peer_binding::ClaimState;
use crate::util::{CondvarExt, MutexExt};

use super::handshake::supports_gossip;
use super::identity_claim::CLAIM_RESERVE_WAIT_MS;
use super::{HewConnMgr, CONN_STATE_ACTIVE};

pub(super) struct GossipPeer {
    pub(super) conn_id: c_int,
    pub(super) publication_token: u64,
    pub(super) route_slot: u16,
    identity: NodeId,
}

/// Snapshot the recipients and their exact publications for outbound gossip.
/// The connections and claims locks never nest. Senders still claim their
/// publication before using a candidate.
pub(super) fn active_gossip_peers(mgr: &HewConnMgr) -> Vec<GossipPeer> {
    let mut candidates = mgr.connections.access(|conns| {
        conns
            .iter()
            .filter(|conn| {
                conn.state.load(Ordering::Acquire) == CONN_STATE_ACTIVE
                    && conn.peer_node_id != 0
                    && supports_gossip(conn.peer_feature_flags)
            })
            .filter_map(|conn| {
                Some(GossipPeer {
                    conn_id: conn.conn_id,
                    publication_token: conn.publication_token,
                    route_slot: conn.peer_node_id,
                    identity: conn.peer_identity?,
                })
            })
            .collect::<Vec<_>>()
    });
    let claims = mgr.claims.0.lock_or_recover();
    candidates.retain(|peer| {
        claims.get(&peer.identity).is_some_and(|claim| {
            claim.route_slot == peer.route_slot
                && claim.carrier() == Some((peer.conn_id, peer.publication_token))
        })
    });
    candidates
}

/// Select authenticated peers for a named lookup. Filtered publications
/// deliberately leave no name in the registry. In their absence we ask each
/// admitted session directly, revalidating its carrier before every request.
pub(crate) fn lookup_peers(mgr: &HewConnMgr, target: Option<Location>) -> Vec<super::SendClaim> {
    let peers = mgr
        .claims
        .0
        .lock_or_recover()
        .iter()
        .filter_map(|(identity, claim)| {
            let (_, publication) = claim.carrier()?;
            Some((*identity, publication))
        })
        .collect::<Vec<_>>();
    let mut claims = Vec::new();
    for (peer, publication) in peers {
        if let Some(claim) = super::claim_send_by_identity(mgr, peer, Some(publication)) {
            if !claim.supports_lookup() {
                continue;
            }
            if target.is_some_and(|location| {
                location.node() == peer
                    && location.incarnation() == claim.peer_session().session_incarnation
            }) {
                return vec![claim];
            }
            claims.push(claim);
        }
    }
    claims
}

/// Retire buried members whose retention has ended, then everything this
/// manager keeps for them.
///
/// The membership table decides retirement. A `Retired` claim whose route
/// slot no longer has a member belongs to a retired peer: the claim, its
/// session replay fence and its routing session go together, which frees the
/// route slot for another identity. A claim mid-admission or published is a
/// live owner and stays. Holding the claims lock fences route publication,
/// which needs this identity's claim to publish.
pub(crate) fn retire_departed_peers(mgr: &HewConnMgr, now_ms: u64) {
    if mgr.cluster.is_null() {
        return;
    }
    // SAFETY: the manager's cluster outlives every caller holding the manager.
    let cluster = unsafe { &*mgr.cluster };
    cluster.retire_buried(now_ms);
    let (lock, condvar) = &mgr.claims;
    let mut claims = lock.lock_or_recover();
    let mut forgotten = Vec::new();
    claims.retain(|identity, claim| {
        let retired =
            claim.state == ClaimState::Retired && cluster.member_state(claim.route_slot) == -1;
        if retired {
            forgotten.push(crate::envelope::NodeSessionIdentity {
                node_id: *identity,
                session_incarnation: claim.session_incarnation,
            });
        }
        !retired
    });
    for peer in &forgotten {
        // SAFETY: the manager's routing table is null or live with it.
        unsafe { crate::routing::hew_routing_forget_node(mgr.routing_table, peer.node_id) };
    }
    drop(claims);
    if !forgotten.is_empty() {
        condvar.notify_all();
    }
    // Service state locks before claims, so its share goes after they unlock.
    for peer in forgotten {
        mgr.service_exports.end_retired_session(peer);
    }
}

/// Project a receiver-local alias from the canonical identity claims. Retired
/// claims retain identity for departure observations and session replay fences
/// until the membership table retires the member.
pub(crate) fn identity_for_route_slot(mgr: &HewConnMgr, route_slot: u16) -> Option<NodeId> {
    if route_slot == mgr.local_node_id {
        return mgr.local_identity;
    }
    let identity = mgr
        .claims
        .0
        .lock_or_recover()
        .iter()
        .find_map(|(identity, claim)| (claim.route_slot == route_slot).then_some(*identity));
    #[cfg(test)]
    let identity = identity.or_else(|| mgr.auth.node_id_for_route_slot(route_slot));
    identity
}

/// The receiver-local route slot assigned to an ACTIVE connection, or `0` if
/// none. It carries no control-plane authority: a superseded connection can
/// still retain its delivery slot.
/// Security-relevant callers must use
/// [`authenticated_peer_node_id_for_conn`] instead. Retained as a test-only
/// accessor for route-publication tests; production inbound delivery routes via
/// the routing table populated at admission, not this lookup.
#[cfg(test)]
pub(crate) fn peer_node_id_for_conn(mgr: &HewConnMgr, conn_id: c_int) -> u16 {
    mgr.connections.access(|conns| {
        conns
            .iter()
            .find(|c| c.conn_id == conn_id && c.state.load(Ordering::Acquire) == CONN_STATE_ACTIVE)
            .map_or(0, |c| c.peer_node_id)
    })
}

/// The *authenticated* peer `NodeId` for a control frame arriving on `conn_id`
///. Returns `Some(node_id)` only when the connection is
/// ACTIVE and advertised a nonzero `NodeId`, and is the exact current owner
/// of a published, credential-bound claim. Any other connection carries no
/// control-plane authority, so it can never inject registry/SWIM/cluster
/// membership gossip or monitor/link control, or complete another peer's ask.
pub(crate) fn authenticated_peer_node_id_for_conn(mgr: &HewConnMgr, conn_id: c_int) -> u16 {
    // (a) the connection must be ACTIVE and advertise a nonzero NodeId.
    let claimed = mgr.connections.access(|conns| {
        conns
            .iter()
            .find(|c| {
                c.conn_id == conn_id
                    && c.state.load(Ordering::Acquire) == CONN_STATE_ACTIVE
                    && c.peer_node_id != 0
                    && c.channel.valid()
            })
            .map(|c| (c.peer_identity, c.peer_node_id))
    });
    let Some((Some(identity), route_slot)) = claimed else {
        return 0;
    };
    // (b)+(c) the connection must be the *exact current owner* of the published
    // claim for its NodeId: the claim must be
    // `Published` AND owned by THIS `conn_id`. A superseded connection
    // is still ACTIVE but its `conn_id` no longer matches the claim owner,
    // so it loses control authority the instant the map is overwritten —
    // before its actor is even closed.
    let (lock, _condvar) = &mgr.claims;
    let guard = lock
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    match guard.get(&identity) {
        Some(claim)
            if claim
                .carrier()
                .is_some_and(|(carrier, _)| carrier == conn_id) =>
        {
            route_slot
        }
        _ => 0,
    }
}

pub(crate) fn local_location_for_actor(mgr: &HewConnMgr, actor_id: u64) -> Option<Location> {
    let slot = crate::pid::hew_pid_serial(actor_id);
    Location::direct(mgr.local_identity?, slot, mgr.local_session_incarnation?).ok()
}

/// As [`authenticated_peer_node_id_for_conn`], but tolerant of this
/// connection's own admission window. `hew_connmgr_add` spawns the reader
/// thread BEFORE `install_connection_actor` pushes the `ConnectionActor` into
/// `mgr.connections` and BEFORE `publish_connection_established` transitions
/// the claim `Reserved → Published`, so an inbound control frame can arrive
/// while the connection is missing from the connections list, or listed but
/// with its claim still `Reserved`. Some of those frames are one-shot — the
/// peer's registry-gossip flush at ITS publish drains the peer's event queue
/// and is never retransmitted — so an instant deny anywhere in that window
/// permanently loses cluster state (the lookup-unresolved race).
///
/// The gate therefore keys on the CLAIMS map first, not the connections list:
/// `reserve_claim` runs strictly before the reader spawn, so a `Reserved`
/// claim owned by THIS admission — identified by `(conn_id, claim_token)`,
/// the publication token minted for this admission before the reserve — is
/// present for the entire admission window and is the complete "admission in
/// flight" signal. While that claim is `Reserved`, block on the claims
/// condvar until the local admission decision resolves; every claim
/// transition (`publish_claim` / `abort_claim` / `retire_claim` /
/// `reserve_claim`) notifies the condvar, so this is a readiness signal on a
/// local bounded step, never a poll. Once the claim is `Published` — which
/// happens strictly after the connections-list install — the connections
/// entry decides (ACTIVE state, self-declared node), matched by the
/// same publication token. An absent claim or a claim from a different
/// admission (superseded / aborted / a successor on a REUSED transport
/// `conn_id`) denies immediately and fail-closed, and the wait itself fails
/// closed on the `CLAIM_RESERVE_WAIT_MS` backstop.
///
/// The token binding matters because transport `conn_id`s are recycled: the
/// TCP transport hands out the first free slot index (`store_conn`), so a
/// reader still processing an already-read frame after its connection was
/// removed could otherwise observe a successor connection's claim under the
/// same `conn_id` and adopt that successor's authority. The publication token
/// is unique per admission (`next_publication_token`), so a stale reader's
/// gate resolves to deny the moment its own claim is gone.
#[cfg(test)]
pub(crate) fn wait_authenticated_peer_node_id_for_conn(
    mgr: &HewConnMgr,
    conn_id: c_int,
    claim_token: u64,
) -> u16 {
    wait_admitted_peer_node_id_for_conn(mgr, conn_id, claim_token, |state| {
        state == ClaimState::Published
    })
}

/// As [`wait_authenticated_peer_node_id_for_conn`], granting authority to a
/// settled claim in any state `admits` accepts. SWIM admits a buried peer's
/// refuting claim too, so the peer can learn of its burial and refute it.
pub(crate) fn wait_admitted_peer_node_id_for_conn(
    mgr: &HewConnMgr,
    conn_id: c_int,
    claim_token: u64,
    admits: impl Fn(ClaimState) -> bool,
) -> u16 {
    let deadline = std::time::Instant::now() + Duration::from_millis(CLAIM_RESERVE_WAIT_MS);
    let (lock, condvar) = &mgr.claims;
    let mut guard = lock.lock_or_recover();
    loop {
        let own_claim = guard
            .iter()
            .find(|(_, claim)| claim.conn_id == conn_id && claim.publication_token == claim_token)
            .map(|(node_id, claim)| (*node_id, claim.route_slot, claim.state));
        match own_claim {
            Some((claimed, route_slot, state)) if admits(state) => {
                // Our admission published. Publication happens strictly after
                // the connections-list install, so the entry is present; bind
                // it by the same publication token (never bare `conn_id`) and
                // apply the ACTIVE / self-declared-node checks the
                // non-waiting gate applies.
                drop(guard);
                return mgr.connections.access(|conns| {
                    conns
                        .iter()
                        .find(|c| {
                            c.conn_id == conn_id
                                && c.publication_token == claim_token
                                && c.state.load(Ordering::Acquire) == CONN_STATE_ACTIVE
                                && c.peer_identity == Some(claimed)
                                && c.peer_node_id == route_slot
                                && c.channel.valid()
                        })
                        .map_or(0, |c| c.peer_node_id)
                });
            }
            Some((_, _, ClaimState::Reserved)) => {
                // Our own admission is mid-flight (pre-install or
                // pre-publication); wait for it to publish or abort rather
                // than dropping the frame.
                let remaining = deadline.saturating_duration_since(std::time::Instant::now());
                if remaining.is_zero() {
                    return 0;
                }
                let (next_guard, _timeout) = condvar.wait_timeout_or_recover(guard, remaining);
                guard = next_guard;
            }
            // A settled claim `admits` refuses carries no authority.
            Some(_) => return 0,
            None => {
                // A published connection that a reservation is replacing
                // carries the peer's traffic until that settles; otherwise
                // this one was superseded, aborted, or is claimless (node_id
                // 0) — no authority, deny now.
                let Some((carried, route_slot)) = guard
                    .iter()
                    .find(|(_, claim)| claim.carrier() == Some((conn_id, claim_token)))
                    .map(|(node_id, claim)| (*node_id, claim.route_slot))
                else {
                    return 0;
                };
                drop(guard);
                return mgr.connections.access(|conns| {
                    conns
                        .iter()
                        .find(|c| {
                            c.conn_id == conn_id
                                && c.publication_token == claim_token
                                && c.state.load(Ordering::Acquire) == CONN_STATE_ACTIVE
                                && c.peer_identity == Some(carried)
                                && c.peer_node_id == route_slot
                                && c.channel.valid()
                        })
                        .map_or(0, |c| c.peer_node_id)
                });
            }
        }
    }
}

/// Deposit an inbound reply envelope (`request_id > 0`, `source_node_id == 0`)
/// into the reply routing table, bypassing the normal inbound router. The
/// completion validates the originating `(conn_mgr, conn_id)`
/// so a peer cannot complete or reject another peer's ask.
pub(super) fn deposit_reply_envelope(
    mgr: *mut HewConnMgr,
    conn_id: c_int,
    publication: u64,
    envelope: &EnvelopeFrame,
) {
    #[cfg(test)]
    crate::hew_node::REPLY_RECEIVED_HOOK.hit();
    // SAFETY: the reader pins this manager throughout envelope dispatch.
    if unsafe { mgr.as_ref() }
        .and_then(|manager| super::claim_send(manager, conn_id, Some(publication)))
        .is_none()
    {
        return;
    }
    if envelope.message == crate::envelope::EnvelopeMessage::NotAdmitted {
        crate::hew_node::refuse_remote_reply(
            mgr.cast_const(),
            conn_id,
            publication,
            envelope.request_id,
            &envelope.payload,
        );
    } else if envelope.message == crate::envelope::EnvelopeMessage::Rejected {
        // Rejection reply: the remote node hit its inbound ask path and sent an
        // encoded AskError reason. Mark the pending ask as failed so the
        // originating caller gets the precise remote rejection reason.
        crate::hew_node::fail_remote_reply(
            mgr.cast_const(),
            conn_id,
            publication,
            envelope.request_id,
            envelope.payload.as_slice(),
        );
    } else {
        crate::hew_node::complete_remote_reply(
            mgr.cast_const(),
            conn_id,
            publication,
            envelope.request_id,
            envelope.payload.as_slice(),
        );
    }
}
