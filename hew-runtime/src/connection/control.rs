//! Inbound control frames: registry gossip, monitor and link control.

use std::ffi::c_int;
use std::sync::atomic::Ordering;

use crate::envelope::{
    decode_link_req_payload, decode_monitor_req_payload, decode_registry_gossip_payload,
    decode_setup_result_payload, decode_terminal_payload, encode_control_frame,
    encode_registry_gossip_payload, encode_setup_result_payload, ControlFrame,
    RegistryGossipPayload, SetupResultPayload, CTRL_DEMONITOR, CTRL_LINK_DOWN, CTRL_LINK_REQ,
    CTRL_LINK_SETUP_RESULT, CTRL_MONITOR_DOWN, CTRL_MONITOR_REQ, CTRL_MONITOR_SETUP_RESULT,
    CTRL_REGISTRY_GOSSIP, CTRL_SWIM, CTRL_UNLINK, REGISTRY_GOSSIP_OP_ADD,
    REGISTRY_GOSSIP_OP_REMOVE, SETUP_STATUS_ACCEPTED, SETUP_STATUS_REFUSED,
    SETUP_STATUS_TARGET_GONE, WIRE_VERSION,
};
use crate::envelope::{encode_envelope_frame, EnvelopeFrame, EnvelopeMessage, WireFrame};
use crate::internal::types::HewActorState;
use crate::node_identity::Location;
use crate::peer_binding::ClaimState;
use crate::set_last_error;
use crate::util::MutexExt;

use super::handshake::{supports_gossip, supports_terminal_fault};
use super::peer::wait_admitted_peer_node_id_for_conn;
use super::send::{queue_on_publication, send_on_held_connection};
use super::swim::handle_swim_control_frame;
use super::{HewConnMgr, CONN_STATE_ACTIVE};

pub(super) fn encode_registry_gossip_control(
    name: &str,
    location: Location,
    is_add: bool,
) -> Option<Vec<u8>> {
    let op = if is_add {
        crate::cluster::GOSSIP_REGISTRY_ADD
    } else {
        crate::cluster::GOSSIP_REGISTRY_REMOVE
    };
    let payload = RegistryGossipPayload {
        op,
        name: name.to_owned(),
        location,
    };
    let payload = match encode_registry_gossip_payload(&payload) {
        Ok(payload) => payload,
        Err(err) => {
            set_last_error(format!(
                "registry gossip control payload encode failure: {err}"
            ));
            return None;
        }
    };
    let frame = ControlFrame {
        version: WIRE_VERSION,
        ctrl_kind: CTRL_REGISTRY_GOSSIP,
        payload,
    };
    match encode_control_frame(&frame) {
        Ok(bytes) => Some(bytes),
        Err(err) => {
            set_last_error(format!(
                "registry gossip control frame encode failure: {err}"
            ));
            None
        }
    }
}

pub(super) fn handle_control_frame(
    mgr: *mut HewConnMgr,
    peer_feature_flags: u32,
    conn_id: c_int,
    claim_token: u64,
    control: &ControlFrame,
) {
    match control.ctrl_kind {
        crate::envelope::CTRL_RELAY_OPEN
        | crate::envelope::CTRL_RELAY_CHUNK
        | crate::envelope::CTRL_RELAY_CLOSE => {
            super::relay::handle_control(mgr, conn_id, claim_token, control);
        }
        crate::envelope::CTRL_LOOKUP_REQUEST
        | crate::envelope::CTRL_LOOKUP_RESULT
        | crate::envelope::CTRL_LOOKUP_RELEASE => {
            if super::supports_lookup(peer_feature_flags) {
                if let Some((_, peer)) =
                    authenticated_peer_identity(mgr, conn_id, claim_token, "lookup")
                {
                    // SAFETY: the reader pins this authenticated manager.
                    let manager = unsafe { &*mgr };
                    crate::hew_node::lookup::handle_frame(
                        manager,
                        conn_id,
                        claim_token,
                        peer,
                        control,
                    );
                }
            }
        }
        crate::envelope::CTRL_SERVICE_OFFER
        | crate::envelope::CTRL_SERVICE_OFFER_RESULT
        | crate::envelope::CTRL_SERVICE_RETRACT => {
            handle_service_frame(mgr, peer_feature_flags, conn_id, claim_token, control);
        }
        CTRL_REGISTRY_GOSSIP => {
            handle_registry_gossip(mgr, peer_feature_flags, conn_id, claim_token, control);
        }
        CTRL_SWIM => {
            handle_swim_control_frame(mgr, peer_feature_flags, conn_id, claim_token, control);
        }
        CTRL_MONITOR_REQ => {
            handle_monitor_req_frame(mgr, conn_id, claim_token, control);
        }
        CTRL_DEMONITOR => {
            handle_demonitor_frame(mgr, conn_id, claim_token, control);
        }
        CTRL_MONITOR_DOWN => {
            handle_monitor_down_frame(mgr, conn_id, claim_token, control, peer_feature_flags);
        }
        CTRL_MONITOR_SETUP_RESULT => {
            handle_setup_result_frame(
                mgr,
                conn_id,
                claim_token,
                control,
                crate::hew_node::RemoteSetupKind::Monitor,
            );
        }
        CTRL_LINK_REQ => {
            handle_link_req_frame(mgr, conn_id, claim_token, control);
        }
        CTRL_UNLINK => {
            handle_unlink_frame(mgr, conn_id, claim_token, control);
        }
        CTRL_LINK_DOWN => {
            handle_link_down_frame(mgr, conn_id, claim_token, control, peer_feature_flags);
        }
        CTRL_LINK_SETUP_RESULT => {
            handle_setup_result_frame(
                mgr,
                conn_id,
                claim_token,
                control,
                crate::hew_node::RemoteSetupKind::Link,
            );
        }
        other => {
            set_last_error(format!(
                "connection reader unknown control frame kind {other}"
            ));
        }
    }
}

fn handle_registry_gossip(
    mgr: *mut HewConnMgr,
    peer_feature_flags: u32,
    conn_id: c_int,
    claim_token: u64,
    control: &ControlFrame,
) {
    if !supports_gossip(peer_feature_flags) {
        set_last_error("connection reader rejected registry gossip from non-gossip peer");
        return;
    }
    // Only an authenticated (`Strict`) peer may inject registry gossip.
    // An `Unverified` (delivery-only) connection carries no control-plane
    // authority — drop its gossip with a diagnostic and apply no registry
    // mutation (fail-closed).
    let Some((_, peer_identity)) =
        authenticated_peer_identity(mgr, conn_id, claim_token, "registry gossip")
    else {
        return;
    };

    let payload = match decode_registry_gossip_payload(&control.payload) {
        Ok(payload) => payload,
        Err(err) => {
            set_last_error(format!(
                "connection reader registry gossip payload decode failure: {err}"
            ));
            return;
        }
    };
    let is_add = match payload.op {
        REGISTRY_GOSSIP_OP_ADD => true,
        REGISTRY_GOSSIP_OP_REMOVE => false,
        op => {
            set_last_error(format!("connection reader registry gossip unknown op {op}"));
            return;
        }
    };
    if mgr.is_null() {
        set_last_error("connection reader registry gossip missing manager");
        return;
    }
    // SAFETY: reader_loop owns a live manager pointer for this connection.
    let mgr_ref = unsafe { &*mgr };
    if mgr_ref.cluster.is_null() {
        set_last_error("connection reader registry gossip missing cluster");
        return;
    }
    if !location_matches_node_session(payload.location, peer_identity) {
        set_last_error("registry gossip rejected a Location not owned by the authenticated peer");
        return;
    }
    mgr_ref.record_gossip_received();
    // SAFETY: a node keeps its canonical registry alive until manager teardown.
    if let Some(registry) = unsafe { mgr_ref.registry.as_ref() } {
        let claims = mgr_ref.claims.0.lock_or_recover();
        // A redial still authenticating may fail and leave this connection in
        // place, and the peer does not send these names again.
        let exact_origin = claims.get(&peer_identity.node_id).is_some_and(|claim| {
            claim.carrier() == Some((conn_id, claim_token))
                && claim.session_incarnation == peer_identity.session_incarnation
        });
        if !exact_origin {
            return;
        }
        let changed = registry.apply_origin_name(&payload.name, payload.location, is_add);
        drop(claims);
        if changed {
            registry.notify_names();
        }
    } else {
        // Standalone native cluster users retain their registered C callback.
        // SAFETY: the manager pins its cluster for this reader's lifetime.
        unsafe {
            (&*mgr_ref.cluster).apply_registry_event(&payload.name, payload.location, is_add);
        }
    }
}

fn authenticated_peer_node_id(
    mgr: *mut HewConnMgr,
    conn_id: c_int,
    claim_token: u64,
    context: &str,
    admits: impl Fn(ClaimState) -> bool,
) -> Option<u16> {
    if mgr.is_null() {
        set_last_error(format!("connection reader {context}: missing manager"));
        return None;
    }
    // SAFETY: reader_loop owns a live manager pointer for this connection.
    let mgr_ref = unsafe { &*mgr };
    // Waiting variant: an inbound control frame can race this connection's own
    // Reserved → Published publication (the reader thread starts before
    // `publish_connection_established`); one-shot frames like the peer's
    // registry-gossip flush must not be dropped inside that window.
    let authenticated = wait_admitted_peer_node_id_for_conn(mgr_ref, conn_id, claim_token, admits);
    if authenticated == 0 {
        set_last_error(format!(
            "connection reader {context}: missing authenticated peer for conn {conn_id} \
             (unverified/delivery-only connections carry no control-plane authority)"
        ));
        return None;
    }
    Some(authenticated)
}

pub(super) fn authenticated_peer_identity(
    mgr: *mut HewConnMgr,
    conn_id: c_int,
    claim_token: u64,
    context: &str,
) -> Option<(u16, crate::envelope::NodeSessionIdentity)> {
    admitted_peer_identity(mgr, conn_id, claim_token, context, |state| {
        state == ClaimState::Published
    })
}

/// As [`authenticated_peer_identity`], for a frame whose authority a settled
/// claim in any state `admits` accepts carries.
pub(super) fn admitted_peer_identity(
    mgr: *mut HewConnMgr,
    conn_id: c_int,
    claim_token: u64,
    context: &str,
    admits: impl Fn(ClaimState) -> bool,
) -> Option<(u16, crate::envelope::NodeSessionIdentity)> {
    let route_slot = authenticated_peer_node_id(mgr, conn_id, claim_token, context, admits)?;
    // SAFETY: `authenticated_peer_node_id` verified the live manager.
    let mgr = unsafe { &*mgr };
    let identity = mgr.connections.access(|connections| {
        connections
            .iter()
            .find(|connection| {
                connection.conn_id == conn_id
                    && connection.publication_token == claim_token
                    && connection.state.load(Ordering::Acquire) == CONN_STATE_ACTIVE
            })
            .and_then(|connection| {
                Some(crate::envelope::NodeSessionIdentity {
                    node_id: connection.peer_identity?,
                    session_incarnation: connection.peer_session_incarnation,
                })
            })
    });
    let Some(identity) = identity else {
        set_last_error(format!(
            "connection reader {context}: authenticated connection is missing its NodeId/session"
        ));
        return None;
    };
    Some((route_slot, identity))
}

pub(super) fn location_matches_node_session(
    location: Location,
    identity: crate::envelope::NodeSessionIdentity,
) -> bool {
    location.node() == identity.node_id
        && location.incarnation() == identity.session_incarnation
        && location
            .direct_serial()
            .is_none_or(crate::pid::actor_slot_fits_internal_alias)
}

pub(super) fn location_matches_local_session(mgr: &HewConnMgr, location: Location) -> bool {
    Some(location.node()) == mgr.local_identity
        && Some(location.incarnation()) == mgr.local_session_incarnation
        && location
            .direct_serial()
            .is_none_or(crate::pid::actor_slot_fits_internal_alias)
}

/// How the child that last held an empty role ended, or a clean stop for a
/// role that never held one.
fn vacant_role_end(target: crate::node_identity::Target) -> crate::monitor::TerminalMonitorReason {
    let crate::node_identity::Target::Role(token) = target else {
        return crate::monitor::TerminalMonitorReason::stopped();
    };
    match crate::lifetime::local_handles::carried_role(token.get())
        .map(crate::supervisor::current_actor_role)
    {
        Some(crate::supervisor::RoleOccupant::Vacant(last)) => last,
        Some(crate::supervisor::RoleOccupant::Occupied(_)) | None => {
            crate::monitor::TerminalMonitorReason::stopped()
        }
    }
}

fn send_empty_role_terminal(
    mgr: *mut HewConnMgr,
    connection: c_int,
    publication: u64,
    reference: u64,
    destination: Location,
    link: bool,
) -> u8 {
    crate::hew_node::monitor_link::send_terminal_setup_notice(
        mgr,
        connection,
        publication,
        reference,
        destination,
        crate::monitor::RemoteTerminal {
            reason: vacant_role_end(destination.target()),
            close_fault: None,
        },
        link,
    );
    SETUP_STATUS_ACCEPTED
}

fn encode_setup_result_frame(ctrl_kind: u64, result: &SetupResultPayload) -> Option<Vec<u8>> {
    let payload = match encode_setup_result_payload(result) {
        Ok(payload) => payload,
        Err(err) => {
            set_last_error(format!(
                "connection reader setup result payload encode failure: {err}"
            ));
            return None;
        }
    };
    let frame = ControlFrame {
        version: WIRE_VERSION,
        ctrl_kind,
        payload,
    };
    match encode_control_frame(&frame) {
        Ok(bytes) => Some(bytes),
        Err(err) => {
            set_last_error(format!(
                "connection reader setup result frame encode failure: {err}"
            ));
            None
        }
    }
}

fn send_setup_result_frame(
    mgr: *mut HewConnMgr,
    conn_id: c_int,
    claim_token: u64,
    ctrl_kind: u64,
    result: &SetupResultPayload,
) {
    let Some(bytes) = encode_setup_result_frame(ctrl_kind, result) else {
        return;
    };
    // SAFETY: the calling reader pins this manager.
    queue_on_publication(unsafe { &*mgr }, conn_id, claim_token, bytes);
}

/// Handle an inbound `CTRL_MONITOR_REQ`: a remote node is monitoring
/// one of our local actors. Record a target-side remote-watcher entry so the
/// terminal sweep can fan out a `CTRL_MONITOR_DOWN` when that actor dies.
///
/// Fail-closed: a malformed / oversized payload is dropped with `set_last_error`
/// and never registers a watcher — no fabricated state from untrusted bytes.
fn handle_monitor_req_frame(
    mgr: *mut HewConnMgr,
    conn_id: c_int,
    claim_token: u64,
    control: &ControlFrame,
) {
    let payload = match decode_monitor_req_payload(&control.payload) {
        Ok(payload) => payload,
        Err(err) => {
            set_last_error(format!(
                "connection reader monitor req payload decode failure: {err}"
            ));
            return;
        }
    };
    let Some((_, peer_identity)) =
        authenticated_peer_identity(mgr, conn_id, claim_token, "monitor req")
    else {
        return;
    };
    // SAFETY: the authenticated identity helper verified the manager.
    let mgr_ref = unsafe { &*mgr };
    if payload.setup_id == 0
        || !location_matches_node_session(payload.watcher, peer_identity)
        || !location_matches_local_session(mgr_ref, payload.target)
    {
        set_last_error("connection reader monitor req Location mismatch");
        return;
    }
    let Some(rt) = crate::runtime::rt_current_opt() else {
        set_last_error("connection reader monitor req: no runtime installed");
        return;
    };
    let selected = crate::lifetime::local_handles::observation_target(payload.target.target());
    if let Some(target) = selected {
        crate::hew_node::remote_setup_race_probe_wait(
            crate::hew_node::RemoteSetupKind::Monitor,
            target.actor_id(),
        );
    }
    let status = crate::connection::claim_send(mgr_ref, conn_id, Some(claim_token))
        .ok_or(crate::internal::types::AskError::Unauthorized)
        .and_then(|claim| {
            mgr_ref.service_exports.claim_observation(
                payload.target,
                peer_identity,
                payload.grant_id,
                &claim.publication_removed(),
                || match selected {
                    Some(target) => match rt.monitors.register_admitted_watcher(
                        target,
                        payload.target,
                        payload.watcher,
                        payload.ref_id,
                        false,
                        claim_token,
                        0,
                    ) {
                        crate::monitor::RemoteWatcherSetup::Registered => SETUP_STATUS_ACCEPTED,
                        crate::monitor::RemoteWatcherSetup::Terminal(reason) => {
                            crate::hew_node::monitor_link::send_terminal_setup_notice(
                                mgr,
                                conn_id,
                                claim_token,
                                payload.ref_id,
                                payload.target,
                                reason,
                                false,
                            );
                            SETUP_STATUS_ACCEPTED
                        }
                        crate::monitor::RemoteWatcherSetup::Refused => {
                            crate::envelope::SETUP_STATUS_REFUSED
                        }
                        crate::monitor::RemoteWatcherSetup::TargetGone => SETUP_STATUS_TARGET_GONE,
                    },
                    None if matches!(
                        payload.target.target(),
                        crate::node_identity::Target::Role(_)
                    ) =>
                    {
                        send_empty_role_terminal(
                            mgr,
                            conn_id,
                            claim_token,
                            payload.ref_id,
                            payload.target,
                            false,
                        )
                    }
                    None => SETUP_STATUS_TARGET_GONE,
                },
            )
        })
        .unwrap_or(crate::envelope::SETUP_STATUS_REFUSED);
    send_setup_result_frame(
        mgr,
        conn_id,
        claim_token,
        CTRL_MONITOR_SETUP_RESULT,
        &SetupResultPayload {
            setup_id: payload.setup_id,
            ref_id: payload.ref_id,
            target: payload.target,
            status,
        },
    );
}

/// Handle an inbound `CTRL_DEMONITOR`: a remote node retracted its
/// monitor of one of our local actors. Remove the target-side remote-watcher
/// entry. Idempotent / fail-closed on malformed input.
fn handle_demonitor_frame(
    mgr: *mut HewConnMgr,
    conn_id: c_int,
    claim_token: u64,
    control: &ControlFrame,
) {
    let payload = match decode_monitor_req_payload(&control.payload) {
        Ok(payload) => payload,
        Err(err) => {
            set_last_error(format!(
                "connection reader demonitor payload decode failure: {err}"
            ));
            return;
        }
    };
    let Some((_, peer_identity)) =
        authenticated_peer_identity(mgr, conn_id, claim_token, "demonitor")
    else {
        return;
    };
    // SAFETY: the authenticated identity helper verified the manager.
    let mgr_ref = unsafe { &*mgr };
    if !location_matches_node_session(payload.watcher, peer_identity)
        || !location_matches_local_session(mgr_ref, payload.target)
    {
        set_last_error("connection reader demonitor Location mismatch");
        return;
    }
    let Some(rt) = crate::runtime::rt_current_opt() else {
        return;
    };
    rt.monitors.retract_admitted_watcher(
        payload.target,
        payload.watcher,
        payload.ref_id,
        claim_token,
    );
}

fn handle_setup_result_frame(
    mgr: *mut HewConnMgr,
    conn_id: c_int,
    claim_token: u64,
    control: &ControlFrame,
    kind: crate::hew_node::RemoteSetupKind,
) {
    let payload = match decode_setup_result_payload(&control.payload) {
        Ok(payload) => payload,
        Err(err) => {
            set_last_error(format!(
                "connection reader setup result payload decode failure: {err}"
            ));
            return;
        }
    };
    let Some((_, peer_identity)) =
        authenticated_peer_identity(mgr, conn_id, claim_token, "setup result")
    else {
        return;
    };
    if payload.setup_id == 0
        || payload.ref_id == 0
        || !location_matches_node_session(payload.target, peer_identity)
    {
        set_last_error("connection reader setup result Location mismatch");
        return;
    }
    if !crate::hew_node::complete_remote_setup_reply(
        mgr,
        conn_id,
        claim_token,
        payload.setup_id,
        kind,
        &control.payload,
    ) {
        set_last_error("connection reader setup result did not match a pending setup");
    }
}

/// Handle an inbound `CTRL_MONITOR_DOWN`: the node owning an actor we
/// monitor reports that actor reached a terminal state. Atomically claim the
/// observation and enqueue DOWN in the local watcher's system mailbox.
///
/// Fail-closed on malformed input. Removing the observation before enqueue is
/// the exactly-once disambiguation: a definitive DOWN beats a later partition
/// signal for the same registration.
fn handle_monitor_down_frame(
    mgr: *mut HewConnMgr,
    conn_id: c_int,
    claim_token: u64,
    control: &ControlFrame,
    peer_feature_flags: u32,
) {
    let payload = match decode_terminal_payload(
        &control.payload,
        supports_terminal_fault(peer_feature_flags),
    ) {
        Ok(payload) => payload,
        Err(err) => {
            set_last_error(format!(
                "connection reader monitor down payload decode failure: {err}"
            ));
            return;
        }
    };
    let Some((_, peer_identity)) =
        authenticated_peer_identity(mgr, conn_id, claim_token, "monitor down")
    else {
        return;
    };
    if !location_matches_node_session(payload.target, peer_identity) {
        set_last_error("connection reader monitor down target Location mismatch");
        return;
    }
    let Ok(end_reason) = crate::internal::types::ActorEndReason::try_from(payload.end_reason)
    else {
        set_last_error("connection reader monitor down invalid terminal reason");
        return;
    };
    let crashed = end_reason == crate::internal::types::ActorEndReason::Crashed;
    if payload.reason != terminal_actor_state(crashed) as i32 {
        set_last_error("connection reader monitor down invalid terminal state");
        return;
    }
    if !(crate::internal::types::CrashKind::Crashed.tag()
        ..=crate::internal::types::CrashKind::WaitCycle.tag())
        .contains(&payload.crash_kind)
        || (!crashed && payload.crash_kind != 0)
    {
        set_last_error("connection reader monitor down invalid crash kind");
        return;
    }
    if crate::runtime::rt_current_opt().is_some_and(|rt| {
        rt.monitors
            .permits_terminal(payload.ref_id, payload.target, claim_token)
    }) {
        crate::hew_node::handle_inbound_monitor_down(&payload);
    }
}

/// Handle an inbound `CTRL_LINK_REQ`: a remote node is linking one of our local
/// actors. Establish the bidirectional cross-node link.
///
/// Fail-closed: a malformed / oversized payload is dropped with `set_last_error`
/// and never registers a link — no fabricated state from untrusted bytes. The
/// decode bar is HIGHER than monitor because a registered link can later crash a
/// real actor.
fn handle_link_req_frame(
    mgr: *mut HewConnMgr,
    conn_id: c_int,
    claim_token: u64,
    control: &ControlFrame,
) {
    let payload = match decode_link_req_payload(&control.payload) {
        Ok(payload) => payload,
        Err(err) => {
            set_last_error(format!(
                "connection reader link req payload decode failure: {err}"
            ));
            return;
        }
    };
    let Some((_, peer_identity)) =
        authenticated_peer_identity(mgr, conn_id, claim_token, "link req")
    else {
        return;
    };
    // SAFETY: the authenticated identity helper verified the manager.
    let mgr_ref = unsafe { &*mgr };
    if payload.setup_id == 0
        || !location_matches_node_session(payload.linker, peer_identity)
        || !location_matches_local_session(mgr_ref, payload.target)
    {
        set_last_error("connection reader link req Location mismatch");
        return;
    }
    let selected = crate::lifetime::local_handles::observation_target(payload.target.target());
    if payload.reciprocate == 1 {
        if let Some(target) = selected {
            crate::hew_node::remote_setup_race_probe_wait(
                crate::hew_node::RemoteSetupKind::Link,
                target.actor_id(),
            );
        }
    }
    let apply = || match selected {
        Some(target) => {
            crate::hew_node::handle_inbound_link_req(&payload, target, mgr, conn_id, claim_token)
        }
        None if matches!(
            payload.target.target(),
            crate::node_identity::Target::Role(_)
        ) =>
        {
            Some(send_empty_role_terminal(
                mgr,
                conn_id,
                claim_token,
                payload.ref_id,
                payload.target,
                true,
            ))
        }
        None => Some(SETUP_STATUS_TARGET_GONE),
    };
    let status = if payload.reciprocate == 0 {
        // A reciprocal request is authorized by its existing observation below.
        // An absent actor cannot install that reciprocal target registration.
        let status = selected
            .and_then(|target| {
                crate::hew_node::handle_inbound_link_req(
                    &payload,
                    target,
                    mgr,
                    conn_id,
                    claim_token,
                )
            })
            .unwrap_or(SETUP_STATUS_TARGET_GONE);
        Some(if status == SETUP_STATUS_ACCEPTED {
            status
        } else {
            answer_ended_link(mgr, conn_id, claim_token, &payload).unwrap_or(status)
        })
    } else if payload.reciprocate == 1 && payload.reciprocal_ref == 0 {
        crate::connection::claim_send(mgr_ref, conn_id, Some(claim_token))
            .ok_or(crate::internal::types::AskError::Unauthorized)
            .and_then(|claim| {
                mgr_ref.service_exports.claim_observation(
                    payload.target,
                    peer_identity,
                    payload.grant_id,
                    &claim.publication_removed(),
                    apply,
                )
            })
            .unwrap_or(Some(crate::envelope::SETUP_STATUS_REFUSED))
    } else {
        Some(crate::envelope::SETUP_STATUS_REFUSED)
    };
    if let Some(status) = status {
        send_setup_result_frame(
            mgr,
            conn_id,
            claim_token,
            CTRL_LINK_SETUP_RESULT,
            &SetupResultPayload {
                setup_id: payload.setup_id,
                ref_id: payload.ref_id,
                target: payload.target,
                status,
            },
        );
    }
}

/// The peer registers its end of a link again after a dropped connection, and
/// this end ended or was unlinked meanwhile: report that end.
fn answer_ended_link(
    mgr: *mut HewConnMgr,
    conn_id: c_int,
    claim_token: u64,
    payload: &crate::envelope::LinkReqPayload,
) -> Option<u8> {
    let end = crate::runtime::rt_current_opt()?
        .monitors
        .ended_link(payload)?;
    crate::hew_node::monitor_link::send_terminal_setup_notice(
        mgr,
        conn_id,
        claim_token,
        payload.ref_id,
        payload.target,
        end,
        true,
    );
    Some(SETUP_STATUS_ACCEPTED)
}

/// Handle an inbound `CTRL_UNLINK`: a remote node retracted a prior
/// link of one of our local actors. Idempotent / fail-closed on malformed input.
fn handle_unlink_frame(
    mgr: *mut HewConnMgr,
    conn_id: c_int,
    claim_token: u64,
    control: &ControlFrame,
) {
    let payload = match decode_link_req_payload(&control.payload) {
        Ok(payload) => payload,
        Err(err) => {
            set_last_error(format!(
                "connection reader unlink payload decode failure: {err}"
            ));
            return;
        }
    };
    let Some((_, peer_identity)) = authenticated_peer_identity(mgr, conn_id, claim_token, "unlink")
    else {
        return;
    };
    // SAFETY: the authenticated identity helper verified the manager.
    let mgr_ref = unsafe { &*mgr };
    if !location_matches_node_session(payload.linker, peer_identity)
        || !location_matches_local_session(mgr_ref, payload.target)
    {
        set_last_error("connection reader unlink Location mismatch");
        return;
    }
    if let Some(rt) = crate::runtime::rt_current_opt() {
        rt.monitors.retract_admitted_watcher(
            payload.target,
            payload.linker,
            payload.ref_id,
            claim_token,
        );
    }
}

/// Handle an inbound `CTRL_LINK_DOWN`: the node owning an actor we LINK
/// reports it reached a terminal state. Fire the cross-node link cascade —
/// synthesize a `HewSysMsg::Exit` into the LOCAL linked actor's mailbox and crash it
/// when the peer crashed. A monitor DOWN queues a typed mailbox notification,
/// while a link DOWN queues EXIT and applies the link policy. Fail-closed on
/// malformed input; the EXIT fires exactly once and ONLY for a link entry
/// this node registered AND ONLY when the handshake-authenticated sender of this
/// connection is the same peer that entry is linked to — otherwise neither a
/// forged `ref_id` this node never linked NOR a different, genuinely-connected
/// peer that merely guessed/learned a pending link `ref_id` can crash an actor
/// linked to another, still-alive peer.
pub(super) fn handle_link_down_frame(
    mgr: *mut HewConnMgr,
    conn_id: c_int,
    claim_token: u64,
    control: &ControlFrame,
    peer_feature_flags: u32,
) {
    let payload = match decode_terminal_payload(
        &control.payload,
        supports_terminal_fault(peer_feature_flags),
    ) {
        Ok(payload) => payload,
        Err(err) => {
            set_last_error(format!(
                "connection reader link down payload decode failure: {err}"
            ));
            return;
        }
    };
    // A link DOWN crashes the LOCAL linked actor, so it must be
    // authorized by the exact handshake-authenticated owner of the peer's
    // published claim — NOT the posture-agnostic delivery id. Using
    // `peer_node_id_for_conn` here was a bypass: it returns the *self-declared*
    // node id even for an `Unverified` (delivery-only) or a superseded
    // connection, so such a peer whose declared id happened to match a stored
    // link's `remote_node_id` could crash an actor linked to the genuine,
    // still-alive owner (`deliver_link_down_to_ref`'s `== 0` guard never fires
    // because the delivery id is nonzero). Route through the exact-owner gate so
    // an `Unverified`/superseded connection yields `None` and is dropped with a
    // diagnostic before any cross-node exit cascade.
    let Some((_, peer_identity)) =
        authenticated_peer_identity(mgr, conn_id, claim_token, "link down")
    else {
        return;
    };
    if !location_matches_node_session(payload.target, peer_identity) {
        set_last_error("connection reader link down target Location mismatch");
        return;
    }
    let Ok(end_reason) = crate::monitor::DownReason::try_from(payload.end_reason) else {
        set_last_error("connection reader link down invalid terminal reason");
        return;
    };
    let crashed = end_reason == crate::monitor::DownReason::Crashed;
    if payload.reason != terminal_actor_state(crashed) as i32 {
        set_last_error("connection reader link down invalid terminal state");
        return;
    }
    if !(crate::internal::types::CrashKind::Crashed.tag()
        ..=crate::internal::types::CrashKind::WaitCycle.tag())
        .contains(&payload.crash_kind)
        || (!crashed
            && !matches!(
                end_reason,
                crate::monitor::DownReason::MonitorLost | crate::monitor::DownReason::LocalShutdown
            )
            && payload.crash_kind != 0)
    {
        set_last_error("connection reader link down invalid crash kind");
        return;
    }
    if !crate::runtime::rt_current_opt().is_some_and(|rt| {
        rt.monitors
            .permits_terminal(payload.ref_id, payload.target, claim_token)
    }) {
        return;
    }
    crate::hew_node::handle_inbound_link_down(
        payload.ref_id,
        payload.target,
        payload.fault_code.unwrap_or_default(),
        u32::from(payload.end_reason),
        payload.crash_kind,
    );
}

fn terminal_actor_state(crashed: bool) -> HewActorState {
    if crashed {
        HewActorState::Crashed
    } else {
        HewActorState::Stopped
    }
}

fn handle_service_frame(
    mgr: *mut HewConnMgr,
    peer_feature_flags: u32,
    conn_id: c_int,
    publication: u64,
    control: &ControlFrame,
) {
    if !super::supports_structural_contracts(peer_feature_flags) {
        return;
    }
    let Some((_, peer)) = authenticated_peer_identity(mgr, conn_id, publication, "service") else {
        return;
    };
    // SAFETY: authentication retained the reader's manager publication.
    let manager = unsafe { &*mgr };
    if control.ctrl_kind == crate::envelope::CTRL_SERVICE_OFFER_RESULT {
        if let Ok(result) = decode_setup_result_payload(&control.payload) {
            manager.service_exports.acknowledge(
                crate::hew_node::ConnectionKey::new(mgr, conn_id),
                peer,
                publication,
                &result,
            );
        }
        return;
    }
    let session_scoped = super::supports_service_sessions(peer_feature_flags);
    #[cfg(test)]
    let session_scoped =
        session_scoped && !super::send::lacks_service_sessions_for_test(manager, peer.node_id);
    if control.ctrl_kind == crate::envelope::CTRL_SERVICE_RETRACT {
        if let Ok(retract) = crate::envelope::decode_service_retract_payload(&control.payload) {
            if session_scoped && location_matches_node_session(retract.target, peer) {
                manager.service_exports.retract(peer, retract.grant_id);
            }
        }
        return;
    }
    let Ok(offer) = crate::envelope::decode_service_offer_payload(&control.payload) else {
        return;
    };
    let Some(local) = manager
        .auth
        .node_identity()
        .zip(manager.auth.session_incarnation())
    else {
        return;
    };
    if !location_matches_node_session(offer.target, peer)
        || offer.recipient
            != (crate::envelope::NodeSessionIdentity {
                node_id: local.0,
                session_incarnation: local.1,
            })
    {
        return;
    }
    let result = SetupResultPayload {
        setup_id: offer.request_id,
        ref_id: offer.grant_id,
        target: offer.target,
        status: match manager.service_exports.offer(offer, session_scoped) {
            Ok(()) => SETUP_STATUS_ACCEPTED,
            Err(crate::internal::types::AskError::WorkerAtCapacity) => {
                crate::envelope::SETUP_STATUS_RESOURCE_EXHAUSTED
            }
            Err(_) => SETUP_STATUS_REFUSED,
        },
    };
    send_setup_result_frame(
        mgr,
        conn_id,
        publication,
        crate::envelope::CTRL_SERVICE_OFFER_RESULT,
        &result,
    );
}

/// Refuse a request a buried peer sent on its refuting connection, which the
/// reader drops unread. A call, monitor, link or service offer waits on its
/// answer and the connection stays open once the peer refutes, so the peer's
/// caller is told the request was refused rather than left waiting for good.
pub(super) fn refuse_unadmitted_request(
    mgr: &HewConnMgr,
    conn_id: c_int,
    claim_token: u64,
    frame: &WireFrame,
) {
    let refused = |ctrl_kind, setup_id, ref_id, target| {
        encode_setup_result_frame(
            ctrl_kind,
            &SetupResultPayload {
                setup_id,
                ref_id,
                target,
                status: SETUP_STATUS_REFUSED,
            },
        )
    };
    let bytes = match frame {
        WireFrame::Envelope(request)
            if request.request_id > 0
                && request.target.is_some()
                && matches!(request.message, EnvelopeMessage::Service { .. }) =>
        {
            encode_envelope_frame(&EnvelopeFrame {
                version: WIRE_VERSION,
                target: None,
                source: None,
                message: EnvelopeMessage::NotAdmitted,
                payload: vec![crate::hew_node::refusal_reason_code()],
                request_id: request.request_id,
                budget_ns: None,
                delivery: crate::call_metadata::DeliveryContext::default(),
            })
            .ok()
        }
        WireFrame::Control(control) => match control.ctrl_kind {
            CTRL_MONITOR_REQ => decode_monitor_req_payload(&control.payload)
                .ok()
                .filter(|request| request.setup_id != 0)
                .and_then(|request| {
                    refused(
                        CTRL_MONITOR_SETUP_RESULT,
                        request.setup_id,
                        request.ref_id,
                        request.target,
                    )
                }),
            CTRL_LINK_REQ => decode_link_req_payload(&control.payload)
                .ok()
                .filter(|request| request.setup_id != 0)
                .and_then(|request| {
                    refused(
                        CTRL_LINK_SETUP_RESULT,
                        request.setup_id,
                        request.ref_id,
                        request.target,
                    )
                }),
            crate::envelope::CTRL_LOOKUP_REQUEST => crate::hew_node::lookup::refuse(control),
            crate::envelope::CTRL_SERVICE_OFFER => {
                crate::envelope::decode_service_offer_payload(&control.payload)
                    .ok()
                    .and_then(|offer| {
                        refused(
                            crate::envelope::CTRL_SERVICE_OFFER_RESULT,
                            offer.request_id,
                            offer.grant_id,
                            offer.target,
                        )
                    })
            }
            _ => None,
        },
        WireFrame::Envelope(_) => None,
    };
    if let Some(bytes) = bytes {
        let _ = send_on_held_connection(mgr, conn_id, claim_token, bytes);
    }
}
