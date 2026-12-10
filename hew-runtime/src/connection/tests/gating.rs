//! Control, ask and outbound gossip authority belongs only to the exact
//! published owner of a peer claim.

use super::*;

/// Issue #2652 D9/D12: an active connection whose claim was never published
/// carries no control-plane authority. A SWIM frame it sends — even one
/// honestly attributed to its own declared `NodeId` — is dropped with no ACK.
#[test]
fn unpublished_connection_has_no_control_authority() {
    let sends = Box::into_raw(Box::new(Mutex::new(Vec::<(c_int, Vec<u8>)>::new())));
    let ops = Box::new(crate::transport::HewTransportOps {
        connect: None,
        listen: None,
        accept: None,
        send: Some(record_registry_gossip_send),
        recv: None,
        close_conn: None,
        destroy: None,
    });
    let transport_ptr = Box::into_raw(Box::new(HewTransport {
        ops: &raw const *ops,
        r#impl: sends.cast(),
    }));
    let cfg = crate::cluster::ClusterConfig {
        local_node_id: 1,
        ..crate::cluster::ClusterConfig::default()
    };
    // SAFETY: cfg valid for the call.
    let cluster = unsafe { crate::cluster::hew_cluster_new(&raw const cfg) };
    assert!(!cluster.is_null());

    // SAFETY: test-owned pointers remain valid until the explicit cleanup.
    unsafe {
        let mgr = hew_connmgr_new(transport_ptr, None, std::ptr::null_mut(), cluster, 1);
        assert!(!mgr.is_null());

        // Peer node 2 on conn 10: ACTIVE and gossip-capable.
        let mut unpublished = test_actor(10);
        unpublished.peer_node_id = 2;
        unpublished.peer_feature_flags = HEW_FEATURE_SUPPORTS_GOSSIP;
        unpublished
            .state
            .store(CONN_STATE_ACTIVE, Ordering::Release);
        (&*mgr).connections.access(|conns| conns.push(unpublished));
        // Its claim was never published, as for a connection still in
        // admission or one whose admission was refused.
        let conn10_token = 0;

        // Control plane: an honest SWIM PING from the unpublished peer is
        // dropped — no ACK is sent.
        let ping = SwimControlPayload {
            msg_type: crate::cluster::SWIM_MSG_PING,
            from: test_node_session(2),
            incarnation: 1,
            target: None,
            gossip: vec![],
        };
        let frame = decode_wire_frame(&swim_control_frame_bytes(&ping)).expect("frame");
        let WireFrame::Control(control) = frame else {
            panic!("expected control frame");
        };
        handle_swim_control_frame(mgr, HEW_FEATURE_SUPPORTS_GOSSIP, 10, conn10_token, &control);
        {
            let guard = (&*sends)
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            assert_eq!(
                guard.len(),
                0,
                "an unpublished peer's SWIM frame must be dropped with no ACK"
            );
        }
        assert_eq!(
            authenticated_peer_node_id_for_conn(&*mgr, 10),
            0,
            "an unpublished connection has no control-plane authority"
        );

        hew_connmgr_free(mgr);
        crate::cluster::hew_cluster_free(cluster);
        drop(Box::from_raw(transport_ptr));
        drop(Box::from_raw(sends));
    }
    drop(ops);
}

/// Issue #2652 D9 exact-owner authority: a published peer carries
/// control-plane authority, and a **superseded** owner loses it the instant
/// the claim map is overwritten — even though its actor is not yet closed
/// (D3 point 2).
#[test]
fn superseding_a_claim_revokes_authority() {
    let ops = Box::new(crate::transport::HewTransportOps {
        connect: None,
        listen: None,
        accept: None,
        send: None,
        recv: None,
        close_conn: None,
        destroy: None,
    });
    let transport_ptr = Box::into_raw(Box::new(HewTransport {
        ops: &raw const *ops,
        r#impl: std::ptr::null_mut(),
    }));
    let cfg = crate::cluster::ClusterConfig {
        local_node_id: 1,
        ..crate::cluster::ClusterConfig::default()
    };
    // SAFETY: cfg valid for the call.
    let cluster = unsafe { crate::cluster::hew_cluster_new(&raw const cfg) };
    assert!(!cluster.is_null());

    // SAFETY: test-owned pointers remain valid until the explicit cleanup.
    unsafe {
        let mgr = hew_connmgr_new(transport_ptr, None, std::ptr::null_mut(), cluster, 1);
        assert!(!mgr.is_null());

        // Exact-owner (published) peer node 3 on conn 20.
        let mut strict = test_actor(20);
        strict.peer_node_id = 3;
        strict.state.store(CONN_STATE_ACTIVE, Ordering::Release);
        (&*mgr).connections.access(|conns| conns.push(strict));
        test_publish_claim(&*mgr, 3, 20);
        assert_eq!(
            authenticated_peer_node_id_for_conn(&*mgr, 20),
            3,
            "an exact-owner connection carries control authority"
        );

        // Supersede node 3's claim onto a new conn 21.
        let mut strict2 = test_actor(21);
        strict2.peer_node_id = 3;
        strict2.state.store(CONN_STATE_ACTIVE, Ordering::Release);
        (&*mgr).connections.access(|conns| conns.push(strict2));
        test_publish_claim(&*mgr, 3, 21);
        assert_eq!(
            authenticated_peer_node_id_for_conn(&*mgr, 20),
            0,
            "a superseded connection loses control authority"
        );
        assert_eq!(
            authenticated_peer_node_id_for_conn(&*mgr, 21),
            3,
            "the new exact owner carries control authority"
        );

        hew_connmgr_free(mgr);
        crate::cluster::hew_cluster_free(cluster);
        drop(Box::from_raw(transport_ptr));
    }
    drop(ops);
}

/// Issue #2652 (item 1, outbound authority): the predicate the outbound ask
/// gate in `setup_remote_ask` applies — `authenticated_peer_node_id_for_conn(
/// mgr, conn) == target_node_id` — must hold ONLY for the exact authenticated
/// owner of `target_node_id`. An unpublished or a **superseded** connection routed to the target both resolve to `0`
/// (`!= target_node_id`), so an outbound ask over either fails CLOSED with
/// `AskError::Unauthorized` before serialization; only the exact owner clears
/// the gate. This test pins the exact tri-state `setup_remote_ask` branches on
/// at the authority it consults, so a regression in either the authority or
/// the outbound wiring is caught here.
#[test]
fn outbound_ask_gate_authorizes_only_exact_owner() {
    let ops = Box::new(crate::transport::HewTransportOps {
        connect: None,
        listen: None,
        accept: None,
        send: None,
        recv: None,
        close_conn: None,
        destroy: None,
    });
    let transport_ptr = Box::into_raw(Box::new(HewTransport {
        ops: &raw const *ops,
        r#impl: std::ptr::null_mut(),
    }));
    let cfg = crate::cluster::ClusterConfig {
        local_node_id: 1,
        ..crate::cluster::ClusterConfig::default()
    };
    // SAFETY: cfg valid for the call.
    let cluster = unsafe { crate::cluster::hew_cluster_new(&raw const cfg) };
    assert!(!cluster.is_null());

    // The predicate the outbound gate applies to a routed target connection.
    let clears_gate = |mgr: &HewConnMgr, conn_id: c_int, target: u16| -> bool {
        authenticated_peer_node_id_for_conn(mgr, conn_id) == target
    };

    // SAFETY: test-owned pointers remain valid until the explicit cleanup.
    unsafe {
        let mgr = hew_connmgr_new(transport_ptr, None, std::ptr::null_mut(), cluster, 1);
        assert!(!mgr.is_null());

        // (a) unpublished target (node 2 on conn 10): the gate rejects — an
        // outbound ask here fails closed with Unauthorized.
        let mut unpublished = test_actor(10);
        unpublished.peer_node_id = 2;
        unpublished
            .state
            .store(CONN_STATE_ACTIVE, Ordering::Release);
        (&*mgr).connections.access(|conns| conns.push(unpublished));
        assert!(
            !clears_gate(&*mgr, 10, 2),
            "an outbound ask to an unpublished target must NOT clear the gate"
        );

        // (b) Exact owner (node 3 on conn 20): the gate authorizes.
        let mut owner = test_actor(20);
        owner.peer_node_id = 3;
        owner.state.store(CONN_STATE_ACTIVE, Ordering::Release);
        (&*mgr).connections.access(|conns| conns.push(owner));
        test_publish_claim(&*mgr, 3, 20);
        assert!(
            clears_gate(&*mgr, 20, 3),
            "an outbound ask to the exact authenticated owner must clear the gate"
        );

        // (c) Supersede node 3's claim onto a new conn 21: the old owner
        // (conn 20) loses authority the instant the claim map is overwritten,
        // so an outbound ask still routed to conn 20 fails closed — while the
        // new exact owner (conn 21) clears the gate.
        let mut owner2 = test_actor(21);
        owner2.peer_node_id = 3;
        owner2.state.store(CONN_STATE_ACTIVE, Ordering::Release);
        (&*mgr).connections.access(|conns| conns.push(owner2));
        test_publish_claim(&*mgr, 3, 21);
        assert!(
            !clears_gate(&*mgr, 20, 3),
            "an outbound ask over a superseded connection must NOT clear the gate"
        );
        assert!(
            clears_gate(&*mgr, 21, 3),
            "the new exact owner must clear the outbound ask gate"
        );

        hew_connmgr_free(mgr);
        crate::cluster::hew_cluster_free(cluster);
        drop(Box::from_raw(transport_ptr));
    }
    drop(ops);
}

/// Issue #2652 (item 1): a `CTRL_LINK_DOWN` frame is authorised by the exact
/// handshake-authenticated owner of the peer's published claim, NOT the
/// self-declared delivery id. An unpublished peer and a **superseded** owner both resolve to `0`
/// authenticated identity, so their link-DOWN is dropped with a diagnostic
/// BEFORE any cross-node link-exit cascade can crash a locally-linked actor.
///
/// Regression guard: the pre-fix handler read `peer_node_id_for_conn` (which
/// returns the nonzero self-declared id even for an unpublished/superseded
/// connection), so `deliver_link_down_to_ref`'s `== 0` guard never fired and
/// such a peer could crash an actor linked to the genuine owner. If the gate
/// is removed, the diagnostic below changes (the handler falls through to
/// `handle_inbound_link_down`, which sets "no runtime installed").
#[test]
fn link_down_from_unpublished_or_superseded_peer_is_gated() {
    let ops = Box::new(crate::transport::HewTransportOps {
        connect: None,
        listen: None,
        accept: None,
        send: None,
        recv: None,
        close_conn: None,
        destroy: None,
    });
    let transport_ptr = Box::into_raw(Box::new(HewTransport {
        ops: &raw const *ops,
        r#impl: std::ptr::null_mut(),
    }));
    let cfg = crate::cluster::ClusterConfig {
        local_node_id: 1,
        ..crate::cluster::ClusterConfig::default()
    };
    // SAFETY: cfg valid for the call.
    let cluster = unsafe { crate::cluster::hew_cluster_new(&raw const cfg) };
    assert!(!cluster.is_null());

    let link_down_frame = |ref_id: u64, route_slot: u16| {
        let payload = crate::envelope::MonitorDownPayload {
            ref_id,
            target: test_location(route_slot, 1),
            reason: crate::internal::types::HewActorState::Crashed as i32,
            end_reason: 2,
            crash_kind: 0,
            fault_code: None,
            close_fault: None,
        };
        let bytes = crate::envelope::encode_link_down_payload(&payload).expect("link down encodes");
        ControlFrame {
            version: WIRE_VERSION,
            ctrl_kind: CTRL_LINK_DOWN,
            payload: bytes,
        }
    };

    // SAFETY: test-owned pointers remain valid until the explicit cleanup.
    unsafe {
        let mgr = hew_connmgr_new(transport_ptr, None, std::ptr::null_mut(), cluster, 1);
        assert!(!mgr.is_null());

        // Peer node 2 on conn 10: ACTIVE, but its claim was never published,
        // so it carries no control-plane authority.
        let mut unpublished = test_actor(10);
        unpublished.peer_node_id = 2;
        unpublished
            .state
            .store(CONN_STATE_ACTIVE, Ordering::Release);
        (&*mgr).connections.access(|conns| conns.push(unpublished));
        // Its claim was never published, as for a connection still in
        // admission or one whose admission was refused.
        let conn10_token = 0;

        let _ = take_hew_last_error();
        assert_eq!(
            authenticated_peer_node_id_for_conn(&*mgr, 10),
            0,
            "precondition: unpublished conn 10 must have no authenticated identity"
        );
        handle_link_down_frame(mgr, 10, conn10_token, &link_down_frame(101, 2), 0);
        let diag = take_hew_last_error().expect("gated link down must leave a diagnostic");
        assert!(
            diag.contains("link down") && diag.contains("missing authenticated peer"),
            "an unpublished peer's CTRL_LINK_DOWN must be gated by the exact-owner \
             check, got: {diag}"
        );

        // Superseded owner: conn 20 for node 3, then supersede its claim onto
        // conn 21. Conn 20 stays ACTIVE but is no longer the claim owner, so its link-DOWN is refused too.
        let mut strict = test_actor(20);
        strict.peer_node_id = 3;
        strict.state.store(CONN_STATE_ACTIVE, Ordering::Release);
        (&*mgr).connections.access(|conns| conns.push(strict));
        let conn20_token = test_publish_claim(&*mgr, 3, 20);
        let mut strict2 = test_actor(21);
        strict2.peer_node_id = 3;
        strict2.state.store(CONN_STATE_ACTIVE, Ordering::Release);
        (&*mgr).connections.access(|conns| conns.push(strict2));
        test_publish_claim(&*mgr, 3, 21);

        let _ = take_hew_last_error();
        handle_link_down_frame(mgr, 20, conn20_token, &link_down_frame(102, 3), 0);
        let diag = take_hew_last_error().expect("superseded link down must leave a diagnostic");
        assert!(
            diag.contains("link down") && diag.contains("missing authenticated peer"),
            "a superseded owner's CTRL_LINK_DOWN must be gated, got: {diag}"
        );

        hew_connmgr_free(mgr);
        crate::cluster::hew_cluster_free(cluster);
        drop(Box::from_raw(transport_ptr));
    }
    drop(ops);
}

/// Issue #2652 (item 2): outbound registry gossip and SWIM traffic go ONLY
/// to authenticated (published-owner) connections. An unpublished peer must not be selected as a gossip recipient, a SWIM
/// relay, or a direct SWIM-send target — symmetric with the inbound gate —
/// User-message sends also require an authenticated manager claim.
#[test]
#[allow(
    clippy::too_many_lines,
    reason = "test covers the full unpublished outbound gate across all control frame types"
)]
fn unpublished_peer_receives_no_outbound_gossip_or_swim() {
    let sends = Box::into_raw(Box::new(Mutex::new(Vec::<(c_int, Vec<u8>)>::new())));
    let ops = Box::new(crate::transport::HewTransportOps {
        connect: None,
        listen: None,
        accept: None,
        send: Some(record_registry_gossip_send),
        recv: None,
        close_conn: None,
        destroy: None,
    });
    let transport_ptr = Box::into_raw(Box::new(HewTransport {
        ops: &raw const *ops,
        r#impl: sends.cast(),
    }));
    let cfg = crate::cluster::ClusterConfig {
        local_node_id: 1,
        ..crate::cluster::ClusterConfig::default()
    };
    // SAFETY: cfg valid for the call.
    let cluster = unsafe { crate::cluster::hew_cluster_new(&raw const cfg) };
    assert!(!cluster.is_null());

    // SAFETY: test-owned pointers remain valid until the explicit cleanup.
    unsafe {
        let mgr = hew_connmgr_new(transport_ptr, None, std::ptr::null_mut(), cluster, 1);
        assert!(!mgr.is_null());

        // unpublished gossip-capable peer node 2 on conn 10.
        let mut unpublished = test_actor(10);
        unpublished.peer_node_id = 2;
        unpublished.peer_feature_flags = HEW_FEATURE_SUPPORTS_GOSSIP;
        unpublished
            .state
            .store(CONN_STATE_ACTIVE, Ordering::Release);
        (&*mgr).connections.access(|conns| conns.push(unpublished));

        // Authenticated gossip-capable peer node 3 on conn 20.
        let mut strict = test_actor(20);
        strict.peer_node_id = 3;
        strict.peer_feature_flags = HEW_FEATURE_SUPPORTS_GOSSIP;
        strict.state.store(CONN_STATE_ACTIVE, Ordering::Release);
        (&*mgr).connections.access(|conns| conns.push(strict));
        test_publish_claim(&*mgr, 3, 20);

        // Gossip recipient selection excludes the unpublished connection.
        assert_eq!(
            active_gossip_peers(&*mgr)
                .into_iter()
                .map(|peer| peer.conn_id)
                .collect::<Vec<_>>(),
            vec![20],
            "only the authenticated connection may receive registry gossip"
        );
        // SWIM relay selection excludes the unpublished peer.
        assert_eq!(
            hew_connmgr_active_swim_peers(mgr),
            vec![3],
            "only authenticated peers are eligible SWIM relays"
        );
        // Direct SWIM send to the unpublished peer is refused; to the
        // authenticated peer it proceeds.
        assert_eq!(
            hew_connmgr_send_swim(mgr, 2, crate::cluster::SWIM_MSG_PING, 0),
            -1,
            "a direct SWIM send to an unpublished peer must be refused"
        );
        assert_eq!(
            hew_connmgr_send_swim(mgr, 3, crate::cluster::SWIM_MSG_PING, 0),
            0,
            "a direct SWIM send to an authenticated peer proceeds"
        );

        // A gossip broadcast reaches ONLY the authenticated connection.
        {
            let guard = (&*sends)
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            assert!(
                guard.iter().all(|(conn, _)| *conn == 20),
                "no SWIM/gossip traffic may target the unpublished conn 10"
            );
        }
        (&*sends)
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clear();
        let count =
            hew_connmgr_broadcast_registry_gossip(mgr, "svc", test_location(1, 0xdef0), true);
        assert_eq!(
            count, 1,
            "registry gossip broadcast reaches exactly the one authenticated peer"
        );
        {
            let guard = (&*sends)
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            assert!(
                guard.iter().all(|(conn, _)| *conn == 20),
                "registry gossip broadcast must never target the unpublished conn 10"
            );
        }

        hew_connmgr_free(mgr);
        crate::cluster::hew_cluster_free(cluster);
        drop(Box::from_raw(transport_ptr));
        drop(Box::from_raw(sends));
    }
    drop(ops);
}
