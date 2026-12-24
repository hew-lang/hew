//! Control-frame authority, ask rejection, registry gossip and SWIM tests.

use super::*;
use crate::connection::control::encode_registry_gossip_control;

#[test]
fn link_controls_from_wrong_authenticated_peer_are_rejected() {
    let _guard = crate::runtime_test_guard();
    let mut peer = test_actor(10);
    peer.peer_node_id = 2;
    peer.state.store(CONN_STATE_ACTIVE, Ordering::Release);
    let mgr = HewConnMgr {
        connections: PoisonSafe::new(vec![peer]),
        transport: std::ptr::null_mut(),
        inbound_router: None,
        service_exports: Arc::default(),
        routing_table: std::ptr::null_mut(),
        cluster: std::ptr::null_mut(),
        reconnect_enabled: AtomicBool::new(false),
        reconnect_max_retries: AtomicU32::new(RECONNECT_DEFAULT_MAX_RETRIES),
        reconnect_shutdown: Arc::new(AtomicBool::new(false)),
        inbound_spawn_closed: Arc::new(AtomicBool::new(false)),
        inbound_ask_active: Arc::new(AtomicUsize::new(0)),
        inbound_asks: Arc::default(),
        reconnect_workers: PoisonSafe::new(Vec::new()),
        relay: relay::RelayHub::default(),
        registry: std::ptr::null(),
        seed_targets: PoisonSafe::new(Vec::new()),
        seed_identities: PoisonSafe::new(Vec::new()),
        reader_lifecycle: Arc::new(ReaderLifecycle::default()),
        inbound_admissions: Arc::new(ReaderLifecycle::default()),
        inbound_sources: Arc::default(),
        next_publication_token: AtomicU64::new(1),
        gossip_in: AtomicU64::new(0),
        gossip_out: Arc::new(AtomicU64::new(0)),
        local_node_id: 1,
        local_identity: None,
        local_session_incarnation: None,
        auth: PeerAuthSnapshot::unconfigured(),
        claims: Default::default(),
        pending_registry_flush: PoisonSafe::new(HashMap::new()),
        pending_registry_flush_count: AtomicUsize::new(0),
    };
    let mgr_ptr = std::ptr::from_ref(&mgr).cast_mut();
    // No claim exists for conn 10; any reader token denies immediately.
    let conn10_token = 1_u64;
    let payload = crate::envelope::LinkReqPayload {
        grant_id: 0,
        reciprocal_ref: 0,
        linker: test_location(9, 88),
        ref_id: 123,
        target: test_location(1, 77),
        policy_tag: 1,
        reciprocate: 0,
        setup_id: 456,
    };

    let target_serial = payload
        .target
        .direct_serial()
        .expect("direct actor fixture");

    let link_req = ControlFrame {
        version: WIRE_VERSION,
        ctrl_kind: CTRL_LINK_REQ,
        payload: crate::envelope::encode_link_req_payload(&payload)
            .expect("link request payload must encode"),
    };
    handle_control_frame(mgr_ptr, 0, 10, conn10_token, &link_req);
    assert!(
        crate::runtime::rt_current()
            .monitors
            .take_remote_watchers(target_serial)
            .is_empty(),
        "a link request claiming another node must not register a watcher"
    );

    crate::runtime::rt_current()
        .monitors
        .register_remote_link_watcher_for_test(
            target_serial,
            test_location(
                2,
                payload
                    .linker
                    .direct_serial()
                    .expect("direct actor fixture"),
            ),
            payload.ref_id,
        );
    let unlink = ControlFrame {
        version: WIRE_VERSION,
        ctrl_kind: CTRL_UNLINK,
        payload: crate::envelope::encode_link_req_payload(&payload)
            .expect("unlink payload must encode"),
    };
    handle_control_frame(mgr_ptr, 0, 10, conn10_token, &unlink);

    let watchers = crate::runtime::rt_current()
        .monitors
        .take_remote_watchers(target_serial);
    assert_eq!(
        watchers.len(),
        1,
        "mismatched unlink must not remove watcher"
    );
    assert_eq!(watchers[0].watcher.node(), test_node_id(2));
    assert_eq!(watchers[0].ref_id, payload.ref_id);
    assert!(watchers[0].is_link);
}

#[test]
fn registry_gossip_broadcast_targets_only_active_gossip_peers() {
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

    // SAFETY: test-owned pointers remain valid until the explicit cleanup below.
    unsafe {
        let mgr = hew_connmgr_new(
            transport_ptr,
            None,
            std::ptr::null_mut(),
            std::ptr::null_mut(),
            1,
        );
        assert!(!mgr.is_null());

        let mut gossip_peer = test_actor(10);
        gossip_peer.peer_node_id = 2;
        gossip_peer.peer_feature_flags = HEW_FEATURE_SUPPORTS_GOSSIP;
        gossip_peer
            .state
            .store(CONN_STATE_ACTIVE, Ordering::Release);

        let mut old_peer = test_actor(11);
        old_peer.peer_node_id = 3;
        old_peer.peer_feature_flags = 0;
        old_peer.state.store(CONN_STATE_ACTIVE, Ordering::Release);

        let mut draining_peer = test_actor(12);
        draining_peer.peer_node_id = 4;
        draining_peer.peer_feature_flags = HEW_FEATURE_SUPPORTS_GOSSIP;
        draining_peer
            .state
            .store(CONN_STATE_DRAINING, Ordering::Release);

        (&*mgr).connections.access(|conns| {
            conns.push(gossip_peer);
            conns.push(old_peer);
            conns.push(draining_peer);
        });
        // Outbound gossip goes only to authenticated
        // (`Strict` + published-owner) peers, so each candidate needs a
        // published claim. Only conn 10 also supports gossip and is ACTIVE,
        // so it remains the sole recipient.
        test_publish_claim(&*mgr, 2, 10);
        test_publish_claim(&*mgr, 3, 11);
        test_publish_claim(&*mgr, 4, 12);

        let location = test_location(2, 0x42);
        assert_eq!(
            hew_connmgr_broadcast_registry_gossip(mgr, "worker", location, true),
            1
        );

        {
            let sends_ref = &*sends;
            let sends_guard = sends_ref
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            assert_eq!(sends_guard.len(), 1);
            assert_eq!(sends_guard[0].0, 10);
            let sent = &sends_guard[0].1;
            let WireFrame::Control(control) = decode_wire_frame(sent).expect("control frame")
            else {
                panic!("registry gossip broadcast must send a control frame");
            };
            assert_eq!(control.ctrl_kind, CTRL_REGISTRY_GOSSIP);
            let payload = decode_registry_gossip_payload(&control.payload).expect("gossip payload");
            assert_eq!(payload.op, crate::cluster::GOSSIP_REGISTRY_ADD);
            assert_eq!(payload.name, "worker");
            assert_eq!(payload.location, test_location(2, 0x42));
        }

        hew_connmgr_free(mgr);
        drop(Box::from_raw(transport_ptr));
        drop(Box::from_raw(sends));
    }
    drop(ops);
}

/// A PING SWIM frame is answered with an ACK, and the cross-attribution
/// guard rejects a frame whose `from` identity does not match the handshake
/// identity and session of the connection it arrived on.
#[test]
fn swim_ping_is_acked_and_cross_attribution_is_rejected() {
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

        // Active gossip-capable peer node 2 on conn 10.
        let mut peer = test_actor(10);
        peer.peer_node_id = 2;
        peer.peer_feature_flags = HEW_FEATURE_SUPPORTS_GOSSIP;
        peer.state.store(CONN_STATE_ACTIVE, Ordering::Release);
        (&*mgr).connections.access(|conns| conns.push(peer));
        // Model node 2 as the admitted, published owner of its NodeId so the
        // exact-owner control gate accepts its SWIM frames.
        let conn10_token = test_publish_claim(&*mgr, 2, 10);

        // Honest PING from node 2 (matches the conn's authenticated id).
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

        // An ACK must have been sent back on conn 10.
        {
            let guard = (&*sends)
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            assert_eq!(guard.len(), 1, "PING must produce exactly one ACK send");
            assert_eq!(guard[0].0, 10);
            let sent = &guard[0].1;
            let WireFrame::Control(ctrl) = decode_wire_frame(sent).expect("ack frame") else {
                panic!("ack must be a control frame");
            };
            assert_eq!(ctrl.ctrl_kind, CTRL_SWIM);
            let ack = decode_swim_payload(&ctrl.payload).expect("ack payload");
            assert_eq!(ack.msg_type, crate::cluster::SWIM_MSG_ACK);
            assert_eq!(
                ack.from,
                test_node_session(1),
                "ACK is stamped with our local node identity and session"
            );
        }

        // Spoofed PING claiming to be node 9 on node 2's connection is
        // rejected — no further send.
        let spoof = SwimControlPayload {
            msg_type: crate::cluster::SWIM_MSG_PING,
            from: test_node_session(9),
            incarnation: 1,
            target: None,
            gossip: vec![],
        };
        let spoof_frame = decode_wire_frame(&swim_control_frame_bytes(&spoof)).expect("frame");
        let WireFrame::Control(spoof_control) = spoof_frame else {
            panic!("expected control frame");
        };
        handle_swim_control_frame(
            mgr,
            HEW_FEATURE_SUPPORTS_GOSSIP,
            10,
            conn10_token,
            &spoof_control,
        );
        {
            let guard = (&*sends)
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            assert_eq!(
                guard.len(),
                1,
                "cross-attributed PING must be dropped without an ACK"
            );
        }

        hew_connmgr_free(mgr);
        crate::cluster::hew_cluster_free(cluster);
        drop(Box::from_raw(transport_ptr));
        drop(Box::from_raw(sends));
    }
    drop(ops);
}

/// An inbound SWIM frame carrying piggybacked DEAD gossip about a third
/// node folds that transition into the local membership view (C6 import).
#[test]
fn swim_frame_imports_piggybacked_gossip() {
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
        // Pre-seed node 3 as ALIVE so the gossip can transition it.
        let addr = std::ffi::CString::new("10.0.0.3:9000").unwrap();
        crate::cluster::hew_cluster_join(cluster, 3, addr.as_ptr());

        let mgr = hew_connmgr_new(transport_ptr, None, std::ptr::null_mut(), cluster, 1);
        assert!(!mgr.is_null());

        let mut peer = test_actor(10);
        peer.peer_node_id = 2;
        peer.peer_feature_flags = HEW_FEATURE_SUPPORTS_GOSSIP;
        peer.state.store(CONN_STATE_ACTIVE, Ordering::Release);
        (&*mgr).connections.access(|conns| conns.push(peer));
        // Model node 2 as the admitted, published owner of its NodeId so the
        // exact-owner control gate accepts its gossip.
        let conn10_token = test_publish_claim(&*mgr, 2, 10);
        // A relay's membership allegation may update an already authenticated
        // origin session; it cannot enrol an unknown origin by itself.
        let origin = test_actor(11);
        origin.state.store(CONN_STATE_ACTIVE, Ordering::Release);
        (&*mgr).connections.access(|conns| conns.push(origin));
        test_publish_claim(&*mgr, 3, 11);

        // ACK from node 2 carrying DEAD-about-node-3 gossip.
        let ack = SwimControlPayload {
            msg_type: crate::cluster::SWIM_MSG_ACK,
            from: test_node_session(2),
            incarnation: 1,
            target: None,
            gossip: vec![SwimGossipEntry {
                member: test_node_session(3),
                state: crate::cluster::MEMBER_DEAD,
                incarnation: 5,
            }],
        };
        let frame = decode_wire_frame(&swim_control_frame_bytes(&ack)).expect("frame");
        let WireFrame::Control(control) = frame else {
            panic!("expected control frame");
        };
        handle_swim_control_frame(mgr, HEW_FEATURE_SUPPORTS_GOSSIP, 10, conn10_token, &control);

        // Node 3 must now be DEAD in our membership view.
        assert_eq!(
            crate::cluster::hew_cluster_member_state(cluster, 3),
            crate::cluster::MEMBER_DEAD,
            "piggybacked DEAD gossip must transition node 3 to DEAD"
        );

        hew_connmgr_free(mgr);
        crate::cluster::hew_cluster_free(cluster);
        drop(Box::from_raw(transport_ptr));
        drop(Box::from_raw(sends));
    }
    drop(ops);
}

#[test]
fn registry_names_require_the_exact_authenticated_origin_session_and_publication() {
    let mut transport = HewTransport {
        ops: std::ptr::null(),
        r#impl: std::ptr::null_mut(),
    };
    let registry = crate::hew_node::HewRegistry::default();
    let config = crate::cluster::ClusterConfig {
        local_node_id: 1,
        ..Default::default()
    };
    // SAFETY: every borrowed object remains live until explicit manager teardown.
    unsafe {
        let cluster = crate::cluster::hew_cluster_new(&raw const config);
        let mgr = hew_connmgr_new(&raw mut transport, None, std::ptr::null_mut(), cluster, 1);
        (*mgr).registry = &raw const registry;
        for conn in [10, 11] {
            let mut actor = test_actor(conn);
            actor.peer_node_id = if conn == 10 { 2 } else { 3 };
            actor.peer_feature_flags = HEW_FEATURE_SUPPORTS_GOSSIP;
            actor.state.store(CONN_STATE_ACTIVE, Ordering::Release);
            (&*mgr)
                .connections
                .access(|connections| connections.push(actor));
        }
        let relay_token = test_publish_claim(&*mgr, 2, 10);
        let origin_token = test_publish_claim(&*mgr, 3, 11);
        let old_session = test_node_session(3);
        let old_location = test_location(3, 88);
        let bytes = encode_registry_gossip_control("origin", old_location, true).unwrap();
        let WireFrame::Control(old) = decode_wire_frame(&bytes).unwrap() else {
            panic!("control frame");
        };
        handle_control_frame(mgr, HEW_FEATURE_SUPPORTS_GOSSIP, 10, relay_token, &old);
        assert_eq!(registry.current_local_name(old_session, "origin"), None);
        handle_control_frame(mgr, HEW_FEATURE_SUPPORTS_GOSSIP, 11, origin_token, &old);
        assert_eq!(
            registry.current_local_name(old_session, "origin"),
            Some(old_location)
        );

        let token = next_publication_token(&*mgr).unwrap();
        let mut replacement = test_actor(12);
        replacement.peer_identity = Some(old_session.node_id);
        replacement.peer_node_id = 3;
        replacement.peer_session_incarnation = 2;
        replacement.publication_token = token;
        replacement
            .state
            .store(CONN_STATE_ACTIVE, Ordering::Release);
        (&*mgr)
            .connections
            .access(|connections| connections.push(replacement));
        assert!(matches!(
            reserve_identity_claim(
                &*mgr,
                old_session.node_id,
                3,
                2,
                None,
                12,
                token,
                None,
                TEST_ADMISSION,
                Commit::Initiator(0)
            ),
            ClaimReservation::Reserved { .. }
        ));
        assert!(publish_identity_claim(
            &*mgr,
            old_session.node_id,
            12,
            token
        ));
        assert_eq!(registry.current_local_name(old_session, "origin"), None);
        // Neither the old connection nor a stale body on the new connection
        // can resurrect a predecessor registration after fresh publication.
        handle_control_frame(mgr, HEW_FEATURE_SUPPORTS_GOSSIP, 11, origin_token, &old);
        handle_control_frame(mgr, HEW_FEATURE_SUPPORTS_GOSSIP, 12, token, &old);
        assert_eq!(registry.current_local_name(old_session, "origin"), None);
        let fresh_session = crate::envelope::NodeSessionIdentity {
            node_id: old_session.node_id,
            session_incarnation: 2,
        };
        let fresh_location = Location::direct(old_session.node_id, 89, 2).unwrap();
        let bytes = encode_registry_gossip_control("origin", fresh_location, true).unwrap();
        let WireFrame::Control(fresh) = decode_wire_frame(&bytes).unwrap() else {
            panic!("control frame");
        };
        handle_control_frame(mgr, HEW_FEATURE_SUPPORTS_GOSSIP, 12, token, &fresh);
        assert_eq!(
            registry.current_local_name(fresh_session, "origin"),
            Some(fresh_location)
        );
        handle_control_frame(mgr, HEW_FEATURE_SUPPORTS_GOSSIP, 11, origin_token, &old);
        assert_eq!(
            registry.current_local_name(fresh_session, "origin"),
            Some(fresh_location)
        );
        hew_connmgr_free(mgr);
        crate::cluster::hew_cluster_free(cluster);
    }
}

/// A peer that declared this session dead dropped its registered names. The
/// refutation readmits the same session over the same connection, so the
/// refuting node must announce its names again or they stay missing for as
/// long as that connection lives. The refutation goes out first: a peer that
/// admitted this node only to refute drops anything else until it readmits.
#[test]
#[expect(
    clippy::too_many_lines,
    reason = "one fixture follows a suspicion, a burial and a stale repeat in order"
)]
fn refuting_a_death_reannounces_local_names() {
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
    let registry = crate::hew_node::HewRegistry::default();
    let cfg = crate::cluster::ClusterConfig {
        local_node_id: 1,
        ..crate::cluster::ClusterConfig::default()
    };
    let local_name = test_location(1, 0x51);
    let sent_controls = || {
        // SAFETY: the test owns `sends` until the cleanup below.
        let guard = unsafe { &*sends }
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        guard
            .iter()
            .map(|(conn, sealed)| {
                let WireFrame::Control(control) = decode_wire_frame(sealed).expect("frame") else {
                    panic!("expected a control frame");
                };
                (*conn, control)
            })
            .collect::<Vec<_>>()
    };
    // SAFETY: test-owned pointers remain valid until the explicit cleanup.
    unsafe {
        let cluster = crate::cluster::hew_cluster_new(&raw const cfg);
        let mgr = hew_connmgr_new(transport_ptr, None, std::ptr::null_mut(), cluster, 1);
        (*mgr).registry = &raw const registry;
        assert!(registry.apply_origin_name("relay", local_name, true));

        let mut peer = test_actor(10);
        peer.peer_node_id = 2;
        peer.peer_feature_flags = HEW_FEATURE_SUPPORTS_GOSSIP;
        peer.state.store(CONN_STATE_ACTIVE, Ordering::Release);
        (&*mgr).connections.access(|conns| conns.push(peer));
        let token = test_publish_claim(&*mgr, 2, 10);

        let swim_ack = |state: i32, incarnation: u64| {
            let ack = SwimControlPayload {
                msg_type: crate::cluster::SWIM_MSG_ACK,
                from: test_node_session(2),
                incarnation: 1,
                target: None,
                gossip: vec![SwimGossipEntry {
                    member: test_node_session(1),
                    state,
                    incarnation,
                }],
            };
            let WireFrame::Control(control) =
                decode_wire_frame(&swim_control_frame_bytes(&ack)).expect("frame")
            else {
                panic!("expected control frame");
            };
            control
        };

        // A suspicion is refuted without touching names the peer still holds.
        let suspected = swim_ack(crate::cluster::MEMBER_SUSPECT, 4);
        handle_swim_control_frame(mgr, HEW_FEATURE_SUPPORTS_GOSSIP, 10, token, &suspected);
        assert!(sent_controls().is_empty());

        // Refuting at 4 moved us to 5; the burial carries the current incarnation.
        let buried = swim_ack(crate::cluster::MEMBER_DEAD, 5);
        handle_swim_control_frame(mgr, HEW_FEATURE_SUPPORTS_GOSSIP, 10, token, &buried);
        let sent = sent_controls();
        assert_eq!(
            sent.len(),
            2,
            "the refutation, then one re-announcement per local name"
        );
        assert!(sent.iter().all(|(conn, _)| *conn == 10));
        assert_eq!(sent[0].1.ctrl_kind, CTRL_SWIM);
        let refutation = decode_swim_payload(&sent[0].1.payload).expect("SWIM payload");
        assert_eq!(refutation.msg_type, crate::cluster::SWIM_MSG_PING);
        assert_eq!(refutation.incarnation, 6, "refuted past the burial at 5");
        assert_eq!(sent[1].1.ctrl_kind, CTRL_REGISTRY_GOSSIP);
        let payload = decode_registry_gossip_payload(&sent[1].1.payload).expect("payload");
        assert_eq!(payload.op, crate::cluster::GOSSIP_REGISTRY_ADD);
        assert_eq!(payload.name, "relay");
        assert_eq!(payload.location, local_name);

        // The same burial relayed again is stale once refuted: no second broadcast.
        let sent_before = (*sends)
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .len();
        handle_swim_control_frame(mgr, HEW_FEATURE_SUPPORTS_GOSSIP, 10, token, &buried);
        let sent_after = (*sends)
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .len();
        assert_eq!(
            sent_after, sent_before,
            "a stale burial is not re-announced"
        );

        // The peer can readmit this node after dropping that answer. Its notice
        // names the same burial, and is answered at the same incarnation.
        let notice = SwimControlPayload {
            msg_type: crate::cluster::SWIM_MSG_GOSSIP,
            from: test_node_session(2),
            incarnation: 1,
            target: None,
            gossip: vec![SwimGossipEntry {
                member: test_node_session(1),
                state: crate::cluster::MEMBER_DEAD,
                incarnation: 5,
            }],
        };
        let WireFrame::Control(notice) =
            decode_wire_frame(&swim_control_frame_bytes(&notice)).expect("frame")
        else {
            panic!("expected control frame");
        };
        handle_swim_control_frame(mgr, HEW_FEATURE_SUPPORTS_GOSSIP, 10, token, &notice);
        let sent = sent_controls().split_off(sent_after);
        assert_eq!(sent.len(), 2, "the refutation and the name again");
        assert_eq!(sent[1].1.ctrl_kind, CTRL_REGISTRY_GOSSIP);
        assert_eq!((*cluster).local_incarnation(), 6, "already refuted");

        hew_connmgr_free(mgr);
        crate::cluster::hew_cluster_free(cluster);
        drop(Box::from_raw(transport_ptr));
        drop(Box::from_raw(sends));
    }
    drop(ops);
}

/// A burial and its refutation can both reach this node as gossip from a third
/// member. This node dropped the member's names with the burial, so it must
/// tell the member, which otherwise never learns that they are missing here.
#[test]
#[expect(
    clippy::too_many_lines,
    reason = "one member is buried and readmitted twice over the same fixture"
)]
fn readmission_by_gossip_tells_the_member_it_was_buried() {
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
    let registry = crate::hew_node::HewRegistry::default();
    let cfg = crate::cluster::ClusterConfig {
        local_node_id: 1,
        ..crate::cluster::ClusterConfig::default()
    };
    // SAFETY: test-owned pointers remain valid until the explicit cleanup.
    unsafe {
        let cluster = crate::cluster::hew_cluster_new(&raw const cfg);
        let mgr = hew_connmgr_new(transport_ptr, None, std::ptr::null_mut(), cluster, 1);
        (*mgr).registry = &raw const registry;
        let mut tokens = Vec::new();
        for (slot, conn_id) in [(2, 10), (3, 11)] {
            let mut peer = test_actor(conn_id);
            peer.peer_node_id = slot;
            peer.peer_feature_flags = HEW_FEATURE_SUPPORTS_GOSSIP;
            peer.state.store(CONN_STATE_ACTIVE, Ordering::Release);
            (&*mgr).connections.access(|conns| conns.push(peer));
            let token = test_publish_claim(&*mgr, slot, conn_id);
            assert!((*cluster).admit_authenticated_session(slot, 1));
            assert_eq!(
                crate::cluster::hew_cluster_notify_connection_established_for_token(
                    cluster, slot, token
                ),
                0
            );
            tokens.push(token);
        }
        // Deliver an ACK from `slot`; returns the frames it caused.
        let deliver = |slot: u16, incarnation: u64, gossip: Vec<SwimGossipEntry>| {
            let frame = SwimControlPayload {
                msg_type: crate::cluster::SWIM_MSG_ACK,
                from: test_node_session(slot),
                incarnation,
                target: None,
                gossip,
            };
            let WireFrame::Control(control) =
                decode_wire_frame(&swim_control_frame_bytes(&frame)).expect("frame")
            else {
                panic!("expected control frame");
            };
            let (conn, token) = if slot == 2 {
                (10, tokens[0])
            } else {
                (11, tokens[1])
            };
            handle_swim_control_frame(mgr, HEW_FEATURE_SUPPORTS_GOSSIP, conn, token, &control);
            std::mem::take(
                &mut *(*sends)
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner),
            )
        };
        // Member 2 reports member 3 in `state`.
        let report = |state: i32, incarnation: u64| {
            let member = test_node_session(3);
            deliver(
                2,
                1,
                vec![SwimGossipEntry {
                    member,
                    state,
                    incarnation,
                }],
            )
        };

        assert!(report(crate::cluster::MEMBER_DEAD, 4).is_empty());
        assert_eq!((*cluster).member_state(3), crate::cluster::MEMBER_DEAD);
        let sent = report(crate::cluster::MEMBER_ALIVE, 5);
        assert_eq!((*cluster).member_state(3), crate::cluster::MEMBER_ALIVE);
        assert_eq!(sent.len(), 1, "one obituary, to the readmitted member");
        assert_eq!(sent[0].0, 11);
        let WireFrame::Control(control) = decode_wire_frame(&sent[0].1).expect("frame") else {
            panic!("expected control frame");
        };
        let obituary = decode_swim_payload(&control.payload).expect("SWIM payload");
        assert_eq!(obituary.gossip.len(), 1);
        assert_eq!(obituary.gossip[0].member, test_node_session(3));
        assert_eq!(obituary.gossip[0].state, crate::cluster::MEMBER_DEAD);
        assert_eq!(
            obituary.gossip[0].incarnation, 4,
            "below the incarnation that already refuted it"
        );
        // A live member's new incarnation owes nothing.
        assert!(report(crate::cluster::MEMBER_ALIVE, 6).is_empty());

        // A suspicion about the refuted incarnation can arrive before the
        // refutation itself, and lifts the burial. The member is told then: the
        // contact that clears the suspicion is no readmission.
        assert!(report(crate::cluster::MEMBER_DEAD, 6).is_empty());
        let sent = report(crate::cluster::MEMBER_SUSPECT, 7);
        assert_eq!(sent.len(), 1, "one obituary, to the suspected member");
        assert_eq!(sent[0].0, 11);
        assert!(deliver(3, 7, Vec::new()).is_empty());
        assert_eq!((*cluster).member_state(3), crate::cluster::MEMBER_ALIVE);

        // The member is told over the connection it has while a redial of it is
        // still authenticating: that redial may fail and leave this one.
        assert!(report(crate::cluster::MEMBER_DEAD, 7).is_empty());
        assert!(matches!(
            reserve_claim(&*mgr, 3, None, 12, 900),
            ClaimReservation::Reserved { .. }
        ));
        let sent = deliver(3, 8, Vec::new());
        assert_eq!(sent.len(), 1, "told despite the reservation");
        assert_eq!(sent[0].0, 11);
        // It answers over the same connection, and sends its names only once.
        let location = test_location(3, 88);
        let bytes = encode_registry_gossip_control("origin", location, true).unwrap();
        let WireFrame::Control(name) = decode_wire_frame(&bytes).unwrap() else {
            panic!("control frame");
        };
        handle_control_frame(mgr, HEW_FEATURE_SUPPORTS_GOSSIP, 11, tokens[1], &name);
        assert_eq!(
            registry.current_local_name(test_node_session(3), "origin"),
            Some(location)
        );

        hew_connmgr_free(mgr);
        crate::cluster::hew_cluster_free(cluster);
        drop(Box::from_raw(transport_ptr));
        drop(Box::from_raw(sends));
    }
    drop(ops);
}

struct DownFrameCase {
    ctrl_kind: u64,
    ref_id: u64,
    slot: u64,
    fault_code: Option<i32>,
    end_reason: u8,
    crash_kind: i32,
    expected_err: Option<&'static str>,
}

fn check_down_frame_diagnostic(mgr: *mut HewConnMgr, token: u64, case: &DownFrameCase) {
    let payload = crate::envelope::MonitorDownPayload {
        ref_id: case.ref_id,
        target: test_location(3, case.slot),
        reason: crate::internal::types::HewActorState::Crashed as i32,
        end_reason: case.end_reason,
        crash_kind: case.crash_kind,
        fault_code: case.fault_code,
        close_fault: None,
    };
    let frame = ControlFrame {
        version: WIRE_VERSION,
        ctrl_kind: case.ctrl_kind,
        payload: crate::envelope::encode_terminal_payload(&payload, true).unwrap(),
    };
    handle_control_frame(mgr, HEW_FEATURE_SUPPORTS_TERMINAL_FAULT, 10, token, &frame);
    let actual = take_hew_last_error();
    match case.expected_err {
        Some(needle) => {
            let err = actual.expect("expected control-frame diagnostic");
            assert!(err.contains(needle), "unexpected diagnostic: {err}");
        }
        None => assert_eq!(actual, None),
    }
}

#[test]
fn monitor_down_and_link_down_frames_preserve_peer_fault_reason() {
    use crate::envelope::CTRL_MONITOR_DOWN;
    use crate::internal::types::{
        ActorEndReason, CrashKind, HEW_TRAP_DIVIDE_BY_ZERO, HEW_TRAP_HEAP_EXCEEDED,
    };
    use crate::monitor::DownReason;

    let _guard = crate::runtime_test_guard();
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
    // SAFETY: cfg is valid for the duration of the call.
    let cluster = unsafe { crate::cluster::hew_cluster_new(&raw const cfg) };
    assert!(!cluster.is_null());

    // SAFETY: test-owned manager, transport, and cluster outlive frame dispatch.
    unsafe {
        let mgr = hew_connmgr_new(transport_ptr, None, std::ptr::null_mut(), cluster, 1);
        assert!(!mgr.is_null());

        let mut peer = test_actor(10);
        peer.peer_node_id = 3;
        peer.state.store(CONN_STATE_ACTIVE, Ordering::Release);
        (&*mgr).connections.access(|conns| conns.push(peer));
        let token = test_publish_claim(&*mgr, 3, 10);

        let _ = take_hew_last_error();
        let cases = [
            DownFrameCase {
                ctrl_kind: CTRL_MONITOR_DOWN,
                ref_id: 101,
                slot: 44,
                fault_code: None,
                end_reason: DownReason::MonitorLost as u8,
                crash_kind: 0,
                expected_err: Some("monitor down invalid terminal reason"),
            },
            DownFrameCase {
                ctrl_kind: CTRL_MONITOR_DOWN,
                ref_id: 102,
                slot: 45,
                fault_code: Some(HEW_TRAP_DIVIDE_BY_ZERO),
                end_reason: ActorEndReason::Crashed as u8,
                crash_kind: CrashKind::Crashed as i32,
                expected_err: None,
            },
            DownFrameCase {
                ctrl_kind: CTRL_LINK_DOWN,
                ref_id: 201,
                slot: 46,
                fault_code: None,
                end_reason: 99,
                crash_kind: CrashKind::HeapExceeded as i32,
                expected_err: Some("is not a known actor end reason"),
            },
            DownFrameCase {
                ctrl_kind: CTRL_LINK_DOWN,
                ref_id: 202,
                slot: 47,
                fault_code: Some(HEW_TRAP_HEAP_EXCEEDED),
                end_reason: DownReason::Crashed as u8,
                crash_kind: CrashKind::HeapExceeded as i32,
                expected_err: None,
            },
        ];
        for case in &cases {
            check_down_frame_diagnostic(mgr, token, case);
        }

        hew_connmgr_free(mgr);
        crate::cluster::hew_cluster_free(cluster);
        drop(Box::from_raw(transport_ptr));
        drop(Box::from_raw(sends));
    }
    drop(ops);
}
