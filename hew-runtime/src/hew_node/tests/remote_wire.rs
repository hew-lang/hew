//! Granted actor calls and authenticated admission over real transports.

use super::inbound::{connect_started_nodes, SimulatedNodeClock};
use super::*;

#[test]
fn two_node_remote_ask_reply_records_remote_attribution() {
    let _guard = crate::runtime_test_guard();
    let _trace_guard = crate::tracing::tracing_test_guard();
    let _real_sched;
    crate::registry::hew_registry_clear();
    register_test_u32_codec(test_dispatch(), 1, c"tests.Counter.handle");

    let (node1, _node1_port, node2, node2_port) = start_authorized_tcp_pair(303, 304);
    _real_sched = init_real_scheduler();
    crate::tracing::hew_trace_enable(1);

    crate::pid::hew_pid_set_local_node(304);
    let echo_actor = spawn_remote_test_actor(ask_probe_dispatch);
    crate::pid::hew_pid_set_local_node(303);
    assert!(!echo_actor.is_null(), "actor spawn failed");
    // SAFETY: actor was just spawned and remains live until teardown.
    let actor_id = unsafe { (*echo_actor).id };
    assert_eq!(crate::pid::hew_pid_node(actor_id), 304);

    let connect_addr = CString::new(format!("127.0.0.1:{node2_port}")).unwrap();
    connect_started_nodes(&node1, &node2, &connect_addr);

    let send_value: u32 = 21;
    let target = granted_target_for_node(&node1, &node2, actor_id, test_dispatch(), 1);
    // SAFETY: send_value is a valid u32 request and the reply codec returns a u32.
    let (reply, status) = unsafe {
        ask_for_test(
            target.route(),
            test_dispatch(),
            1,
            (&raw const send_value).cast::<c_void>().cast_mut(),
            std::mem::size_of::<u32>(),
            NO_ASK_DEADLINE_MS,
            std::mem::size_of::<u32>(),
        )
    };
    assert_eq!(status, AskError::None as i32);
    assert_eq!(
        u32::from_ne_bytes(reply[..4].try_into().expect("u32 reply")),
        42
    );

    let snapshot = crate::tracing::trace_snapshot(None, None, 256)
        .expect("inbound ask trace snapshot must be readable");
    let inbound_ask = snapshot
        .events
        .iter()
        .find(|record| {
            record.event.event_type == crate::tracing::SPAN_SEND
                && record.event.msg_type == 1
                && record.destination_actor_id == Some(actor_id)
        })
        .expect("real inbound ask must trace delivery to its local target");
    assert_eq!(inbound_ask.source_actor_id, None);
    assert_eq!(
        inbound_ask.source_attribution,
        crate::tracing::TraceActorAttribution::RemoteUnknown
    );
    assert_eq!(
        inbound_ask.destination_attribution,
        crate::tracing::TraceActorAttribution::LocalActor
    );
    assert_eq!(
        inbound_ask.destination_spawn_serial,
        Some(unsafe {
            // SAFETY: echo_actor remains live until teardown below.
            (*echo_actor).spawn_serial()
        })
    );
    assert_eq!(
        inbound_ask.destination_dispatch_ptr,
        ask_probe_dispatch as *const () as usize
    );
    crate::tracing::hew_trace_reset();

    // SAFETY: actor and nodes were allocated by this test and remain valid.
    unsafe {
        assert_eq!(crate::actor::hew_actor_free(echo_actor), 0);
        assert_eq!(hew_node_stop(node1.as_ptr()), 0);
        assert_eq!(hew_node_stop(node2.as_ptr()), 0);
    }
    crate::registry::hew_registry_clear();
}

#[test]
fn tcp_peer_resolves_the_pinned_signer_to_its_local_slot() {
    check_peer_route_slot(start_authorized_tcp_pair);
}

#[cfg(feature = "quic")]
#[test]
fn wire_route_slot_peer_observes_configured_slot() {
    check_peer_route_slot(start_authorized_quic_mesh_pair);
}

/// The authenticated peer signer determines the receiver-local route slot.
/// Neither the TLS certificate nor a peer's advertised identity assigns it.
fn check_peer_route_slot(start: fn(u16, u16) -> (TestNode, u16, TestNode, u16)) {
    // Configured slots chosen to be unrelated to any PID-derived scheme.
    const ID_A: u16 = 331;
    const ID_B: u16 = 332;

    let _guard = crate::runtime_test_guard();
    crate::registry::hew_registry_clear();

    let (node1, _node1_port, node2, node2_port) = start(ID_A, ID_B);

    let connect_addr = CString::new(format!("127.0.0.1:{node2_port}")).unwrap();
    connect_started_nodes(&node1, &node2, &connect_addr);

    // SAFETY: node2 retains its manager after its admission worker has finished.
    let mgr2 = unsafe { (*node2.as_ptr()).conn_mgr };
    assert!(!mgr2.is_null(), "node2 conn_mgr must be live");
    // SAFETY: the responder is running and the manager is live.
    let conn_id = unsafe { connection::first_active_connection_for_test(mgr2, ID_A) };
    assert!(
        conn_id >= 0,
        "node2 must route the initiator under its configured id {ID_A}"
    );
    // SAFETY: mgr2 is a live manager pointer for the duration of these reads.
    let mgr2_ref = unsafe { &*mgr2 };
    assert_eq!(
        connection::peer_node_id_for_conn(mgr2_ref, conn_id),
        ID_A,
        "peer-observed route slot must equal the configured slot"
    );
    assert_eq!(
        connection::authenticated_peer_node_id_for_conn(mgr2_ref, conn_id),
        ID_A,
        "the observed NodeId must be credential-bound (authenticated), not merely declared"
    );

    // SAFETY: nodes were allocated in this test and remain valid here.
    unsafe {
        assert_eq!(hew_node_stop(node1.as_ptr()), 0);
        assert_eq!(hew_node_stop(node2.as_ptr()), 0);
    }
    crate::registry::hew_registry_clear();
}

/// Fail-closed: when the two in-process nodes do NOT mutually pin each
/// other's SPKIs, the mTLS handshake must fail and `hew_node_connect`
/// must surface a typed diagnostic rather than silently degrading or
/// hanging.
///
/// Check the refusal and diagnostic from the first handshake attempt.
#[cfg(feature = "quic")]
#[test]
fn two_node_remote_send_quic_mesh_rejects_unknown_peer() {
    use crate::quic_mesh::MeshTls;

    let _guard = crate::runtime_test_guard();
    crate::registry::hew_registry_clear();

    // Build asymmetric TLS: node A pins no peer SPKIs, node B pins no
    // peer SPKIs. Either side rejects the other → fail-closed.
    let (tls_a, _spki_a) =
        MeshTls::self_signed(vec!["node-411".into()]).expect("tls_a self_signed");
    let (tls_b, _spki_b) =
        MeshTls::self_signed(vec!["node-412".into()]).expect("tls_b self_signed");

    let (node1, _node1_port) = start_quic_mesh_test_listener_node(411, tls_a);
    let (node2, node2_port) = start_quic_mesh_test_listener_node(412, tls_b);

    let connect_addr = CString::new(format!("127.0.0.1:{node2_port}")).unwrap();

    // SAFETY: the node and bound peer address are live for this handshake.
    let last_rc = unsafe { hew_node_connect(node1.as_ptr(), connect_addr.as_ptr()) };
    assert_eq!(
        last_rc,
        hew_cabi::node::NodeFailure::Refused as i32,
        "quic_mesh connect to an SPKI-unpinned peer must fail-closed"
    );

    // Verify a typed diagnostic was emitted to LAST_ERROR. Use the C-API
    // because the runtime's `set_last_error` is internal to `hew-runtime`,
    // not the `hew_cabi::sink` last-error slot.
    let err_ptr = crate::hew_last_error();
    assert!(
        !err_ptr.is_null(),
        "quic_mesh fail-closed path must populate hew_last_error()"
    );
    // SAFETY: hew_last_error returns a thread-local C string valid until
    // the next set_last_error on this thread.
    let err = unsafe { std::ffi::CStr::from_ptr(err_ptr) }
        .to_string_lossy()
        .into_owned();
    assert!(
        err.contains("connect") || err.contains("quic_mesh") || err.contains("transport"),
        "expected a typed quic_mesh/transport diagnostic, got: {err:?}"
    );

    // SAFETY: nodes were allocated in this test and remain valid.
    unsafe {
        assert_eq!(hew_node_stop(node1.as_ptr()), 0);
        assert_eq!(hew_node_stop(node2.as_ptr()), 0);
    }
    crate::registry::hew_registry_clear();
}

#[cfg(feature = "quic")]
#[test]
fn two_node_remote_void_ask_returns_sentinel() {
    let _guard = crate::runtime_test_guard();
    let _real_sched;
    crate::registry::hew_registry_clear();

    // Cross-bound SPKI→NodeId credentials → Strict authorized connection
    // (inbound ask authority requires an authenticated peer, D9/D12).
    let (node1, _node1_port, node2, node2_port) = start_authorized_quic_mesh_pair(313, 314);

    _real_sched = init_real_scheduler();

    crate::pid::hew_pid_set_local_node(314);
    let void_actor = spawn_remote_test_actor(void_ask_probe_dispatch);
    crate::pid::hew_pid_set_local_node(313);
    assert!(!void_actor.is_null(), "actor spawn failed");
    // SAFETY: the actor was just spawned successfully and remains valid here.
    let actor_id = unsafe { (*void_actor).id };
    assert_eq!(crate::pid::hew_pid_node(actor_id), 314);

    let connect_addr = CString::new(format!("127.0.0.1:{node2_port}")).unwrap();
    connect_started_nodes(&node1, &node2, &connect_addr);

    let target = granted_target_for_node(
        &node1,
        &node2,
        actor_id,
        inbound_test_codec(void_ask_probe_dispatch, 0),
        1,
    );
    // SAFETY: this is a remote void ask; null payload/size are valid and no reply buffer is expected.
    let (reply, status) = unsafe {
        ask_for_test(
            target.route(),
            inbound_test_codec(void_ask_probe_dispatch, 0),
            1,
            TEST_U32_REQUEST.cast_mut(),
            std::mem::size_of::<u32>(),
            NO_ASK_DEADLINE_MS,
            0,
        )
    };
    assert!(status == AskError::None as i32 && reply.is_empty());
    assert_eq!(
        status,
        AskError::None as i32,
        "successful void ask must leave the error slot cleared"
    );

    // SAFETY: the actor and nodes were allocated in this test and are still valid here.
    unsafe {
        assert_eq!(crate::actor::hew_actor_free(void_actor), 0);
        assert_eq!(hew_node_stop(node1.as_ptr()), 0);
        assert_eq!(hew_node_stop(node2.as_ptr()), 0);
    }
    crate::registry::hew_registry_clear();
}

#[cfg(feature = "quic")]
#[test]
fn two_node_remote_ask_reply() {
    remote_ask_reply_from_an_actor_on_route(312);
}

/// An actor spawned before its node started, or under an earlier start, kept
/// another route slot; a `Location` names it by its serial all the same.
#[cfg(feature = "quic")]
#[test]
fn remote_ask_reaches_an_actor_spawned_under_another_route() {
    for spawn_route in [0, 7] {
        remote_ask_reply_from_an_actor_on_route(spawn_route);
    }
}

#[cfg(feature = "quic")]
fn remote_ask_reply_from_an_actor_on_route(spawn_route: u16) {
    let _guard = crate::runtime_test_guard();
    let _real_sched;
    crate::registry::hew_registry_clear();
    // Remote ask requires a registered codec for the payload msg_type.
    register_test_u32_codec(test_dispatch(), 1, c"tests.Counter.handle");

    // Node 1 (initiator) starts first → CURRENT_NODE = node1, LOCAL_NODE_ID = 311.
    // Node 2 (responder) starts after; CURRENT_NODE stays as node1. Both nodes
    // carry cross-bound SPKI→NodeId credentials so the connection admits
    // Strict — inbound ask authority (D9/D12) requires an authenticated peer.
    let (node1, _node1_port, node2, node2_port) = start_authorized_quic_mesh_pair(311, 312);

    // Ensure the scheduler is running so actor dispatches work.
    _real_sched = init_real_scheduler();

    // The actor's PID carries the route slot its process had at its spawn.
    crate::pid::hew_pid_set_local_node(spawn_route);
    let echo_actor = spawn_remote_test_actor(ask_probe_dispatch);
    // Restore node1 as the local node before any routing decisions.
    crate::pid::hew_pid_set_local_node(311);
    assert!(!echo_actor.is_null(), "actor spawn failed");
    // SAFETY: actor was just spawned and is valid.
    let actor_id = unsafe { (*echo_actor).id };
    assert_eq!(crate::pid::hew_pid_node(actor_id), spawn_route);

    let connect_addr = CString::new(format!("127.0.0.1:{node2_port}")).unwrap();
    connect_started_nodes(&node1, &node2, &connect_addr);

    // Remote ask from node1 (CURRENT_NODE, LOCAL_NODE_ID=311) to actor on node2.
    //
    // Routing: target_node_id=312 ≠ local_node_id=311 → remote path.
    // routing_table[312] provides the outbound conn_id (populated during handshake).
    // On node2 the inbound router fires handle_inbound_ask with conn_mgr=node2.conn_mgr;
    // send_reply_envelope selects the published connection that received the ask,
    // enabling the reply to flow back to node1.
    let send_value: u32 = 21;
    let target = granted_target_for_node(&node1, &node2, actor_id, test_dispatch(), 1);
    // SAFETY: send_value is a valid u32 on the stack; reply is sized-block-allocated, freed below.
    let (reply, status) = unsafe {
        ask_for_test(
            target.route(),
            test_dispatch(),
            1,
            (&raw const send_value).cast::<c_void>().cast_mut(),
            std::mem::size_of::<u32>(),
            NO_ASK_DEADLINE_MS,
            std::mem::size_of::<u32>(),
        )
    };

    assert!(
        status == AskError::None as i32,
        "remote ask should return a non-null reply"
    );
    let reply_value = u32::from_ne_bytes(reply[..4].try_into().expect("u32 reply"));
    assert_eq!(
        reply_value,
        send_value * 2,
        "echo-double should return 21 * 2 = 42"
    );

    // SAFETY: actor and nodes were allocated in this test and are valid.
    unsafe {
        assert_eq!(crate::actor::hew_actor_free(echo_actor), 0);
        assert_eq!(hew_node_stop(node1.as_ptr()), 0);
        assert_eq!(hew_node_stop(node2.as_ptr()), 0);
    }
    crate::registry::hew_registry_clear();
}

#[cfg(feature = "quic")]
#[test]
fn two_node_remote_call_wakes_on_wire_reply() {
    // A coroutine remote call submits without blocking its caller; the
    // wire reply, delivered by the connection reader thread, wakes the
    // call's waker and the decoded reply is taken exactly once.
    let _guard = crate::runtime_test_guard();
    let _real_sched;
    crate::registry::hew_registry_clear();
    register_test_u32_codec(test_dispatch(), 1, c"tests.Counter.handle");

    // Cross-bound SPKI→NodeId credentials → Strict authorized connection.
    let (node1, _node1_port, node2, node2_port) = start_authorized_quic_mesh_pair(321, 322);

    _real_sched = init_real_scheduler();

    crate::pid::hew_pid_set_local_node(322);
    let echo_actor = spawn_remote_test_actor(ask_probe_dispatch);
    crate::pid::hew_pid_set_local_node(321);
    assert!(!echo_actor.is_null(), "echo actor spawn failed");
    // SAFETY: actor was just spawned and is valid.
    let actor_id = unsafe { (*echo_actor).id };
    assert_eq!(crate::pid::hew_pid_node(actor_id), 322);

    let connect_addr = CString::new(format!("127.0.0.1:{node2_port}")).unwrap();
    connect_started_nodes(&node1, &node2, &connect_addr);

    let send_value: u32 = 21;
    let target = granted_target_for_node(&node1, &node2, actor_id, test_dispatch(), 1);
    let (readiness, waker) = crate::wake::blocking::Readiness::new();
    // SAFETY: send_value is a valid u32 on the stack; the waker is live.
    let call = unsafe {
        remote_call::start_granted_call(
            Ok(target.route()),
            test_dispatch(),
            1,
            (&raw const send_value).cast::<c_void>().cast_mut(),
            std::mem::size_of::<u32>(),
            std::mem::size_of::<u32>(),
            -1,
            waker.descriptor(),
            crate::request_state::RequestKind::CallWait,
            crate::call_metadata::DeliveryContext::default(),
        )
    };
    let deadline = std::time::Instant::now() + Duration::from_secs(5);
    // SAFETY: `call` is live and exclusively driven here.
    while unsafe { hew_remote_call_poll(call) } == -1 {
        assert!(
            readiness.wait_until(deadline),
            "wire reply did not wake its caller"
        );
    }
    let mut reply_value: u32 = 0;
    // SAFETY: the call is ready and the output holds its u32 reply.
    let status = unsafe { hew_remote_call_take(call, (&raw mut reply_value).cast::<c_void>()) };
    // SAFETY: the call is released once after its take.
    unsafe { hew_remote_call_free(call) };
    assert_eq!(status, AskError::None as i32, "the wire reply decodes");
    assert_eq!(
        reply_value,
        send_value * 2,
        "echo-double should return 21 * 2 = 42"
    );

    // SAFETY: actors and nodes were allocated in this test and are valid.
    unsafe {
        assert_eq!(crate::actor::hew_actor_free(echo_actor), 0);
        assert_eq!(hew_node_stop(node1.as_ptr()), 0);
        assert_eq!(hew_node_stop(node2.as_ptr()), 0);
    }
    crate::registry::hew_registry_clear();
}

#[cfg(feature = "quic")]
#[test]
fn two_node_inbound_orphaned_ask_reports_orphaned() {
    let _guard = crate::runtime_test_guard();
    let _real_sched;
    crate::registry::hew_registry_clear();

    // Cross-bound SPKI→NodeId credentials → Strict authorized connection.
    let (node1, _node1_port, node2, node2_port) = start_authorized_quic_mesh_pair(315, 316);

    _real_sched = init_real_scheduler();

    crate::pid::hew_pid_set_local_node(316);
    let actor = spawn_remote_test_actor(orphaned_void_ask_dispatch);
    crate::pid::hew_pid_set_local_node(315);
    assert!(!actor.is_null(), "actor spawn failed");
    // SAFETY: actor was just spawned and is valid here.
    let actor_id = unsafe { (*actor).id };
    assert_eq!(crate::pid::hew_pid_node(actor_id), 316);

    let connect_addr = CString::new(format!("127.0.0.1:{node2_port}")).unwrap();
    connect_started_nodes(&node1, &node2, &connect_addr);

    let target = granted_target_for_node(
        &node1,
        &node2,
        actor_id,
        inbound_test_codec(orphaned_void_ask_dispatch, 0),
        1,
    );
    // SAFETY: this is a remote void ask; null payload/size are valid.
    let (_, status) = unsafe {
        ask_for_test(
            target.route(),
            inbound_test_codec(orphaned_void_ask_dispatch, 0),
            1,
            TEST_U32_REQUEST.cast_mut(),
            std::mem::size_of::<u32>(),
            NO_ASK_DEADLINE_MS,
            0,
        )
    };
    let err = status;

    assert!(
        status != AskError::None as i32,
        "orphaned inbound void ask must not return the void-success sentinel"
    );
    assert_eq!(
        err,
        AskError::OrphanedAsk as i32,
        "orphaned inbound ask must preserve the remote orphaned reason"
    );

    // SAFETY: actor and nodes were allocated in this test and remain valid here.
    unsafe {
        assert_eq!(crate::actor::hew_actor_free(actor), 0);
        assert_eq!(hew_node_stop(node1.as_ptr()), 0);
        assert_eq!(hew_node_stop(node2.as_ptr()), 0);
    }
    crate::registry::hew_registry_clear();
}

#[cfg(feature = "quic")]
#[test]
fn two_node_inbound_actor_stopped_reports_actor_stopped() {
    let _guard = crate::runtime_test_guard();
    let _real_sched;
    crate::registry::hew_registry_clear();

    // Cross-bound SPKI→NodeId credentials → Strict authorized connection.
    let (node1, _node1_port, node2, node2_port) = start_authorized_quic_mesh_pair(317, 318);

    _real_sched = init_real_scheduler();

    crate::pid::hew_pid_set_local_node(318);
    let actor = spawn_remote_test_actor(noop_dispatch);
    crate::pid::hew_pid_set_local_node(317);
    assert!(!actor.is_null(), "actor spawn failed");
    // SAFETY: actor was just spawned and is valid here.
    let actor_id = unsafe { (*actor).id };
    assert_eq!(crate::pid::hew_pid_node(actor_id), 318);

    let connect_addr = CString::new(format!("127.0.0.1:{node2_port}")).unwrap();
    connect_started_nodes(&node1, &node2, &connect_addr);

    let target = granted_target_for_node(
        &node1,
        &node2,
        actor_id,
        inbound_test_codec(noop_dispatch, 0),
        1,
    );

    // SAFETY: actor was spawned above and remains valid while stopped here.
    unsafe { crate::actor::hew_actor_stop(actor) };

    // SAFETY: this is a remote void ask; null payload/size are valid.
    let (_, status) = unsafe {
        ask_for_test(
            target.route(),
            inbound_test_codec(noop_dispatch, 0),
            1,
            TEST_U32_REQUEST.cast_mut(),
            std::mem::size_of::<u32>(),
            NO_ASK_DEADLINE_MS,
            0,
        )
    };
    let err = status;

    assert!(
        status != AskError::None as i32,
        "inbound ask to a stopped actor must not return the void-success sentinel"
    );
    assert_eq!(
        err,
        AskError::ActorStopped as i32,
        "stopped inbound actor ask must preserve the remote actor-stopped reason"
    );

    // SAFETY: actor and nodes were allocated in this test and remain valid here.
    unsafe {
        assert_eq!(crate::actor::hew_actor_free(actor), 0);
        assert_eq!(hew_node_stop(node1.as_ptr()), 0);
        assert_eq!(hew_node_stop(node2.as_ptr()), 0);
    }
    crate::registry::hew_registry_clear();
}

/// An unsupervised actor is freed once it stops. A remote ask after its
/// `stopped` returns finds the incarnation gone and reports `StaleRef`, the
/// same public `ActorError.Dead` a stopped-but-tracked target reports.
#[cfg(feature = "quic")]
#[test]
fn two_node_inbound_ask_after_reclamation_reports_dead() {
    let _guard = crate::runtime_test_guard();
    let _real_sched;
    crate::registry::hew_registry_clear();
    let (node1, _node1_port, node2, node2_port) = start_authorized_quic_mesh_pair(323, 324);
    _real_sched = init_real_scheduler();

    crate::pid::hew_pid_set_local_node(324);
    let token = spawn_native_test_actor(
        noop_dispatch,
        0,
        crate::internal::types::HewOverflowPolicy::DropNew,
    );
    crate::pid::hew_pid_set_local_node(323);
    let actor_id = crate::lifetime::local_handles::resolve_current_actor(token)
        .expect("live test actor")
        .actor_id();

    let connect_addr = CString::new(format!("127.0.0.1:{node2_port}")).unwrap();
    connect_started_nodes(&node1, &node2, &connect_addr);
    let target = granted_target_for_node(
        &node1,
        &node2,
        actor_id,
        inbound_test_codec(noop_dispatch, 0),
        1,
    );

    crate::actor_native::hew_actor_stop_native(token);
    let (ready, waker) = crate::wake::blocking::Readiness::new();
    // SAFETY: the waker and the owned token outlive this observer.
    unsafe {
        let wait = crate::actor_native::hew_actor_wait_new(token, waker.descriptor());
        if crate::actor_native::hew_actor_wait_poll(wait) == 0 {
            assert!(
                ready.wait_until(std::time::Instant::now() + Duration::from_secs(5)),
                "actor stop did not wake its observer"
            );
        }
        assert_eq!(crate::actor_native::hew_actor_wait_poll(wait), 1);
        crate::actor_native::hew_actor_wait_free(wait);
    }
    // `stopped` returned, so liveness has already ended.
    assert!(crate::lifetime::live_actors::get_actor_ptr_by_id(actor_id).is_none());

    // SAFETY: this is a remote void ask; null payload/size are valid.
    let (_, status) = unsafe {
        ask_for_test(
            target.route(),
            inbound_test_codec(noop_dispatch, 0),
            1,
            TEST_U32_REQUEST.cast_mut(),
            std::mem::size_of::<u32>(),
            NO_ASK_DEADLINE_MS,
            0,
        )
    };
    assert_eq!(status, AskError::StaleRef as i32);
    assert_eq!(
        AskError::ALL[usize::try_from(status).expect("ask status")].public_role(),
        Some(crate::internal::types::ActorErrorRole::Dead),
    );

    crate::lifetime::local_handles::hew_actor_handle_release(token);
    // SAFETY: nodes were allocated in this test and remain valid here.
    unsafe {
        assert_eq!(hew_node_stop(node1.as_ptr()), 0);
        assert_eq!(hew_node_stop(node2.as_ptr()), 0);
    }
    crate::registry::hew_registry_clear();
}

/// A remote ask targeting an actor id that was never spawned at all (a
/// bogus serial under the peer's real node identity and session) must
/// report `StaleRef`/`Dead`, the same as a genuinely freed one below, not a
/// bare `Timeout` from the connection reader silently dropping the envelope.
#[cfg(feature = "quic")]
#[test]
fn two_node_inbound_ask_to_never_spawned_actor_reports_dead() {
    let _guard = crate::runtime_test_guard();
    let _real_sched;
    crate::registry::hew_registry_clear();
    let (node1, _node1_port, node2, node2_port) = start_authorized_quic_mesh_pair(321, 322);
    _real_sched = init_real_scheduler();
    crate::pid::hew_pid_set_local_node(322);
    // A live actor establishes node2's identity/session for `Location`
    // construction below; its own id is never used as the ask target.
    let anchor = spawn_remote_test_actor(noop_dispatch);
    crate::pid::hew_pid_set_local_node(321);
    assert!(!anchor.is_null(), "anchor actor spawn failed");
    // SAFETY: anchor was just spawned and is valid here.
    let anchor_id = unsafe { (*anchor).id };
    let bogus_serial = crate::pid::hew_pid_serial(anchor_id) + 1_000_000;

    let connect_addr = CString::new(format!("127.0.0.1:{node2_port}")).unwrap();
    connect_started_nodes(&node1, &node2, &connect_addr);

    // SAFETY: node2 is a live test node.
    let node2_ref = unsafe { node2.as_ptr().as_ref() }.expect("test node must be live");
    let location = Location::direct(
        node2_ref
            .auth
            .node_identity()
            .expect("authorized test node has an identity"),
        bogus_serial,
        node2_ref
            .auth
            .session_incarnation()
            .expect("authorized test node has a session"),
    )
    .expect("bogus location must still be well-formed");
    let target = (location, 1);

    // SAFETY: this is a remote void ask; null payload/size are valid.
    let (_, status) = unsafe {
        ask_for_test(
            target,
            inbound_test_codec(noop_dispatch, 0),
            1,
            TEST_U32_REQUEST.cast_mut(),
            std::mem::size_of::<u32>(),
            NO_ASK_DEADLINE_MS,
            0,
        )
    };

    assert!(
        status != AskError::None as i32,
        "inbound ask to a never-spawned actor must not return the void-success sentinel"
    );
    assert_eq!(
        status,
        AskError::StaleRef as i32,
        "an unknown exact target must report StaleRef, not a silent drop"
    );
    assert_eq!(
        AskError::ALL[usize::try_from(status).expect("ask status")].public_role(),
        Some(crate::internal::types::ActorErrorRole::Dead),
        "a dead remote actor must surface the same public ActorError.Dead role the \
         local ask route reports (D526)"
    );

    // SAFETY: nodes were allocated in this test and remain valid here.
    unsafe {
        assert_eq!(hew_node_stop(node1.as_ptr()), 0);
        assert_eq!(hew_node_stop(node2.as_ptr()), 0);
    }
    crate::registry::hew_registry_clear();
}

/// A remote ask targeting an actor that is genuinely dead — fully freed on
/// its own node, not merely stopped-but-still-tracked (the scenario above)
/// — must report the same reason a local ask to a dead target reports
/// (`ActorError.Dead`), not `DecodeFailure`: a freed actor has no tracked
/// dispatch pointer, which must not read as a codec-lookup failure.
#[cfg(feature = "quic")]
#[test]
fn two_node_inbound_dead_actor_ask_reports_dead_not_decode_failure() {
    let _guard = crate::runtime_test_guard();
    let _real_sched;
    crate::registry::hew_registry_clear();

    // Cross-bound SPKI→NodeId credentials → Strict authorized connection.
    let (node1, _node1_port, node2, node2_port) = start_authorized_quic_mesh_pair(319, 320);

    _real_sched = init_real_scheduler();

    crate::pid::hew_pid_set_local_node(320);
    let actor = spawn_remote_test_actor(noop_dispatch);
    crate::pid::hew_pid_set_local_node(319);
    assert!(!actor.is_null(), "actor spawn failed");
    // SAFETY: actor was just spawned and is valid here.
    let actor_id = unsafe { (*actor).id };
    assert_eq!(crate::pid::hew_pid_node(actor_id), 320);

    let connect_addr = CString::new(format!("127.0.0.1:{node2_port}")).unwrap();
    connect_started_nodes(&node1, &node2, &connect_addr);

    let target = granted_target_for_node(
        &node1,
        &node2,
        actor_id,
        inbound_test_codec(noop_dispatch, 0),
        1,
    );

    // Fully free the actor — not merely stop it — before the ask arrives,
    // so the receiving node's incarnation lookup has no tracked entry
    // at all (the dead case), distinct from the stopped-but-tracked case
    // `two_node_inbound_actor_stopped_reports_actor_stopped` covers.
    // SAFETY: actor was spawned above and remains valid until freed here.
    unsafe {
        crate::actor::hew_actor_stop(actor);
        assert_eq!(crate::actor::hew_actor_free(actor), 0);
    }

    // SAFETY: this is a remote void ask; null payload/size are valid.
    let (_, status) = unsafe {
        ask_for_test(
            target.route(),
            inbound_test_codec(noop_dispatch, 0),
            1,
            TEST_U32_REQUEST.cast_mut(),
            std::mem::size_of::<u32>(),
            NO_ASK_DEADLINE_MS,
            0,
        )
    };

    assert!(
        status != AskError::None as i32,
        "inbound ask to a dead actor must not return the void-success sentinel"
    );
    assert_eq!(
        status,
        AskError::StaleRef as i32,
        "a granted call to a freed actor must report StaleRef, matching a \
         local dead target's reason rather than DecodeFailure"
    );
    assert_eq!(
        AskError::ALL[usize::try_from(status).expect("ask status")].public_role(),
        Some(crate::internal::types::ActorErrorRole::Dead),
        "a dead remote actor must surface the same public ActorError.Dead role the \
         local ask route reports (D526)"
    );

    // SAFETY: nodes were allocated in this test and remain valid here.
    unsafe {
        assert_eq!(hew_node_stop(node1.as_ptr()), 0);
        assert_eq!(hew_node_stop(node2.as_ptr()), 0);
    }
    crate::registry::hew_registry_clear();
}

#[cfg(feature = "quic")]
#[test]
fn two_node_inbound_mailbox_full_reports_mailbox_full() {
    let _guard = crate::runtime_test_guard();
    let _real_sched;
    crate::registry::hew_registry_clear();

    // Cross-bound SPKI→NodeId credentials → Strict authorized connection.
    let (node1, _node1_port, node2, node2_port) = start_authorized_quic_mesh_pair(326, 327);

    _real_sched = init_real_scheduler();

    crate::pid::hew_pid_set_local_node(327);
    let actor = spawn_bounded_test_actor(
        noop_dispatch,
        1,
        crate::internal::types::HewOverflowPolicy::DropNew,
    );
    crate::pid::hew_pid_set_local_node(326);
    assert!(!actor.is_null(), "actor spawn failed");
    // SAFETY: actor was just spawned and is valid here.
    let actor_id = unsafe { (*actor).id };
    assert_eq!(crate::pid::hew_pid_node(actor_id), 327);

    // SAFETY: actor is valid; mailbox pointer is valid for the actor lifetime.
    let mailbox = unsafe { (*actor).mailbox.cast::<crate::mailbox::HewMailbox>() };
    // SAFETY: mailbox is a valid bounded mailbox pointer; the null payload is intentional.
    let pre_fill = unsafe { crate::mailbox::hew_mailbox_send(mailbox, 1, ptr::null_mut(), 0) };
    assert_eq!(
        pre_fill, 0,
        "pre-fill into empty bounded mailbox must succeed"
    );

    let connect_addr = CString::new(format!("127.0.0.1:{node2_port}")).unwrap();
    connect_started_nodes(&node1, &node2, &connect_addr);

    let target = granted_target_for_node(
        &node1,
        &node2,
        actor_id,
        inbound_test_codec(noop_dispatch, 0),
        1,
    );
    // SAFETY: this is a remote void ask; null payload/size are valid.
    let (_, status) = unsafe {
        ask_for_test(
            target.route(),
            inbound_test_codec(noop_dispatch, 0),
            1,
            TEST_U32_REQUEST.cast_mut(),
            std::mem::size_of::<u32>(),
            NO_ASK_DEADLINE_MS,
            0,
        )
    };
    let err = status;

    assert!(
        status != AskError::None as i32,
        "full-mailbox remote ask must return null"
    );
    assert_eq!(
        err,
        AskError::MailboxFull as i32,
        "full-mailbox remote ask must propagate MailboxFull, not WorkerAtCapacity or ActorStopped"
    );

    // The same full DropNew mailbox owes completion calls their requests,
    // but discards submissions even when the sender would refuse a wait.
    for kind in [
        crate::request_state::RequestKind::SendDeclared,
        crate::request_state::RequestKind::SendReject,
    ] {
        let (readiness, waker) = crate::wake::blocking::Readiness::new();
        // SAFETY: both nodes, the grant and the request remain live until take.
        unsafe {
            let call = remote_call::start_granted_call(
                Ok(target.route()),
                inbound_test_codec(noop_dispatch, 0),
                1,
                TEST_U32_REQUEST.cast_mut(),
                std::mem::size_of::<u32>(),
                0,
                -1,
                waker.descriptor(),
                kind,
                crate::call_metadata::DeliveryContext::default(),
            );
            while hew_remote_call_poll(call) == -1 {
                readiness.wait();
            }
            let outcome = remote_call::take_imported_request(call, ptr::null_mut());
            hew_remote_call_free(call);
            assert!(
                matches!(
                    outcome,
                    crate::request_state::RequestOutcome::Submitted { discarded: true }
                ),
                "{kind:?} gave {outcome:?}"
            );
        }
    }

    // SAFETY: actor and nodes were allocated in this test and remain valid here.
    unsafe {
        crate::actor::hew_actor_stop(actor);
        assert_eq!(crate::actor::hew_actor_free(actor), 0);
        assert_eq!(hew_node_stop(node1.as_ptr()), 0);
        assert_eq!(hew_node_stop(node2.as_ptr()), 0);
    }
    crate::registry::hew_registry_clear();
}

#[cfg(feature = "quic")]
#[test]
fn two_node_remote_nonvoid_empty_reply_returns_null() {
    let _guard = crate::runtime_test_guard();
    let _real_sched;
    crate::registry::hew_registry_clear();

    // Cross-bound SPKI→NodeId credentials → Strict authorized connection.
    let (node1, _node1_port, node2, node2_port) = start_authorized_quic_mesh_pair(317, 318);

    _real_sched = init_real_scheduler();

    crate::pid::hew_pid_set_local_node(318);
    let empty_reply_actor = spawn_remote_test_actor(void_ask_probe_dispatch);
    crate::pid::hew_pid_set_local_node(317);
    assert!(!empty_reply_actor.is_null(), "actor spawn failed");
    // SAFETY: the actor was just spawned successfully and remains valid here.
    let actor_id = unsafe { (*empty_reply_actor).id };
    assert_eq!(crate::pid::hew_pid_node(actor_id), 318);

    let connect_addr = CString::new(format!("127.0.0.1:{node2_port}")).unwrap();
    connect_started_nodes(&node1, &node2, &connect_addr);

    let target = granted_target_for_node(
        &node1,
        &node2,
        actor_id,
        inbound_test_codec(void_ask_probe_dispatch, 0),
        1,
    );
    // SAFETY: non-void remote ask expects a u32-sized reply; an empty success must fail closed.
    let (_, status) = unsafe {
        ask_for_test(
            target.route(),
            inbound_test_codec(void_ask_probe_dispatch, 0),
            1,
            TEST_U32_REQUEST.cast_mut(),
            std::mem::size_of::<u32>(),
            NO_ASK_DEADLINE_MS,
            std::mem::size_of::<u32>(),
        )
    };
    assert!(
        status != AskError::None as i32,
        "non-void remote ask should return null on an empty reply payload"
    );
    assert_eq!(
        status,
        AskError::PayloadSizeMismatch as i32,
        "empty reply to non-void ask should report PayloadSizeMismatch"
    );

    // SAFETY: the actor and nodes were allocated in this test and are still valid here.
    unsafe {
        assert_eq!(crate::actor::hew_actor_free(empty_reply_actor), 0);
        assert_eq!(hew_node_stop(node1.as_ptr()), 0);
        assert_eq!(hew_node_stop(node2.as_ptr()), 0);
    }
    crate::registry::hew_registry_clear();
}

#[test]
fn two_node_remote_ask_timeout_reports_timeout() {
    let _guard = crate::runtime_test_guard();
    let _clock = SimulatedNodeClock::for_process_wheel();
    let _real_sched;
    crate::registry::hew_registry_clear();

    // Authenticated pair: a genuine timeout requires the ask to
    // be sent to an authorized peer and left unanswered — an unverified target
    // would instead fail closed with Unauthorized before the send.
    let (node1, _node1_port, node2, node2_port) = start_authorized_tcp_pair(328, 329);

    _real_sched = init_real_scheduler();

    crate::pid::hew_pid_set_local_node(329);
    let silent_actor = spawn_remote_test_actor(blocked_ask_probe_dispatch);
    crate::pid::hew_pid_set_local_node(328);
    assert!(!silent_actor.is_null(), "silent actor spawn failed");
    // SAFETY: the actor was just spawned successfully and remains valid here.
    let actor_id = unsafe { (*silent_actor).id };
    assert_eq!(crate::pid::hew_pid_node(actor_id), 329);

    let connect_addr = CString::new(format!("127.0.0.1:{node2_port}")).unwrap();
    connect_started_nodes(&node1, &node2, &connect_addr);

    let target = granted_target_for_node(
        &node1,
        &node2,
        actor_id,
        inbound_test_codec(blocked_ask_probe_dispatch, std::mem::size_of::<u32>()),
        1,
    );
    let expiry = crate::request_deadline::RequestDeadline::after(
        i64::try_from(TEST_REMOTE_ASK_TIMEOUT_MS * 1_000_000).unwrap(),
    );
    let ask = pending_remote_ask(target, expiry);
    SimulatedNodeClock::advance_wheel(TEST_REMOTE_ASK_TIMEOUT_MS);
    let (err, _) = ask.join().expect("remote ask");
    assert_eq!(
        err,
        AskError::Timeout as i32,
        "remote ask that receives no reply must report Timeout: {:?}",
        crate::stream_error::take_last_error()
    );

    // SAFETY: the actor and nodes were allocated in this test and remain valid here.
    unsafe {
        crate::actor::hew_actor_stop(silent_actor);
        assert_eq!(crate::actor::hew_actor_free(silent_actor), 0);
        assert_eq!(hew_node_stop(node1.as_ptr()), 0);
        assert_eq!(hew_node_stop(node2.as_ptr()), 0);
    }
    crate::registry::hew_registry_clear();
}

/// V2 distributed admission rejects a pair with local identities but no
/// configured peer bindings before either side can install a route or create
/// an outbound ask.
#[test]
fn unconfigured_peer_pair_rejected_during_connection_admission() {
    let _guard = crate::runtime_test_guard();
    crate::registry::hew_registry_clear();

    // Each TestNode has a real local identity, but neither snapshot binds the
    // other peer's signer to its claimed route slot.
    let node1_bind = CString::new("127.0.0.1:0").unwrap();
    // SAFETY: bind address is a valid C string for the duration of this test.
    let node1 = unsafe { TestNode::new(342, &node1_bind) };
    assert!(!node1.as_ptr().is_null());
    // SAFETY: node1 came from TestNode::new and is valid for start-up here.
    unsafe {
        assert_eq!(hew_node_start(node1.as_ptr()), 0);
    }
    let (node2, node2_port) = start_tcp_test_listener_node(343);

    let connect_addr = CString::new(format!("127.0.0.1:{node2_port}")).unwrap();
    // SAFETY: node1 and the connect address are valid for this admission attempt.
    let connect_rc = unsafe { hew_node_connect(node1.as_ptr(), connect_addr.as_ptr()) };
    assert_eq!(
        connect_rc,
        hew_cabi::node::NodeFailure::Refused as i32,
        "unconfigured v2 peers must be rejected during connection admission: {:?}",
        crate::stream_error::take_last_error()
    );

    // SAFETY: both connection managers remain live until teardown below.
    unsafe {
        assert_eq!(
            connection::first_active_connection_for_test((*node1.as_ptr()).conn_mgr, 343),
            -1,
            "initiator must not install a route for the rejected peer"
        );
        assert_eq!(
            connection::first_active_connection_for_test((*node2.as_ptr()).conn_mgr, 342),
            -1,
            "responder must not install a route for the rejected peer"
        );
        assert_eq!(
            connection::hew_connmgr_count((*node1.as_ptr()).conn_mgr),
            0,
            "initiator must retain no rejected connection"
        );
        assert_eq!(
            connection::hew_connmgr_count((*node2.as_ptr()).conn_mgr),
            0,
            "responder must retain no rejected connection"
        );
        assert_eq!(hew_node_stop(node1.as_ptr()), 0);
        assert_eq!(hew_node_stop(node2.as_ptr()), 0);
    }
    crate::registry::hew_registry_clear();
}

/// Return only after the call registered its waker and its first poll found
/// no outcome. The waiter retains the grant until teardown wakes the call,
/// then yields the call's status and the reply it wrote.
fn pending_remote_ask(
    target: GrantedTestTarget,
    expiry: crate::request_deadline::RequestDeadline,
) -> thread::JoinHandle<(i32, u32)> {
    let (registered, pending) = std::sync::mpsc::channel();
    let handle = thread::spawn(move || {
        let (readiness, waker) = crate::wake::blocking::Readiness::new();
        // SAFETY: the request and grant are live and the output is a u32.
        unsafe {
            let call = remote_call::start_granted_call(
                Ok(target.route()),
                inbound_test_codec(blocked_ask_probe_dispatch, std::mem::size_of::<u32>()),
                1,
                TEST_U32_REQUEST.cast_mut(),
                std::mem::size_of::<u32>(),
                std::mem::size_of::<u32>(),
                expiry.raw(),
                waker.descriptor(),
                crate::request_state::RequestKind::CallReject,
                crate::call_metadata::DeliveryContext::default(),
            );
            assert_eq!(hew_remote_call_poll(call), -1, "ask must start pending");
            registered.send(()).expect("registration receiver");
            let deadline = std::time::Instant::now() + Duration::from_secs(10);
            loop {
                assert!(readiness.wait_until(deadline), "pending ask was not woken");
                if hew_remote_call_poll(call) != -1 {
                    break;
                }
            }
            let mut output = 0_u32;
            let err = hew_remote_call_take(call, (&raw mut output).cast());
            hew_remote_call_free(call);
            (err, output)
        }
    });
    pending
        .recv_timeout(Duration::from_secs(5))
        .expect("ask registration");
    handle
}

/// Parks [`occupied_ask_probe_dispatch`] on its occupying message.
static OCCUPIED: std::sync::LazyLock<crate::hew_node::inbound::TestGate> =
    std::sync::LazyLock::new(crate::hew_node::inbound::TestGate::default);

/// The local message that holds [`occupied_ask_probe_dispatch`] at [`OCCUPIED`].
const OCCUPY_MESSAGE: i32 = 2;

/// Hold the actor on its occupying message, so a remote ask queued behind it
/// is claimed only once the gate opens; leave every ask unanswered.
unsafe extern "C-unwind" fn occupied_ask_probe_dispatch(
    _ctx: *mut crate::execution_context::HewExecutionContext,
    _state: *mut c_void,
    msg_type: i32,
    _data: *mut c_void,
    _size: usize,
    _borrow_mode: i32,
) -> *mut c_void {
    if msg_type == OCCUPY_MESSAGE {
        OCCUPIED.hit();
    }
    std::ptr::null_mut()
}

/// A stop owns the outcome of its node's pending asks. The peer forgets the
/// caller's grant when the caller announces its leave, and refuses an ask it
/// claims after that as unauthorized; the caller still reports the dropped
/// connection.
#[test]
fn node_stop_wins_over_a_peer_answer_to_a_pending_ask() {
    use crate::hew_node::inbound::NODE_STOP_AFTER_LEAVE_HOOK;
    let _guard = crate::runtime_test_guard();
    let _real_sched;
    crate::registry::hew_registry_clear();

    let (node1, _node1_port, node2, node2_port) = start_authorized_tcp_pair(315, 316);

    _real_sched = init_real_scheduler();

    crate::pid::hew_pid_set_local_node(316);
    let occupied_actor = spawn_remote_test_actor(occupied_ask_probe_dispatch);
    crate::pid::hew_pid_set_local_node(315);
    assert!(!occupied_actor.is_null(), "actor spawn failed");
    // SAFETY: the actor was just spawned successfully and remains valid here.
    let actor_id = unsafe { (*occupied_actor).id };
    assert_eq!(crate::pid::hew_pid_node(actor_id), 316);

    let connect_addr = CString::new(format!("127.0.0.1:{node2_port}")).unwrap();
    connect_started_nodes(&node1, &node2, &connect_addr);
    // SAFETY: node2 owns its running manager through this test.
    let node2_manager = unsafe { &*(*node2.as_ptr()).conn_mgr };
    // SAFETY: node1 remains live throughout this lookup.
    let node1_identity = unsafe { &*node1.as_ptr() }.auth.node_identity().unwrap();
    let node1_session = connection::claim_send_by_identity(node2_manager, node1_identity, None)
        .expect("node2 publishes node1")
        .peer_session();

    let target = granted_target_for_node(
        &node1,
        &node2,
        actor_id,
        inbound_test_codec(occupied_ask_probe_dispatch, std::mem::size_of::<u32>()),
        1,
    );
    let _reset = super::lifecycle::HookReset(&[&OCCUPIED, &NODE_STOP_AFTER_LEAVE_HOOK]);
    OCCUPIED.arm(true);
    // SAFETY: the actor is live; the occupying message carries no payload.
    unsafe { crate::actor::hew_actor_send(occupied_actor, OCCUPY_MESSAGE, ptr::null_mut(), 0) };
    assert!(
        OCCUPIED.wait_for_enter(Duration::from_secs(10)),
        "the actor takes its occupying message"
    );

    let ask_handle =
        pending_remote_ask(target, crate::request_deadline::RequestDeadline::default());
    // SAFETY: the actor and its mailbox stay live until teardown.
    let mailbox = unsafe {
        (*occupied_actor)
            .mailbox
            .cast::<crate::mailbox::HewMailbox>()
    };
    super::inbound::wait_for(
        "node2 to queue the ask behind the occupying message",
        || {
            // SAFETY: the mailbox stays live until teardown.
            (unsafe { crate::mailbox::hew_mailbox_len(mailbox) }) == 1
        },
    );

    NODE_STOP_AFTER_LEAVE_HOOK.arm(true);
    let node1_addr = node1.as_ptr() as usize;
    let stopper = thread::spawn(move || {
        // SAFETY: node1 stays allocated until this thread is joined.
        unsafe { hew_node_stop(node1_addr as *mut HewNode) }
    });
    assert!(
        NODE_STOP_AFTER_LEAVE_HOOK.wait_for_enter(Duration::from_secs(10)),
        "node1 announces its leave"
    );
    super::inbound::wait_for("node2 to end node1's session", || {
        !node2_manager
            .service_exports
            .holds_grants_for_test(node1_session)
    });
    // node2 claims the queued ask with node1's grant gone and refuses it
    // while node1's connection still carries the answer.
    OCCUPIED.release();
    let (ask_err, _) = ask_handle.join().expect("ask thread panicked");
    NODE_STOP_AFTER_LEAVE_HOOK.release();
    assert_eq!(stopper.join().expect("stop thread"), 0);
    assert_eq!(
        ask_err,
        AskError::ConnectionDropped as i32,
        "node stop should report ConnectionDropped on pending asks"
    );

    // SAFETY: the actor and node2 were allocated in this test and remain valid here.
    unsafe {
        assert_eq!(crate::actor::hew_actor_free(occupied_actor), 0);
        assert_eq!(hew_node_stop(node2.as_ptr()), 0);
    }
    crate::registry::hew_registry_clear();
}

/// Parks [`held_echo_dispatch`] before it answers.
static HELD: std::sync::LazyLock<crate::hew_node::inbound::TestGate> =
    std::sync::LazyLock::new(crate::hew_node::inbound::TestGate::default);

/// Answer as [`ask_probe_dispatch`] does once [`HELD`] lets the actor go.
unsafe extern "C-unwind" fn held_echo_dispatch(
    ctx: *mut crate::execution_context::HewExecutionContext,
    state: *mut c_void,
    msg_type: i32,
    data: *mut c_void,
    size: usize,
    borrow_mode: i32,
) -> *mut c_void {
    HELD.hit();
    // SAFETY: the runtime lends this dispatch's arguments for the call.
    unsafe { ask_probe_dispatch(ctx, state, msg_type, data, size, borrow_mode) }
}

/// A stopping node drains the requests it accepted before it leaves. A
/// gateway handler among them may be waiting on its own call to another
/// node, so that call still takes the peer's answer during the drain.
#[test]
fn node_stop_drain_delivers_a_pending_ask_answer() {
    use crate::hew_node::inbound::NODE_STOP_INBOUND_DRAIN_HOOK;
    let _guard = crate::runtime_test_guard();
    let _real_sched;
    crate::registry::hew_registry_clear();

    let (node1, _node1_port, node2, node2_port) = start_authorized_tcp_pair(336, 337);

    _real_sched = init_real_scheduler();

    crate::pid::hew_pid_set_local_node(337);
    let held_actor = spawn_remote_test_actor(held_echo_dispatch);
    crate::pid::hew_pid_set_local_node(336);
    assert!(!held_actor.is_null(), "actor spawn failed");
    // SAFETY: the actor was just spawned successfully and remains valid here.
    let actor_id = unsafe { (*held_actor).id };

    let connect_addr = CString::new(format!("127.0.0.1:{node2_port}")).unwrap();
    connect_started_nodes(&node1, &node2, &connect_addr);
    let target = granted_target_for_node(
        &node1,
        &node2,
        actor_id,
        inbound_test_codec(held_echo_dispatch, std::mem::size_of::<u32>()),
        1,
    );
    let _reset = super::lifecycle::HookReset(&[&HELD, &NODE_STOP_INBOUND_DRAIN_HOOK]);
    HELD.arm(true);
    let ask_handle =
        pending_remote_ask(target, crate::request_deadline::RequestDeadline::default());
    assert!(
        HELD.wait_for_enter(Duration::from_secs(10)),
        "node2 takes the ask and holds its answer"
    );

    NODE_STOP_INBOUND_DRAIN_HOOK.arm(true);
    let node1_addr = node1.as_ptr() as usize;
    let stopper = thread::spawn(move || {
        // SAFETY: node1 stays allocated until this thread is joined.
        unsafe { hew_node_stop(node1_addr as *mut HewNode) }
    });
    assert!(
        NODE_STOP_INBOUND_DRAIN_HOOK.wait_for_enter(Duration::from_secs(10)),
        "node1 reaches its drain"
    );
    HELD.release();
    let (ask_err, reply) = ask_handle.join().expect("ask thread panicked");
    NODE_STOP_INBOUND_DRAIN_HOOK.release();
    assert_eq!(stopper.join().expect("stop thread"), 0);
    assert_eq!(
        ask_err,
        AskError::None as i32,
        "an answer that arrives during the drain reaches the caller"
    );
    assert_eq!(reply, 14);

    // SAFETY: the actor and node2 were allocated in this test and remain valid here.
    unsafe {
        assert_eq!(crate::actor::hew_actor_free(held_actor), 0);
        assert_eq!(hew_node_stop(node2.as_ptr()), 0);
    }
    crate::registry::hew_registry_clear();
}

#[test]
fn connection_drop_wakes_pending_remote_ask() {
    let _guard = crate::runtime_test_guard();
    let _real_sched;
    crate::registry::hew_registry_clear();

    // Authenticated pair: the pending ask must register against
    // the outbound connection, which requires an authorized target.
    let (node1, _node1_port, node2, node2_port) = start_authorized_tcp_pair(320, 321);

    _real_sched = init_real_scheduler();

    crate::pid::hew_pid_set_local_node(321);
    let blocked_actor = spawn_remote_test_actor(blocked_ask_probe_dispatch);
    crate::pid::hew_pid_set_local_node(320);
    assert!(!blocked_actor.is_null(), "actor spawn failed");
    // SAFETY: the actor was just spawned successfully and remains valid here.
    let actor_id = unsafe { (*blocked_actor).id };
    assert_eq!(crate::pid::hew_pid_node(actor_id), 321);

    let connect_addr = CString::new(format!("127.0.0.1:{node2_port}")).unwrap();
    connect_started_nodes(&node1, &node2, &connect_addr);

    // SAFETY: both nodes are running and their connection managers are valid here.
    let outbound_conn_id =
        unsafe { connection::first_active_connection_for_test((*node1.as_ptr()).conn_mgr, 321) };
    // SAFETY: both nodes are running and their connection managers are valid here.
    let accepted_conn_id =
        unsafe { connection::first_active_connection_for_test((*node2.as_ptr()).conn_mgr, 320) };
    assert!(
        outbound_conn_id >= 0,
        "initiator outbound connection missing"
    );
    assert!(
        accepted_conn_id >= 0,
        "responder accepted connection missing"
    );
    // SAFETY: node1 remains valid here and its connection manager stays alive until teardown below.
    let outbound_key = ConnectionKey::new(
        unsafe { (*node1.as_ptr()).conn_mgr.cast_const() },
        outbound_conn_id,
    );

    let target = granted_target_for_node(
        &node1,
        &node2,
        actor_id,
        inbound_test_codec(blocked_ask_probe_dispatch, std::mem::size_of::<u32>()),
        1,
    );
    let ask_handle =
        pending_remote_ask(target, crate::request_deadline::RequestDeadline::default());
    assert!(reply_table()
        .pending
        .lock_or_recover()
        .values()
        .any(|pending| pending.connection == outbound_key));

    // SAFETY: node2 remains valid here and removing its accepted connection simulates a peer drop.
    unsafe {
        assert_eq!(
            connection::hew_connmgr_remove((*node2.as_ptr()).conn_mgr, accepted_conn_id),
            0
        );
    }
    let (ask_err, _) = ask_handle.join().expect("ask thread panicked");
    assert_eq!(
        ask_err,
        AskError::ConnectionDropped as i32,
        "connection drop should report ConnectionDropped"
    );
    // SAFETY: the actor and nodes were allocated in this test and remain valid here.
    unsafe {
        assert_eq!(crate::actor::hew_actor_free(blocked_actor), 0);
        assert_eq!(hew_node_stop(node1.as_ptr()), 0);
        assert_eq!(hew_node_stop(node2.as_ptr()), 0);
    }
    crate::registry::hew_registry_clear();
}

/// A SWIM-declared-DEAD peer (socket still nominally open)
/// must resolve a pending remote ask IMMEDIATELY with `AskError::Partition`,
/// not hang to the caller's deadline. The connection-drop test above proves
/// the socket-drop cause; this proves the SWIM-DEAD cause through the
/// node-side fan-out (`fail_remote_and_quarantine`), with the socket left
/// open so the only thing that resolves the ask is the failure-detector
/// verdict — distinct from `ConnectionDropped`.
#[test]
#[expect(
    clippy::too_many_lines,
    reason = "exercise pending ask, SWIM death and cleanup in one owned node lifecycle"
)]
fn swim_dead_wakes_pending_remote_ask_with_partition() {
    let _guard = crate::runtime_test_guard();
    let _real_sched;
    crate::registry::hew_registry_clear();

    // Authenticated pair: the pending ask must reach the reply
    // table so the SWIM-DEAD fan-out can resolve it with Partition; that only
    // happens for an authorized outbound target.
    let (node1, _node1_port, node2, node2_port) = start_authorized_tcp_pair(330, 331);

    _real_sched = init_real_scheduler();

    crate::pid::hew_pid_set_local_node(331);
    let blocked_actor = spawn_remote_test_actor(blocked_ask_probe_dispatch);
    crate::pid::hew_pid_set_local_node(330);
    assert!(!blocked_actor.is_null(), "actor spawn failed");
    // SAFETY: the actor was just spawned successfully and remains valid here.
    let actor_id = unsafe { (*blocked_actor).id };
    assert_eq!(crate::pid::hew_pid_node(actor_id), 331);

    let connect_addr = CString::new(format!("127.0.0.1:{node2_port}")).unwrap();
    connect_started_nodes(&node1, &node2, &connect_addr);

    // SAFETY: both nodes are running and their connection managers are valid here.
    let outbound_conn_id =
        unsafe { connection::first_active_connection_for_test((*node1.as_ptr()).conn_mgr, 331) };
    assert!(
        outbound_conn_id >= 0,
        "initiator outbound connection missing"
    );
    // SAFETY: node1 remains valid here and its connection manager stays alive until teardown.
    let outbound_key = ConnectionKey::new(
        unsafe { (*node1.as_ptr()).conn_mgr.cast_const() },
        outbound_conn_id,
    );

    let target = granted_target_for_node(
        &node1,
        &node2,
        actor_id,
        inbound_test_codec(blocked_ask_probe_dispatch, std::mem::size_of::<u32>()),
        1,
    );
    // The inbound reply channel carries this manager's grant through its request.
    // SAFETY: node2 owns the running manager until teardown.
    let exports = unsafe { Arc::downgrade(&(*(*node2.as_ptr()).conn_mgr).service_exports) };
    let ask_handle =
        pending_remote_ask(target, crate::request_deadline::RequestDeadline::default());
    // Registration alone can race withdrawal before the actor even receives the ask.
    super::inbound::wait_for("the unanswered ask to finish dispatch", || {
        // SAFETY: this test owns the actor until after the verdict.
        unsafe {
            (*blocked_actor)
                .prof_messages_processed
                .load(Ordering::Acquire)
                == 1
        }
    });
    assert!(reply_table()
        .pending
        .lock_or_recover()
        .values()
        .any(|pending| pending.connection == outbound_key));

    // Re-admit a higher durable session before the old terminal verdict drains.
    // Keep the socket open so the replacement's pending ask remains unresolved.
    // SAFETY: node1 remains live until the test teardown.
    let (session, publication, incarnation) =
        unsafe { &*(*node1.as_ptr()).cluster }.member_owner(331);
    assert!(publication.is_some());
    let old_session = session.expect("the authenticated peer has a durable session");
    let old_publication = publication.expect("the authenticated peer has a publication");
    // Publication counters are per manager; the same number in another live
    // node must not be swept by this manager's terminal verdict.
    // SAFETY: node2 remains valid and owns its connection manager until teardown.
    let other_manager_key = ConnectionKey::new(
        unsafe { (*node2.as_ptr()).conn_mgr.cast_const() },
        outbound_conn_id,
    );
    let (other_manager_id, other_manager_pending) = reply_table().register_with_waker(
        other_manager_key,
        None,
        PendingReplyKind::Ask(old_publication),
    );
    let replacement_publication = old_publication + 1;
    let (replacement_id, replacement_pending) = reply_table().register_with_waker(
        outbound_key,
        None,
        PendingReplyKind::Ask(replacement_publication),
    );
    let publication_sync = Arc::new(Mutex::new(()));
    let publication_removed = Arc::new(AtomicBool::new(false));
    // SAFETY: node1's cluster and the synchronization values remain live here.
    let admitted = unsafe {
        crate::cluster::hew_cluster_notify_connection_established_for_token_if_not_removed(
            (*node1.as_ptr()).cluster,
            331,
            old_session + 1,
            replacement_publication,
            &publication_sync,
            &publication_removed,
        )
    };
    assert_eq!(admitted, 1, "the higher session should be admitted");

    // The stale SWIM-DEAD settles asks owned by the retired publication but
    // cannot fail the replacement's entry or quarantine the replacement.
    fail_remote_and_quarantine(
        331,
        Some(old_session),
        Some(old_publication),
        incarnation.expect("the authenticated peer has a membership record"),
    );

    let (ask_err, _) = ask_handle.join().expect("ask thread panicked");
    // The teeth: the exact Partition discriminant (14), distinct from
    // ConnectionDropped (6) and Timeout (5).
    assert_eq!(
        ask_err,
        AskError::Partition as i32,
        "SWIM-DEAD should report Partition, not ConnectionDropped or Timeout"
    );
    assert!(
        replacement_pending
            .outcome
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .is_none(),
        "a stale verdict must leave the replacement's pending ask alone"
    );
    assert!(
        other_manager_pending
            .outcome
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .is_none(),
        "a duplicate token from another connection manager must remain pending"
    );
    assert!(
        !quarantine_is_blocked(331, Some(old_session + 1), 1),
        "a stale verdict must not quarantine the replacement"
    );
    reply_table().remove(replacement_id);
    reply_table().remove(other_manager_id);
    // The ask has no deadline of its own, so only the fan-out can have
    // resolved it.
    // Exactly-once: the entry was drained on the first fan-out, so a second
    // verdict (or a racing socket drop) finds nothing — assert the map is
    // empty for this connection and a repeat fan-out is a no-op.
    {
        let table = reply_table();
        let map = table
            .pending
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        assert!(
            !map.values().any(|p| p.connection == outbound_key),
            "partition fan-out must remove the pending entry (no leak, exactly-once)"
        );
    }
    fail_remote_and_quarantine(
        331,
        Some(old_session),
        Some(old_publication),
        incarnation.expect("the authenticated peer has a membership record"),
    ); // second verdict: no panic, no double-wake.

    // SAFETY: the actor and nodes were allocated in this test and remain valid here.
    unsafe {
        assert_eq!(crate::actor::hew_actor_free(blocked_actor), 0);
        assert_eq!(hew_node_stop(node1.as_ptr()), 0);
        assert_eq!(hew_node_stop(node2.as_ptr()), 0);
    }
    crate::registry::hew_registry_clear();
    assert!(
        exports.upgrade().is_none(),
        "the unanswered ask retained the receiving node's grant after shutdown"
    );
}
