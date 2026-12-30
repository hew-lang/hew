//! Inbound ask admission and node-stop drain tests.

use super::*;
use crate::hew_node::inbound::{
    handle_inbound_ask, send_reply_envelope, INBOUND_ASK_ERROR_REPLY_HOOK,
    INBOUND_ASK_REPLY_ADMISSION_HOOK, INBOUND_ROUTER_AFTER_INCREMENT_HOOK,
};
use crate::peer_binding::{ClaimState, ConnectionOrigin};
use std::sync::LazyLock;

/// The test pairs expose bound listeners before returning. The dial completes
/// its own publication synchronously; the accept worker signals its exit.
pub(super) fn connect_started_nodes(initiator: &TestNode, responder: &TestNode, address: &CStr) {
    // SAFETY: both fixtures own their started nodes throughout the handshake.
    unsafe {
        assert_eq!(
            hew_node_connect(initiator.as_ptr(), address.as_ptr()),
            0,
            "dial failed: {:?}",
            crate::stream_error::take_last_error()
        );
        assert!(
            (&*(*responder.as_ptr()).conn_mgr)
                .wait_for_inbound_admissions_for_test(Duration::from_secs(5)),
            "accepted handshake did not finish"
        );
        for (node, peer) in [(initiator, responder), (responder, initiator)] {
            let manager = &*(*node.as_ptr()).conn_mgr;
            let peer = &*peer.as_ptr();
            let identity = peer.auth.node_identity().expect("peer identity");
            let claim = connection::claim_send_by_identity(manager, identity, None)
                .expect("published carrier for the authenticated peer");
            assert_eq!(
                connection::authenticated_peer_node_id_for_conn(manager, claim.connection_id()),
                peer.route_slot
            );
        }
    }
}

/// Observe state with no notification interface until its owner publishes it.
#[track_caller]
pub(super) fn wait_for(description: &str, mut ready: impl FnMut() -> bool) {
    let deadline = std::time::Instant::now() + Duration::from_secs(5);
    while !ready() {
        assert!(
            std::time::Instant::now() < deadline,
            "timed out waiting for {description}"
        );
        thread::yield_now();
    }
}

#[test]
fn secondary_node_stop_does_not_fail_current_node_pending_asks() {
    let _guard = crate::runtime_test_guard();
    crate::registry::hew_registry_clear();

    let node1_bind = CString::new("127.0.0.1:0").unwrap();

    // SAFETY: bind addresses are valid C strings for the duration of this test.
    let node1 = unsafe { TestNode::new(318, &node1_bind) };
    assert!(!node1.as_ptr().is_null());

    // SAFETY: node1 comes from TestNode::new and is valid for start-up here.
    unsafe {
        assert_eq!(hew_node_start(node1.as_ptr()), 0);
    }
    let (node2, _node2_port) = start_tcp_test_listener_node(319);

    let (request_id, pending) = reply_table().register(ConnectionKey {
        conn_mgr: 1,
        conn_id: 0,
    });

    // SAFETY: node2 remains valid here and stopping it is the behaviour under test.
    unsafe {
        assert_eq!(hew_node_stop(node2.as_ptr()), 0);
    }

    let guard = pending
        .outcome
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    assert!(
        guard.is_none(),
        "secondary node stop must not fail pending asks owned by CURRENT_NODE"
    );
    drop(guard);
    reply_table().remove(request_id);

    // SAFETY: node1 remains valid until the end of the test.
    unsafe {
        assert_eq!(hew_node_stop(node1.as_ptr()), 0);
    }
    crate::registry::hew_registry_clear();
}

#[test]
fn send_reply_envelope_bails_before_touching_stopping_connmgr() {
    let _guard = crate::runtime_test_guard();
    crate::registry::hew_registry_clear();

    let bind_addr = CString::new("127.0.0.1:0").unwrap();
    // SAFETY: bind_addr is a valid C string for the duration of this test.
    let node = unsafe { TestNode::new(317, &bind_addr) };
    assert!(!node.as_ptr().is_null());

    // SAFETY: node pointer is valid for start/stop in this scope.
    unsafe {
        assert_eq!(hew_node_start(node.as_ptr()), 0);
    }

    let shutdown_started = Arc::new(AtomicBool::new(true));
    let dangling_mgr = std::ptr::NonNull::<connection::HewConnMgr>::dangling().as_ptr();
    send_reply_envelope(999, 123, 0, &[], dangling_mgr, shutdown_started.as_ref());

    // SAFETY: node pointer remains valid until drop.
    unsafe {
        assert_eq!(hew_node_stop(node.as_ptr()), 0);
    }
    crate::registry::hew_registry_clear();
}

#[test]
#[expect(
    clippy::too_many_lines,
    reason = "keep the paused overlap and real reply outcomes together"
)]
fn replies_select_the_request_publication_during_connection_overlap() {
    let _guard = crate::runtime_test_guard();
    let (client, _, server, port) = start_authorized_tcp_pair(355, 356);
    let address = CString::new(format!("127.0.0.1:{port}")).unwrap();
    // SAFETY: both test nodes retain their managers and routing tables.
    let (client_manager, server_manager, client_routes, server_routes) = unsafe {
        connect_started_nodes(&client, &server, &address);
        (
            (*client.as_ptr()).conn_mgr,
            (*server.as_ptr()).conn_mgr,
            &*(*client.as_ptr()).routing_table,
            &*(*server.as_ptr()).routing_table,
        )
    };
    // SAFETY: the test nodes retain their authenticated identity snapshots.
    let (client_identity, server_identity) = unsafe {
        (
            (*client.as_ptr()).auth.node_identity().unwrap(),
            (*server.as_ptr()).auth.node_identity().unwrap(),
        )
    };
    // SAFETY: server remains live for this complete test.
    let old_publication =
        connection::claim_send_by_identity(unsafe { &*server_manager }, client_identity, None)
            .unwrap()
            .publication_token;
    let (client_entered, client_wait) = std::sync::mpsc::channel();
    let (client_release, client_resume) = std::sync::mpsc::channel();
    let (server_entered, server_wait) = std::sync::mpsc::channel();
    let (server_release, server_resume) = std::sync::mpsc::channel();
    client_routes.set_add_route_probe(Some(Arc::new(crate::routing::RouteAddProbe {
        phase: crate::routing::RoutePhase::After,
        entered: client_entered,
        release: Mutex::new(client_resume),
    })));
    server_routes.set_add_route_probe(Some(Arc::new(crate::routing::RouteAddProbe {
        phase: crate::routing::RoutePhase::After,
        entered: server_entered,
        release: Mutex::new(server_resume),
    })));
    let client_pointer = client.as_ptr() as usize;
    let reconnect = thread::spawn(move || {
        // SAFETY: the test retains the client until this thread has joined.
        unsafe { hew_node_connect(client_pointer as *mut HewNode, address.as_ptr()) }
    });
    let observed = (|| -> Result<_, &'static str> {
        client_wait
            .recv_timeout(Duration::from_secs(5))
            .map_err(|_| "client publication")?;
        server_wait
            .recv_timeout(Duration::from_secs(5))
            .map_err(|_| "server publication")?;
        // Both current claims are published while both predecessors remain active.
        // SAFETY: the test nodes retain both managers until reconnect has joined.
        let client_claim =
            connection::claim_send_by_identity(unsafe { &*client_manager }, server_identity, None)
                .ok_or("client send claim")?;
        // SAFETY: the server node remains live throughout the paused publication.
        let server_claim =
            connection::claim_send_by_identity(unsafe { &*server_manager }, client_identity, None)
                .ok_or("server send claim")?;
        if server_claim.publication_token == old_publication {
            return Err("server successor publication");
        }
        let shutdown = AtomicBool::new(false);
        let mut pending = Vec::new();
        for kind in 0..3 {
            let (request, reply) = reply_table().register_with_waker(
                ConnectionKey::new(client_manager, client_claim.connection_id()),
                None,
                PendingReplyKind::Ask(client_claim.publication_token),
            );
            // An old request must never migrate onto the successor connection.
            send_reply_envelope(
                355,
                request,
                old_publication,
                b"obsolete",
                server_manager,
                &shutdown,
            );
            match kind {
                0 => crate::hew_node::inbound::send_refusal_reply(
                    355,
                    request,
                    server_claim.publication_token,
                    AskError::Unauthorized,
                    server_manager,
                    &shutdown,
                ),
                1 => crate::hew_node::inbound::send_rejection_reply(
                    355,
                    request,
                    server_claim.publication_token,
                    AskError::WorkerAtCapacity,
                    server_manager,
                    &shutdown,
                ),
                _ => send_reply_envelope(
                    355,
                    request,
                    server_claim.publication_token,
                    b"current",
                    server_manager,
                    &shutdown,
                ),
            }
            pending.push(reply);
        }
        // The contract is exact reply publication, not one-second delivery
        // on a loaded sanitizer host. Retain each request until its observed
        // outcome, with one bounded hang guard for the complete exchange.
        let deadline = std::time::Instant::now() + Duration::from_secs(10);
        for reply in &pending {
            let (outcome, _) = reply
                .cond
                .wait_timeout_while(
                    reply.outcome.lock().unwrap(),
                    deadline.saturating_duration_since(std::time::Instant::now()),
                    |outcome| outcome.is_none(),
                )
                .unwrap();
            drop(outcome);
        }
        Ok(pending
            .into_iter()
            .map(|reply| {
                reply_table().remove(reply.request_id);
                reply
                    .outcome
                    .lock()
                    .unwrap()
                    .take()
                    .map(|outcome| (outcome.status, outcome.ask_error, outcome.data))
            })
            .collect::<Vec<_>>())
    })();
    // Release both publication threads before assertions or node teardown.
    let _ = client_release.send(());
    let _ = server_release.send(());
    client_routes.set_add_route_probe(None);
    server_routes.set_add_route_probe(None);
    let connected = reconnect.join().expect("reconnect thread");
    assert_eq!(connected, 0);
    assert_eq!(
        observed.expect("paused connection overlap"),
        vec![
            Some((ReplyStatus::Refused, AskError::Unauthorized, vec![])),
            Some((ReplyStatus::Failed, AskError::WorkerAtCapacity, vec![])),
            Some((ReplyStatus::Success, AskError::None, b"current".to_vec())),
        ]
    );
}

// ── Regression: race-window fixes ────────────────────────────────────

/// After `hew_connmgr_mark_stopping` is called, `node_inbound_router`
/// must not spawn a new inbound-ask worker (the spawn-window fix).
///
/// This test marks the connection manager as stopping, then calls the
/// inbound router directly with an ask-shaped message and asserts that
/// the per-manager counter stays at zero: no request was admitted.
#[test]
fn inbound_router_no_spawn_after_shutdown_started() {
    let _guard = crate::runtime_test_guard();
    crate::registry::hew_registry_clear();

    let (node, _port) = start_tcp_test_listener_node(351);

    // Capture per-manager counter before marking stopping.
    // SAFETY: node was just started and conn_mgr is valid here.
    let per_mgr_active =
        unsafe { connection::hew_connmgr_inbound_ask_active((*node.as_ptr()).conn_mgr) }
            .expect("conn_mgr must have inbound_ask_active");

    // Mark the connection manager as stopping — this is what hew_node_stop
    // does inside its CURRENT_NODE write lock.
    // SAFETY: node was just started and conn_mgr is valid here.
    unsafe { connection::hew_connmgr_mark_stopping((*node.as_ptr()).conn_mgr) };

    assert_eq!(
        per_mgr_active.load(Ordering::Acquire),
        0,
        "precondition: per-manager counter must be zero before the test call"
    );

    // Call the inbound router with an ask-shaped message (request_id > 0,
    // source_node_id > 0).  The router should bail without spawning.
    // SAFETY: conn_mgr is valid; null data with size 0 is the empty-payload contract.
    unsafe {
        node_inbound_router(
            test_location(1, 1).into(),
            c"tests.Counter.handle".as_ptr(),
            ptr::null_mut(),
            0,
            1,
            1,
            (*node.as_ptr()).conn_mgr,
            crate::node_identity::HewNodeId::default(),
            0,
            0,
            -1,
            crate::request_state::RequestKind::CallReject as u8,
            ptr::null(),
        );
    }

    assert_eq!(
        per_mgr_active.load(Ordering::Acquire),
        0,
        "per-manager counter must not increase after shutdown has started"
    );

    // SAFETY: node is valid and owned by the TestNode guard.
    unsafe { assert_eq!(hew_node_stop(node.as_ptr()), 0) };
    crate::registry::hew_registry_clear();
}

/// `hew_node_stop` must return only after the per-manager inbound-ask
/// active counter reaches zero (the drain postcondition).
///
/// This test reserves one per-manager drain reference, lets a background
/// thread release it once stop is under way, and then asserts
/// that stop waited for the decrement (counter is zero on return).
#[test]
fn node_stop_drains_inbound_ask_active() {
    let _guard = crate::runtime_test_guard();
    crate::registry::hew_registry_clear();

    let (node, _port) = start_tcp_test_listener_node(352);

    // Capture the per-manager counter Arc while conn_mgr is still live.
    // SAFETY: node was just started and conn_mgr is valid here.
    let per_mgr_active =
        unsafe { connection::hew_connmgr_inbound_ask_active((*node.as_ptr()).conn_mgr) }
            .expect("conn_mgr must have inbound_ask_active");

    per_mgr_active.fetch_add(1, Ordering::AcqRel);
    // SAFETY: acquire the gate while the running node still owns its manager.
    let closed =
        unsafe { connection::hew_connmgr_inbound_spawn_closed_flag((*node.as_ptr()).conn_mgr) }
            .unwrap();

    let node_ptr = node.as_ptr() as usize;
    let active_at_return = Arc::clone(&per_mgr_active);
    let stop_handle = thread::spawn(move || {
        // SAFETY: the fixture owns the node until this thread joins.
        let status = unsafe { hew_node_stop(node_ptr as *mut HewNode) };
        (status, active_at_return.load(Ordering::Acquire))
    });
    wait_for("stop to close admission", || closed.load(Ordering::SeqCst));
    per_mgr_active.fetch_sub(1, Ordering::AcqRel);
    assert_eq!(
        stop_handle.join().expect("stop thread panicked"),
        (0, 0),
        "stop must return after the last inbound request drains"
    );

    crate::registry::hew_registry_clear();
}

/// `Node.shutdown()` drains accepted requests, so the reply of one that
/// finishes during the drain reaches its caller.
#[test]
fn api_shutdown_sends_the_reply_of_a_request_that_finishes_while_it_drains() {
    let _guard = crate::runtime_test_guard();
    let (client, _, mut server, port) = start_authorized_tcp_pair(355, 356);
    let address = CString::new(format!("127.0.0.1:{port}")).unwrap();
    connect_started_nodes(&client, &server, &address);
    // SAFETY: both nodes are live; shutdown takes over the server's allocation.
    let (client_manager, server_manager, client_id, server_id) = unsafe {
        (*server.as_ptr()).api_owned = true;
        (
            &*(*client.as_ptr()).conn_mgr,
            (*server.as_ptr()).conn_mgr,
            (*client.as_ptr()).auth.node_identity().unwrap(),
            (*server.as_ptr()).auth.node_identity().unwrap(),
        )
    };
    with_current_node(|current| *current = server.as_ptr() as usize);
    server.0 = ptr::null_mut();
    let asked = connection::claim_send_by_identity(client_manager, server_id, None).unwrap();
    let (request, reply) = reply_table().register_with_waker(
        ConnectionKey::new(client_manager, asked.connection_id()),
        None,
        PendingReplyKind::Ask(asked.publication_token),
    );
    drop(asked);
    assert!(reply_table().begin_send(request));
    // SAFETY: the server's manager lives until the drain below completes.
    let (publication, active, closed) = unsafe {
        (
            connection::claim_send_by_identity(&*server_manager, client_id, None)
                .unwrap()
                .publication_token,
            connection::hew_connmgr_inbound_ask_active(server_manager).unwrap(),
            connection::hew_connmgr_inbound_spawn_closed_flag(server_manager).unwrap(),
        )
    };

    let _reset = super::lifecycle::HookReset(&[&REPLY_RECEIVED_HOOK]);
    REPLY_RECEIVED_HOOK.arm(true);
    active.fetch_add(1, Ordering::SeqCst);
    // SAFETY: the API owns the current node installed above.
    let shutdown = thread::spawn(|| unsafe { hew_node_api_shutdown() });
    poll_until(|_| {
        thread::yield_now();
        closed.load(Ordering::SeqCst)
    });
    send_reply_envelope(
        355,
        request,
        publication,
        b"finished",
        server_manager,
        &AtomicBool::new(false),
    );
    active.fetch_sub(1, Ordering::SeqCst);

    // The caller's node reads the reply only after the server is gone. Both
    // nodes share this process's table of pending calls, and the stop must
    // leave the caller's alone.
    assert!(REPLY_RECEIVED_HOOK.wait_for_enter(Duration::from_secs(10)));
    assert_eq!(shutdown.join().unwrap(), 0);
    REPLY_RECEIVED_HOOK.release();
    let outcome = reply
        .cond
        .wait_while(reply.outcome.lock().unwrap(), |outcome| outcome.is_none())
        .unwrap()
        .take()
        .unwrap();
    assert_eq!(outcome.status, ReplyStatus::Success);
    assert_eq!(outcome.data, b"finished");
    with_current_node_read(|current| assert_eq!(*current, 0));
    // SAFETY: the client is still live.
    unsafe { assert_eq!(hew_node_stop(client.as_ptr()), 0) };
}

#[test]
fn node_stop_waits_to_free_connmgr_until_inbound_ask_error_worker_drains() {
    struct HookResetGuard;

    impl Drop for HookResetGuard {
        fn drop(&mut self) {
            INBOUND_ASK_ERROR_REPLY_HOOK.release();
            INBOUND_ASK_ERROR_REPLY_HOOK.reset();
            NODE_STOP_BEFORE_CONNMGR_FREE_HOOK.release();
            NODE_STOP_BEFORE_CONNMGR_FREE_HOOK.reset();
        }
    }

    let _guard = crate::runtime_test_guard();
    let _real_sched;
    let _hook_reset = HookResetGuard;
    crate::registry::hew_registry_clear();

    INBOUND_ASK_ERROR_REPLY_HOOK.arm(true);
    NODE_STOP_BEFORE_CONNMGR_FREE_HOOK.arm(false);

    let (node1, _node1_port, node2, node2_port) = start_authorized_tcp_pair(353, 354);

    _real_sched = init_real_scheduler();

    crate::pid::hew_pid_set_local_node(354);
    let actor = spawn_remote_test_actor(noop_dispatch);
    crate::pid::hew_pid_set_local_node(353);
    assert!(!actor.is_null(), "actor spawn failed");
    // SAFETY: actor was just spawned and is valid here.
    let actor_id = unsafe { (*actor).id };
    assert_eq!(crate::pid::hew_pid_node(actor_id), 354);

    let connect_addr = CString::new(format!("127.0.0.1:{node2_port}")).unwrap();
    connect_started_nodes(&node1, &node2, &connect_addr);

    // SAFETY: node2 was started above and its conn_mgr is live here.
    let per_mgr_active =
        unsafe { connection::hew_connmgr_inbound_ask_active((*node2.as_ptr()).conn_mgr) }
            .expect("conn_mgr must expose inbound_ask_active");

    // SAFETY: actor was spawned above and remains valid while stopped here.
    unsafe { crate::actor::hew_actor_stop(actor) };

    // Run the router on its reader thread while the rejection publication is held.
    // SAFETY: node2 retains the manager until both test threads have joined.
    let manager = unsafe { (*node2.as_ptr()).conn_mgr } as usize;
    let router = thread::spawn(move || {
        // SAFETY: the manager and peer are live; the empty payload is intentional.
        unsafe {
            node_inbound_router(
                test_location(1, crate::pid::hew_pid_serial(actor_id)).into(),
                c"tests.Counter.handle".as_ptr(),
                ptr::null_mut(),
                0,
                1,
                353,
                manager as *mut connection::HewConnMgr,
                crate::node_identity::HewNodeId::default(),
                0,
                0,
                -1,
                crate::request_state::RequestKind::CallReject as u8,
                ptr::null(),
            );
        }
    });

    assert!(
        INBOUND_ASK_ERROR_REPLY_HOOK.wait_for_enter(Duration::from_secs(5)),
        "inbound ask error path never reached the feature-flags lookup hook"
    );
    assert_eq!(
        per_mgr_active.load(Ordering::Acquire),
        1,
        "worker must remain counted while the error path is blocked"
    );

    // SAFETY: capture the manager's gate before starting teardown.
    let closed =
        unsafe { connection::hew_connmgr_inbound_spawn_closed_flag((*node2.as_ptr()).conn_mgr) }
            .unwrap();
    let (stop_tx, stop_rx) = std::sync::mpsc::channel();
    let node2_ptr = node2.as_ptr() as usize;
    let stop_handle = thread::spawn(move || {
        // SAFETY: node2_ptr comes from the live TestNode allocation above
        // and remains valid until this stop thread joins.
        let rc = unsafe { hew_node_stop(node2_ptr as *mut HewNode) };
        let reached_free = NODE_STOP_BEFORE_CONNMGR_FREE_HOOK.wait_until_entered();
        let _ = stop_tx.send((rc, reached_free));
    });

    wait_for("stop to close admission", || closed.load(Ordering::SeqCst));
    assert!(
        !NODE_STOP_BEFORE_CONNMGR_FREE_HOOK.wait_for_enter(Duration::ZERO),
        "hew_node_stop must not reach conn_mgr free while an inbound-ask error worker still holds the manager"
    );

    INBOUND_ASK_ERROR_REPLY_HOOK.release();
    router.join().expect("router completed");

    assert_eq!(
        stop_rx
            .recv_timeout(Duration::from_secs(5))
            .expect("hew_node_stop did not finish after the worker drained"),
        (0, true),
        "stop must free the manager and finish after the worker drains"
    );
    stop_handle.join().expect("stop thread panicked");

    assert_eq!(
        per_mgr_active.load(Ordering::Acquire),
        0,
        "per-manager worker count must be zero after node_stop returns"
    );

    // SAFETY: actor and node1 remain valid until teardown here.
    unsafe {
        assert_eq!(crate::actor::hew_actor_free(actor), 0);
        assert_eq!(hew_node_stop(node1.as_ptr()), 0);
    }
    crate::registry::hew_registry_clear();
}

/// Pins the ATOMIC spawn-gate + counter protocol in `node_inbound_router`:
/// a worker that has incremented the per-manager counter (passed the gate's
/// increment edge) is ALWAYS observed by a concurrent `hew_node_stop` drain,
/// so `conn_mgr` is never freed (Phase 2) while that worker is live.
///
/// Without the increment-then-recheck protocol the router checked the gate
/// BEFORE incrementing, so a router could pass the check, have the drain
/// close the gate and observe a zero counter, then increment + spawn AFTER
/// the drain finished — reaching teardown and abandoning its reply / touching
/// freed memory. This test wedges a router in the exact Dekker window
/// (counter incremented, gate not yet re-read) and proves the drain blocks
/// for it.
#[test]
fn node_stop_drain_waits_for_router_wedged_after_counter_increment() {
    struct HookResetGuard;
    impl Drop for HookResetGuard {
        fn drop(&mut self) {
            INBOUND_ROUTER_AFTER_INCREMENT_HOOK.release();
            INBOUND_ROUTER_AFTER_INCREMENT_HOOK.reset();
            NODE_STOP_BEFORE_CONNMGR_FREE_HOOK.release();
            NODE_STOP_BEFORE_CONNMGR_FREE_HOOK.reset();
        }
    }

    let _guard = crate::runtime_test_guard();
    let _hook_reset = HookResetGuard;
    crate::registry::hew_registry_clear();

    // Block a router that reaches the post-increment point; observe (do not
    // block) when stop reaches the conn_mgr free.
    INBOUND_ROUTER_AFTER_INCREMENT_HOOK.arm(true);
    NODE_STOP_BEFORE_CONNMGR_FREE_HOOK.arm(false);

    let (node, _port) = start_tcp_test_listener_node(361);

    // SAFETY: node just started; conn_mgr is live here.
    let per_mgr_active =
        unsafe { connection::hew_connmgr_inbound_ask_active((*node.as_ptr()).conn_mgr) }
            .expect("conn_mgr must expose inbound_ask_active");

    // Drive a router on a background thread with an ask-shaped message. It
    // increments the per-manager counter, then blocks at the post-increment
    // hook BEFORE the gate re-check — the precise Dekker window.
    // SAFETY: node is live here; we read its conn_mgr pointer as an integer
    // to ferry it across the thread boundary (it stays valid until join).
    let conn_mgr_addr = unsafe { (*node.as_ptr()).conn_mgr } as usize;
    let router_handle = thread::spawn(move || {
        // SAFETY: conn_mgr stays live until this test frees it after join.
        unsafe {
            node_inbound_router(
                test_location(1, 1).into(),
                c"tests.Counter.handle".as_ptr(),
                ptr::null_mut(),
                0,
                1,
                1,
                conn_mgr_addr as *mut connection::HewConnMgr,
                crate::node_identity::HewNodeId::default(),
                0,
                0,
                -1,
                crate::request_state::RequestKind::CallReject as u8,
                ptr::null(),
            );
        }
    });

    assert!(
        INBOUND_ROUTER_AFTER_INCREMENT_HOOK.wait_for_enter(Duration::from_secs(5)),
        "router never reached the post-increment hook"
    );
    assert_eq!(
        per_mgr_active.load(Ordering::SeqCst),
        1,
        "router must have incremented the per-manager counter before the gate re-check"
    );

    // Start stop on another thread. It closes the spawn gate (SeqCst) and
    // drains; the drain MUST block on the wedged router's increment.
    // SAFETY: capture the manager's gate before starting teardown.
    let closed =
        unsafe { connection::hew_connmgr_inbound_spawn_closed_flag((*node.as_ptr()).conn_mgr) }
            .unwrap();
    let node_ptr = node.as_ptr() as usize;
    let (stop_tx, stop_rx) = std::sync::mpsc::channel();
    let stop_handle = thread::spawn(move || {
        // SAFETY: node stays valid until this stop thread joins below.
        let rc = unsafe { hew_node_stop(node_ptr as *mut HewNode) };
        stop_tx.send(rc).expect("stop result receiver dropped");
    });

    // The drain is wedged: stop must NOT reach the conn_mgr free while the
    // counted router is still parked at the hook.
    wait_for("stop to close admission", || closed.load(Ordering::SeqCst));
    assert!(
        !NODE_STOP_BEFORE_CONNMGR_FREE_HOOK.wait_for_enter(Duration::ZERO),
        "hew_node_stop reached conn_mgr free while a router counted by the drain was still wedged \
         — the spawn-gate/counter protocol failed to keep the worker visible to the drain"
    );
    assert!(
        matches!(
            stop_rx.try_recv(),
            Err(std::sync::mpsc::TryRecvError::Empty)
        ),
        "hew_node_stop returned before the wedged router drained"
    );

    // Release the router. It re-reads the now-closed gate, decrements, and
    // bails WITHOUT spawning — the counter returns to zero, unblocking the
    // drain. (The gate was closed by stop before the drain, so the re-check
    // sees it closed: this is the Dekker `router observes gate closed` leg.)
    INBOUND_ROUTER_AFTER_INCREMENT_HOOK.release();
    router_handle.join().expect("router thread panicked");

    assert!(
        NODE_STOP_BEFORE_CONNMGR_FREE_HOOK.wait_for_enter(Duration::from_secs(5)),
        "hew_node_stop never reached conn_mgr free after the wedged router drained"
    );
    assert_eq!(
        stop_rx
            .recv_timeout(Duration::from_secs(5))
            .expect("hew_node_stop did not finish after the router drained"),
        0,
        "hew_node_stop should succeed once the wedged router drained"
    );
    stop_handle.join().expect("stop thread panicked");

    assert_eq!(
        per_mgr_active.load(Ordering::SeqCst),
        0,
        "per-manager counter must be zero after the wedged router bailed and stop drained"
    );

    crate::registry::hew_registry_clear();
}

/// Pins the SECONDARY-node safety of the up-front feature-flags capture in
/// `handle_inbound_ask`.
///
/// The capture's barrier must be keyed on the SPECIFIC manager's lifetime,
/// not the global `CURRENT_NODE`. In a multi-node runtime `CURRENT_NODE`
/// points at the FIRST node started (node1 here) and stays there; stopping a
/// secondary node (node2) frees node2's `conn_mgr` WITHOUT zeroing
/// `CURRENT_NODE`. A `*guard == 0` check therefore passes during a secondary
/// teardown, so the OLD capture dereferenced node2's already-freed
/// `conn_mgr` (use-after-free; the deeper freed-`conn_mgr` path surfaced
/// under `AddressSanitizer`). The fix also consults THIS manager's
/// `shutdown_started` (`reconnect_shutdown`) flag, which `hew_node_stop` sets
/// for the stopping node under the `CURRENT_NODE` write lock before it frees
/// the manager.
///
/// This test reproduces the straggler exactly: it drives `handle_inbound_ask`
/// for node2 DIRECTLY (uncounted by the per-manager guard, i.e. a worker the
/// drain no longer waits on), wedges it at the capture hook, lets
/// `hew_node_stop(node2)` run to completion (freeing node2's `conn_mgr` while
/// `CURRENT_NODE` still points at node1), then releases the worker. With the
/// fix the worker observes node2's `shutdown_started` and returns `None`
/// WITHOUT touching the freed manager; under `AddressSanitizer` the run is
/// clean. Against the old `*guard == 0`-only capture the release reads freed
/// memory.
#[test]
fn handle_inbound_ask_capture_safe_for_secondary_node_freed_connmgr() {
    struct HookResetGuard;
    impl Drop for HookResetGuard {
        fn drop(&mut self) {
            INBOUND_ASK_REPLY_ADMISSION_HOOK.release();
            INBOUND_ASK_REPLY_ADMISSION_HOOK.reset();
        }
    }

    let _guard = crate::runtime_test_guard();
    let _real_sched;
    let _hook_reset = HookResetGuard;
    crate::registry::hew_registry_clear();

    // Wedge any worker that reaches the top-of-handler capture hook.
    INBOUND_ASK_REPLY_ADMISSION_HOOK.arm(true);

    // node1 starts FIRST and keeps CURRENT_NODE; node2 remains the secondary.
    let (node1, _node1_port, node2, node2_port) = start_authorized_tcp_pair(363, 364);

    _real_sched = init_real_scheduler();

    // Spawn (and immediately stop) a node2-PID actor so the inbound ask hits
    // the actor-error path — exercising the full post-capture handler on a
    // freed-conn_mgr straggler. The error path's reply send is itself
    // `shutdown_started`-guarded, so no path may touch the freed manager.
    crate::pid::hew_pid_set_local_node(364);
    let actor = spawn_remote_test_actor(noop_dispatch);
    crate::pid::hew_pid_set_local_node(363);
    assert!(!actor.is_null(), "actor spawn failed");
    // SAFETY: actor was just spawned and is valid here.
    let actor_id = unsafe { (*actor).id };
    assert_eq!(crate::pid::hew_pid_node(actor_id), 364);
    // SAFETY: actor was spawned above and remains valid while stopped here.
    unsafe { crate::actor::hew_actor_stop(actor) };

    // Establish the node1→node2 connection so node2 has an ACTIVE connection
    // back to node1 — the entry `feature_flags_for_node` would walk if the
    // capture dereferenced the (soon-to-be-freed) manager.
    let connect_addr = CString::new(format!("127.0.0.1:{node2_port}")).unwrap();
    connect_started_nodes(&node1, &node2, &connect_addr);

    // Capture node2's manager pointer (as an integer to ferry across the
    // thread) and a clone of its `shutdown_started` (`reconnect_shutdown`)
    // flag — exactly what `node_inbound_router` passes into the worker.
    // SAFETY: node2 is live here; conn_mgr is valid until we free it below.
    let node2_conn_mgr = unsafe { (*node2.as_ptr()).conn_mgr };
    assert!(!node2_conn_mgr.is_null());
    // SAFETY: node2's conn_mgr is live here.
    let shutdown_started = unsafe { connection::hew_connmgr_shutdown_flag(node2_conn_mgr) }
        .expect("conn_mgr must expose its shutdown flag");
    let conn_mgr_addr = node2_conn_mgr as usize;

    // Drive `handle_inbound_ask` for node2 DIRECTLY — uncounted by the
    // per-manager guard, modelling a straggler the drain has already given
    // up on. It parks at the capture hook before touching conn_mgr.
    let worker_handle = thread::spawn(move || {
        handle_inbound_ask(
            test_location(1, crate::pid::hew_pid_serial(actor_id)),
            "tests.Counter.handle",
            &[],
            1,
            363,
            SendConnMgr(conn_mgr_addr as *mut connection::HewConnMgr),
            shutdown_started,
            crate::actor_caller::HewCallerStamp::default(),
            0,
            0,
            crate::request_deadline::RequestDeadline::default(),
            crate::request_state::RequestKind::CallReject,
            crate::call_metadata::DeliveryContext::default(),
        );
    });

    assert!(
        INBOUND_ASK_REPLY_ADMISSION_HOOK.wait_for_enter(Duration::from_secs(5)),
        "straggler worker never reached the feature-flags capture hook"
    );

    // Stop the SECONDARY node to completion. Its drain sees no counted
    // workers and proceeds: it sets node2's `reconnect_shutdown` (under the
    // CURRENT_NODE write lock) and frees node2's conn_mgr — while
    // CURRENT_NODE still points at node1 (so `*guard != 0`).
    // SAFETY: node2 is a live allocation; stop is the documented teardown.
    let stop_rc = unsafe { hew_node_stop(node2.as_ptr()) };
    assert_eq!(stop_rc, 0, "hew_node_stop(node2) should succeed");

    // node2's conn_mgr is now FREED. Release the wedged worker: it must
    // observe node2's `shutdown_started == true` and return `None` WITHOUT
    // dereferencing the freed manager.
    INBOUND_ASK_REPLY_ADMISSION_HOOK.release();
    worker_handle
        .join()
        .expect("straggler worker panicked after secondary-node teardown");

    crate::registry::hew_registry_clear();
}

/// Complete the wake whose message this worker-less fixture consumed itself.
///
/// # Safety
///
/// The caller owns the actor allocation and has drained its mailbox.
unsafe fn free_manually_serviced_actor(actor: *mut crate::actor::HewActor) {
    use crate::internal::types::HewActorState;

    assert!(crate::scheduler::discard_queued_actor_for_test(actor));
    // SAFETY: this fixture has no worker and just retired the only queued wake.
    let state = unsafe { &(*actor).actor_state };
    assert_eq!(
        state.swap(HewActorState::Idle as i32, Ordering::AcqRel),
        HewActorState::Runnable as i32
    );
    // SAFETY: the caller owns the now idle, unscheduled actor.
    assert_eq!(unsafe { crate::actor::hew_actor_free(actor) }, 0);
}

fn route_metadata_request(
    manager: &connection::HewConnMgr,
    peer_id: crate::node_identity::NodeId,
    publication: u64,
    location: Location,
    grant_id: u64,
    request_deadline: crate::request_deadline::RequestDeadline,
    delivery: crate::call_metadata::DeliveryContext,
) {
    let wire = crate::envelope::EnvelopeFrame {
        target: Some(location),
        version: crate::envelope::WIRE_VERSION,
        request_id: 42,
        source: None,
        payload: vec![7],
        budget_ns: Some(60_000_000_000),
        message: crate::envelope::EnvelopeMessage::Service {
            handler: "tests.Counter.handle".into(),
            grant_id,
            kind: crate::request_state::RequestKind::CallReject,
        },
        delivery,
    };
    let bytes = crate::envelope::encode_envelope_frame(&wire).unwrap();
    let mut decoded = crate::envelope::decode_envelope_frame(&bytes).unwrap();
    // SAFETY: this authenticated connection and the decoded frame remain
    // live for routing. The queued request must outlive this borrow.
    unsafe {
        node_inbound_router(
            decoded.target.unwrap().into(),
            c"tests.Counter.handle".as_ptr(),
            decoded.payload.as_mut_ptr(),
            decoded.payload.len(),
            decoded.request_id,
            366,
            ptr::from_ref(manager).cast_mut(),
            peer_id.into(),
            publication,
            grant_id,
            request_deadline.raw(),
            crate::request_state::RequestKind::CallReject as u8,
            &raw const decoded.delivery,
        );
    }
}

fn assert_metadata_refusal(
    manager: &connection::HewConnMgr,
    route: impl Fn(crate::call_metadata::DeliveryContext),
) {
    // An admitted request would stay active, because no worker serves it.
    let refused = || {
        poll_until(|_| {
            thread::yield_now();
            manager.inbound_ask_active.load(Ordering::Acquire) == 0
        });
    };
    crate::call_metadata::register_i64_fixture(1, 2);
    let mut mismatch = crate::call_metadata::fixture(7);
    mismatch.metadata =
        crate::call_metadata::Metadata::from_entries(&[crate::call_metadata::Entry {
            key: 1,
            schema: 3,
            bytes: &[7],
        }])
        .unwrap();
    route(mismatch);
    refused();
    // Well-formed CBOR text, with the right declaration and fingerprint,
    // still cannot be decoded as the registered integer.
    let mut wrong_value = crate::call_metadata::fixture(7);
    wrong_value.metadata =
        crate::call_metadata::Metadata::from_entries(&[crate::call_metadata::Entry {
            key: 1,
            schema: 2,
            bytes: &[0x61, b'x'],
        }])
        .unwrap();
    route(wrong_value);
    refused();
}

#[test]
fn queued_withdrawal_requires_the_exact_request_and_connection_publication() {
    let _guard = crate::runtime_test_guard();
    let _scheduler = crate::scheduler::NoWorkerSchedulerForTest::install();
    let (node, port, peer, _) = start_authorized_tcp_pair(365, 366);
    crate::pid::hew_pid_set_local_node(365);
    let actor = spawn_remote_test_actor(noop_dispatch);
    inbound_test_codec(noop_dispatch, 0);
    // SAFETY: this test retains the node and actor through every admission.
    let (actor_id, manager) = unsafe { ((*actor).id, &*(*node.as_ptr()).conn_mgr) };
    // SAFETY: the test retains both authenticated nodes through every admission.
    let peer_id = unsafe { (*peer.as_ptr()).auth.node_identity().unwrap() };
    let address = CString::new(format!("127.0.0.1:{port}")).unwrap();
    let mut previous_publication = None;
    for iteration in 0..2 {
        connect_started_nodes(&peer, &node, &address);
        let claim = connection::claim_send_by_identity(manager, peer_id, None)
            .expect("receiver must publish the new claim");
        assert_ne!(Some(claim.publication_token), previous_publication);
        let publication = claim.publication_token;
        let location = connection::local_location_for_actor(manager, actor_id).unwrap();
        let (_export, offer) = manager
            .service_exports
            .export(
                claim.peer_session(),
                42,
                location,
                super::service_contract("tests.Counter.handle"),
            )
            .unwrap();
        let request_deadline = crate::request_deadline::RequestDeadline::after(60_000_000_000);
        let delivery = crate::call_metadata::fixture(7);
        let route = |context| {
            route_metadata_request(
                manager,
                peer_id,
                publication,
                location,
                offer.grant_id,
                request_deadline,
                context,
            );
        };
        assert_metadata_refusal(manager, route);
        route(delivery.clone());
        assert_eq!(
            manager.inbound_ask_active.load(Ordering::Acquire),
            1,
            "admission at iteration {iteration}, publication {publication}, previous {previous_publication:?}"
        );
        // Drive inbound admission without a worker racing the dispatch claim.
        manager.inbound_asks.poll_for_test(42);
        // Observe actual mailbox admission before withdrawing: the test owns
        // the dequeued message and deliberately delays the dispatch claim.
        // SAFETY: the test is the only consumer of this actor's mailbox.
        let message = unsafe { crate::mailbox::hew_mailbox_try_recv((*actor).mailbox.cast()) };
        assert!(!message.is_null(), "request was not queued");
        // SAFETY: this test retains the dequeued node and envelope.
        unsafe {
            assert_eq!((*message).trace_context, delivery.trace);
            assert_eq!((*(*message).envelope).delivery, delivery);
        }
        assert_eq!(
            // SAFETY: the dequeued node retains its request envelope.
            unsafe { crate::request_state::message_deadline((*message).envelope) },
            request_deadline,
            "queueing must retain the receiver's original expiry"
        );
        for (target, connection, request) in [
            (actor_id + 1, publication, 42),
            (actor_id, previous_publication.unwrap_or(0), 42),
            (actor_id, publication, 43),
        ] {
            manager.inbound_asks.withdraw(
                Location::direct(
                    location.node(),
                    crate::pid::hew_pid_serial(target),
                    location.incarnation(),
                )
                .unwrap(),
                connection,
                request,
            );
            assert_eq!(manager.inbound_ask_active.load(Ordering::Acquire), 1);
        }
        manager.inbound_asks.withdraw(location, publication, 42);
        assert_eq!(manager.inbound_ask_active.load(Ordering::Acquire), 0);
        manager.inbound_asks.withdraw(location, publication, 42);
        assert_eq!(manager.inbound_ask_active.load(Ordering::Acquire), 0);
        // SAFETY: the dequeued node and its reply channel remain owned here.
        unsafe {
            assert!(!crate::request_state::claim_message(
                (*message).envelope,
                (*message).reply_channel.cast()
            ));
            crate::mailbox::hew_msg_node_free(message);
        }
        previous_publication = Some(publication);
    }
    // SAFETY: the queued requests have released their ownership above.
    unsafe {
        free_manually_serviced_actor(actor);
        assert_eq!(hew_node_stop(node.as_ptr()), 0);
    }
}

#[test]
#[expect(
    clippy::too_many_lines,
    reason = "one admitted request fixture verifies grant revocation at dispatch"
)]
fn service_revocation_refuses_an_already_queued_dispatch_claim() {
    unsafe extern "C" fn drop_unit(_payload: *mut c_void) {}
    let _guard = crate::runtime_test_guard();
    let (node, port, peer, _) = start_authorized_tcp_pair(367, 368);
    crate::pid::hew_pid_set_local_node(367);
    let actor = spawn_remote_test_actor(noop_dispatch);
    inbound_test_codec(noop_dispatch, 0);
    let address = CString::new(format!("127.0.0.1:{port}")).unwrap();
    // SAFETY: this test retains both nodes and the actor until all requests retire.
    let (actor_id, incarnation, manager, peer_id) = unsafe {
        connect_started_nodes(&peer, &node, &address);
        (
            (*actor).id,
            crate::lifetime::live_actors::ActorIncarnation::of(actor),
            &*(*node.as_ptr()).conn_mgr,
            (*peer.as_ptr()).auth.node_identity().unwrap(),
        )
    };
    let claim = connection::claim_send_by_identity(manager, peer_id, None).unwrap();
    let location = connection::local_location_for_actor(manager, actor_id).unwrap();
    // An authenticated peer cannot call even a never-exported actor without a grant.
    assert!(matches!(
        super::super::service::RemoteAdmission::new(
            manager,
            location,
            incarnation,
            peer_id,
            claim.publication_token,
            0,
            "tests.Counter.handle",
        ),
        Err(AskError::Unauthorized)
    ));
    let (export, offer) = manager
        .service_exports
        .export(
            claim.peer_session(),
            99,
            location,
            super::service_contract("tests.Counter.handle"),
        )
        .unwrap();
    assert!(matches!(
        super::super::service::RemoteAdmission::new(
            manager,
            location,
            incarnation,
            peer_id,
            claim.publication_token,
            offer.grant_id,
            "tests.Counter.other",
        ),
        Err(AskError::Unauthorized)
    ));
    let publication_removed = AtomicBool::new(false);
    let mut wrong_session = claim.peer_session();
    wrong_session.session_incarnation += 1;
    assert!(manager
        .service_exports
        .claim_observation(
            location,
            wrong_session,
            offer.grant_id,
            &publication_removed,
            || ()
        )
        .is_err());
    assert!(manager
        .service_exports
        .claim_observation(
            Location::direct(
                location.node(),
                location.direct_serial().unwrap() + 1,
                location.incarnation()
            )
            .unwrap(),
            claim.peer_session(),
            offer.grant_id,
            &publication_removed,
            || ()
        )
        .is_err());
    assert!(manager
        .service_exports
        .claim_observation(
            location,
            claim.peer_session(),
            0,
            &publication_removed,
            || ()
        )
        .is_err());
    assert!(manager
        .service_exports
        .claim_observation(
            location,
            claim.peer_session(),
            offer.grant_id,
            &AtomicBool::new(true),
            || ()
        )
        .is_err());
    assert!(manager
        .service_exports
        .claim_observation(
            location,
            claim.peer_session(),
            offer.grant_id,
            &publication_removed,
            || ()
        )
        .is_ok());
    let admission = super::super::service::RemoteAdmission::new(
        manager,
        location,
        incarnation,
        peer_id,
        claim.publication_token,
        offer.grant_id,
        "tests.Counter.handle",
    )
    .unwrap();
    let (_readiness, waker) = crate::wake::blocking::Readiness::new();
    // SAFETY: the test transfers one request with a live readiness owner.
    let operation = unsafe {
        crate::actor_call_native::actor_call_new(
            (*actor).local_pid_id,
            1,
            crate::mem::buf_alloc(1),
            1,
            drop_unit,
            0,
            None,
            waker.descriptor(),
            -1,
            crate::request_state::RequestKind::CallWait,
            None,
            None,
            crate::actor_caller::HewCallerStamp::peer(peer_id.into()),
            ptr::null(),
            crate::platform::host_io::RemoteAdmissionSlot::from_native(Some(admission)),
            core::ptr::null(),
            core::ptr::null(),
            crate::call_metadata::DeliveryContext::default(),
        )
    };
    drop(export);
    drop(claim);
    // SAFETY: the test is the mailbox's sole consumer; no scheduler runs this actor.
    unsafe {
        let message = crate::mailbox::hew_mailbox_try_recv((*actor).mailbox.cast());
        assert!(!message.is_null(), "the request must already be queued");
        assert!(!crate::request_state::claim_message(
            (*message).envelope,
            (*message).reply_channel.cast()
        ));
        crate::mailbox::hew_msg_node_free(message);
        assert_eq!(
            crate::actor_call_native::hew_actor_call_poll(operation),
            AskError::Unauthorized as i32
        );
        crate::actor_call_native::hew_actor_call_free(operation);
    }
    // SAFETY: revocation and withdrawal released every queued request owner.
    unsafe {
        free_manually_serviced_actor(actor);
        assert_eq!(hew_node_stop(node.as_ptr()), 0);
    }
}

#[test]
fn inbound_call_uses_the_destination_waiter_bound() {
    use crate::actor_call_native::{hew_actor_call_free, hew_actor_call_poll};
    use crate::request_state::RequestKind;
    unsafe extern "C" fn drop_unit(_payload: *mut c_void) {}
    let _guard = crate::runtime_test_guard();
    let _scheduler = crate::scheduler::NoWorkerSchedulerForTest::install();
    let (node, port, peer, _) = start_authorized_tcp_pair(367, 368);
    crate::pid::hew_pid_set_local_node(367);
    let actor = spawn_bounded_test_actor(
        noop_dispatch,
        1,
        crate::internal::types::HewOverflowPolicy::Block,
    );
    inbound_test_codec(noop_dispatch, 0);
    let address = CString::new(format!("127.0.0.1:{port}")).unwrap();
    // SAFETY: this test retains both nodes and the actor until all requests retire.
    let (actor_id, incarnation, manager, peer_id) = unsafe {
        connect_started_nodes(&peer, &node, &address);
        (
            (*actor).id,
            crate::lifetime::live_actors::ActorIncarnation::of(actor),
            &*(*node.as_ptr()).conn_mgr,
            (*peer.as_ptr()).auth.node_identity().unwrap(),
        )
    };
    let claim = connection::claim_send_by_identity(manager, peer_id, None).unwrap();
    let location = connection::local_location_for_actor(manager, actor_id).unwrap();
    let (export, offer) = manager
        .service_exports
        .export(
            claim.peer_session(),
            99,
            location,
            super::service_contract("tests.Counter.handle"),
        )
        .unwrap();

    let (_ready, waker) = crate::wake::blocking::Readiness::new();
    let start = |kind, value| {
        let admission = super::super::service::RemoteAdmission::new(
            manager,
            location,
            incarnation,
            peer_id,
            claim.publication_token,
            offer.grant_id,
            "tests.Counter.handle",
        )
        .unwrap();

        // SAFETY: the test transfers one request with a live readiness owner.
        unsafe {
            crate::actor_call_native::actor_call_new(
                (*actor).local_pid_id,
                1,
                crate::mem::buf_alloc(1),
                1,
                drop_unit,
                0,
                None,
                waker.descriptor(),
                -1,
                kind,
                None,
                None,
                crate::actor_caller::HewCallerStamp::peer(peer_id.into()),
                ptr::null(),
                crate::platform::host_io::RemoteAdmissionSlot::from_native(Some(admission)),
                core::ptr::null(),
                core::ptr::null(),
                crate::call_metadata::fixture(value),
            )
        }
    };
    // SAFETY: only this test drives the mailbox and the four owned operations.
    unsafe {
        let queued = start(RequestKind::SendDeclared, 1);
        assert_eq!(hew_actor_call_poll(queued), 0);
        let parked = start(RequestKind::CallWait, 2);
        assert_eq!(hew_actor_call_poll(parked), -1);
        let excess = start(RequestKind::SendDeclared, 3);
        assert_eq!(hew_actor_call_poll(excess), AskError::MailboxFull as i32);
        hew_actor_call_free(excess);
        hew_actor_call_free(parked);
        let next = start(RequestKind::SendDeclared, 4);
        assert_eq!(hew_actor_call_poll(next), -1);
        let receive = |value| {
            let message = crate::mailbox::hew_mailbox_try_recv((*actor).mailbox.cast());
            assert!(!message.is_null());
            let expected = crate::call_metadata::fixture(value);
            assert_eq!((*message).trace_context, expected.trace);
            assert_eq!((*(*message).envelope).delivery, expected);
            crate::mailbox::hew_msg_node_free(message);
        };
        receive(1);
        assert_eq!(hew_actor_call_poll(next), 0);
        hew_actor_call_free(next);
        receive(4);
        hew_actor_call_free(queued);
        drop(export);
        drop(claim);
        free_manually_serviced_actor(actor);
        assert_eq!(hew_node_stop(node.as_ptr()), 0);
    }
}

#[test]
fn full_queue_admission_distinguishes_refusal_from_waiting() {
    use crate::actor_call_native::{
        actor_call_new, hew_actor_call_free, hew_actor_call_poll, hew_actor_call_take,
    };
    use crate::internal::types::HewOverflowPolicy;
    use crate::request_state::RequestKind;

    unsafe extern "C" fn drop_unit(_payload: *mut c_void) {}
    let _guard = crate::runtime_test_guard();
    let _scheduler = crate::scheduler::NoWorkerSchedulerForTest::install();
    let full = AskError::MailboxFull as i32;
    for policy in [
        HewOverflowPolicy::Fail,
        HewOverflowPolicy::DropOld,
        HewOverflowPolicy::Block,
    ] {
        let actor = spawn_bounded_test_actor(noop_dispatch, 1, policy);
        assert!(!actor.is_null());
        let (_ready, waker) = crate::wake::blocking::Readiness::new();
        // SAFETY: the fixture owns the actor. Every operation owns one empty request and
        // is driven by this thread while no worker can dequeue the first call.
        unsafe {
            let start = |kind| {
                actor_call_new(
                    (*actor).local_pid_id,
                    1,
                    crate::mem::buf_alloc(1),
                    1,
                    drop_unit,
                    0,
                    None,
                    waker.descriptor(),
                    -1,
                    kind,
                    None,
                    None,
                    crate::actor_caller::local_sender(),
                    ptr::null(),
                    crate::platform::host_io::RemoteAdmissionSlot::NONE,
                    ptr::null(),
                    ptr::null(),
                    crate::call_metadata::DeliveryContext::default(),
                )
            };
            let held = start(RequestKind::CallWait);
            let declared = if policy == HewOverflowPolicy::Block {
                -1
            } else {
                full
            };
            for (kind, expected) in [
                (RequestKind::CallWait, -1),
                (RequestKind::CallReject, full),
                (RequestKind::SendReject, full),
                (RequestKind::SendDeclared, declared),
            ] {
                let operation = start(kind);
                assert_eq!(
                    hew_actor_call_poll(operation),
                    expected,
                    "{policy:?} {kind:?}"
                );
                hew_actor_call_free(operation);
            }
            // Exhaust the only waiter credit. Both completions receive the
            // same status, but only the explicitly rejecting one owns a retry.
            let parked = start(RequestKind::CallWait);
            assert_eq!(hew_actor_call_poll(parked), -1);
            for kind in [RequestKind::CallWait, RequestKind::CallReject] {
                let call = start(kind);
                assert_eq!(hew_actor_call_poll(call), full, "{policy:?} {kind:?}");
                let mut request = ptr::null_mut();
                assert_eq!(
                    hew_actor_call_take(call, ptr::null_mut(), &raw mut request),
                    full
                );
                assert_eq!(!request.is_null(), kind == RequestKind::CallReject);
                hew_actor_call_free(call);
                if !request.is_null() {
                    crate::mailbox::hew_msg_envelope_release(request);
                }
            }
            hew_actor_call_free(parked);
            let queued = crate::mailbox::hew_mailbox_try_recv((*actor).mailbox.cast());
            assert!(!queued.is_null());
            assert!(!(*queued).reply_channel.is_null());
            hew_actor_call_free(held);
            crate::mailbox::hew_msg_node_free(queued);
            free_manually_serviced_actor(actor);
        }
    }
}

#[test]
#[expect(
    clippy::too_many_lines,
    reason = "one admission scenario follows authority through queued dispatch"
)]
fn mailbox_admission_precedes_dispatch_and_preserves_queued_authority() {
    unsafe extern "C" fn drop_unit(_payload: *mut c_void) {}
    let _guard = crate::runtime_test_guard();
    for kind in [
        crate::request_state::RequestKind::SendDeclared,
        crate::request_state::RequestKind::SendReject,
    ] {
        for withdraw in [false, true] {
            let (node, port, peer, _) = start_authorized_tcp_pair(367, 368);
            crate::pid::hew_pid_set_local_node(367);
            let actor = spawn_remote_test_actor(noop_dispatch);
            inbound_test_codec(noop_dispatch, 0);
            let address = CString::new(format!("127.0.0.1:{port}")).unwrap();
            // SAFETY: this test retains both nodes and the actor until all requests retire.
            let (actor_id, incarnation, manager, peer_id) = unsafe {
                connect_started_nodes(&peer, &node, &address);
                (
                    (*actor).id,
                    crate::lifetime::live_actors::ActorIncarnation::of(actor),
                    &*(*node.as_ptr()).conn_mgr,
                    (*peer.as_ptr()).auth.node_identity().unwrap(),
                )
            };
            let claim = connection::claim_send_by_identity(manager, peer_id, None).unwrap();
            let location = connection::local_location_for_actor(manager, actor_id).unwrap();
            let (export, offer) = manager
                .service_exports
                .export(
                    claim.peer_session(),
                    99,
                    location,
                    super::service_contract("tests.Counter.handle"),
                )
                .unwrap();
            assert!(matches!(
                super::super::service::RemoteAdmission::new(
                    manager,
                    location,
                    incarnation,
                    peer_id,
                    claim.publication_token,
                    0,
                    "tests.Counter.handle",
                ),
                Err(AskError::Unauthorized)
            ));
            assert!(matches!(
                super::super::service::RemoteAdmission::new(
                    manager,
                    location,
                    incarnation,
                    peer_id,
                    claim.publication_token,
                    offer.grant_id,
                    "tests.Counter.other",
                ),
                Err(AskError::Unauthorized)
            ));
            let admission = super::super::service::RemoteAdmission::new(
                manager,
                location,
                incarnation,
                peer_id,
                claim.publication_token,
                offer.grant_id,
                "tests.Counter.handle",
            )
            .unwrap();
            let (readiness, waker) = crate::wake::blocking::Readiness::new();
            // SAFETY: the test transfers one request with a live readiness owner.
            let operation = unsafe {
                crate::actor_call_native::actor_call_new(
                    (*actor).local_pid_id,
                    1,
                    crate::mem::buf_alloc(1),
                    1,
                    drop_unit,
                    0,
                    None,
                    waker.descriptor(),
                    -1,
                    kind,
                    None,
                    None,
                    crate::actor_caller::HewCallerStamp::peer(peer_id.into()),
                    ptr::null(),
                    crate::platform::host_io::RemoteAdmissionSlot::from_native(Some(admission)),
                    core::ptr::null(),
                    core::ptr::null(),
                    crate::call_metadata::DeliveryContext::default(),
                )
            };
            // SAFETY: admission is ready while no actor worker has claimed the message.
            let request = unsafe {
                assert_eq!(crate::actor_call_native::hew_actor_call_poll(operation), 0);
                assert!(matches!(
                    (*operation).take_outcome(ptr::null_mut()),
                    crate::request_state::RequestOutcome::Submitted { discarded: false }
                ));
                let queued = (*operation).queued_request();
                crate::actor_call_native::hew_actor_call_free(operation);
                queued
            };
            assert!(
                !request.terminal(),
                "taking admission must leave dispatch possible"
            );
            if withdraw {
                request.withdraw();
            }
            drop(export);
            drop(claim);
            // SAFETY: this fixture is the sole mailbox consumer; revocation and
            // explicit withdrawal must both prevent the already accepted dispatch.
            unsafe {
                let message = crate::mailbox::hew_mailbox_try_recv((*actor).mailbox.cast());
                assert!(!message.is_null());
                assert!(
                    (*message).reply_channel.is_null(),
                    "mailbox sends owe no completion"
                );
                assert!(!crate::request_state::claim_message(
                    (*message).envelope,
                    ptr::null_mut()
                ));
                assert!(request.terminal());
                assert!(
                    readiness.take_ready(),
                    "withdrawal wakes the queued publication owner"
                );
                crate::mailbox::hew_msg_node_free(message);
            }
            drop(request);
            drop(waker);
            assert_eq!(
                Arc::strong_count(&readiness),
                1,
                "retirement releases its observer"
            );
            // SAFETY: revocation and withdrawal released every queued request owner.
            unsafe {
                free_manually_serviced_actor(actor);
                assert_eq!(hew_node_stop(node.as_ptr()), 0);
            }
        }
    }
}

fn await_observation_setup(
    operation: *mut crate::actor_observe::HewNativeActorObservation,
    readiness: &crate::wake::blocking::Readiness,
) {
    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(5);
    // SAFETY: each fixture retains its unique operation until this helper returns.
    while unsafe { crate::actor_observe::hew_native_actor_observe_poll(operation) } == -1 {
        assert!(
            readiness.wait_until(deadline),
            "peer setup acknowledgement timed out"
        );
    }
}

#[test]
#[expect(
    clippy::too_many_lines,
    reason = "one peer fixture owns both nodes, actor allocations, grants and every observer"
)]
fn admitted_lifecycle_observes_peer_cleanup_and_revokes_only_future_setup() {
    use crate::actor_native::{hew_actor_wait_free, hew_actor_wait_new, hew_actor_wait_poll};
    use crate::lifetime::local_handles::{
        hew_actor_handle_identical, hew_actor_handle_release, register_current_imported_actor,
    };
    let _guard = crate::runtime_test_guard();
    let _scheduler = init_real_scheduler();
    let (client, _, server, port) = start_authorized_tcp_pair(371, 372);
    crate::pid::hew_pid_set_local_node(372);
    let target = spawn_remote_test_actor(noop_dispatch);
    inbound_test_codec(noop_dispatch, 0);
    crate::pid::hew_pid_set_local_node(371);
    let watcher = spawn_remote_test_actor(noop_dispatch);
    let address = CString::new(format!("127.0.0.1:{port}")).unwrap();
    // SAFETY: both nodes and actor allocations remain live through all observers.
    unsafe {
        connect_started_nodes(&client, &server, &address);
        let client_manager = &*(*client.as_ptr()).conn_mgr;
        let server_manager = &*(*server.as_ptr()).conn_mgr;
        let client_identity = (*client.as_ptr()).auth.node_identity().unwrap();
        let claim =
            connection::claim_send_by_identity(server_manager, client_identity, None).unwrap();
        let location = connection::local_location_for_actor(server_manager, (*target).id).unwrap();
        let (export, offer) = server_manager
            .service_exports
            .export(
                claim.peer_session(),
                1,
                location,
                super::service_contract("tests.Counter.handle"),
            )
            .unwrap();
        drop(claim);
        let descriptor = service_api::ImportedService::from_offer(
            Arc::downgrade(&client_manager.service_exports),
            offer.clone(),
        );
        let token = register_current_imported_actor(descriptor).unwrap();
        let mut same_offer = offer.clone();
        same_offer.grant_id += 100;
        let same = register_current_imported_actor(service_api::ImportedService::from_offer(
            Arc::downgrade(&client_manager.service_exports),
            same_offer,
        ))
        .unwrap();
        let mut other_offer = offer.clone();
        other_offer.target = Location::direct(
            location.node(),
            location.direct_serial().expect("direct actor fixture") + 1,
            location.incarnation(),
        )
        .unwrap();
        let other = register_current_imported_actor(service_api::ImportedService::from_offer(
            Arc::downgrade(&client_manager.service_exports),
            other_offer,
        ))
        .unwrap();
        assert_eq!(hew_actor_handle_identical(token, same), 1);
        assert_eq!(hew_actor_handle_identical(token, other), 0);

        let (readiness, waker) = crate::wake::blocking::Readiness::new();
        // stopped is valid outside an actor context and must remain pending while alive.
        let stopped = hew_actor_wait_new(token, waker.descriptor());
        let (detached_ready, detached_waker) = crate::wake::blocking::Readiness::new();
        let detached = hew_actor_wait_new(token, detached_waker.descriptor());
        assert_eq!(hew_actor_wait_poll(stopped), 0);
        assert_eq!(hew_actor_wait_poll(detached), 0);
        hew_actor_wait_free(detached);
        let _ = detached_ready.take_ready();

        let mut context = crate::execution_context::HewExecutionContext {
            actor: watcher,
            actor_id: (*watcher).id,
            ..Default::default()
        };
        let previous = crate::execution_context::set_current_context(&raw mut context);
        let monitor =
            crate::actor_observe::hew_native_actor_observe_new(token, 0, waker.descriptor());
        await_observation_setup(monitor, &readiness);
        let mut monitor_id = 0;
        assert_eq!(
            crate::actor_observe::hew_native_actor_observe_take(monitor, &raw mut monitor_id),
            0
        );
        assert_ne!(monitor_id, 0);
        crate::actor_observe::hew_native_actor_observe_free(monitor);

        // A counterfeit grant cannot subscribe even though it has the exact Location.
        let refused =
            crate::actor_observe::hew_native_actor_observe_new(same, 0, waker.descriptor());
        await_observation_setup(refused, &readiness);
        assert!(
            crate::actor_observe::hew_native_actor_observe_take(refused, &raw mut monitor_id) < 0
        );
        crate::actor_observe::hew_native_actor_observe_free(refused);

        // The reciprocal half completes before the original link is acknowledged.
        let link = crate::actor_observe::hew_native_actor_observe_new(token, 1, waker.descriptor());
        await_observation_setup(link, &readiness);
        assert_eq!(
            crate::actor_observe::hew_native_actor_observe_take(link, &raw mut monitor_id),
            0
        );
        crate::actor_observe::hew_native_actor_observe_free(link);
        crate::link::hew_native_actor_unlink(token);
        wait_for("unlink to release the reciprocal observation", || {
            crate::runtime::rt_current()
                .monitors
                .pending_observation_count()
                <= 2
        });
        drop(export);
        assert_eq!(
            hew_actor_handle_identical(token, same),
            1,
            "identity survives grant revocation"
        );
        let revoked =
            crate::actor_observe::hew_native_actor_observe_new(token, 1, waker.descriptor());
        await_observation_setup(revoked, &readiness);
        assert!(
            crate::actor_observe::hew_native_actor_observe_take(revoked, &raw mut monitor_id) < 0
        );
        crate::actor_observe::hew_native_actor_observe_free(revoked);
        let _ = crate::execution_context::set_current_context(previous);
        assert_eq!(hew_actor_wait_poll(stopped), 0);

        // The target's terminal owner publishes only after state cleanup.
        with_current_node(|current| *current = server.as_ptr() as usize);
        (*target).actor_state.store(
            crate::internal::types::HewActorState::Stopped as i32,
            Ordering::Release,
        );
        (*target).terminate_finished.store(true, Ordering::Release);
        crate::actor_native::finish_native_terminal(&*target);
        with_current_node(|current| *current = client.as_ptr() as usize);
        let deadline = std::time::Instant::now() + std::time::Duration::from_secs(5);
        while hew_actor_wait_poll(stopped) == 0 {
            assert!(
                readiness.wait_until(deadline),
                "stopped missed the peer terminal notice"
            );
        }
        assert_eq!(hew_actor_wait_poll(stopped), 1);
        assert!(
            !detached_ready.take_ready(),
            "cancelled stopped observer retained a callback target"
        );
        hew_actor_wait_free(stopped);
        crate::monitor::hew_actor_demonitor(monitor_id);
        hew_actor_handle_release(token);
        hew_actor_handle_release(same);
        hew_actor_handle_release(other);
        assert_eq!(crate::actor::hew_actor_free(watcher), 0);
        assert_eq!(crate::actor::hew_actor_free(target), 0);
        assert_eq!(hew_node_stop(server.as_ptr()), 0);
        assert_eq!(hew_node_stop(client.as_ptr()), 0);
    }
}

/// A close that overtakes the setup a returned session sends again must not
/// leave the peer with a watcher that nothing retracts.
#[test]
fn a_closed_monitor_is_not_registered_again_when_its_session_returns() {
    close_overtakes_repeated_setup(false);
}

#[test]
fn a_closed_link_is_not_registered_again_when_its_session_returns() {
    close_overtakes_repeated_setup(true);
}

fn close_overtakes_repeated_setup(link: bool) {
    use crate::lifetime::local_handles::{
        hew_actor_handle_release, register_current_imported_actor,
    };
    let _guard = crate::runtime_test_guard();
    let _scheduler = init_real_scheduler();
    let (client, _, server, port) = start_authorized_tcp_pair(375, 376);
    crate::pid::hew_pid_set_local_node(376);
    let target = spawn_remote_test_actor(noop_dispatch);
    inbound_test_codec(noop_dispatch, 0);
    crate::pid::hew_pid_set_local_node(375);
    let watcher = spawn_remote_test_actor(noop_dispatch);
    let address = CString::new(format!("127.0.0.1:{port}")).unwrap();
    // SAFETY: both nodes and actor allocations remain live through the monitor.
    unsafe {
        connect_started_nodes(&client, &server, &address);
        let client_manager = &*(*client.as_ptr()).conn_mgr;
        let server_manager = &*(*server.as_ptr()).conn_mgr;
        let client_identity = (*client.as_ptr()).auth.node_identity().unwrap();
        let claim =
            connection::claim_send_by_identity(server_manager, client_identity, None).unwrap();
        let location = connection::local_location_for_actor(server_manager, (*target).id).unwrap();
        let (export, offer) = server_manager
            .service_exports
            .export(
                claim.peer_session(),
                1,
                location,
                super::service_contract("tests.Counter.handle"),
            )
            .unwrap();
        drop(claim);
        let token = register_current_imported_actor(service_api::ImportedService::from_offer(
            Arc::downgrade(&client_manager.service_exports),
            offer,
        ))
        .unwrap();
        let (readiness, waker) = crate::wake::blocking::Readiness::new();
        let mut context = crate::execution_context::HewExecutionContext {
            actor: watcher,
            actor_id: (*watcher).id,
            ..Default::default()
        };
        let previous = crate::execution_context::set_current_context(&raw mut context);
        let monitor = crate::actor_observe::hew_native_actor_observe_new(
            token,
            u8::from(link),
            waker.descriptor(),
        );
        await_observation_setup(monitor, &readiness);
        let mut monitor_id = 0;
        assert_eq!(
            crate::actor_observe::hew_native_actor_observe_take(monitor, &raw mut monitor_id),
            0
        );
        crate::actor_observe::hew_native_actor_observe_free(monitor);

        let rt = crate::runtime::rt_current();
        let monitors = &rt.monitors;
        // A link's peer watches this end in turn.
        assert_eq!(monitors.remote_watcher_count(), 1 + usize::from(link));
        let to_server =
            connection::claim_send_by_identity(client_manager, location.node(), None).unwrap();
        let (connection, publication) = (to_server.connection_id(), to_server.publication_token);
        drop(to_server);
        // Stand the monitor on an earlier publication of the session that
        // dropped and is held, then resume it onto the live one.
        let (node, session, dropped) = (location.node(), location.incarnation(), !publication);
        monitors.hold_owner(node, session, publication);
        assert_eq!(monitors.resume_held_owner(node, session, dropped).len(), 1);
        monitors.hold_owner(node, session, dropped);
        let resumed = monitors.resume_held_owner(node, session, publication);
        assert_eq!(resumed.len(), 1);
        if link {
            crate::link::hew_native_actor_unlink(token);
        } else {
            crate::monitor::hew_actor_demonitor(monitor_id);
        }
        let _ = crate::execution_context::set_current_context(previous);
        wait_for("the peer to drop the closed observation", || {
            monitors.remote_watcher_count() == 0
        });
        for observation in resumed {
            monitor_link::resume_observation(
                (*client.as_ptr()).conn_mgr,
                connection,
                publication,
                observation,
            );
        }
        wait_for("the repeated setup to settle", || {
            reply_table().pending.lock_or_recover().is_empty()
        });
        assert_eq!(monitors.remote_watcher_count(), 0);

        drop(export);
        hew_actor_handle_release(token);
        assert_eq!(crate::actor::hew_actor_free(watcher), 0);
        assert_eq!(crate::actor::hew_actor_free(target), 0);
        assert_eq!(hew_node_stop(server.as_ptr()), 0);
        assert_eq!(hew_node_stop(client.as_ptr()), 0);
    }
}

#[test]
fn linking_to_an_unreachable_peer_crashes_the_linker_unless_it_unlinks() {
    use crate::lifetime::local_handles::{
        hew_actor_handle_release, register_current_imported_actor,
    };
    const LINK: u8 = 1;
    const LINK_UNLESS_PARTITIONED: u8 = 2;
    let _guard = crate::runtime_test_guard();
    // The two nodes trust each other but never connect.
    let (client, _, server, _) = start_authorized_tcp_pair(373, 374);
    crate::pid::hew_pid_set_local_node(373);
    let linker = spawn_remote_test_actor(noop_dispatch);
    // SAFETY: this test owns both nodes and the actor, which no worker runs.
    unsafe {
        let manager = &*(*client.as_ptr()).conn_mgr;
        let peer = (*server.as_ptr()).auth.node_identity().unwrap();
        let target = Location::direct(peer, 7, 1).unwrap();
        let service = service_api::ImportedService::from_offer(
            Arc::downgrade(&manager.service_exports),
            crate::envelope::ServiceOfferPayload {
                request_id: 1,
                grant_id: 1,
                target,
                recipient: service_api::local_session(manager).unwrap(),
                contract: super::service_contract("tests.Counter.handle"),
            },
        );
        let token = register_current_imported_actor(service).unwrap();
        let (_readiness, waker) = crate::wake::blocking::Readiness::new();
        let mut context = crate::execution_context::HewExecutionContext {
            actor: linker,
            actor_id: (*linker).id,
            ..Default::default()
        };
        let previous = crate::execution_context::set_current_context(&raw mut context);
        (*linker).actor_state.store(
            crate::internal::types::HewActorState::Running as i32,
            Ordering::Release,
        );
        let mailbox = (*linker).mailbox.cast::<crate::mailbox::HewMailbox>();
        for (kind, unlink, sent, crashes) in [
            (LINK, false, true, true),
            (LINK, true, true, false),
            (LINK_UNLESS_PARTITIONED, false, false, false),
        ] {
            let link =
                crate::actor_observe::hew_native_actor_observe_new(token, kind, waker.descriptor());
            assert_eq!(crate::actor_observe::hew_native_actor_observe_poll(link), 0);
            let mut unused = 0;
            assert_eq!(
                crate::actor_observe::hew_native_actor_observe_take(link, &raw mut unused),
                0
            );
            crate::actor_observe::hew_native_actor_observe_free(link);
            if unlink {
                crate::link::hew_native_actor_unlink(token);
            }
            let exit = crate::mailbox::hew_mailbox_try_recv_sys(mailbox);
            assert_eq!(!exit.is_null(), sent);
            if sent {
                crate::mailbox::hew_msg_node_free(exit);
            }
            assert_eq!(
                crate::link::claim_exit(
                    (*linker).id,
                    crate::monitor::HewNotificationTarget::remote(target)
                ),
                crashes,
                "kind {kind}, unlinked {unlink}"
            );
        }
        let _ = crate::execution_context::set_current_context(previous);
        (*linker).actor_state.store(
            crate::internal::types::HewActorState::Idle as i32,
            Ordering::Release,
        );
        hew_actor_handle_release(token);
        assert_eq!(crate::actor::hew_actor_free(linker), 0);
        assert_eq!(hew_node_stop(server.as_ptr()), 0);
        assert_eq!(hew_node_stop(client.as_ptr()), 0);
    }
}

#[test]
fn a_link_setup_that_ends_while_its_node_stops_leaves_the_actor_alone() {
    let _guard = crate::runtime_test_guard();
    let (node, _, peer, _) = start_authorized_tcp_pair(375, 376);
    crate::pid::hew_pid_set_local_node(375);
    let actor = spawn_remote_test_actor(noop_dispatch);
    // SAFETY: this test owns both nodes and the actor, which no worker runs.
    unsafe {
        let node_ref = &*node.as_ptr();
        let manager = &*node_ref.conn_mgr;
        let linker =
            Location::direct((*peer.as_ptr()).auth.node_identity().unwrap(), 7, 1).unwrap();
        let payload = crate::envelope::LinkReqPayload {
            grant_id: 1,
            reciprocal_ref: 1,
            linker,
            ref_id: 1,
            target: connection::local_location_for_actor(manager, (*actor).id).unwrap(),
            policy_tag: crate::link::LINK_PARTITION_CRASH,
            reciprocate: 1,
            setup_id: 1,
        };
        let monitors = &crate::runtime::rt_current().monitors;
        // Both the peer's yes, which can no longer be passed on, and its loss.
        for status in [
            crate::envelope::SETUP_STATUS_ACCEPTED,
            crate::envelope::SETUP_STATUS_TARGET_GONE,
        ] {
            for (state, crashes) in [(NODE_STATE_RUNNING, true), (NODE_STATE_STOPPING, false)] {
                let reverse_ref = monitors.next_observation_id().unwrap();
                monitors.insert_admitted_observation(
                    reverse_ref,
                    linker,
                    crate::monitor::WatcherAction::Link {
                        local_actor_id: (*actor).id,
                        policy_tag: payload.policy_tag,
                    },
                    crate::monitor::ObservationAuthority {
                        grant: payload.grant_id,
                        publication: 1,
                        watcher: payload.target,
                    },
                    None,
                );
                with_known_nodes(|_| node_ref.state.store(state, Ordering::Release));
                complete_inbound_link_setup(
                    &payload,
                    reverse_ref,
                    status,
                    SendConnMgr(node_ref.conn_mgr),
                    &Arc::downgrade(&manager.service_exports),
                    1,
                    1,
                );
                with_known_nodes(|_| node_ref.state.store(NODE_STATE_RUNNING, Ordering::Release));
                assert_eq!(monitors.pending_observation_count(), 0);
                assert_eq!(
                    crate::link::claim_exit(
                        (*actor).id,
                        crate::monitor::HewNotificationTarget::remote(linker)
                    ),
                    crashes,
                    "status {status}, node state {state}"
                );
            }
        }
        free_manually_serviced_actor(actor);
        assert_eq!(hew_node_stop(peer.as_ptr()), 0);
        assert_eq!(hew_node_stop(node.as_ptr()), 0);
    }
}

#[test]
fn silent_inbound_handshake_does_not_stall_other_admissions() {
    use std::io::Read;
    let _guard = crate::runtime_test_guard();
    crate::registry::hew_registry_clear();
    let budget = crate::transport::CONNECTION_ATTEMPT_TIMEOUT;

    let (node1, _node1_port, node2, node2_port) = start_authorized_tcp_pair(331, 332);

    // A dialer whose path died mid-handshake: connected, then silent.
    let mut silent =
        std::net::TcpStream::connect(("127.0.0.1", node2_port)).expect("connect silent peer");
    silent
        .set_read_timeout(Some(budget * 3))
        .expect("set silent peer read timeout");
    stall_before_client_finished(&mut silent);
    let silent_since = std::time::Instant::now();

    // One attempt, no retry: it must be admitted while the silent one waits.
    let target = CString::new(format!("127.0.0.1:{node2_port}")).expect("valid connect addr");
    // SAFETY: node1 and the address remain valid for this call.
    let rc = unsafe { hew_node_connect(node1.as_ptr(), target.as_ptr()) };
    assert_eq!(
        rc,
        0,
        "a redial is admitted beside a silent handshake: {:?}",
        {
            let error = crate::hew_last_error();
            // SAFETY: a non-null `hew_last_error` is a live NUL-terminated string.
            (!error.is_null()).then(|| unsafe { CStr::from_ptr(error) }.to_string_lossy())
        }
    );

    // The silent handshake is closed once its attempt budget runs out.
    let mut byte = [0_u8; 1];
    let closed = silent.read(&mut byte);
    assert!(
        matches!(closed, Ok(0))
            || closed
                .as_ref()
                .is_err_and(|error| error.kind() == std::io::ErrorKind::ConnectionReset),
        "silent handshake is closed, not left open: {closed:?}"
    );
    assert!(
        silent_since.elapsed() < budget * 2,
        "silent handshake closed within its budget: {:?}",
        silent_since.elapsed()
    );

    // Stopping a node joins an admission still waiting on a silent peer
    // within the same budget.
    let mut pending = std::net::TcpStream::connect(("127.0.0.1", node2_port))
        .expect("connect second silent peer");
    pending
        .set_read_timeout(Some(budget * 3))
        .expect("set second silent peer read timeout");
    stall_before_client_finished(&mut pending);
    let stopping = std::time::Instant::now();
    // SAFETY: both nodes remain owned by this test.
    unsafe {
        assert_eq!(hew_node_stop(node2.as_ptr()), 0);
        assert_eq!(hew_node_stop(node1.as_ptr()), 0);
    }
    assert!(
        stopping.elapsed() < budget * 2,
        "node stop is not held by a silent admission: {:?}",
        stopping.elapsed()
    );
    crate::registry::hew_registry_clear();
}

/// How `node` sees `peer`, by authenticated identity.
///
/// # Safety
/// Both nodes are started and live.
unsafe fn peer_view(node: &TestNode, peer: &TestNode) -> connection::PeerConnectionView {
    // SAFETY: the caller keeps both nodes started.
    unsafe {
        connection::peer_connection_view(
            &*(*node.as_ptr()).conn_mgr,
            (*peer.as_ptr())
                .auth
                .node_identity()
                .expect("peer identity"),
        )
    }
}

/// Wait until `node` holds exactly one installed connection to `peer` and
/// that connection, opened from `origin`, owns the published claim.
///
/// # Safety
/// Both nodes are started and live.
unsafe fn await_kept_connection(node: &TestNode, peer: &TestNode, origin: ConnectionOrigin) {
    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(5);
    loop {
        // SAFETY: the caller keeps both nodes started.
        let view = unsafe { peer_view(node, peer) };
        if view.installed == 1 && view.owner == Some((ClaimState::Published, origin)) {
            return;
        }
        assert!(
            std::time::Instant::now() < deadline,
            "never kept only the {origin:?} connection: {view:?}"
        );
        std::thread::yield_now();
    }
}

/// The origin of the connection both ends keep, seen from `node`.
///
/// # Safety
/// Both nodes are started and live.
unsafe fn kept_origin(node: &TestNode, peer: &TestNode) -> ConnectionOrigin {
    // SAFETY: the caller keeps both nodes started.
    let (local, remote) = unsafe {
        (
            (*node.as_ptr())
                .auth
                .node_identity()
                .expect("local identity"),
            (*peer.as_ptr())
                .auth
                .node_identity()
                .expect("peer identity"),
        )
    };
    if local.to_bytes() < remote.to_bytes() {
        ConnectionOrigin::Dialled
    } else {
        ConnectionOrigin::Accepted
    }
}

/// `NODE_SUSPECT` events each node's cluster raised, by node address.
static SUSPECTS: LazyLock<Mutex<Vec<usize>>> = LazyLock::new(Mutex::default);

/// Record a suspicion, then run the node's own membership callback.
extern "C" fn recording_membership_callback(
    route_slot: u16,
    event: u8,
    user_data: *mut std::ffi::c_void,
) {
    if event == cluster::HEW_MEMBERSHIP_EVENT_NODE_SUSPECT {
        SUSPECTS.lock_or_recover().push(user_data as usize);
    }
    crate::hew_node::node_membership_callback(route_slot, event, user_data);
}

/// Count the suspicions `node`'s cluster raises from here on.
///
/// # Safety
/// The node is started and live.
unsafe fn record_suspects(node: &TestNode) {
    SUSPECTS
        .lock_or_recover()
        .retain(|&recorded| recorded != node.as_ptr() as usize);
    // SAFETY: the started node owns its cluster; the callback forwards to the
    // node's own with the node as its user data, as start installed it.
    unsafe {
        cluster::hew_cluster_set_membership_callback(
            (*node.as_ptr()).cluster,
            recording_membership_callback,
            node.as_ptr().cast(),
        );
    }
}

fn suspects(node: &TestNode) -> usize {
    SUSPECTS
        .lock_or_recover()
        .iter()
        .filter(|&&recorded| recorded == node.as_ptr() as usize)
        .count()
}

/// Dial `port` from `node` on a thread released by `barrier`; the thread
/// reports the result and sets `settled` once the dial returns.
fn spawn_dial(
    node: &TestNode,
    port: u16,
    barrier: &Arc<std::sync::Barrier>,
    settled: Option<Arc<(Mutex<CrossingProgress>, std::sync::Condvar)>>,
) -> std::thread::JoinHandle<(c_int, Option<String>)> {
    let node = node.as_ptr() as usize;
    let barrier = Arc::clone(barrier);
    std::thread::spawn(move || {
        let target = CString::new(format!("127.0.0.1:{port}")).expect("valid address");
        barrier.wait();
        // SAFETY: the test joins this dial before stopping the node.
        let rc = unsafe { hew_node_connect(node as *mut HewNode, target.as_ptr()) };
        let error = crate::hew_last_error();
        let error = (!error.is_null()).then(|| {
            // SAFETY: a non-null `hew_last_error` is a live NUL-terminated string.
            unsafe { CStr::from_ptr(error) }
                .to_string_lossy()
                .into_owned()
        });
        if let Some(progress) = settled {
            progress.0.lock_or_recover().higher_dial_settled = true;
            progress.1.notify_all();
        }
        (rc, error)
    })
}

/// How far a scripted crossing has got.
#[derive(Debug, Default)]
#[expect(
    clippy::struct_excessive_bools,
    reason = "each flag marks an independent event of the script"
)]
struct CrossingProgress {
    /// The higher node's own dial has returned.
    higher_dial_settled: bool,
    /// The lower node's dial is waiting for the higher node's commit.
    lower_awaiting_commit: bool,
    /// The lower node has begun to admit the higher node's dial.
    lower_admitting: bool,
    /// A scripted wait gave up instead of seeing its condition.
    timed_out: bool,
}

type Progress = Arc<(Mutex<CrossingProgress>, std::sync::Condvar)>;

/// Block until the script reports the next event or its deadline expires.
fn await_progress(progress: &Progress, ready: impl Fn(&CrossingProgress) -> bool) {
    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(5);
    let (lock, condvar) = &**progress;
    let mut state = lock.lock_or_recover();
    while !ready(&state) {
        let Some(left) = deadline.checked_duration_since(std::time::Instant::now()) else {
            state.timed_out = true;
            return;
        };
        state = condvar.wait_timeout_or_recover(state, left).0;
    }
}

/// What one scripted crossing observed.
#[derive(Debug)]
struct Crossing {
    lower_dial: (c_int, Option<String>),
    higher_dial: (c_int, Option<String>),
    progress: CrossingProgress,
    lower_suspects: usize,
    higher_suspects: usize,
}

/// Two nodes dial each other at once, in the order that lost the higher
/// node's member on the old admission. The higher node's dial publishes
/// first; the lower node's dial authenticates only after that; the higher
/// node's accept of the lower dial reserves only once the lower node is
/// waiting for its commit. Neither wait relies on the scheduler.
fn scripted_crossing(id_a: u16, id_b: u16) -> Crossing {
    let (a, port_a, b, port_b) = start_authorized_tcp_pair(id_a, id_b);
    // SAFETY: both nodes stay started until the stops below.
    unsafe {
        let ((lower, lower_port), (higher, higher_port)) =
            if kept_origin(&a, &b) == ConnectionOrigin::Dialled {
                ((&a, port_a), (&b, port_b))
            } else {
                ((&b, port_b), (&a, port_a))
            };
        let lower_mgr = (*lower.as_ptr()).conn_mgr.cast_const();
        let higher_mgr = (*higher.as_ptr()).conn_mgr.cast_const();
        record_suspects(lower);
        record_suspects(higher);

        let progress: Progress = Arc::default();
        let lower_hook: connection::admission_script::Hook = {
            let progress = Arc::clone(&progress);
            Arc::new(move |point, origin| {
                use connection::admission_script::Point;
                match (point, origin) {
                    (Point::Authenticated, ConnectionOrigin::Dialled) => {
                        await_progress(&progress, |state| state.higher_dial_settled);
                    }
                    (Point::AwaitingCommit, ConnectionOrigin::Dialled) => {
                        progress.0.lock_or_recover().lower_awaiting_commit = true;
                        progress.1.notify_all();
                    }
                    _ => {}
                }
            })
        };
        let higher_hook: connection::admission_script::Hook = {
            let progress = Arc::clone(&progress);
            Arc::new(move |point, origin| {
                if point == connection::admission_script::Point::Authenticated
                    && origin == ConnectionOrigin::Accepted
                {
                    await_progress(&progress, |state| state.lower_awaiting_commit);
                }
            })
        };
        let script = connection::admission_script::install(&[
            (lower_mgr, lower_hook),
            (higher_mgr, higher_hook),
        ]);

        let barrier = Arc::new(std::sync::Barrier::new(2));
        let lower_dial = spawn_dial(lower, higher_port, &barrier, None);
        let higher_dial = spawn_dial(higher, lower_port, &barrier, Some(Arc::clone(&progress)));
        let lower_dial = lower_dial.join().expect("lower dial");
        let higher_dial = higher_dial.join().expect("higher dial");
        await_kept_connection(lower, higher, ConnectionOrigin::Dialled);
        await_kept_connection(higher, lower, ConnectionOrigin::Accepted);
        drop(script);
        let crossing = Crossing {
            lower_dial,
            higher_dial,
            progress: std::mem::take(&mut *progress.0.lock_or_recover()),
            lower_suspects: suspects(lower),
            higher_suspects: suspects(higher),
        };
        assert_eq!(hew_node_stop(b.as_ptr()), 0);
        assert_eq!(hew_node_stop(a.as_ptr()), 0);
        crossing
    }
}

/// Two nodes that dial each other at once switch to the lower node's dial in
/// one order: the higher node commits it before the lower node closes the
/// higher node's dial. Neither node loses the other's member for a moment,
/// and both dials report the peer connected.
#[test]
fn crossing_dials_switch_to_the_winner_without_suspicion() {
    let _guard = crate::runtime_test_guard();
    crate::registry::hew_registry_clear();
    for round in 0..4 {
        let crossing = scripted_crossing(343, 344);
        assert!(
            crossing.progress.lower_awaiting_commit && !crossing.progress.timed_out,
            "round {round}: the script did not run: {crossing:?}"
        );
        assert_eq!(
            (crossing.lower_dial.0, crossing.higher_dial.0),
            (0, 0),
            "round {round}: both dials connect: {crossing:?}"
        );
        assert_eq!(
            (crossing.lower_suspects, crossing.higher_suspects),
            (0, 0),
            "round {round}: no member is suspected: {crossing:?}"
        );
    }
    crate::registry::hew_registry_clear();
}

/// Every cluster member settles crossing dials through the responder-commit
/// step, so a node refuses a peer that does not advertise it, whichever end
/// dials and whichever lacks it. Both ends refuse on the exchanged records, so
/// neither keeps a connection or a claim the other does not, and the dial
/// reports why.
#[test]
fn peer_without_responder_commit_is_refused_at_both_ends() {
    check_missing_feature(
        connection::HEW_FEATURE_RESPONDER_COMMIT,
        "requires cluster protocol feature 4",
    );
}

#[test]
fn peer_without_structural_contracts_is_refused_at_both_ends() {
    check_missing_feature(
        connection::HEW_FEATURE_STRUCTURAL_CONTRACTS,
        "lacks structural service contracts (feature 8), upgrade the peer",
    );
}

fn check_missing_feature(bit: u32, reason: &str) {
    let _guard = crate::runtime_test_guard();
    crate::registry::hew_registry_clear();
    for (lower_lacks, lower_dials) in [(true, true), (true, false), (false, true), (false, false)] {
        let (a, port_a, b, port_b) = start_authorized_tcp_pair(347, 348);
        // SAFETY: both nodes stay started until the stops below.
        unsafe {
            let ((lower, lower_port), (higher, higher_port)) =
                if kept_origin(&a, &b) == ConnectionOrigin::Dialled {
                    ((&a, port_a), (&b, port_b))
                } else {
                    ((&b, port_b), (&a, port_a))
                };
            let lacking = if lower_lacks { lower } else { higher };
            let _withheld = connection::withheld_feature::withhold(
                (*lacking.as_ptr()).conn_mgr.cast_const(),
                bit,
            );
            let (dialler, port) = if lower_dials {
                (lower, higher_port)
            } else {
                (higher, lower_port)
            };
            let dial = spawn_dial(dialler, port, &Arc::new(std::sync::Barrier::new(1)), None)
                .join()
                .expect("dial");
            let case = format!("lower lacks the step: {lower_lacks}, lower dials: {lower_dials}");
            assert_ne!(dial.0, 0, "{case}: the dial is refused");
            assert!(
                dial.1
                    .as_deref()
                    .is_some_and(|error| error.contains(reason)),
                "{case}: the dial reports the missing feature: {dial:?}"
            );
            for (local, peer) in [(lower, higher), (higher, lower)] {
                assert!(
                    (&*(*local.as_ptr()).conn_mgr)
                        .wait_for_inbound_admissions_for_test(Duration::from_secs(5)),
                    "{case}: admission did not finish"
                );
                let view = peer_view(local, peer);
                assert!(
                    view.installed == 0 && view.owner.is_none(),
                    "{case}: peer was admitted: {view:?}"
                );
            }
            assert_eq!(hew_node_stop(b.as_ptr()), 0);
            assert_eq!(hew_node_stop(a.as_ptr()), 0);
        }
    }
    crate::registry::hew_registry_clear();
}

/// Each node authenticates its own dial before it admits the peer's, the order
/// in which two ends that each keep the newer connection close each other's
/// keeper. The responder decides both admissions, so the pair still ends on one
/// connection and neither suspects the other.
#[test]
fn opposite_admission_orders_keep_one_connection() {
    let _guard = crate::runtime_test_guard();
    crate::registry::hew_registry_clear();
    for round in 0..4 {
        let (a, port_a, b, port_b) = start_authorized_tcp_pair(359, 360);
        // SAFETY: both nodes stay started until the stops below.
        unsafe {
            let ((lower, lower_port), (higher, higher_port)) =
                if kept_origin(&a, &b) == ConnectionOrigin::Dialled {
                    ((&a, port_a), (&b, port_b))
                } else {
                    ((&b, port_b), (&a, port_a))
                };
            record_suspects(lower);
            record_suspects(higher);
            // Each node admits the peer's dial once its own has authenticated.
            let own_dial_first = || -> connection::admission_script::Hook {
                let own: Progress = Arc::default();
                Arc::new(move |point, origin| {
                    if point != connection::admission_script::Point::Authenticated {
                        return;
                    }
                    if origin == ConnectionOrigin::Dialled {
                        own.0.lock_or_recover().higher_dial_settled = true;
                        own.1.notify_all();
                    } else {
                        await_progress(&own, |state| state.higher_dial_settled);
                    }
                })
            };
            let script = connection::admission_script::install(&[
                ((*lower.as_ptr()).conn_mgr.cast_const(), own_dial_first()),
                ((*higher.as_ptr()).conn_mgr.cast_const(), own_dial_first()),
            ]);
            let barrier = Arc::new(std::sync::Barrier::new(2));
            let lower_dial = spawn_dial(lower, higher_port, &barrier, None);
            let higher_dial = spawn_dial(higher, lower_port, &barrier, None);
            let dials = (
                lower_dial.join().expect("lower dial"),
                higher_dial.join().expect("higher dial"),
            );
            drop(script);
            await_one_shared_connection(lower, higher, &format!("round {round}: dials {dials:?}"));
            assert_eq!(
                (suspects(lower), suspects(higher)),
                (0, 0),
                "round {round}: no member is suspected: dials {dials:?}"
            );
            assert_eq!(hew_node_stop(b.as_ptr()), 0);
            assert_eq!(hew_node_stop(a.as_ptr()), 0);
        }
    }
    crate::registry::hew_registry_clear();
}

/// Block until `mgr` publishes the connection to `peer` that `origin` opened.
/// Returns whether it did within five seconds.
fn await_published(
    mgr: &connection::HewConnMgr,
    peer: crate::node_identity::NodeId,
    origin: ConnectionOrigin,
) -> bool {
    let (claims, changed) = &mgr.claims;
    let (_claims, timeout) = changed
        .wait_timeout_while(claims.lock_or_recover(), Duration::from_secs(5), |claims| {
            !claims
                .get(&peer)
                .is_some_and(|claim| claim.state == ClaimState::Published && claim.origin == origin)
        })
        .unwrap();
    !timeout.timed_out()
}

/// Dials cross only when the lower node begins to admit the higher dial
/// before it publishes its own; otherwise the higher dial is a later redial,
/// which replaces the lower one. Hold both admissions of `lower` to that order.
fn admit_before_publishing(
    lower: &connection::HewConnMgr,
    higher: crate::node_identity::NodeId,
    progress: &Progress,
) -> connection::admission_script::Hook {
    let progress = Arc::clone(progress);
    let mgr = std::ptr::from_ref(lower) as usize;
    Arc::new(move |point, origin| {
        if point != connection::admission_script::Point::Authenticated {
            return;
        }
        if origin == ConnectionOrigin::Dialled {
            await_progress(&progress, |state| state.lower_admitting);
            return;
        }
        progress.0.lock_or_recover().lower_admitting = true;
        progress.1.notify_all();
        // SAFETY: the manager outlives its admissions.
        let mgr = unsafe { &*(mgr as *const connection::HewConnMgr) };
        if !await_published(mgr, higher, ConnectionOrigin::Dialled) {
            progress.0.lock_or_recover().timed_out = true;
        }
    })
}

/// A dial that yields to the peer's crossing dial is closed, and its transport
/// id can name another connection before reconnect is armed. Reconnect goes to
/// the connection the dial yielded to, never to the id's next holder.
#[test]
fn yielded_dial_arms_reconnect_on_the_kept_connection() {
    let _guard = crate::runtime_test_guard();
    crate::registry::hew_registry_clear();
    let (a, port_a, b, port_b) = start_authorized_tcp_pair(349, 350);
    // SAFETY: both nodes stay started until the stops below.
    unsafe {
        let ((lower, lower_port), (higher, higher_port)) =
            if kept_origin(&a, &b) == ConnectionOrigin::Dialled {
                ((&a, port_a), (&b, port_b))
            } else {
                ((&b, port_b), (&a, port_a))
            };
        let lower_mgr = (*lower.as_ptr()).conn_mgr;
        let higher_mgr = (*higher.as_ptr()).conn_mgr;
        let [lower_identity, higher_identity] = [lower, higher].map(|node| {
            (*node.as_ptr())
                .auth
                .node_identity()
                .expect("node identity")
        });
        let reissued = Arc::new(Mutex::new(None));
        let progress: Progress = Arc::default();
        let higher_hook: connection::admission_script::Hook = {
            let reissued = Arc::clone(&reissued);
            let progress = Arc::clone(&progress);
            let mgr = higher_mgr as usize;
            Arc::new(move |point, origin| {
                use connection::admission_script::Point;
                // The manager outlives its admissions.
                let mgr = &*(mgr as *const connection::HewConnMgr);
                match (point, origin) {
                    // Hold the higher node's own dial until the lower node's
                    // dial has published here, so the higher dial yields.
                    (Point::Authenticated, ConnectionOrigin::Dialled) => {
                        if !await_published(mgr, lower_identity, ConnectionOrigin::Accepted) {
                            progress.0.lock_or_recover().timed_out = true;
                        }
                    }
                    (Point::Admitted(conn_id), ConnectionOrigin::Dialled) => {
                        connection::install_stand_in_for_test(mgr, conn_id);
                        *reissued.lock_or_recover() = Some(conn_id);
                    }
                    _ => {}
                }
            })
        };
        let lower_hook = admit_before_publishing(&*lower_mgr, higher_identity, &progress);
        let script = connection::admission_script::install(&[
            (lower_mgr.cast_const(), lower_hook),
            (higher_mgr.cast_const(), higher_hook),
        ]);
        let barrier = Arc::new(std::sync::Barrier::new(2));
        let lower_dial = spawn_dial(lower, higher_port, &barrier, None);
        let higher_dial = spawn_dial(higher, lower_port, &barrier, None);
        assert_eq!(lower_dial.join().expect("lower dial").0, 0);
        assert_eq!(higher_dial.join().expect("higher dial").0, 0);
        drop(script);
        assert!(
            !progress.0.lock_or_recover().timed_out,
            "the scripted crossing ran in order"
        );
        let reissued = reissued
            .lock_or_recover()
            .expect("the higher dial was admitted");
        let lower_address = format!("127.0.0.1:{lower_port}");
        let targets = connection::reconnect_targets_for_test(&*higher_mgr);
        let stand_in = targets
            .iter()
            .find(|(conn_id, token, _)| *conn_id == reissued && *token == 0)
            .expect("stand-in installed");
        assert_eq!(
            stand_in.2, None,
            "the reissued id is not supervised: {targets:?}"
        );
        let kept = connection::peer_connection_view(&*higher_mgr, lower_identity);
        assert_eq!(
            kept.owner,
            Some((ClaimState::Published, ConnectionOrigin::Accepted)),
            "the higher dial yielded to the lower one"
        );
        assert!(
            targets.iter().any(
                |(conn_id, token, target)| (*conn_id, *token) != (reissued, 0)
                    && target.as_deref() == Some(lower_address.as_str())
            ),
            "the kept connection is supervised: {targets:?}"
        );
        assert_eq!(connection::hew_connmgr_remove(higher_mgr, reissued), 0);
        assert_eq!(hew_node_stop(b.as_ptr()), 0);
        assert_eq!(hew_node_stop(a.as_ptr()), 0);
    }
    crate::registry::hew_registry_clear();
}

/// The tie-break covers only dials in flight together. A same-session redial
/// that begins after the lower node's connection published still replaces
/// it, as it must replace that connection if it were half-open, and neither
/// node suspects the other while it does.
#[test]
fn later_redial_replaces_the_lower_node_dial() {
    let _guard = crate::runtime_test_guard();
    crate::registry::hew_registry_clear();
    let (a, port_a, b, port_b) = start_authorized_tcp_pair(345, 346);
    // SAFETY: both nodes stay started until the stops below.
    unsafe {
        let (lower, lower_port, higher, higher_port) =
            if kept_origin(&a, &b) == ConnectionOrigin::Dialled {
                (&a, port_a, &b, port_b)
            } else {
                (&b, port_b, &a, port_a)
            };
        let higher_address = CString::new(format!("127.0.0.1:{higher_port}")).unwrap();
        assert_eq!(hew_node_connect(lower.as_ptr(), higher_address.as_ptr()), 0);
        await_kept_connection(lower, higher, ConnectionOrigin::Dialled);
        await_kept_connection(higher, lower, ConnectionOrigin::Accepted);
        record_suspects(lower);
        record_suspects(higher);

        let lower_address = CString::new(format!("127.0.0.1:{lower_port}")).unwrap();
        assert_eq!(hew_node_connect(higher.as_ptr(), lower_address.as_ptr()), 0);
        await_kept_connection(lower, higher, ConnectionOrigin::Accepted);
        await_kept_connection(higher, lower, ConnectionOrigin::Dialled);
        assert_eq!(
            (suspects(lower), suspects(higher)),
            (0, 0),
            "the redial replaces the connection without suspicion"
        );
        assert_eq!(hew_node_stop(b.as_ptr()), 0);
        assert_eq!(hew_node_stop(a.as_ptr()), 0);
    }
    crate::registry::hew_registry_clear();
}

/// Accept the dial at the proxy without forwarding its first frame.
fn begin_proxied_dial(
    node: &TestNode,
) -> (
    thread::JoinHandle<(c_int, Option<String>)>,
    std::net::TcpStream,
) {
    let listener = std::net::TcpListener::bind("127.0.0.1:0").expect("proxy listener");
    listener.set_nonblocking(true).expect("non-blocking accept");
    let port = listener.local_addr().expect("proxy address").port();
    let dial = spawn_dial(node, port, &Arc::new(std::sync::Barrier::new(1)), None);
    let deadline = std::time::Instant::now() + Duration::from_secs(5);
    loop {
        match listener.accept() {
            Ok((client, _)) => {
                client
                    .set_nonblocking(false)
                    .expect("blocking proxy stream");
                return (dial, client);
            }
            Err(error)
                if error.kind() == std::io::ErrorKind::WouldBlock
                    && std::time::Instant::now() < deadline =>
            {
                thread::yield_now();
            }
            Err(error) => {
                drop(listener);
                let result = dial.join().expect("proxied dial");
                panic!("proxy accept failed: {error}, dial {result:?}");
            }
        }
    }
}

fn forward_proxy(client: std::net::TcpStream, upstream_port: u16) {
    let upstream =
        std::net::TcpStream::connect(("127.0.0.1", upstream_port)).expect("proxy upstream");
    let pipe = |mut from: std::net::TcpStream, mut to: std::net::TcpStream| {
        thread::spawn(move || {
            let _ = std::io::copy(&mut from, &mut to);
            let _ = to.shutdown(std::net::Shutdown::Both);
            let _ = from.shutdown(std::net::Shutdown::Both);
        });
    };
    pipe(
        client.try_clone().expect("clone client"),
        upstream.try_clone().expect("clone upstream"),
    );
    pipe(upstream, client);
}

pub(super) struct SimulatedNodeClock;

impl SimulatedNodeClock {
    pub(super) fn start(start_ms: i64) -> Self {
        crate::deterministic::hew_simtime_enable(start_ms);
        Self
    }

    pub(super) fn for_process_wheel() -> Self {
        // SAFETY: sample the wheel's monotonic timeline before freezing it.
        let now = unsafe { crate::clock::hew_now_ms() };
        Self::start(i64::try_from(now).unwrap())
    }

    pub(super) fn advance_wheel(millis: u64) {
        crate::deterministic::hew_simtime_advance_ms(i64::try_from(millis).unwrap());
        // SAFETY: the runtime retains its process wheel while this test runs.
        unsafe {
            crate::timer_wheel::hew_timer_wheel_tick(crate::timer_periodic::global_wheel());
        }
    }
}

impl Drop for SimulatedNodeClock {
    fn drop(&mut self) {
        crate::deterministic::hew_simtime_disable();
    }
}

/// Crossing dials whose paths differ in latency still settle on one
/// connection at both ends, with the same commit order. One node's dial passes
/// through a proxy that holds it for the given delay; the other node dials
/// directly 100 ms later, and with `redial` the slow node also dials directly
/// 50 ms after that. Each node sees the admissions overlap differently on its
/// own clock, so only one end may decide. A dial whose path outlasts its
/// attempt budget may report failure; the pair must still keep a connection.
#[test]
fn crossing_dials_with_skewed_latency_keep_one_connection() {
    let _guard = crate::runtime_test_guard();
    let _clock = SimulatedNodeClock::start(0);
    crate::registry::hew_registry_clear();
    for (delay_ms, redial) in [
        (0, false),
        (300, false),
        (600, false),
        (1500, false),
        (1500, true),
    ] {
        for slow_higher in [true, false] {
            let (a, port_a, b, port_b) = start_authorized_tcp_pair(351, 352);
            // SAFETY: both nodes stay started until the stops below.
            unsafe {
                let ((lower, lower_port), (higher, higher_port)) =
                    if kept_origin(&a, &b) == ConnectionOrigin::Dialled {
                        ((&a, port_a), (&b, port_b))
                    } else {
                        ((&b, port_b), (&a, port_a))
                    };
                let (slow, slow_direct, fast, fast_target) = if slow_higher {
                    (higher, lower_port, lower, higher_port)
                } else {
                    (lower, higher_port, higher, lower_port)
                };
                let start = Arc::new(std::sync::Barrier::new(1));
                let (slow_dial, client) = begin_proxied_dial(slow);
                let mut held = Some(client);
                if delay_ms == 0 {
                    forward_proxy(held.take().unwrap(), slow_direct);
                    wait_for("first dial to settle", || slow_dial.is_finished());
                }
                crate::deterministic::hew_simtime_advance_ms(100);
                let fast_dial = spawn_dial(fast, fast_target, &start, None);
                // The direct dial has authenticated and settled before the
                // proxy releases the delayed dial or the slow node redials.
                wait_for("direct dial to settle", || fast_dial.is_finished());
                let redial = redial.then(|| {
                    crate::deterministic::hew_simtime_advance_ms(50);
                    let dial = spawn_dial(slow, slow_direct, &start, None);
                    wait_for("direct redial to settle", || dial.is_finished());
                    dial
                });
                if let Some(client) = held {
                    let elapsed = if redial.is_some() { 150 } else { 100 };
                    crate::deterministic::hew_simtime_advance_ms(delay_ms - elapsed);
                    forward_proxy(client, slow_direct);
                }
                let dials = (
                    slow_dial.join().expect("slow dial"),
                    fast_dial.join().expect("fast dial"),
                    redial.map(|dial| dial.join().expect("redial")),
                );
                let case = format!(
                    "delay {delay_ms} ms on the {} dial: dials {dials:?}",
                    if slow_higher { "higher" } else { "lower" }
                );
                await_one_shared_connection(lower, higher, &case);
                assert_eq!(hew_node_stop(b.as_ptr()), 0);
                assert_eq!(hew_node_stop(a.as_ptr()), 0);
            }
        }
    }
    crate::registry::hew_registry_clear();
}

/// The responder's commit is provisional until the initiator echoes it. A
/// redial whose initiator gives up after the responder committed it leaves
/// both ends on the connection they already shared. (The shared connection's
/// frames wait while the commit is pending, so a stall this long can briefly
/// suspect the peer; it never loses the connection.)
#[test]
fn initiator_that_gives_up_after_the_commit_keeps_the_shared_connection() {
    let _guard = crate::runtime_test_guard();
    let _clock = SimulatedNodeClock::start(0);
    crate::registry::hew_registry_clear();
    let (a, port_a, b, port_b) = start_authorized_tcp_pair(357, 358);
    // SAFETY: both nodes stay started until the stops below.
    unsafe {
        let (lower, higher, higher_port) = if kept_origin(&a, &b) == ConnectionOrigin::Dialled {
            (&a, &b, port_b)
        } else {
            (&b, &a, port_a)
        };
        let higher_address = CString::new(format!("127.0.0.1:{higher_port}")).unwrap();
        assert_eq!(hew_node_connect(lower.as_ptr(), higher_address.as_ptr()), 0);
        await_one_shared_connection(lower, higher, "first dial");
        let order = connection::commit_order_for_test(
            &*(*lower.as_ptr()).conn_mgr,
            (*higher.as_ptr())
                .auth
                .node_identity()
                .expect("higher identity"),
        );
        // Hold the redial past its attempt budget once it is waiting for the
        // commit, so it gives up after the responder has committed.
        let higher_mgr = (*higher.as_ptr()).conn_mgr as usize;
        let peer_id = (*lower.as_ptr()).auth.node_identity().unwrap();
        let reserved = Arc::new(AtomicBool::new(false));
        let lower_hook: connection::admission_script::Hook = {
            let reserved = Arc::clone(&reserved);
            Arc::new(move |point, origin| {
                if point == connection::admission_script::Point::AwaitingCommit
                    && origin == ConnectionOrigin::Dialled
                {
                    // The higher node retains its manager through the dial.
                    let manager = &*(higher_mgr as *const connection::HewConnMgr);
                    let deadline = std::time::Instant::now() + Duration::from_secs(5);
                    while connection::peer_connection_view(manager, peer_id).owner
                        != Some((ClaimState::Reserved, ConnectionOrigin::Accepted))
                    {
                        if std::time::Instant::now() >= deadline {
                            return;
                        }
                        thread::yield_now();
                    }
                    reserved.store(true, Ordering::Release);
                    let budget_ms =
                        i64::try_from(crate::transport::CONNECTION_ATTEMPT_TIMEOUT.as_millis())
                            .unwrap();
                    crate::deterministic::hew_simtime_advance_ms(budget_ms + 1);
                }
            })
        };
        let script = connection::admission_script::install(&[(
            (*lower.as_ptr()).conn_mgr.cast_const(),
            lower_hook,
        )]);
        assert_ne!(
            hew_node_connect(lower.as_ptr(), higher_address.as_ptr()),
            0,
            "the redial gave up"
        );
        assert!(
            reserved.load(Ordering::Acquire),
            "responder never reserved the redial"
        );
        drop(script);
        await_one_shared_connection(lower, higher, "after the abandoned redial");
        assert_eq!(
            connection::commit_order_for_test(
                &*(*lower.as_ptr()).conn_mgr,
                (*higher.as_ptr())
                    .auth
                    .node_identity()
                    .expect("higher identity"),
            ),
            order,
            "the pair kept the connection it shared"
        );
        assert_eq!(hew_node_stop(b.as_ptr()), 0);
        assert_eq!(hew_node_stop(a.as_ptr()), 0);
    }
    crate::registry::hew_registry_clear();
}

/// While the responder waits for the initiator's echo on a redial, the
/// connection the pair shares still carries the peer's traffic at the
/// responder: it can send there, and a reply the initiator returns there is
/// delivered. Counterfactual: the reservation takes the claim from the shared
/// connection at once, sends to the peer fail and its replies are dropped
/// for a round trip, and a SWIM probe in that window suspects the peer.
#[test]
#[expect(
    clippy::too_many_lines,
    reason = "keep the held reservation and the reply that crosses it together"
)]
fn responder_keeps_the_shared_connection_while_it_awaits_the_echo() {
    let _guard = crate::runtime_test_guard();
    crate::registry::hew_registry_clear();
    let (a, port_a, b, port_b) = start_authorized_tcp_pair(363, 364);
    // SAFETY: both nodes stay started until the stops below.
    unsafe {
        let (lower, higher, higher_port) = if kept_origin(&a, &b) == ConnectionOrigin::Dialled {
            (&a, &b, port_b)
        } else {
            (&b, &a, port_a)
        };
        let higher_address = CString::new(format!("127.0.0.1:{higher_port}")).unwrap();
        assert_eq!(hew_node_connect(lower.as_ptr(), higher_address.as_ptr()), 0);
        await_one_shared_connection(lower, higher, "first dial");
        let (lower_mgr, higher_mgr) = ((*lower.as_ptr()).conn_mgr, (*higher.as_ptr()).conn_mgr);
        let lower_identity = (*lower.as_ptr())
            .auth
            .node_identity()
            .expect("lower identity");
        let higher_identity = (*higher.as_ptr())
            .auth
            .node_identity()
            .expect("higher identity");
        let lower_shared = connection::claim_send_by_identity(&*lower_mgr, higher_identity, None)
            .expect("the lower node's shared connection")
            .publication_token;

        // Hold the redial's initiator once the responder has committed.
        let (waiting, at_commit) = std::sync::mpsc::channel();
        let (release, released) = std::sync::mpsc::channel::<()>();
        let released = Mutex::new(released);
        let lower_hook: connection::admission_script::Hook = Arc::new(move |point, origin| {
            if point == connection::admission_script::Point::AwaitingCommit
                && origin == ConnectionOrigin::Dialled
            {
                let _ = waiting.send(());
                let _ = released
                    .lock_or_recover()
                    .recv_timeout(std::time::Duration::from_secs(5));
            }
        });
        let script = connection::admission_script::install(&[(lower_mgr.cast_const(), lower_hook)]);
        let lower_pointer = lower.as_ptr() as usize;
        let redial = thread::spawn(move || {
            // The test keeps the lower node started until this joins.
            hew_node_connect(lower_pointer as *mut HewNode, higher_address.as_ptr())
        });
        let observed = (|| -> Result<_, String> {
            at_commit
                .recv_timeout(std::time::Duration::from_secs(5))
                .map_err(|_| "the initiator never awaited the commit")?;
            // The responder has reserved the redial and committed it.
            let deadline = std::time::Instant::now() + std::time::Duration::from_secs(5);
            while connection::peer_connection_view(&*higher_mgr, lower_identity).owner
                != Some((ClaimState::Reserved, ConnectionOrigin::Accepted))
            {
                if std::time::Instant::now() >= deadline {
                    return Err("the responder never reserved the redial".into());
                }
                std::thread::yield_now();
            }
            let shared = connection::claim_send_by_identity(&*higher_mgr, lower_identity, None)
                .ok_or("the responder cannot send on the shared connection")?;
            let (request, reply) = reply_table().register_with_waker(
                ConnectionKey::new(higher_mgr, shared.connection_id()),
                None,
                PendingReplyKind::Ask(shared.publication_token),
            );
            drop(shared);
            send_reply_envelope(
                connection::authenticated_peer_node_id_for_conn(
                    &*lower_mgr,
                    connection::claim_send_by_identity(&*lower_mgr, higher_identity, None)
                        .ok_or("the initiator lost the shared connection")?
                        .connection_id(),
                ),
                request,
                lower_shared,
                b"shared",
                lower_mgr,
                &AtomicBool::new(false),
            );
            let (outcome, _) = reply
                .cond
                .wait_timeout_while(
                    reply.outcome.lock().unwrap(),
                    Duration::from_secs(5),
                    |outcome| outcome.is_none(),
                )
                .unwrap();
            let outcome = outcome
                .as_ref()
                .map(|outcome| (outcome.status, outcome.data.clone()));
            reply_table().remove(request);
            Ok(outcome)
        })();
        let _ = release.send(());
        let rc = redial.join().expect("redial");
        drop(script);
        assert_eq!(
            observed,
            Ok(Some((ReplyStatus::Success, b"shared".to_vec()))),
            "the reply returned on the shared connection"
        );
        // The held redial may outlast its attempt budget; either way the pair
        // keeps one connection.
        await_one_shared_connection(lower, higher, &format!("after the redial (rc {rc})"));
        assert_eq!(hew_node_stop(b.as_ptr()), 0);
        assert_eq!(hew_node_stop(a.as_ptr()), 0);
    }
    crate::registry::hew_registry_clear();
}

/// A redial that reaches the responder late and is held there still leaves
/// the pair sharing one connection, whichever connection that turns out to be.
#[test]
fn late_redial_through_a_slow_path_keeps_one_shared_connection() {
    let _guard = crate::runtime_test_guard();
    let _clock = SimulatedNodeClock::start(0);
    crate::registry::hew_registry_clear();
    for round in 0..3 {
        let (a, port_a, b, port_b) = start_authorized_tcp_pair(355, 356);
        // SAFETY: both nodes stay started until the stops below.
        unsafe {
            let (lower, higher, higher_port) = if kept_origin(&a, &b) == ConnectionOrigin::Dialled {
                (&a, &b, port_b)
            } else {
                (&b, &a, port_a)
            };
            let higher_address = CString::new(format!("127.0.0.1:{higher_port}")).unwrap();
            assert_eq!(hew_node_connect(lower.as_ptr(), higher_address.as_ptr()), 0);
            await_one_shared_connection(lower, higher, "first dial");
            let held = Arc::new(AtomicBool::new(false));
            let higher_hook: connection::admission_script::Hook = {
                let held = Arc::clone(&held);
                Arc::new(move |point, origin| {
                    if point == connection::admission_script::Point::Authenticated
                        && origin == ConnectionOrigin::Accepted
                        && !held.swap(true, Ordering::AcqRel)
                    {
                        crate::deterministic::hew_simtime_advance_ms(300);
                    }
                })
            };
            let script = connection::admission_script::install(&[(
                (*higher.as_ptr()).conn_mgr.cast_const(),
                higher_hook,
            )]);
            let (dial, client) = begin_proxied_dial(lower);
            crate::deterministic::hew_simtime_advance_ms(1500);
            forward_proxy(client, higher_port);
            let (rc, _) = dial.join().expect("proxied redial");
            assert!(
                held.load(Ordering::Acquire),
                "redial did not reach the responder"
            );
            drop(script);
            await_one_shared_connection(lower, higher, &format!("round {round}: redial rc {rc}"));
            assert_eq!(hew_node_stop(b.as_ptr()), 0);
            assert_eq!(hew_node_stop(a.as_ptr()), 0);
        }
    }
    crate::registry::hew_registry_clear();
}

/// Wait until each node holds exactly one published connection to the other,
/// and it is the same connection: dialled by one end, accepted by the other,
/// with the same commit order at both ends.
///
/// # Safety
/// Both nodes are started and live.
unsafe fn await_one_shared_connection(lower: &TestNode, higher: &TestNode, case: &str) {
    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(5);
    loop {
        // SAFETY: the caller keeps both nodes started.
        let (lower_view, higher_view) =
            unsafe { (peer_view(lower, higher), peer_view(higher, lower)) };
        let shared = match (lower_view.owner, higher_view.owner) {
            (
                Some((ClaimState::Published, lower_origin)),
                Some((ClaimState::Published, higher_origin)),
            ) => lower_origin != higher_origin,
            _ => false,
        };
        // SAFETY: the caller keeps both nodes started.
        let orders = unsafe {
            (
                connection::commit_order_for_test(
                    &*(*lower.as_ptr()).conn_mgr,
                    (*higher.as_ptr())
                        .auth
                        .node_identity()
                        .expect("higher identity"),
                ),
                connection::commit_order_for_test(
                    &*(*higher.as_ptr()).conn_mgr,
                    (*lower.as_ptr())
                        .auth
                        .node_identity()
                        .expect("lower identity"),
                ),
            )
        };
        if shared && lower_view.installed == 1 && higher_view.installed == 1 && orders.0 == orders.1
        {
            return;
        }
        assert!(
            std::time::Instant::now() < deadline,
            "{case}: no shared connection: lower {lower_view:?}, higher {higher_view:?}"
        );
        std::thread::yield_now();
    }
}
