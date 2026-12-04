//! Driven SWIM failure-detection tests.

use super::inbound::{connect_started_nodes, wait_for};
use super::*;

/// Stop `node` the way a crash ends it: peer IO dies before the node can
/// announce LEFT, so peers see only the lost connections.
///
/// # Safety
///
/// `node` must be a running node owned by the caller.
unsafe fn crash_node(node: *mut HewNode) {
    // SAFETY: the caller owns the running node and its manager.
    unsafe {
        connection::hew_connmgr_mark_stopping((*node).conn_mgr);
        connection::hew_connmgr_cancel_io((*node).conn_mgr);
        assert_eq!(hew_node_stop(node), 0);
    }
}

/// A graceful stop reaches peers as a departure. The stopping node announces
/// LEFT while its connections still carry frames, so a peer records LEFT
/// without passing through SUSPECT and never escalates it afterwards.
#[test]
fn graceful_stop_reaches_peer_as_left() {
    graceful_stop_reaches_peer_as_left_using(start_authorized_tcp_pair);
}

#[cfg(feature = "quic")]
#[test]
fn graceful_stop_reaches_quic_peer_as_left() {
    graceful_stop_reaches_peer_as_left_using(start_authorized_quic_mesh_pair);
}

fn graceful_stop_reaches_peer_as_left_using(
    start_pair: fn(u16, u16) -> (TestNode, u16, TestNode, u16),
) {
    use crate::cluster::{hew_cluster_member_state, MEMBER_DEAD, MEMBER_LEFT, MEMBER_SUSPECT};
    const NODE_A: u16 = 344;
    const NODE_B: u16 = 345;
    // Both transport variants hold the runtime test guard for the callback's
    // lifetime. Each run installs its own receiver before stopping A.
    static DEPARTURE: Mutex<Option<std::sync::mpsc::Sender<i32>>> = Mutex::new(None);
    unsafe extern "C" fn record_departure(node: u16, state: i32, _incarnation: u64) {
        if node == NODE_A && matches!(state, MEMBER_LEFT | MEMBER_SUSPECT | MEMBER_DEAD) {
            if let Some(sender) = DEPARTURE.lock_or_recover().as_ref() {
                let _ = sender.send(state);
            }
        }
    }
    let _guard = crate::runtime_test_guard();
    let _swim_env = SwimTimingEnv::fast();
    crate::registry::hew_registry_clear();

    let (node_a, _node_a_port, node_b, node_b_port) = start_pair(NODE_A, NODE_B);
    let connect_addr = CString::new(format!("127.0.0.1:{node_b_port}")).unwrap();
    connect_started_nodes(&node_a, &node_b, &connect_addr);

    let (departure_tx, departure_rx) = std::sync::mpsc::channel();
    *DEPARTURE.lock_or_recover() = Some(departure_tx);
    // SAFETY: B owns this cluster and the callback has static lifetime.
    unsafe {
        crate::cluster::hew_cluster_set_callback(
            (*node_b.as_ptr()).cluster,
            Some(record_departure),
        );
    };
    // SAFETY: node_a is valid.
    unsafe { assert_eq!(hew_node_stop(node_a.as_ptr()), 0) };
    // B then loses the connection; that loss must not demote the departed
    // member to SUSPECT.
    wait_for("B to observe A's closed connection", || {
        // SAFETY: B's manager is live.
        let conn = unsafe {
            connection::first_active_connection_for_test((*node_b.as_ptr()).conn_mgr, NODE_A)
        };
        conn < 0
    });
    // Removing the connection precedes its membership notification. A peer
    // that loses the departure reports SUSPECT and fails at this assertion.
    assert_eq!(
        departure_rx
            .recv_timeout(Duration::from_secs(5))
            .expect("B must report A's departure"),
        MEMBER_LEFT,
        "B's first departure event for A must be LEFT"
    );
    // SAFETY: B's cluster is live until B stops below.
    let cluster_b = unsafe { &*(*node_b.as_ptr()).cluster };
    // SAFETY: B's cluster is live.
    let state = unsafe { hew_cluster_member_state((*node_b.as_ptr()).cluster, NODE_A) };
    assert_eq!(state, MEMBER_LEFT, "B must keep A as LEFT");
    let failure_events: Vec<_> = cluster_b
        .take_swim_gossip(NODE_A, usize::MAX)
        .into_iter()
        .filter(|&(slot, _, state, _)| {
            slot == NODE_A && matches!(state, MEMBER_SUSPECT | MEMBER_DEAD)
        })
        .collect();
    assert!(
        failure_events.is_empty(),
        "a graceful stop must not look like a failure: {failure_events:?}"
    );

    // SAFETY: node_b is valid.
    unsafe { assert_eq!(hew_node_stop(node_b.as_ptr()), 0) };
    DEPARTURE.lock_or_recover().take();
    assert!(
        departure_rx.try_iter().all(|state| state == MEMBER_LEFT),
        "A must stay departed through B's connection teardown"
    );
    crate::registry::hew_registry_clear();
}

/// A dead node is detected by a survivor via the now-driven SWIM detector:
/// SUSPECT→DEAD escalation records the terminal membership state within a
/// bounded number of protocol periods.
///
/// This is the C1 proof. SUSPECT→DEAD escalation happens inside
/// `hew_cluster_tick`, which had zero production
/// call sites before the driver. Without the driver, node B would stay
/// SUSPECT forever (the connection-event path only reaches SUSPECT) and the
/// membership state would remain SUSPECT without the driver.
///
/// Runs under simulated time (enabled by `SwimTimingEnv::fast()` before
/// any node starts): the SWIM driver uses the sim clock, so the test is
/// load-immune — wall time is irrelevant.
///
/// The detector is driven through its two transitions in order — SUSPECT
/// first (synchronised on, not raced), then SUSPECT→DEAD — because a single
/// sim-time advance only fires one tick and each tick applies at most one
/// transition.  See the inline notes at the advance points.
#[test]
fn dead_node_is_detected_by_survivor_via_driven_swim() {
    use crate::cluster::hew_cluster_member_state;
    const NODE_A: u16 = 340;
    const NODE_B: u16 = 341;
    let _guard = crate::runtime_test_guard();
    // Enable simtime BEFORE any node starts so the SWIM drivers pick up
    // the sim clock at thread spawn time.
    let _swim_env = SwimTimingEnv::fast();
    crate::registry::hew_registry_clear();

    let (node_a, _node_a_port, node_b, node_b_port) = start_authorized_tcp_pair(NODE_A, NODE_B);

    // Connect A → B and wait for the handshake so A knows B is ALIVE.
    let connect_addr = CString::new(format!("127.0.0.1:{node_b_port}")).unwrap();
    connect_started_nodes(&node_a, &node_b, &connect_addr);

    // Crash node B: its connections die before it can announce LEFT, so A's
    // view of B is no longer refreshed. The driver must escalate it to DEAD.
    // SAFETY: node_b is valid.
    unsafe { crash_node(node_b.as_ptr()) };

    // A publishes suspicion before the suspect timeout can expire.
    // SAFETY: node A owns its live cluster through both advances.
    let cluster = unsafe { &*(*node_a.as_ptr()).cluster };
    crate::deterministic::hew_simtime_advance_ms((2 * SWIM_TEST_PERIOD_MS).cast_signed());
    wait_for("A to gossip that B is SUSPECT", || {
        cluster
            .take_swim_gossip(NODE_B, usize::MAX)
            .iter()
            .any(|&(slot, _, state, _)| slot == NODE_B && state == crate::cluster::MEMBER_SUSPECT)
    });
    // The published event follows the committed state. Check the exported
    // membership view at this boundary before allowing the next tick.
    // SAFETY: node A is running and its clock is frozen below the dead timeout.
    unsafe {
        wait_for_member_state_at_least(node_a.as_ptr(), NODE_B, crate::cluster::MEMBER_SUSPECT);
    }

    crate::deterministic::hew_simtime_advance_ms(
        (SWIM_TEST_SUSPECT_TIMEOUT_MS + 2 * SWIM_TEST_PERIOD_MS).cast_signed(),
    );
    wait_for("A to declare B dead", || {
        cluster.member_state(NODE_B) == crate::cluster::MEMBER_DEAD
    });
    // SAFETY: node A still owns its live cluster until the stop below.
    let state = unsafe { hew_cluster_member_state((*node_a.as_ptr()).cluster, NODE_B) };
    assert_eq!(
        state,
        crate::cluster::MEMBER_DEAD,
        "A's membership view must record node B as DEAD"
    );
    // SAFETY: nodes were allocated in this test and remain valid.
    unsafe { assert_eq!(hew_node_stop(node_a.as_ptr()), 0) };
    crate::registry::hew_registry_clear();
}

/// No false positive: two connected, both-alive nodes run the driven SWIM
/// detector for many simulated protocol periods and neither is wrongly
/// declared DEAD.
///
/// This proves the detector does not kill a slow-but-reachable peer: as
/// long as the mesh connection stays up (refreshing last-seen via incoming
/// SWIM frames) the tick never escalates either node.
///
/// Runs under simulated time.  The test explicitly advances `SIMTIME_MS`
/// by one protocol period at a time, observing fresh peer timestamps
/// between advances so the loopback TCP ping-ack round-trip completes and
/// the connection-reader thread can update `last_seen_ms = hew_now_ms()`.
/// This is load-immune: the SWIM thresholds are in sim time, so high CPU
/// overhead (e.g. from `TSan` or coverage instrumentation) never causes a
/// false-DEAD verdict.
#[cfg(feature = "quic")]
#[test]
fn alive_node_is_not_falsely_killed_by_driven_swim() {
    const NODE_A: u16 = 342;
    const NODE_B: u16 = 343;
    // Number of simulated protocol periods to observe.  3 periods span
    // suspect_timeout (120 ms sim) so this exercises the "don't kill a live
    // peer" invariant across the full timeout window.
    const OBSERVATION_PERIODS: u64 = 5;

    let _guard = crate::runtime_test_guard();
    // Enable simtime BEFORE any node starts so the SWIM drivers pick up
    // the sim clock at thread spawn time.
    let _swim_env = SwimTimingEnv::fast();
    crate::registry::hew_registry_clear();

    // Cross-bound SPKI→NodeId credentials → Strict authorized connection.
    // Driven SWIM requires an authenticated peer (D9 gates the handler).
    let (node_a, _node_a_port, node_b, node_b_port) =
        start_authorized_quic_mesh_pair(NODE_A, NODE_B);

    let connect_addr = CString::new(format!("127.0.0.1:{node_b_port}")).unwrap();
    connect_started_nodes(&node_a, &node_b, &connect_addr);

    // SAFETY: both nodes keep their clusters live through the observation.
    let (a, b) = unsafe { (&*(*node_a.as_ptr()).cluster, &*(*node_b.as_ptr()).cluster) };
    for _ in 0..OBSERVATION_PERIODS {
        let now = crate::deterministic::hew_simtime_advance_ms(SWIM_TEST_PERIOD_MS.cast_signed())
            .cast_unsigned();
        // Time stays frozen until both readers record contact in this period.
        // An ALIVE state alone could still describe a previous round-trip.
        wait_for("both peers to refresh this period's PING-ACK", || {
            a.member_state(NODE_B) == crate::cluster::MEMBER_ALIVE
                && b.member_state(NODE_A) == crate::cluster::MEMBER_ALIVE
                && a.member_last_seen_ms(NODE_B) == Some(now)
                && b.member_last_seen_ms(NODE_A) == Some(now)
        });
    }

    // SAFETY: nodes were allocated in this test and remain valid.
    unsafe {
        assert_eq!(hew_node_stop(node_a.as_ptr()), 0);
        assert_eq!(hew_node_stop(node_b.as_ptr()), 0);
    }
    crate::registry::hew_registry_clear();
}

/// The SWIM driver thread applies a node's membership effects in the runtime
/// that started the node. A published peer buried by the detector is
/// quarantined there, and a disconnected buried peer retired after its window
/// takes its quarantine entry with it. Counterfactual: the ticker thread
/// resolves the process default runtime, so the insert lands in another
/// runtime's set and the retired peer's entry stays blocking its slot.
#[test]
fn swim_driver_quarantines_and_retires_in_its_nodes_runtime() {
    const NODE: u16 = 360;
    const BURIED: u16 = 361;
    const RETIRED: u16 = 362;
    let _guard = crate::runtime_test_guard();
    let _swim_env = SwimTimingEnv::fast();
    let runtime = Box::new(crate::runtime::RuntimeInner::new(
        crate::scheduler::worker_less_scheduler(),
    ));
    // SAFETY: `runtime` outlives the entered scope, which ends after the node
    // and its driver are stopped and freed.
    let entered = unsafe { crate::runtime::enter(&runtime) };
    // The driver runs on its normal cadence while membership reads the frozen
    // test clock. A late-starting driver still processes the advanced time.
    crate::deterministic::hew_simtime_disable();
    let bind = CString::new("127.0.0.1:0").expect("bind address");
    // SAFETY: the test owns this freshly allocated node.
    let node = unsafe { hew_node_new(NODE, bind.as_ptr()) };
    // SAFETY: install the test identity before starting the node.
    unsafe {
        install_test_auth(node, NODE);
        assert_eq!(hew_node_start(node), 0);
    }
    crate::deterministic::hew_simtime_enable(0);
    // SAFETY: the running node owns its cluster.
    let cluster = unsafe { &*(*node).cluster };

    // A published peer the detector will bury.
    assert!(cluster.admit_authenticated_session(BURIED, 4));
    let sync = Arc::new(Mutex::new(()));
    let removed = Arc::new(AtomicBool::new(false));
    // SAFETY: the live cluster and publication guards outlive the call.
    let published = unsafe {
        crate::cluster::hew_cluster_notify_connection_established_for_token_if_not_removed(
            (*node).cluster,
            BURIED,
            4,
            77,
            &sync,
            &removed,
        )
    };
    assert_eq!(published, 1);
    cluster.seed_member_for_test(BURIED, crate::cluster::MEMBER_SUSPECT, 1);

    // A disconnected peer already buried and quarantined here.
    cluster.apply_swim_gossip(&[(RETIRED, 2, crate::cluster::MEMBER_DEAD, 3)]);
    quarantine_insert(RETIRED, Some(2), 3);

    // Start the disconnected member's retention window at the known clock
    // value. Only the node's driver may apply its retirement in this runtime.
    assert!(cluster.retire_buried(0).is_empty());
    crate::deterministic::hew_simtime_advance_ms((1_000 * SWIM_TEST_PERIOD_MS).cast_signed());
    wait_for(
        "the node's runtime to quarantine the published peer",
        || quarantine_is_blocked(BURIED, Some(4), 1),
    );
    assert_eq!(
        cluster.member_state(BURIED),
        crate::cluster::MEMBER_DEAD,
        "a buried peer whose connection is published is retained"
    );
    wait_for(
        "the driver to retire both membership and quarantine",
        || cluster.member_state(RETIRED) == -1 && !quarantine_is_blocked(RETIRED, Some(2), 1),
    );

    // SAFETY: the node was started above and is freed exactly once.
    unsafe {
        assert_eq!(hew_node_stop(node), 0);
        hew_node_free(node);
    }
    drop(entered);
}

/// After both nodes retire each other's burial, a reconnect worker for the
/// buried peer is admitted as a fresh member through the full authenticated
/// admission. Counterfactual: the retired claim leaves the retry no
/// predecessor to match, so it is refused for good.
#[test]
fn reconnect_after_retirement_is_admitted_end_to_end() {
    const NODE_A: u16 = 370;
    const NODE_B: u16 = 371;
    let _guard = crate::runtime_test_guard();
    let _swim_env = SwimTimingEnv::fast();
    crate::registry::hew_registry_clear();
    // A real ticker processes the two explicit membership deadlines even
    // if its first scheduling turn follows the simulated clock advance.
    crate::deterministic::hew_simtime_disable();
    let (node_a, _, node_b, port_b) = start_authorized_tcp_pair(NODE_A, NODE_B);
    crate::deterministic::hew_simtime_enable(0);
    let addr_b = format!("127.0.0.1:{port_b}");
    let connect_addr = CString::new(addr_b.as_str()).unwrap();
    connect_started_nodes(&node_a, &node_b, &connect_addr);
    // SAFETY: the running nodes own their managers and clusters.
    let (mgr_a, cluster_a, cluster_b) = unsafe {
        (
            (*node_a.as_ptr()).conn_mgr,
            &*(*node_a.as_ptr()).cluster,
            &*(*node_b.as_ptr()).cluster,
        )
    };
    // SAFETY: node A is live.
    let identity_b = unsafe { identity_for_route_slot(&*node_a.as_ptr(), NODE_B) }.expect("B");
    let owner = || {
        // SAFETY: A's manager is live.
        unsafe { &*mgr_a }
            .claims
            .0
            .lock_or_recover()
            .get(&identity_b)
            .map(|claim| {
                (
                    claim.state,
                    claim.session_incarnation,
                    claim.publication_token,
                )
            })
    };
    let (_, session, token) = owner().expect("B's claim");

    // Drop the connection, then bury B at its session.
    // SAFETY: A's manager is live.
    let conn = unsafe { connection::first_active_connection_for_test(mgr_a, NODE_B) };
    // SAFETY: A owns this connection.
    assert_eq!(unsafe { connection::hew_connmgr_remove(mgr_a, conn) }, 0);
    wait_for("A to retire B's claim", || {
        owner().is_some_and(|(state, ..)| state == crate::peer_binding::ClaimState::Retired)
    });
    let incarnation = cluster_a.member_incarnation(NODE_B).expect("B");
    cluster_a.apply_swim_gossip(&[(
        NODE_B,
        session,
        crate::cluster::MEMBER_DEAD,
        incarnation + 1,
    )]);
    assert_eq!(cluster_a.member_state(NODE_B), crate::cluster::MEMBER_DEAD);

    wait_for("B to suspect A after disconnect", || {
        cluster_b.member_state(NODE_A) == crate::cluster::MEMBER_SUSPECT
    });
    let after_timeout = crate::deterministic::hew_simtime_advance_ms(
        (SWIM_TEST_SUSPECT_TIMEOUT_MS + SWIM_TEST_PERIOD_MS).cast_signed(),
    );
    wait_for("B's detector to bury A", || {
        cluster_b.member_state(NODE_A) == crate::cluster::MEMBER_DEAD
    });
    // The first sweep timestamps a burial. Establish both timestamps before
    // advancing the clock through the retention window.
    for cluster in [cluster_a, cluster_b] {
        assert!(cluster
            .retire_buried(after_timeout.cast_unsigned())
            .is_empty());
    }
    crate::deterministic::hew_simtime_advance_ms(
        (1_000 * SWIM_TEST_PERIOD_MS).cast_signed() - after_timeout,
    );
    wait_for(
        "both drivers to retire the memberships and A's claim",
        || {
            owner().is_none()
                && cluster_a.member_state(NODE_B) == -1
                && cluster_b.member_state(NODE_A) == -1
        },
    );
    assert!(connection::reconnect_successor_for_test(
        mgr_a, identity_b, session, token, &addr_b
    ));
    assert!(owner().is_some_and(|(state, current, _)| {
        state == crate::peer_binding::ClaimState::Published && current == session
    }));
    assert_eq!(cluster_a.member_state(NODE_B), crate::cluster::MEMBER_ALIVE);

    // SAFETY: both nodes were started by the pair helper.
    unsafe {
        assert_eq!(hew_node_stop(node_a.as_ptr()), 0);
        assert_eq!(hew_node_stop(node_b.as_ptr()), 0);
    }
    crate::registry::hew_registry_clear();
}

/// Freeing a runtime joins the SWIM ticker of a node it started, even when the
/// program never stopped the node, as `hew_runtime_cleanup` does. The ticker
/// runs with that runtime entered, so it must not outlive it. Counterfactual:
/// the ticker keeps running and its next retirement reads the freed runtime
/// (an invalid read under valgrind in `retire_member_quarantine`).
#[test]
fn freeing_a_runtime_joins_its_running_nodes_ticker() {
    const CHILD: &str = "HEW_SWIM_RUNTIME_FREED_CHILD";
    const NODE: u16 = 380;
    const RETIRED: u16 = 381;
    if std::env::var_os(CHILD).is_none() {
        // The node is leaked running, so isolate it from other cases.
        let output = std::process::Command::new(std::env::current_exe().expect("test binary"))
            .args([
                "hew_node::tests::swim::freeing_a_runtime_joins_its_running_nodes_ticker",
                "--exact",
                "--nocapture",
                "--test-threads=1",
            ])
            .env(CHILD, "1")
            .output()
            .expect("isolated runtime-free case");
        assert!(
            output.status.success(),
            "runtime-free case failed:\n{}\n{}",
            String::from_utf8_lossy(&output.stdout),
            String::from_utf8_lossy(&output.stderr)
        );
        return;
    }

    let _guard = crate::runtime_test_guard();
    let _swim_env = SwimTimingEnv::fast();
    let runtime = Box::new(crate::runtime::RuntimeInner::new(
        crate::scheduler::worker_less_scheduler(),
    ));
    // SAFETY: the entered scope ends before the runtime is dropped.
    let entered = unsafe { crate::runtime::enter(&runtime) };
    let bind = CString::new("127.0.0.1:0").expect("bind address");
    // SAFETY: the test owns this freshly allocated node.
    let node = unsafe { hew_node_new(NODE, bind.as_ptr()) };
    // SAFETY: install the test identity before starting the node.
    unsafe {
        install_test_auth(node, NODE);
        assert_eq!(hew_node_start(node), 0);
    }
    // SAFETY: the running node owns its cluster.
    let cluster = unsafe { &*(*node).cluster };
    cluster.apply_swim_gossip(&[(RETIRED, 2, crate::cluster::MEMBER_DEAD, 3)]);
    drop(entered);
    assert!(crate::swim_driver::driver_running_for_test(node));

    drop(runtime);
    assert!(!crate::swim_driver::driver_running_for_test(node));
    for _ in 0..100 {
        crate::deterministic::hew_simtime_advance_ms(SWIM_TEST_PERIOD_MS.cast_signed());
    }
    // Runtime drop joins the driver before it returns.
    assert_eq!(
        cluster.member_state(RETIRED),
        crate::cluster::MEMBER_DEAD,
        "no ticker runs against the freed runtime"
    );
    // Stopping the node would consult a runtime's node slot; it is leaked.
    std::process::exit(0);
}

/// A peer this node buried while it was still alive reconnects at the same
/// session. It is admitted to refute over SWIM alone, learns of its burial
/// from the obituary, refutes, and is readmitted with its connection
/// published and its names restored. Counterfactual: the same-session
/// reconnect is refused at reservation for good and the peer stays DEAD.
#[test]
fn buried_peer_reconnecting_at_same_session_is_readmitted() {
    reconnect_buried_peer(380, 381, false);
}

/// Two nodes that buried each other never probe each other, so the node
/// admitting the refuting connection opens it with a PING that carries the
/// obituary: each learns of its burial, refutes, and readmits the other.
#[test]
fn mutually_buried_peers_reconnecting_at_same_session_are_readmitted() {
    reconnect_buried_peer(382, 383, true);
}

fn reconnect_buried_peer(id_a: u16, id_b: u16, mutual: bool) {
    use crate::peer_binding::ClaimState;
    let _guard = crate::runtime_test_guard();
    let _swim_env = SwimTimingEnv::fast();
    crate::registry::hew_registry_clear();
    let (node_a, port_a, node_b, port_b) = start_authorized_tcp_pair(id_a, id_b);
    let (a, b) = (node_a.as_ptr(), node_b.as_ptr());

    // B registers a name that A learns over the connection.
    crate::pid::hew_pid_set_local_node(id_b);
    let actor = spawn_remote_test_actor(noop_dispatch);
    crate::pid::hew_pid_set_local_node(id_a);
    // SAFETY: the actor was just spawned.
    let actor_id = unsafe { (*actor).id };
    let name = CString::new("buried-peer").expect("name");
    let addr_b = CString::new(format!("127.0.0.1:{port_b}")).expect("address");
    // SAFETY: both nodes run until the stops below.
    unsafe {
        assert_eq!(hew_node_register(b, name.as_ptr(), actor_id), 0);
    }
    connect_started_nodes(&node_a, &node_b, &addr_b);
    let named_at_a = || {
        // SAFETY: node A and the name are live.
        unsafe { lookup_exact(a, name.as_ptr()) }.is_some()
    };
    wait_for("A to learn B's registered name", named_at_a);

    // SAFETY: the running nodes own their managers and clusters.
    let (mgr_a, cluster_a, cluster_b) = unsafe { ((*a).conn_mgr, &*(*a).cluster, &*(*b).cluster) };
    let claim = |node: *mut HewNode, peer: *mut HewNode| {
        // SAFETY: both nodes are live.
        let (manager, identity) = unsafe { (&*(*node).conn_mgr, (*peer).auth.node_identity()) };
        identity.and_then(|identity| {
            manager
                .claims
                .0
                .lock_or_recover()
                .get(&identity)
                .map(|claim| claim.state)
        })
    };
    let bury = |cluster: &crate::cluster::HewCluster, peer: *mut HewNode, slot: u16| {
        // SAFETY: the peer node is live.
        let session = unsafe { (*peer).auth.session_incarnation() }.expect("session");
        let incarnation = cluster.member_incarnation(slot).expect("member") + 1;
        cluster.apply_swim_gossip(&[(slot, session, crate::cluster::MEMBER_DEAD, incarnation)]);
        assert_eq!(cluster.member_state(slot), crate::cluster::MEMBER_DEAD);
        incarnation
    };

    // A drops the connection and buries B, which is still running.
    // SAFETY: A owns this connection.
    unsafe {
        let conn = connection::first_active_connection_for_test(mgr_a, id_b);
        assert_eq!(connection::hew_connmgr_remove(mgr_a, conn), 0);
    }
    wait_for("both claims to retire", || {
        claim(a, b) == Some(ClaimState::Retired) && claim(b, a) == Some(ClaimState::Retired)
    });
    let buried_at = bury(cluster_a, b, id_b);
    if mutual {
        bury(cluster_b, a, id_a);
    }

    // B reconnects at the same session.
    let addr_a = CString::new(format!("127.0.0.1:{port_a}")).expect("address");
    // This dial may return while both claims are still refuting their burials.
    // SAFETY: node B and A's bound address are live.
    unsafe { assert_eq!(hew_node_connect(b, addr_a.as_ptr()), 0) };
    wait_for("both peers to refute and republish", || {
        claim(a, b) == Some(ClaimState::Published)
            && claim(b, a) == Some(ClaimState::Published)
            && cluster_a.member_state(id_b) == crate::cluster::MEMBER_ALIVE
            && cluster_b.member_state(id_a) == crate::cluster::MEMBER_ALIVE
    });
    assert!(
        cluster_a.member_incarnation(id_b).expect("member") > buried_at,
        "B returned by refuting its burial"
    );
    // Both republished claims must also have a Strict active carrier.
    for (node, peer) in [(a, id_b), (b, id_a)] {
        // SAFETY: both nodes and their managers are live.
        unsafe {
            let manager = (*node).conn_mgr;
            let conn = connection::first_active_connection_for_test(manager, peer);
            assert!(conn >= 0);
            assert_eq!(
                connection::authenticated_peer_node_id_for_conn(&*manager, conn),
                peer
            );
        }
    }
    wait_for("A to learn B's registered name", named_at_a);

    // SAFETY: the actor and nodes were created in this test.
    unsafe {
        let _ = crate::actor::hew_actor_free(actor);
        assert_eq!(hew_node_stop(a), 0);
        assert_eq!(hew_node_stop(b), 0);
    }
    crate::registry::hew_registry_clear();
}
