//! Node lifecycle, quarantine and name-registry tests.

use super::*;

fn seed_authenticated_dead_peer(
    cluster: &crate::cluster::HewCluster,
    peer: u16,
    session: u32,
    publication: u64,
    incarnation: u64,
) {
    assert!(cluster.admit_authenticated_session(peer, session));
    let publication_sync = Arc::new(Mutex::new(()));
    let publication_removed = Arc::new(AtomicBool::new(false));
    // SAFETY: the test owns this live cluster and retains the publication
    // synchronization values for the duration of the call.
    let published = unsafe {
        crate::cluster::hew_cluster_notify_connection_established_for_token_if_not_removed(
            std::ptr::from_ref(cluster).cast_mut(),
            peer,
            session,
            publication,
            &publication_sync,
            &publication_removed,
        )
    };
    assert_eq!(published, 1, "the authenticated publication should succeed");
    cluster.seed_member_for_test(peer, crate::cluster::MEMBER_DEAD, incarnation);
}

#[test]
fn accept_thread_stop_reports_panic_and_consumes_handle() {
    let _runtime_guard = crate::runtime_test_guard();
    crate::hew_clear_error();
    let bind = CString::new("127.0.0.1:0").expect("valid bind address");
    // SAFETY: bind is a valid C string for the duration of the call.
    let node_ptr = unsafe { hew_node_new(991, bind.as_ptr()) };
    assert!(!node_ptr.is_null());
    // SAFETY: this test exclusively owns the live node allocation.
    let node = unsafe { &mut *node_ptr };
    *node.accept_thread.lock_or_recover() =
        Some(std::thread::spawn(|| panic!("accept intentional panic")));

    stop_node_accept_thread(node);

    let error_ptr = crate::hew_last_error();
    assert!(
        !error_ptr.is_null(),
        "joining a panicked accept thread must record a diagnostic"
    );
    // SAFETY: stop_node_accept_thread populated this thread's last-error slot.
    let error = unsafe {
        CStr::from_ptr(error_ptr)
            .to_str()
            .expect("last error should be utf-8")
    };
    assert!(
        error.contains("hew node accept thread panicked during teardown"),
        "unexpected last error: {error}"
    );
    assert!(
        error.contains("accept intentional panic"),
        "panic payload must be included in the diagnostic: {error}"
    );
    assert!(node.accept_stop.load(Ordering::Acquire));
    assert!(node.accept_thread.lock_or_recover().is_none());

    // SAFETY: the test owns node_ptr and its accept thread has been joined.
    unsafe { hew_node_free(node_ptr) };
}

#[test]
fn quarantine_insert_blocks_then_evict_clears() {
    let _guard = crate::runtime_test_guard();
    // Insert quarantines the peer at the dead incarnation; a same-or-lower
    // live incarnation is blocked, a higher live incarnation is not.
    quarantine_insert(7, Some(1), 5);
    assert!(
        quarantine_is_blocked(7, Some(1), 5),
        "equal live incarnation is blocked"
    );
    assert!(
        quarantine_is_blocked(7, Some(1), 4),
        "lower live incarnation is blocked"
    );
    assert!(
        !quarantine_is_blocked(7, Some(1), 6),
        "a live incarnation past the quarantined one is not blocked"
    );
    assert!(
        !quarantine_is_blocked(8, Some(1), 5),
        "an unrelated node is not blocked"
    );
    // Eviction clears the entry.
    quarantine_evict(7, Some(1), 6);
    assert!(
        !quarantine_is_blocked(7, Some(1), 5),
        "evicted node is sendable again"
    );
}

/// A member retired after its burial takes its quarantine entry with it, so
/// a rejoin admitted as a new member at incarnation 1 in the same session is
/// sendable. Counterfactual: the entry at the buried incarnation blocks it.
#[test]
fn retired_member_leaves_no_quarantine_behind() {
    let _guard = crate::runtime_test_guard();
    let config = crate::cluster::ClusterConfig {
        local_node_id: 1,
        ..crate::cluster::ClusterConfig::default()
    };
    // SAFETY: the test owns the cluster until the matching free.
    let cluster = unsafe { crate::cluster::hew_cluster_new(&raw const config) };
    // SAFETY: allocated above and live until the free below.
    let members = unsafe { &*cluster };
    members.apply_swim_gossip(&[(7, 1, crate::cluster::MEMBER_DEAD, 5)]);
    quarantine_insert(7, Some(1), 5);
    members.retire_buried(0);
    assert!(quarantine_is_blocked(7, Some(1), 1));
    assert_eq!(members.retire_buried(1_000_000).len(), 1);
    assert!(!quarantine_is_blocked(7, Some(1), 1));
    // SAFETY: allocated above; nothing borrows it any more.
    unsafe { crate::cluster::hew_cluster_free(cluster) };
}

#[test]
fn registry_repoint_changes_future_lookup_without_rewriting_old_location() {
    let registry = HewRegistry::default();
    let old = Location::direct(crate::node_identity::NodeId::from_bytes([1; 16]), 100, 3).unwrap();
    let new = Location::direct(crate::node_identity::NodeId::from_bytes([1; 16]), 200, 3).unwrap();
    registry
        .remote_names
        .lock_or_recover()
        .insert("kv".to_owned(), old);
    let captured = registry
        .remote_names
        .lock_or_recover()
        .get("kv")
        .copied()
        .unwrap();
    registry
        .remote_names
        .lock_or_recover()
        .insert("kv".to_owned(), new);
    assert_eq!(captured, old);
    assert_eq!(
        registry.remote_names.lock_or_recover().get("kv").copied(),
        Some(new)
    );
}

#[test]
fn quarantine_insert_is_monotonic() {
    let _guard = crate::runtime_test_guard();
    quarantine_insert(9, Some(1), 3);
    // A higher-incarnation death overwrites.
    quarantine_insert(9, Some(1), 7);
    assert!(
        quarantine_is_blocked(9, Some(1), 7),
        "blocked at the higher incarnation"
    );
    assert!(
        quarantine_is_blocked(9, Some(1), 6),
        "blocked below the higher incarnation"
    );
    // A lower-incarnation death never regresses the recorded incarnation.
    quarantine_insert(9, Some(1), 2);
    assert!(
        quarantine_is_blocked(9, Some(1), 7),
        "a lower re-insert must not regress the quarantined incarnation"
    );
}

#[test]
fn delayed_quarantine_from_old_owner_cannot_replace_successor() {
    let _guard = crate::runtime_test_guard();
    quarantine_insert(10, Some(2), 3);
    quarantine_insert(10, Some(1), 99);
    assert!(quarantine_is_blocked(10, Some(2), 3));
    assert!(
        !quarantine_is_blocked(10, Some(1), 99),
        "a delayed old-session verdict cannot become the current quarantine owner"
    );

    quarantine_insert(10, Some(2), 5);
    assert!(quarantine_is_blocked(10, Some(2), 5));
}

#[test]
fn quarantine_evict_absent_node_is_noop() {
    let _guard = crate::runtime_test_guard();
    // No panic, no effect.
    quarantine_evict(123, Some(1), 1);
    assert!(!quarantine_is_blocked(123, Some(1), 1));
}

/// Proving gate B: a send to a buried peer fails closed at the consult, then
/// resolves normally once the quarantine entry is evicted. The consult is
/// exercised through `quarantine_blocks_send` (the exact code the send/ask
/// paths call) with a real node + cluster so the live-incarnation lookup is
/// genuine.
#[test]
fn quarantine_blocks_send_then_clears_on_evict() {
    const PEER: u16 = 602;
    let _guard = crate::runtime_test_guard();
    let bind_addr = CString::new("127.0.0.1:0").expect("valid bind addr");
    // SAFETY: bind_addr is a valid C string for the duration of this test.
    let node_handle = unsafe { TestNode::new(601, &bind_addr) };
    assert!(!node_handle.as_ptr().is_null());
    // SAFETY: pointer came from TestNode::new and is valid until drop.
    unsafe { assert_eq!(hew_node_start(node_handle.as_ptr()), 0) };
    // SAFETY: started node has a non-null cluster.
    let node = unsafe { &*node_handle.as_ptr() };
    assert!(!node.cluster.is_null());
    // SAFETY: cluster is valid while the node is running.
    let cluster = unsafe { &*node.cluster };

    // The peer is known to the cluster, buried (DEAD) at incarnation 5. Seed
    // the membership table so the live-incarnation lookup resolves, and record
    // the quarantine at the incarnation it died at.
    seed_authenticated_dead_peer(cluster, PEER, 1, 10, 5);
    quarantine_insert(PEER, Some(1), 5);
    assert!(
        quarantine_blocks_send(node, PEER),
        "a send to a buried peer must fail closed"
    );

    // Evict (the readmission edge) clears the block.
    quarantine_evict(PEER, Some(1), 6);
    assert!(
        !quarantine_blocks_send(node, PEER),
        "after eviction the peer is sendable again"
    );

    // SAFETY: stop the node before drop.
    unsafe { assert_eq!(hew_node_stop(node_handle.as_ptr()), 0) };
}

/// A peer the failure detector buried stays unsendable on a connection that is
/// still open: a new request would otherwise wait for a reply from a peer that
/// has stopped answering.
#[test]
fn buried_peer_refuses_new_requests() {
    const PEER: u16 = 612;
    let _guard = crate::runtime_test_guard();
    let bind_addr = CString::new("127.0.0.1:0").expect("valid bind addr");
    // SAFETY: bind_addr is a valid C string for the duration of this test.
    let node_handle = unsafe { TestNode::new(611, &bind_addr) };
    assert!(!node_handle.as_ptr().is_null());
    // SAFETY: pointer came from TestNode::new and is valid until drop.
    unsafe { assert_eq!(hew_node_start(node_handle.as_ptr()), 0) };
    // SAFETY: started node has a non-null cluster.
    let node = unsafe { &*node_handle.as_ptr() };
    // SAFETY: cluster is valid while the node is running.
    let cluster = unsafe { &*node.cluster };

    for (state, buried) in [
        (crate::cluster::MEMBER_ALIVE, false),
        (crate::cluster::MEMBER_SUSPECT, false),
        (crate::cluster::MEMBER_DEAD, true),
        (crate::cluster::MEMBER_LEFT, true),
    ] {
        cluster.seed_member_for_test(PEER, state, 3);
        assert_eq!(peer_buried(node, PEER), buried, "member state {state}");
    }
    assert!(!peer_buried(node, 4_000), "an unknown member is not buried");

    // SAFETY: stop the node before drop.
    unsafe { assert_eq!(hew_node_stop(node_handle.as_ptr()), 0) };
}

#[test]
fn node_read_and_sweep_paths_treat_missing_runtime_as_empty_state() {
    let _lock = crate::scheduler::SchedTestLock::acquire();
    assert!(
        crate::runtime::rt_default().is_none(),
        "test requires the runtime slot to be empty"
    );

    with_current_node_read(|current| assert_eq!(*current, 0));
    assert!(!complete_remote_reply(
        std::ptr::null(),
        0,
        0,
        1,
        &[1, 2, 3]
    ));
    assert!(!fail_remote_reply(std::ptr::null(), 0, 0, 1, &[]));
    fail_remote_replies_for_connection(std::ptr::null(), 0);
    // SAFETY: with no runtime there are no known-node registries to sweep.
    unsafe { unregister_actor_names(crate::pid::hew_pid_make(1, 1)) };
}

#[test]
fn real_scheduler_guard_drop_restores_empty_runtime_slot() {
    let _lock = crate::scheduler::SchedTestLock::acquire();
    assert!(
        crate::runtime::rt_default().is_none(),
        "test requires the runtime slot to start empty"
    );

    {
        let _real_sched = init_real_scheduler();
        assert!(
            crate::runtime::rt_default().is_some(),
            "real scheduler init must install a runtime"
        );
    }

    assert!(
        crate::runtime::rt_default().is_none(),
        "dropping the real scheduler guard must restore the empty runtime slot"
    );
}

/// A low-level node whose explicit route slot contradicts its installed
/// snapshot route slot is rejected before the listener binds.
#[test]
fn node_start_rejects_conflicting_snapshot_route_slot_before_listen() {
    use crate::peer_binding::{PeerAuthConfig, PeerCredential};
    let _guard = crate::runtime_test_guard();
    let bind_addr = CString::new("127.0.0.1:0").expect("valid bind addr");
    // Explicit low-level route slot 100 conflicts with snapshot route slot 42.
    // SAFETY: bind_addr is valid for the duration of this test.
    let node = unsafe { TestNode::new(100, &bind_addr) };
    assert!(!node.as_ptr().is_null());
    let mut config = PeerAuthConfig::default();
    config.local_route_slot = std::num::NonZeroU16::new(42);
    config
        .pin_peer(43, PeerCredential::Signer([0xAB; 32]))
        .expect("distinct peer pin");
    let snapshot = config.snapshot();
    // SAFETY: node is STOPPED; installing a snapshot is valid.
    let set_rc = unsafe { hew_node_set_auth_snapshot(node.as_ptr(), snapshot) };
    assert_eq!(set_rc, 0);
    // SAFETY: node is valid; start must reject the conflicting route slot.
    let rc = unsafe { hew_node_start(node.as_ptr()) };
    assert_eq!(rc, -1, "conflicting snapshot route slot must be rejected");
    // SAFETY: node valid; assert fail-closed: STOPPED, no manager, no transport.
    unsafe {
        let n = &*node.as_ptr();
        assert_eq!(n.state.load(Ordering::Acquire), NODE_STATE_STOPPED);
        assert!(n.conn_mgr.is_null(), "no manager on rejected start");
        assert!(n.transport.is_null(), "no listener bound on rejected start");
    }
    // SAFETY: reads the thread-local last-error C string set by the start
    // path; the pointer is valid until the next error is set on this thread.
    let err = unsafe {
        let p = crate::hew_last_error();
        if p.is_null() {
            String::new()
        } else {
            std::ffi::CStr::from_ptr(p).to_string_lossy().into_owned()
        }
    };
    assert!(
        err.contains("conflicts with the frozen local route slot"),
        "diagnostic should name the conflict; got: {err}"
    );
}

/// A low-level node created with route slot zero adopts the frozen snapshot
/// route slot at start.
#[test]
fn node_start_adopts_snapshot_route_slot_when_created_with_zero() {
    use crate::peer_binding::{PeerAuthConfig, PeerCredential};
    let _guard = crate::runtime_test_guard();
    let bind_addr = CString::new("127.0.0.1:0").expect("valid bind addr");
    // SAFETY: bind_addr valid for the test.
    let node = unsafe { TestNode::new(0, &bind_addr) };
    assert!(!node.as_ptr().is_null());
    let mut config = PeerAuthConfig::default();
    config.local_route_slot = std::num::NonZeroU16::new(4242);
    config
        .pin_peer(4243, PeerCredential::Signer([0xCD; 32]))
        .expect("distinct peer pin");
    let snapshot = config.snapshot();
    // SAFETY: node STOPPED.
    let set_rc = unsafe { hew_node_set_auth_snapshot(node.as_ptr(), snapshot) };
    assert_eq!(set_rc, 0);
    // SAFETY: node valid; start should adopt 4242 and succeed.
    let rc = unsafe { hew_node_start(node.as_ptr()) };
    assert_eq!(
        rc,
        0,
        "start should adopt snapshot route slot: {:?}",
        crate::stream_error::take_last_error()
    );
    // SAFETY: node valid & running.
    unsafe {
        assert_eq!((*node.as_ptr()).route_slot, 4242);
        assert_eq!(hew_node_stop(node.as_ptr()), 0);
    }
}

/// Defence-in-depth: a self-inconsistent snapshot (a peer bound to the local
/// route slot) fails the node's own start before listen.
#[test]
fn node_start_rejects_malformed_snapshot() {
    use crate::peer_binding::{PeerAuthConfig, PeerCredential};
    let _guard = crate::runtime_test_guard();
    let bind_addr = CString::new("127.0.0.1:0").expect("valid bind addr");
    // SAFETY: bind_addr valid.
    let node = unsafe { TestNode::new(7, &bind_addr) };
    assert!(!node.as_ptr().is_null());
    let mut config = PeerAuthConfig::default();
    config.local_route_slot = std::num::NonZeroU16::new(7);
    config
        .pin_peer(7, PeerCredential::Signer([0x11; 32]))
        .expect("distinct peer pin");
    let snapshot = config.snapshot();
    // SAFETY: node STOPPED.
    let set_rc = unsafe { hew_node_set_auth_snapshot(node.as_ptr(), snapshot) };
    assert_eq!(set_rc, 0);
    // SAFETY: node valid; start must reject the malformed snapshot.
    assert_eq!(unsafe { hew_node_start(node.as_ptr()) }, -1);
    // SAFETY: node valid.
    unsafe {
        assert!((*node.as_ptr()).transport.is_null());
    }
}

/// `hew_node_set_auth_snapshot` is rejected once the node is not STOPPED.
#[test]
fn set_auth_snapshot_rejected_when_running() {
    let _guard = crate::runtime_test_guard();
    let (node, _port) = start_tcp_test_listener_node(55);
    // SAFETY: node is RUNNING; the setter must refuse.
    let rc = unsafe { hew_node_set_auth_snapshot(node.as_ptr(), PeerAuthSnapshot::unconfigured()) };
    assert_eq!(rc, -1, "installing a snapshot on a running node must fail");
    // SAFETY: node valid.
    unsafe {
        assert_eq!(hew_node_stop(node.as_ptr()), 0);
    }
}

#[test]
fn node_lifecycle_start_stop() {
    let _guard = crate::runtime_test_guard();

    let bind_addr = CString::new("127.0.0.1:0").expect("valid bind addr");
    // SAFETY: bind_addr is a valid C string for the duration of this test.
    let node = unsafe { TestNode::new(101, &bind_addr) };
    assert!(!node.as_ptr().is_null());

    // SAFETY: node pointer is created in this test and valid until drop.
    unsafe {
        assert_eq!(hew_node_start(node.as_ptr()), 0);
        assert_eq!(
            (&*node.as_ptr()).state.load(Ordering::Acquire),
            NODE_STATE_RUNNING
        );
        assert_eq!(hew_node_stop(node.as_ptr()), 0);
        assert_eq!(
            (&*node.as_ptr()).state.load(Ordering::Acquire),
            NODE_STATE_STOPPED
        );
    }
}

#[test]
fn local_registry_publish_and_lookup() {
    let _guard = crate::runtime_test_guard();

    crate::registry::hew_registry_clear();

    let bind_addr = CString::new("127.0.0.1:0").expect("valid bind addr");
    // SAFETY: bind_addr is a valid C string for the duration of this test.
    let node = unsafe { TestNode::new(102, &bind_addr) };
    assert!(!node.as_ptr().is_null());

    let actor_name = CString::new("hew-node-local-registry").expect("valid actor name");
    let missing_name = CString::new("hew-node-missing-registry").expect("valid actor name");

    // SAFETY: node and C string pointers are valid for each call.
    unsafe {
        assert_eq!(hew_node_start(node.as_ptr()), 0);
        let actor = spawn_remote_test_actor(noop_dispatch);
        let actor_id = (*actor).id;
        let publication = publish_actor(&actor_name, actor);
        assert_eq!(
            lookup_exact(node.as_ptr(), actor_name.as_ptr()),
            local_actor_location(&*node.as_ptr(), actor_id)
        );
        assert_eq!(lookup_exact(node.as_ptr(), missing_name.as_ptr()), None);
        drop(publication);
        assert_eq!(crate::actor::hew_actor_free(actor), 0);
        assert_eq!(hew_node_stop(node.as_ptr()), 0);
    }

    crate::registry::hew_registry_clear();
}

#[test]
fn actor_free_unregisters_named_actor_and_emits_gossip_remove() {
    let _guard = crate::runtime_test_guard();

    crate::registry::hew_registry_clear();

    let bind_addr = CString::new("127.0.0.1:0").expect("valid bind addr");
    // SAFETY: bind_addr is a valid C string for the duration of this test.
    let node = unsafe { TestNode::new(103, &bind_addr) };
    assert!(!node.as_ptr().is_null());

    let actor_name = CString::new("hew-node-actor-free-cleanup").expect("valid actor name");

    // SAFETY: pointers are valid for this scope.
    unsafe {
        assert_eq!(hew_node_start(node.as_ptr()), 0);

        let actor = spawn_remote_test_actor(noop_dispatch);
        assert!(!actor.is_null());
        let actor_id = (*actor).id;
        assert_eq!(crate::pid::hew_pid_node(actor_id), 103);

        let _publication = publish_actor(&actor_name, actor);
        assert_eq!(
            lookup_exact(node.as_ptr(), actor_name.as_ptr()),
            local_actor_location(&*node.as_ptr(), actor_id)
        );

        let n = &*node.as_ptr();
        assert!(!n.cluster.is_null());
        let cluster = &*n.cluster;
        let _ = cluster.take_registry_gossip(10);

        assert_eq!(crate::actor::hew_actor_free(actor), 0);
        assert_eq!(lookup_exact(node.as_ptr(), actor_name.as_ptr()), None);

        let events = cluster.take_registry_gossip(10);
        assert_eq!(events.len(), 1);
        assert_eq!(events[0].name, "hew-node-actor-free-cleanup");
        assert!(!events[0].is_add);

        assert_eq!(hew_node_stop(node.as_ptr()), 0);
    }

    crate::registry::hew_registry_clear();
}

#[test]
fn node_stop_unregisters_local_names() {
    let _guard = crate::runtime_test_guard();

    crate::registry::hew_registry_clear();

    let bind_addr = CString::new("127.0.0.1:0").expect("valid bind addr");
    // SAFETY: bind_addr is a valid C string for the duration of this test.
    let node = unsafe { TestNode::new(104, &bind_addr) };
    assert!(!node.as_ptr().is_null());

    let actor_name = CString::new("hew-node-stop-cleanup").expect("valid actor name");

    // SAFETY: pointers are valid for this scope.
    unsafe {
        assert_eq!(hew_node_start(node.as_ptr()), 0);

        let actor = spawn_remote_test_actor(noop_dispatch);
        assert!(!actor.is_null());
        let actor_id = (*actor).id;
        assert_eq!(crate::pid::hew_pid_node(actor_id), 104);

        let _publication = publish_actor(&actor_name, actor);
        assert_eq!(
            lookup_exact(node.as_ptr(), actor_name.as_ptr()),
            local_actor_location(&*node.as_ptr(), actor_id)
        );

        assert_eq!(hew_node_stop(node.as_ptr()), 0);
        assert_eq!(lookup_exact(node.as_ptr(), actor_name.as_ptr()), None);

        assert_eq!(crate::actor::hew_actor_free(actor), 0);
    }

    crate::registry::hew_registry_clear();
}

#[test]
fn two_node_connect_and_handshake() {
    let _guard = crate::runtime_test_guard();

    crate::registry::hew_registry_clear();

    // The first node started owns the process publication index.
    let (node2, node2_port, node1, _node1_port) = start_authorized_tcp_pair(202, 201);

    let connect_addr = CString::new(format!("127.0.0.1:{node2_port}")).expect("valid connect addr");
    // SAFETY: node pointer and connect_addr are valid for this call.
    unsafe { connect_with_retry(node1.as_ptr(), &connect_addr) };

    let actor_name = CString::new("hew-node-remote-actor").expect("valid actor name");
    crate::pid::hew_pid_set_local_node(202);
    let actor = spawn_remote_test_actor(noop_dispatch);
    // SAFETY: the allocation remains live until cleanup below.
    let actor_id = unsafe { (*actor).id };
    // SAFETY: the actor stays live through publication.
    let _publication = unsafe { publish_actor(&actor_name, actor) };
    // SAFETY: pointers are valid in this scope.
    unsafe {
        assert_eq!(
            lookup_exact(node2.as_ptr(), actor_name.as_ptr()),
            local_actor_location(&*node2.as_ptr(), actor_id)
        );
    }

    // SAFETY: node pointers are valid while the test owns both nodes.
    unsafe { wait_for_handshake(node1.as_ptr(), node2.as_ptr()) };

    // SAFETY: pointers remain valid until dropped.
    unsafe {
        assert_eq!(crate::actor::hew_actor_free(actor), 0);
        assert_eq!(hew_node_stop(node1.as_ptr()), 0);
        assert_eq!(hew_node_stop(node2.as_ptr()), 0);
    }

    crate::registry::hew_registry_clear();
}

#[test]
fn departure_prunes_exact_session_and_preserves_rejoined_names() {
    let _guard = crate::runtime_test_guard();
    let (local, _, peer, port) = start_authorized_tcp_pair(801, 802);
    let target = CString::new(format!("127.0.0.1:{port}")).unwrap();
    // SAFETY: both owned nodes and the target remain live throughout the call.
    unsafe { connect_with_retry(local.as_ptr(), &target) };
    // SAFETY: the test owns both live nodes.
    let (local_node, peer_node) = unsafe { (&*local.as_ptr(), &*peer.as_ptr()) };
    let identity = peer_node.auth.node_identity().unwrap();
    let session = peer_node.auth.session_incarnation().unwrap();
    let old = Location::direct(identity, 1, session).unwrap();
    let fresh = Location::direct(identity, 2, session + 1).unwrap();
    // SAFETY: the live node owns its registry and cluster.
    let (registry, cluster) = unsafe { (&*local_node.registry, &*local_node.cluster) };
    {
        let mut names = registry.remote_names.lock_or_recover();
        names.insert("old".into(), old);
        names.insert("fresh".into(), fresh);
        names.insert("other".into(), test_location(803, 3));
    }
    cluster.seed_member_for_test(802, crate::cluster::MEMBER_DEAD, 1);
    node_membership_callback(
        802,
        crate::cluster::HEW_MEMBERSHIP_EVENT_NODE_DEAD,
        local.as_ptr().cast(),
    );
    {
        let names = registry.remote_names.lock_or_recover();
        assert!(!names.contains_key("old"));
        assert_eq!(names.get("fresh"), Some(&fresh));
        assert_eq!(names.get("other"), Some(&test_location(803, 3)));
    }
    cluster.seed_member_for_test(802, crate::cluster::MEMBER_ALIVE, 2);
    node_membership_callback(
        802,
        crate::cluster::HEW_MEMBERSHIP_EVENT_NODE_DEAD,
        local.as_ptr().cast(),
    );
    assert_eq!(
        registry.remote_names.lock_or_recover().get("fresh"),
        Some(&fresh)
    );
}

#[test]
fn publication_close_withdraws_location() {
    // `hew_node_new` records the node in the runtime-owned node slot, which
    // resolves through `rt_current()` and fails closed when no runtime is
    // installed; the guard installs the worker-less default runtime.
    let _guard = crate::runtime_test_guard();

    // SAFETY: bind_addr is a valid NUL-terminated C string literal.
    let node = unsafe { hew_node_new(50, c"127.0.0.1:0".as_ptr()) };
    assert!(!node.is_null());
    // SAFETY: test owns this stopped node.
    unsafe {
        install_test_auth(node, 50);
        assert_eq!(hew_node_start(node), 0);
    }
    let name = c"test_unreg_actor";
    crate::pid::hew_pid_set_local_node(50);
    let actor = spawn_remote_test_actor(noop_dispatch);
    // SAFETY: the allocation remains live through every registration.
    let actor_id = unsafe { (*actor).id };

    // SAFETY: the actor stays live through publication.
    let publication = unsafe { publish_actor(name, actor) };
    // SAFETY: node and name are live.
    unsafe {
        let mut found = HewLocation::default();
        assert_eq!(
            hew_node_lookup_location(node, name.as_ptr(), &raw mut found),
            0
        );
        assert_eq!(
            Location::try_from(found).unwrap(),
            local_actor_location(&*node, actor_id).unwrap()
        );
    }

    // SAFETY: node is a valid pointer; name is a valid C string literal.
    unsafe {
        drop(publication);
        assert_eq!(lookup_exact(node, name.as_ptr()), None);
    }

    // SAFETY: node was allocated by hew_node_new above.
    unsafe {
        assert_eq!(crate::actor::hew_actor_free(actor), 0);
        hew_node_free(node);
    };
}

#[test]
fn publishing_same_name_repoints_future_lookup() {
    // `hew_node_new` records the node in the runtime-owned node slot, which
    // resolves through `rt_current()` and fails closed when no runtime is
    // installed; the guard installs the worker-less default runtime.
    let _guard = crate::runtime_test_guard();

    // SAFETY: bind_addr is a valid NUL-terminated C string literal.
    let node = unsafe { hew_node_new(51, c"127.0.0.1:0".as_ptr()) };
    assert!(!node.is_null());
    // SAFETY: test owns this stopped node.
    unsafe {
        install_test_auth(node, 51);
        assert_eq!(hew_node_start(node), 0);
    }
    let name = c"l18_primary";
    crate::pid::hew_pid_set_local_node(51);
    let (first, second) = (
        spawn_remote_test_actor(noop_dispatch),
        spawn_remote_test_actor(noop_dispatch),
    );
    // SAFETY: both allocations remain live through all name changes.
    let second_id = unsafe { (*second).id };

    // SAFETY: node is a valid pointer; name is a valid C string literal.
    unsafe {
        let old = publish_actor(name, first);
        let duplicate = publish_actor(name, first);
        drop(old);
        assert!(lookup_exact(node, name.as_ptr()).is_some());
        let publication = publish_actor(name, second);
        drop(duplicate);
        let mut found = HewLocation::default();
        assert_eq!(
            hew_node_lookup_location(node, name.as_ptr(), &raw mut found),
            0
        );
        assert_eq!(
            Location::try_from(found).unwrap(),
            local_actor_location(&*node, second_id).unwrap()
        );
        let other = publish_actor(c"l18_secondary", second);
        drop(publication);
        drop(other);
        assert_eq!(crate::actor::hew_actor_free(first), 0);
        assert_eq!(crate::actor::hew_actor_free(second), 0);
        hew_node_free(node);
    }
}

#[test]
fn lookup_location_writes_output_only_on_success() {
    let _guard = crate::runtime_test_guard();

    // SAFETY: bind address is a valid C string for the duration of the test.
    let node = unsafe { hew_node_new(52, c"127.0.0.1:0".as_ptr()) };
    assert!(!node.is_null());
    // SAFETY: test owns this stopped node.
    unsafe { install_test_auth(node, 52) };
    let missing = c"missing_exact_location";
    let sentinel = HewLocation::from(test_location(99, 777));
    let mut found = sentinel;

    // SAFETY: node, name, and output pointers are valid.
    unsafe {
        assert_eq!(
            hew_node_lookup_location(node, missing.as_ptr(), &raw mut found),
            -1
        );
        assert_eq!(found, sentinel);
        hew_node_free(node);
    }
}

#[test]
fn close_keeps_issued_location_live_until_actor_death() {
    let _guard = crate::runtime_test_guard();

    // SAFETY: bind address is a valid C string for the duration of the test.
    let node = unsafe { hew_node_new(53, c"127.0.0.1:0".as_ptr()) };
    assert!(!node.is_null());
    // SAFETY: test owns this stopped node.
    unsafe {
        install_test_auth(node, 53);
        assert_eq!(hew_node_start(node), 0);
        let actor = spawn_remote_test_actor(noop_dispatch);
        assert!(!actor.is_null());
        let name = c"issued_location_lifetime";
        let publication = publish_actor(name, actor);
        let mut target = HewLocation::default();
        assert_eq!(
            hew_node_lookup_location(node, name.as_ptr(), &raw mut target),
            0
        );
        drop(publication);
        let exact = Location::try_from(target).unwrap();
        assert_eq!(
            routing::hew_routing_lookup_location((*node).routing_table, exact),
            routing::LocationRoute::Local {}
        );
        assert_eq!(
            crate::lifetime::live_actors::get_actor_ptr_by_id((*actor).id),
            Some(actor)
        );
        let incarnation = crate::lifetime::live_actors::ActorIncarnation::of(actor);
        assert_eq!(crate::actor::hew_actor_free(actor), 0);
        assert_eq!(
            crate::lifetime::live_actors::with_live_incarnation(incarnation, |_| ()),
            None
        );
        assert_eq!(hew_node_stop(node), 0);
        hew_node_free(node);
    }
}

#[test]
fn gossip_repoint_updates_future_lookup_and_old_remove_does_not_erase_it() {
    let _guard = crate::runtime_test_guard();

    let registry = HewRegistry::default();
    let old = HewLocation::from(test_location(90, 9001));
    let new = HewLocation::from(test_location(90, 9002));
    registry
        .remote_names
        .lock_or_recover()
        .insert("l18_gossip".to_owned(), Location::try_from(old).unwrap());
    let user_data = (&raw const registry).cast_mut().cast::<c_void>();
    let name = c"l18_gossip";

    node_registry_gossip_callback(name.as_ptr(), &raw const new, true, user_data);
    let map = registry.remote_names.lock_or_recover();
    assert_eq!(
        map.get("l18_gossip").copied(),
        Some(Location::try_from(new).unwrap()),
        "new registration must re-point future lookup"
    );
    drop(map);
    node_registry_gossip_callback(name.as_ptr(), &raw const old, false, user_data);
    assert_eq!(
        registry
            .remote_names
            .lock_or_recover()
            .get("l18_gossip")
            .copied(),
        Some(Location::try_from(new).unwrap())
    );
}

#[test]
fn remote_lookup_via_registry_gossip() {
    // Verify that a registry gossip callback populates remote_names
    // and that hew_node_lookup falls through to it.
    let _guard = crate::runtime_test_guard();
    crate::registry::hew_registry_clear();

    let bind_addr = CString::new("127.0.0.1:0").expect("valid bind addr");
    // SAFETY: bind_addr is a valid C string.
    let node = unsafe { TestNode::new(110, &bind_addr) };
    assert!(!node.as_ptr().is_null());

    // SAFETY: pointer is valid for each call in this scope.
    unsafe {
        assert_eq!(hew_node_start(node.as_ptr()), 0);

        // Simulate a remote registry gossip event arriving.
        let n = &*node.as_ptr();
        let remote_name = c"remote_counter";
        let remote_location = HewLocation::from(test_location(200, 0x99));

        // Invoke the callback directly (as the cluster would).
        node_registry_gossip_callback(
            remote_name.as_ptr(),
            &raw const remote_location,
            true,
            n.registry.cast::<c_void>(),
        );

        // Canonical node metadata identifies this as a remote registration.
        assert_ne!(
            Location::try_from(remote_location).unwrap().node(),
            n.auth.node_identity().unwrap()
        );

        // Node lookup should find it via remote_names.
        let mut found = HewLocation::default();
        assert_eq!(
            hew_node_lookup_location(node.as_ptr(), remote_name.as_ptr(), &raw mut found,),
            0
        );
        assert_eq!(
            Location::try_from(found).unwrap(),
            Location::try_from(remote_location).unwrap()
        );

        // Simulate removal.
        node_registry_gossip_callback(
            remote_name.as_ptr(),
            &raw const remote_location,
            false,
            n.registry.cast::<c_void>(),
        );
        assert_eq!(lookup_exact(node.as_ptr(), remote_name.as_ptr()), None);

        assert_eq!(hew_node_stop(node.as_ptr()), 0);
    }
    crate::registry::hew_registry_clear();
}

#[test]
fn publish_emits_gossip_event() {
    // Verify that hew_node_publish queues a gossip event in the cluster.
    let _guard = crate::runtime_test_guard();
    crate::registry::hew_registry_clear();

    let bind_addr = CString::new("127.0.0.1:0").expect("valid bind addr");
    // SAFETY: bind_addr is a valid C string.
    let node = unsafe { TestNode::new(111, &bind_addr) };
    assert!(!node.as_ptr().is_null());

    // SAFETY: pointer is valid for each call in this scope.
    unsafe {
        assert_eq!(hew_node_start(node.as_ptr()), 0);

        let name = c"gossip_actor";
        let actor = spawn_remote_test_actor(noop_dispatch);
        let _publication = publish_actor(name, actor);

        // The cluster should have a pending registry gossip event.
        let n = &*node.as_ptr();
        assert!(!n.cluster.is_null());
        assert!(cluster::hew_cluster_registry_gossip_count(n.cluster) > 0);

        assert_eq!(crate::actor::hew_actor_free(actor), 0);
        assert_eq!(hew_node_stop(node.as_ptr()), 0);
    }
    crate::registry::hew_registry_clear();
}

/// A peer that connects and then stalls (a frozen process, a half-open
/// socket) leaves the accept thread blocked mid-handshake. Stopping the node
/// must cancel that read rather than wait on the peer.
#[test]
fn node_stop_cancels_inbound_handshake_from_stalled_peer() {
    use std::io::Read;

    let _guard = crate::runtime_test_guard();
    let dir = tempfile::tempdir().expect("stalled-peer keydir");
    let path = dir.path().join("node.key");
    let identity =
        crate::node_signer::NodeSigner::load_or_create(&path).expect("mint node identity");
    let peer = crate::node_signer::NodeSigner::ephemeral()
        .unwrap()
        .public();
    let (node, port) = start_tcp_node_pinning(131, identity, &path, &[(133, peer)]);

    let mut stalled = std::net::TcpStream::connect(("127.0.0.1", port)).expect("dial node");
    stall_before_client_finished(&mut stalled);

    let (stopped_tx, stopped_rx) = std::sync::mpsc::channel();
    let node_addr = node.as_ptr() as usize;
    let stopper = thread::spawn(move || {
        // SAFETY: the node stays allocated until this thread is joined.
        let rc = unsafe { hew_node_stop(node_addr as *mut HewNode) };
        let _ = stopped_tx.send(rc);
    });
    // The stalled socket stays open: closing it would wake the read with EOF
    // and hide the missing cancellation.
    let Ok(rc) = stopped_rx.recv_timeout(Duration::from_secs(30)) else {
        // Freeing the node would contend with the blocked stop; leak it.
        std::mem::forget(node);
        panic!("hew_node_stop must cancel an inbound handshake blocked on a stalled peer");
    };
    assert_eq!(rc, 0);
    stopper.join().expect("stop thread");
    drop(node);
    // The node closed its side; the stalled peer now observes the end.
    let mut rest = Vec::new();
    let _ = stalled.read_to_end(&mut rest);
}

fn read_tls_handshake_record(stream: &mut std::net::TcpStream) {
    use std::io::Read;

    let mut header = [0u8; 5];
    stream.read_exact(&mut header).expect("TLS record header");
    assert_eq!(header[0], 22, "expected a TLS handshake record");
    let length = u16::from_be_bytes([header[3], header[4]]);
    let mut record = vec![0u8; usize::from(length)];
    stream.read_exact(&mut record).expect("TLS handshake bytes");
}

/// Where a peer that accepted a node's dial stops responding.
#[derive(Clone, Copy, Debug)]
enum FreezePoint {
    /// It never answers the handshake.
    BeforeHandshake,
    /// It sends part of its handshake record and then stalls.
    MidHandshake,
}

/// Accept one dial and then freeze at `point`, keeping the socket open as a
/// suspended process does. Returns the listener's port and a receiver that
/// fires once the dial is in the frozen state.
fn frozen_peer(
    point: FreezePoint,
) -> (
    u16,
    std::sync::mpsc::Receiver<std::net::TcpStream>,
    thread::JoinHandle<()>,
) {
    use std::io::Write;

    let listener = std::net::TcpListener::bind(("127.0.0.1", 0)).expect("bind frozen peer");
    let port = listener.local_addr().expect("frozen peer address").port();
    let (frozen_tx, frozen_rx) = std::sync::mpsc::channel();
    let peer = thread::spawn(move || {
        let (mut stream, _) = listener.accept().expect("accept the node's dial");
        read_tls_handshake_record(&mut stream);
        if matches!(point, FreezePoint::MidHandshake) {
            // TLS 1.3 handshake record with an incomplete 64-byte payload.
            stream
                .write_all(&[22, 3, 3, 0, 64, 2])
                .expect("partial TLS handshake record");
        }
        let _ = frozen_tx.send(stream);
    });
    (port, frozen_rx, peer)
}

/// A peer that accepted the node's dial and then froze cannot hold node stop,
/// whichever handshake phase it froze in.
#[test]
fn node_stop_is_bounded_by_a_peer_frozen_during_a_dial() {
    for point in [FreezePoint::BeforeHandshake, FreezePoint::MidHandshake] {
        let _guard = crate::runtime_test_guard();
        let dir = tempfile::tempdir().expect("frozen-dial keydir");
        let path = dir.path().join("node.key");
        let identity =
            crate::node_signer::NodeSigner::load_or_create(&path).expect("mint node identity");
        let peer = crate::node_signer::NodeSigner::ephemeral()
            .unwrap()
            .public();
        let (node, _) = start_tcp_node_pinning(132, identity, &path, &[(133, peer)]);
        let (port, frozen, peer) = frozen_peer(point);

        let node_addr = node.as_ptr() as usize;
        let dialler = thread::spawn(move || {
            let target = CString::new(format!("127.0.0.1:{port}")).expect("dial target");
            // SAFETY: the node stays allocated until this thread is joined.
            unsafe { hew_node_connect(node_addr as *mut HewNode, target.as_ptr()) }
        });
        let stream = frozen.recv().expect("peer froze the dial");

        let (stopped_tx, stopped_rx) = std::sync::mpsc::channel();
        let stopper = thread::spawn(move || {
            // SAFETY: the node stays allocated until this thread is joined.
            let _ = stopped_tx.send(unsafe { hew_node_stop(node_addr as *mut HewNode) });
        });
        let Ok(rc) = stopped_rx.recv_timeout(Duration::from_secs(30)) else {
            std::mem::forget(node);
            panic!("hew_node_stop must not wait on a peer frozen {point:?}");
        };
        assert_eq!(rc, 0);
        stopper.join().expect("stop thread");
        assert_ne!(
            dialler.join().expect("dial thread"),
            0,
            "a frozen dial fails"
        );
        drop(stream);
        peer.join().expect("frozen peer thread");
        drop(node);
    }
}

/// Stop frees the transport and manager only after a dial in flight on a
/// caller's thread has returned.
#[test]
fn node_stop_waits_for_a_dial_in_flight_before_freeing_the_node_transport() {
    use crate::hew_node::inbound::{
        NODE_CONNECT_AFTER_DIAL_HOOK, NODE_STOP_BEFORE_CONNMGR_FREE_HOOK, NODE_STOP_DIAL_DRAIN_HOOK,
    };
    let _guard = crate::runtime_test_guard();
    let dir = tempfile::tempdir().expect("dial-in-flight keydir");
    let path = dir.path().join("node.key");
    let identity =
        crate::node_signer::NodeSigner::load_or_create(&path).expect("mint node identity");
    let peer = crate::node_signer::NodeSigner::ephemeral()
        .unwrap()
        .public();
    let (node, _) = start_tcp_node_pinning(134, identity, &path, &[(135, peer)]);
    // Declared after the node so a failed assertion releases a parked stop
    // before the node's own drop stops it again.
    let _hooks = HookReset(&[
        &NODE_CONNECT_AFTER_DIAL_HOOK,
        &NODE_STOP_BEFORE_CONNMGR_FREE_HOOK,
        &NODE_STOP_DIAL_DRAIN_HOOK,
    ]);
    // The kernel completes the dial's connect from the backlog; nothing answers.
    let listener = std::net::TcpListener::bind(("127.0.0.1", 0)).expect("bind silent peer");
    let port = listener.local_addr().expect("silent peer address").port();

    NODE_CONNECT_AFTER_DIAL_HOOK.arm(true);
    NODE_STOP_DIAL_DRAIN_HOOK.arm(false);
    // A stop that skips the drain parks here instead of freeing.
    NODE_STOP_BEFORE_CONNMGR_FREE_HOOK.arm(true);
    let node_addr = node.as_ptr() as usize;
    let dialler = thread::spawn(move || {
        let target = CString::new(format!("127.0.0.1:{port}")).expect("dial target");
        // SAFETY: the node stays allocated until this thread is joined.
        unsafe { hew_node_connect(node_addr as *mut HewNode, target.as_ptr()) }
    });
    assert!(
        NODE_CONNECT_AFTER_DIAL_HOOK.wait_for_enter(Duration::from_secs(10)),
        "the dial never reached admission"
    );

    let stopper = thread::spawn(move || {
        // SAFETY: the node stays allocated until this thread is joined.
        unsafe { hew_node_stop(node_addr as *mut HewNode) }
    });
    assert!(
        NODE_STOP_DIAL_DRAIN_HOOK.wait_for_enter(Duration::from_secs(10)),
        "hew_node_stop never waited for the dial in flight"
    );
    assert!(
        !NODE_STOP_BEFORE_CONNMGR_FREE_HOOK.wait_for_enter(Duration::ZERO),
        "hew_node_stop reached the manager free while a dial still used it"
    );

    NODE_CONNECT_AFTER_DIAL_HOOK.release();
    assert_ne!(
        dialler.join().expect("dial thread"),
        0,
        "a dial overtaken by stop fails"
    );
    assert!(
        NODE_STOP_BEFORE_CONNMGR_FREE_HOOK.wait_for_enter(Duration::from_secs(10)),
        "stop frees the manager once the dial returns"
    );
    NODE_STOP_BEFORE_CONNMGR_FREE_HOOK.release();
    assert_eq!(stopper.join().expect("stop thread"), 0);
    drop(listener);
    drop(node);
}

/// Releases and resets test hooks however the test ends.
struct HookReset<'a>(&'a [&'static std::sync::LazyLock<crate::hew_node::inbound::TestGate>]);

impl Drop for HookReset<'_> {
    fn drop(&mut self) {
        for hook in self.0 {
            hook.release();
            hook.reset();
        }
    }
}

/// A dial is refused before start and after stop, and admitted again once
/// the node restarts.
#[test]
fn a_dial_reaches_the_transport_only_while_the_node_runs() {
    let _guard = crate::runtime_test_guard();
    let bind_addr = CString::new("127.0.0.1:0").unwrap();
    // SAFETY: the C string is valid for the call.
    let node = unsafe { TestNode::new(145, &bind_addr) };
    // Nothing listens on a port this test just released.
    let closed = std::net::TcpListener::bind(("127.0.0.1", 0)).expect("reserve a port");
    let target = CString::new(format!(
        "127.0.0.1:{}",
        closed.local_addr().expect("reserved address").port()
    ))
    .unwrap();
    drop(closed);
    let not_running = hew_cabi::node::NodeFailure::NotRunning as c_int;
    // SAFETY: the node and target are live for every call.
    unsafe {
        assert_eq!(
            hew_node_connect(node.as_ptr(), target.as_ptr()),
            not_running
        );
        assert_eq!(hew_node_start(node.as_ptr()), 0);
        assert_eq!(hew_node_stop(node.as_ptr()), 0);
        assert_eq!(
            hew_node_connect(node.as_ptr(), target.as_ptr()),
            not_running
        );
        assert_eq!(hew_node_start(node.as_ptr()), 0);
        let rc = hew_node_connect(node.as_ptr(), target.as_ptr());
        assert!(
            rc != 0 && rc != not_running,
            "a restarted node dials again: {rc}"
        );
        assert_eq!(hew_node_stop(node.as_ptr()), 0);
    }
}

/// Stop wakes a dial whose connect is still unanswered instead of waiting
/// out its attempt budget, and the dial reports why it failed.
fn stop_cancels_an_unanswered_dial(node: &TestNode, target: &str) {
    use crate::hew_node::inbound::NODE_CONNECT_ENTERED_HOOK;
    let _hooks = HookReset(&[&NODE_CONNECT_ENTERED_HOOK]);
    NODE_CONNECT_ENTERED_HOOK.arm(false);
    let node_addr = node.as_ptr() as usize;
    let target = CString::new(target).unwrap();
    let dialler = thread::spawn(move || {
        // SAFETY: the node stays allocated until this thread is joined.
        let rc = unsafe { hew_node_connect(node_addr as *mut HewNode, target.as_ptr()) };
        // SAFETY: `hew_last_error` returns null or a live C string.
        let error = unsafe { crate::hew_last_error().as_ref() }.map(|error| {
            // SAFETY: a non-null last error is a live C string.
            unsafe { CStr::from_ptr(error) }
                .to_string_lossy()
                .into_owned()
        });
        (rc, error)
    });
    assert!(
        NODE_CONNECT_ENTERED_HOOK.wait_for_enter(Duration::from_secs(10)),
        "the dial never entered the node"
    );
    // SAFETY: the node is live and stays allocated until the dial is joined.
    assert_eq!(unsafe { hew_node_stop(node.as_ptr()) }, 0);
    let (rc, error) = dialler.join().expect("dial thread");
    assert_ne!(rc, 0, "a cancelled dial fails");
    // A dial left to its attempt deadline reports the deadline instead.
    let error = error.unwrap_or_default();
    assert!(error.contains("node stopping"), "dial error: {error}");
}

#[test]
fn node_stop_cancels_an_unanswered_tcp_dial() {
    struct Unstall;
    impl Drop for Unstall {
        fn drop(&mut self) {
            crate::transport::STALLED_CONNECT_PORT.store(0, std::sync::atomic::Ordering::Relaxed);
        }
    }
    let _guard = crate::runtime_test_guard();
    let bind_addr = CString::new("127.0.0.1:0").unwrap();
    // SAFETY: the C string is valid for the call.
    let node = unsafe { TestNode::new(146, &bind_addr) };
    // SAFETY: the node is live.
    assert_eq!(unsafe { hew_node_start(node.as_ptr()) }, 0);
    let listener = std::net::TcpListener::bind(("127.0.0.1", 0)).expect("bind peer");
    let port = listener.local_addr().expect("peer address").port();
    let _unstall = Unstall;
    crate::transport::STALLED_CONNECT_PORT.store(port, std::sync::atomic::Ordering::Relaxed);
    stop_cancels_an_unanswered_dial(&node, &format!("127.0.0.1:{port}"));
    drop(listener);
}

#[cfg(feature = "quic")]
#[test]
fn node_stop_cancels_an_unanswered_quic_dial() {
    let _guard = crate::runtime_test_guard();
    let (node, _, peer, _) = start_authorized_quic_mesh_pair(150, 151);
    // A bound UDP socket that never answers holds the handshake open.
    let silent = std::net::UdpSocket::bind(("127.0.0.1", 0)).expect("bind silent peer");
    let port = silent.local_addr().expect("silent peer address").port();
    stop_cancels_an_unanswered_dial(&node, &format!("127.0.0.1:{port}"));
    drop(silent);
    drop(peer);
}

/// Stop drains every dial parked at admission, including under two
/// concurrent stops, and the restarted node's dials reach its new transport
/// again: a cancellation left over from the last stop would fail them before
/// they park.
fn stop_and_restart_with_parked_dials(node: &TestNode, targets: &[String]) {
    use crate::hew_node::inbound::{NODE_CONNECT_AFTER_DIAL_HOOK, NODE_STOP_DIAL_DRAIN_HOOK};
    let _hooks = HookReset(&[&NODE_CONNECT_AFTER_DIAL_HOOK, &NODE_STOP_DIAL_DRAIN_HOOK]);
    let node_addr = node.as_ptr() as usize;
    for stoppers in [1, 2, 1, 2] {
        NODE_CONNECT_AFTER_DIAL_HOOK.arm(true);
        NODE_STOP_DIAL_DRAIN_HOOK.arm(false);
        let diallers: Vec<_> = targets
            .iter()
            .map(|target| {
                let target = CString::new(target.as_str()).unwrap();
                thread::spawn(move || {
                    // SAFETY: the node stays allocated until this thread is joined.
                    unsafe { hew_node_connect(node_addr as *mut HewNode, target.as_ptr()) }
                })
            })
            .collect();
        NODE_CONNECT_AFTER_DIAL_HOOK.wait_for_entries(diallers.len());
        let barrier = Arc::new(std::sync::Barrier::new(stoppers));
        let stops: Vec<_> = (0..stoppers)
            .map(|_| {
                let barrier = Arc::clone(&barrier);
                thread::spawn(move || {
                    barrier.wait();
                    // SAFETY: the node stays allocated until this thread is joined.
                    unsafe { hew_node_stop(node_addr as *mut HewNode) }
                })
            })
            .collect();
        NODE_STOP_DIAL_DRAIN_HOOK.wait_until_entered();
        assert!(
            diallers.iter().all(|dialler| !dialler.is_finished()),
            "every dial is still parked when stop starts draining"
        );
        NODE_CONNECT_AFTER_DIAL_HOOK.release();
        for dialler in diallers {
            assert_ne!(
                dialler.join().expect("dial thread"),
                0,
                "stop fails a parked dial"
            );
        }
        for stop in stops {
            assert_eq!(stop.join().expect("stop thread"), 0);
        }
        NODE_CONNECT_AFTER_DIAL_HOOK.reset();
        NODE_STOP_DIAL_DRAIN_HOOK.reset();
        let started = {
            // SAFETY: the node is stopped and stays allocated.
            unsafe { hew_node_start(node.as_ptr()) }
        };
        assert_eq!(
            started,
            0,
            "restart: {:?}",
            crate::stream_error::take_last_error()
        );
    }
    // SAFETY: the node is running and stays allocated.
    assert_eq!(unsafe { hew_node_stop(node.as_ptr()) }, 0);
}

#[test]
fn node_stop_drains_parked_tcp_dials_across_restarts() {
    let _guard = crate::runtime_test_guard();
    let (node, _, peer, peer_port) = start_authorized_tcp_pair(152, 153);
    // The kernel completes a connect to this listener from its backlog.
    let silent = std::net::TcpListener::bind(("127.0.0.1", 0)).expect("bind silent peer");
    let silent_port = silent.local_addr().expect("silent peer address").port();
    let live = format!("127.0.0.1:{peer_port}");
    let targets = [live.clone(), live, format!("127.0.0.1:{silent_port}")];
    stop_and_restart_with_parked_dials(&node, &targets);
    drop(silent);
    drop(peer);
}

#[cfg(feature = "quic")]
#[test]
fn node_stop_drains_parked_quic_dials_across_restarts() {
    let _guard = crate::runtime_test_guard();
    let (node, _, peer, peer_port) = start_authorized_quic_mesh_pair(154, 155);
    let live = format!("127.0.0.1:{peer_port}");
    stop_and_restart_with_parked_dials(&node, &[live.clone(), live]);
    drop(peer);
}

/// Forward each dial attempt until its handshake fails or the test freezes
/// the published pair. A frozen pair stays open until the sender is dropped.
fn freezable_proxy(
    target: u16,
) -> (
    u16,
    Arc<AtomicBool>,
    std::sync::mpsc::Sender<()>,
    thread::JoinHandle<()>,
) {
    use std::io::{ErrorKind, Read, Write};
    use std::net::{Shutdown, TcpListener, TcpStream};
    use std::sync::mpsc::RecvTimeoutError;

    let listener = TcpListener::bind(("127.0.0.1", 0)).expect("bind proxy");
    listener.set_nonblocking(true).expect("non-blocking accept");
    let port = listener.local_addr().expect("proxy address").port();
    let freeze = Arc::new(AtomicBool::new(false));
    let (release_tx, release_rx) = std::sync::mpsc::channel::<()>();
    let release = Mutex::new(release_rx);
    let flag = Arc::clone(&freeze);
    let acceptor = thread::spawn(move || loop {
        let client = match listener.accept() {
            Ok((client, _)) => client,
            Err(error) if error.kind() == ErrorKind::WouldBlock => {
                // The test can also end before a successful handshake.
                match release
                    .lock_or_recover()
                    .recv_timeout(Duration::from_millis(1))
                {
                    Err(RecvTimeoutError::Timeout) => continue,
                    _ => break,
                }
            }
            Err(error) => panic!("proxy accept failed: {error}"),
        };
        client
            .set_nonblocking(false)
            .expect("blocking proxy client");
        let server = TcpStream::connect(("127.0.0.1", target)).expect("proxy dial");
        thread::scope(|scope| {
            for (mut from, mut to) in [(&client, &server), (&server, &client)] {
                let flag = &flag;
                let release = &release;
                scope.spawn(move || {
                    let mut buffer = [0u8; 4096];
                    while let Ok(read) = from.read(&mut buffer) {
                        if read == 0
                            || flag.load(Ordering::Acquire)
                            || to.write_all(&buffer[..read]).is_err()
                        {
                            break;
                        }
                    }
                    if flag.load(Ordering::Acquire) {
                        let _ = release.lock_or_recover().recv();
                    }
                    // End both directions together so a failed attempt cannot
                    // strand its other pump or block the next dial.
                    let _ = from.shutdown(Shutdown::Both);
                    let _ = to.shutdown(Shutdown::Both);
                });
            }
        });
        if flag.load(Ordering::Acquire) {
            break;
        }
    });
    (port, freeze, release_tx, acceptor)
}

/// A connected, published peer that freezes cannot hold node stop: the LEFT
/// announcement to it is bounded and its blocked IO is cancelled.
#[test]
fn node_stop_is_bounded_by_a_published_peer_that_froze() {
    let _guard = crate::runtime_test_guard();
    crate::registry::hew_registry_clear();
    let (node_a, _, node_b, node_b_port) = start_authorized_tcp_pair(133, 134);
    let (proxy_port, freeze, release, proxy) = freezable_proxy(node_b_port);
    // Abandon the first attempt before authentication. The next dial must
    // reach the responder through the same proxy before we test shutdown.
    drop(std::net::TcpStream::connect(("127.0.0.1", proxy_port)).expect("first proxy dial"));
    let connect_addr = CString::new(format!("127.0.0.1:{proxy_port}")).expect("proxy addr");
    // SAFETY: node_a and the connect addr are valid for this call.
    unsafe { connect_with_retry(node_a.as_ptr(), &connect_addr) };
    // SAFETY: both nodes are valid here.
    unsafe { wait_for_handshake(node_a.as_ptr(), node_b.as_ptr()) };
    freeze.store(true, Ordering::Release);

    let node_addr = node_a.as_ptr() as usize;
    let (stopped_tx, stopped_rx) = std::sync::mpsc::channel();
    let stopper = thread::spawn(move || {
        // SAFETY: the node stays allocated until this thread is joined.
        let _ = stopped_tx.send(unsafe { hew_node_stop(node_addr as *mut HewNode) });
    });
    let Ok(rc) = stopped_rx.recv_timeout(Duration::from_secs(30)) else {
        std::mem::forget(node_a);
        panic!("hew_node_stop must not wait on a published peer that froze");
    };
    assert_eq!(rc, 0);
    stopper.join().expect("stop thread");
    drop(release);
    proxy.join().expect("proxy thread");
    // SAFETY: node_b is valid.
    unsafe { assert_eq!(hew_node_stop(node_b.as_ptr()), 0) };
    crate::registry::hew_registry_clear();
}

/// A TCP node enrolled with `authority`, which admits any member it enrolled.
fn start_enrolled_tcp_node(
    node_id: u16,
    authority: &std::path::Path,
    dir: &std::path::Path,
) -> (TestNode, u16) {
    use crate::cluster_admission::{issue, write_bundle, Admission};
    let key = dir.join(format!("node-{node_id}.key"));
    let bundle = dir.join(format!("node-{node_id}.enrolment"));
    let signer = crate::node_signer::NodeSigner::load_or_create(&key).expect("mint node identity");
    write_bundle(
        &bundle,
        &issue(authority, &signer.public()).expect("enrol node"),
    )
    .expect("write enrolment");
    let mut config = signed_node_config(node_id, signer, &key);
    config.transport = Some(PeerTransport::Tcp);
    config.admission = Some(Arc::new(Admission::load(&bundle).expect("load enrolment")));
    let snapshot = config
        .snapshot_for_start()
        .expect("acquire enrolled session");
    let bind_addr = CString::new("127.0.0.1:0").unwrap();
    // SAFETY: the C string is valid for the call.
    let node = unsafe { TestNode::new(node_id, &bind_addr) };
    // SAFETY: the node is fresh and stopped; install before start.
    unsafe {
        assert_eq!(hew_node_set_auth_snapshot(node.as_ptr(), snapshot), 0);
        assert_eq!(
            hew_node_start(node.as_ptr()),
            0,
            "start enrolled node {node_id}: {:?}",
            crate::stream_error::take_last_error()
        );
    }
    // SAFETY: the node started on TCP.
    let port =
        unsafe { crate::transport::hew_transport_tcp_bound_port((*node.as_ptr()).transport) }
            .expect("enrolled node listens");
    (node, port)
}

/// Park a relay open at `at`, stop its node until `stop_at`, then release
/// the open and return how it ended. The stop finishes after.
fn relay_open_released_during_stop(
    at: crate::connection::RelayOpenPoint,
    stop_at: &'static std::sync::LazyLock<crate::hew_node::inbound::TestGate>,
    block_stop: bool,
) -> crate::connection::RelayOpenEnd {
    use crate::connection::{RelayOpenProbe as OpenProbe, RELAY_OPEN_PROBE as OPEN_PROBE};
    struct Reset(&'static std::sync::LazyLock<crate::hew_node::inbound::TestGate>);
    impl Drop for Reset {
        fn drop(&mut self) {
            OPEN_PROBE.lock_or_recover().take();
            self.0.release();
            self.0.reset();
        }
    }
    let dir = tempfile::tempdir().expect("relay keydir");
    let authority = dir.path().join("authority.key");
    crate::cluster_admission::authority_identity(&authority).expect("mint authority");
    let (seed, seed_port) = start_enrolled_tcp_node(160, &authority, dir.path());
    let (a, _) = start_enrolled_tcp_node(161, &authority, dir.path());
    let (c, _) = start_enrolled_tcp_node(162, &authority, dir.path());
    // Declared after the nodes so a failed assertion frees a parked stop
    // before their own drops stop them again.
    let _reset = Reset(stop_at);
    let (entered_tx, entered) = std::sync::mpsc::channel();
    let (release, release_rx) = std::sync::mpsc::channel();
    let (ended_tx, ended) = std::sync::mpsc::channel();
    *OPEN_PROBE.lock_or_recover() = Some(OpenProbe::new(at, entered_tx, release_rx, ended_tx));
    // Both members know only the seed, which tells each about the other.
    let seed_uri = CString::new(format!("127.0.0.1:{seed_port}")).unwrap();
    for member in [&a, &c] {
        // SAFETY: the member is running.
        let rc = unsafe { hew_node_connect(member.as_ptr(), seed_uri.as_ptr()) };
        assert_eq!(rc, 0);
    }
    let opener = entered
        .recv_timeout(Duration::from_secs(30))
        .expect("a member opens a relayed session to the other");
    let opener = [&a, &c]
        .into_iter()
        // SAFETY: both members are running, so their managers are live.
        .find(|member| unsafe { (*member.as_ptr()).conn_mgr } as usize == opener)
        .expect("the opener is a member");

    stop_at.arm(block_stop);
    let opener_addr = opener.as_ptr() as usize;
    let (stop_done_tx, stop_done) = std::sync::mpsc::channel();
    let stopper = thread::spawn(move || {
        // SAFETY: the node stays allocated until this thread is joined.
        let rc = unsafe { hew_node_stop(opener_addr as *mut HewNode) };
        let _ = stop_done_tx.send(());
        rc
    });
    assert!(
        stop_at.wait_for_enter(Duration::from_secs(10)),
        "stop never reached the point the open waits for"
    );
    if !block_stop {
        // Stop cannot finish while the open it must wait for is parked.
        assert!(
            stop_done.recv_timeout(Duration::from_secs(1)).is_err(),
            "stop returned while its relay open was still running"
        );
    }
    release.send(()).expect("release the open");
    let ended = ended.recv().expect("the open finishes");
    stop_at.release();
    assert_eq!(stopper.join().expect("stop thread"), 0);
    drop(c);
    drop(a);
    drop(seed);
    ended
}

/// A stopping node's relay open is refused without reaching the relay.
fn assert_refused_quietly(ended: crate::connection::RelayOpenEnd) {
    assert!(ended.refused, "the open was not refused: {ended:?}");
    assert!(!ended.sent, "the open reached the relay: {ended:?}");
}

/// An open that starts once stop refuses new work is refused before it
/// reaches the relay, though its carrier still works.
#[test]
fn a_relay_open_that_starts_as_its_node_stops_is_refused() {
    let _guard = crate::runtime_test_guard();
    assert_refused_quietly(relay_open_released_during_stop(
        crate::connection::RelayOpenPoint::Start,
        &crate::hew_node::inbound::NODE_STOP_BEFORE_CANCEL_HOOK,
        true,
    ));
}

/// An open already past that refusal when stop begins cannot reach the relay
/// once stop has cancelled I/O, and is refused.
#[test]
fn node_stop_cancels_a_relay_open_under_way() {
    let _guard = crate::runtime_test_guard();
    assert_refused_quietly(relay_open_released_during_stop(
        crate::connection::RelayOpenPoint::Running,
        &crate::hew_node::inbound::NODE_STOP_AFTER_CANCEL_HOOK,
        true,
    ));
}

/// The manager's free waits for a relay open still running on its worker.
#[test]
fn node_stop_joins_a_relay_open_before_freeing_its_manager() {
    let _guard = crate::runtime_test_guard();
    assert_refused_quietly(relay_open_released_during_stop(
        crate::connection::RelayOpenPoint::Start,
        &crate::hew_node::CONNMGR_FREE_JOIN_HOOK,
        false,
    ));
}
