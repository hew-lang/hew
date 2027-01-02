//! Reconnect planning and attempt tests.

use super::*;

#[test]
fn peer_identity_validation_rejects_self_connections() {
    assert!(peer_identity_compatible(
        test_node_identity(10),
        test_node_identity(20)
    ));
    assert!(!peer_identity_compatible(
        test_node_identity(10),
        test_node_identity(10)
    ));
}

#[test]
fn reconnect_refuses_a_manager_without_a_signer() {
    unsafe extern "C" fn dial(_: *mut std::ffi::c_void, _: *const c_char) -> c_int {
        91
    }
    unsafe extern "C" fn close(state: *mut std::ffi::c_void, id: c_int) {
        // SAFETY: the manager borrows the test counter until it is freed.
        let closed = unsafe { &*state.cast::<AtomicI32>() };
        closed.store(id, Ordering::Release);
    }
    let ops = crate::transport::HewTransportOps {
        connect: Some(dial),
        listen: None,
        accept: None,
        send: None,
        recv: None,
        close_conn: Some(close),
        destroy: None,
    };
    let closed = AtomicI32::new(-1);
    let mut transport = HewTransport {
        ops: &raw const ops,
        r#impl: (&raw const closed).cast_mut().cast(),
    };
    // SAFETY: transport, ops and counter outlive the manager.
    unsafe {
        let manager = hew_connmgr_new(
            &raw mut transport,
            None,
            std::ptr::null_mut(),
            std::ptr::null_mut(),
            1,
        );
        assert!(!manager.is_null());
        let plan = ReconnectPlan {
            predecessor: ReconnectOwner {
                node_id: test_node_identity(20),
                session_incarnation: 1,
                publication_token: 1,
            },
            target_addr: "127.0.0.1:1".into(),
            max_retries: 3,
        };
        assert_eq!(
            reconnect_attempt(manager, &plan, 10, 1),
            ReconnectAttemptOutcome::Rejected
        );
        assert!(last_error_string().contains("missing node signer"));
        assert_eq!(hew_connmgr_count(manager), 0);
        assert_eq!(closed.load(Ordering::Acquire), 91);
        hew_connmgr_free(manager);
    }
}

#[test]
#[expect(
    clippy::too_many_lines,
    reason = "stage the delayed retry, successor publication and preserved route together"
)]
fn stale_reconnect_cannot_replace_newer_publication() {
    for successor_session in [1, 2] {
        let (mgr_ptr, transport) = test_manager_with_transport();
        // SAFETY: this test retains the manager and routing table through cleanup.
        unsafe {
            (*mgr_ptr).routing_table = crate::routing::hew_routing_table_new_for_test(1);
        }
        // SAFETY: the manager remains live through the assertions below.
        let mgr = unsafe { &*mgr_ptr };
        mgr.reconnect_enabled.store(true, Ordering::Release);
        let identity = test_node_identity(20);
        reserve_unverified_identity_claim(mgr, identity, 20, 1, 10, 100);
        install_strict_conn(mgr, 20, 10, 100);
        mgr.connections.access(|connections| {
            connections[0].reconnect = Some(ReconnectSettings {
                target_addr: "127.0.0.1:1".into(),
                max_retries: 3,
            });
        });
        assert!(publish_identity_claim(mgr, identity, 10, 100));
        let plan = reconnect_plan(mgr, 10).expect("admitted peer has reconnect owner");
        assert_eq!(plan.predecessor.node_id, identity);
        assert_eq!(plan.predecessor.session_incarnation, 1);
        assert_eq!(plan.predecessor.publication_token, 100);
        // SAFETY: the manager owns the installed predecessor.
        assert_eq!(unsafe { hew_connmgr_remove(mgr_ptr, 10) }, 0);

        // A failed attempt restores the retired predecessor so retry remains
        // possible; shutdown cancels that otherwise valid retry before connect.
        let ClaimReservation::Reserved { superseded, .. } = reserve_identity_claim(
            mgr,
            identity,
            20,
            1,
            None,
            11,
            101,
            Some(&plan.predecessor),
            TEST_ADMISSION,
            Commit::Initiator(0),
        ) else {
            panic!("current retired predecessor must permit reconnect");
        };
        assert_eq!(
            reconnect_attempt(mgr_ptr, &plan, 10, 1),
            ReconnectAttemptOutcome::TransportError,
            "a provisional successor must not cancel retry before it resolves"
        );
        abort_identity_claim(mgr, identity, 11, 101, superseded);
        mgr.reconnect_shutdown.store(true, Ordering::Release);
        assert_eq!(
            reconnect_attempt(mgr_ptr, &plan, 10, 1),
            ReconnectAttemptOutcome::Cancelled
        );
        mgr.reconnect_shutdown.store(false, Ordering::Release);
        assert_eq!(
            reconnect_attempt(mgr_ptr, &plan, 10, 1),
            ReconnectAttemptOutcome::TransportError,
            "the restored predecessor permits retry to reach the stub transport"
        );

        // A separately admitted connection wins while the old retry is
        // delayed. Reuse its transport id to exercise the publication token.
        let superseded =
            reserve_unverified_identity_claim(mgr, identity, 20, successor_session, 10, 102);
        let mut actor = test_actor(10);
        actor.peer_node_id = 20;
        actor.peer_identity = Some(identity);
        actor.peer_session_incarnation = successor_session;
        actor.publication_token = 102;
        actor.state.store(CONN_STATE_ACTIVE, Ordering::Release);
        let Ok(publication) = install_connection_actor(mgr, actor) else {
            panic!("successor installs");
        };
        assert!(publish_identity_connection_established(
            mgr,
            identity,
            20,
            successor_session,
            10,
            0,
            102,
            &publication.sync,
            &publication.removed,
            superseded,
            false,
        ));
        assert_eq!(
            reconnect_attempt(mgr_ptr, &plan, 10, 2),
            ReconnectAttemptOutcome::Cancelled
        );
        // A delayed exit from the old reader must also leave the new owner
        // routable when the transport has recycled its numeric slot.
        reader_cleanup(mgr_ptr, 10, 100, &AtomicI32::new(0));
        assert!(mgr.reconnect_workers.access(|workers| workers.is_empty()));

        // Also drive the reservation boundary directly: a worker that passed
        // its early check before the successor published must still lose.
        assert!(matches!(
            reserve_identity_claim(
                mgr,
                identity,
                20,
                successor_session,
                None,
                12,
                103,
                Some(&plan.predecessor),
                TEST_ADMISSION,
                Commit::Initiator(0),
            ),
            ClaimReservation::Rejected(_)
        ));
        let claim = mgr
            .claims
            .0
            .lock_or_recover()
            .get(&identity)
            .cloned()
            .unwrap();
        assert_eq!(claim.state, ClaimState::Published);
        assert_eq!(claim.session_incarnation, successor_session);
        assert_eq!(claim.publication_token, 102);
        // SAFETY: routing table and manager are still owned by this test.
        unsafe {
            assert_eq!(
                crate::routing::hew_routing_lookup(
                    mgr.routing_table,
                    crate::pid::hew_pid_make(20, 0),
                ),
                10
            );
            assert_eq!(hew_connmgr_count(mgr_ptr), 1);
            let routing_table = mgr.routing_table;
            free_test_manager_and_transport(mgr_ptr, transport);
            crate::routing::hew_routing_table_free(routing_table);
        }
    }
}

#[test]
fn configured_seed_retries_absence_once_per_target_and_joins_on_stop() {
    // Advancing the retry clock must not expire another test's deadlines.
    crate::run_in_isolated_test_process(
        "connection::tests::reconnect::configured_seed_retries_absence_once_per_target_and_joins_on_stop",
        "HEW_RECONNECT_RETRY_CLOCK_CHILD",
        check_seed_retries,
    );
}

fn check_seed_retries() {
    struct ManagerGuard(*mut HewConnMgr);
    impl Drop for ManagerGuard {
        fn drop(&mut self) {
            // SAFETY: this guard drops before the stack-owned transport and sender.
            unsafe { hew_connmgr_free(self.0) };
        }
    }
    unsafe extern "C" fn absent(implementation: *mut std::ffi::c_void, _: *const c_char) -> c_int {
        // SAFETY: the sender remains live until the manager joins its worker.
        let attempts = unsafe { &*implementation.cast::<std::sync::mpsc::Sender<()>>() };
        attempts.send(()).unwrap();
        crate::transport::HEW_CONN_INVALID
    }
    crate::deterministic::hew_simtime_enable(1_000);
    let (attempts, observed) = std::sync::mpsc::channel::<()>();
    let ops = crate::transport::HewTransportOps {
        connect: Some(absent),
        listen: None,
        accept: None,
        send: None,
        recv: None,
        close_conn: None,
        destroy: None,
    };
    let mut transport = HewTransport {
        ops: &raw const ops,
        r#impl: (&raw const attempts).cast_mut().cast(),
    };
    // SAFETY: transport and sender outlive manager shutdown and worker join.
    unsafe {
        let mgr = hew_connmgr_new(
            &raw mut transport,
            None,
            std::ptr::null_mut(),
            std::ptr::null_mut(),
            1,
        );
        let manager = ManagerGuard(mgr);
        let seed = String::from("127.0.0.1:1");
        assert!(start_seed(mgr, seed.clone()));
        assert!(start_seed(mgr, seed));
        observed
            .recv_timeout(Duration::from_secs(1))
            .expect("initial absent dial");
        // Advance the existing virtual monotonic clock past the capped
        // backoff. Exceed transient reconnect's retry ceiling without making
        // the test wait for a succession of wall-clock backoffs.
        let watchdog = std::time::Instant::now() + Duration::from_secs(5);
        for _ in 0..8 {
            loop {
                crate::deterministic::hew_simtime_advance_ms(30_000);
                if observed.recv_timeout(Duration::from_millis(100)).is_ok() {
                    break;
                }
                assert!(
                    std::time::Instant::now() < watchdog,
                    "seed stopped retrying"
                );
            }
        }
        assert_eq!((*mgr).reconnect_workers.access(|workers| workers.len()), 1);
        drop(manager);
        // An attempt may have completed immediately before stop, but no
        // sender remains alive after the registered supervisor is joined.
        while observed.try_recv().is_ok() {}
    }
    crate::deterministic::hew_simtime_disable();
}

#[test]
fn configured_seed_follows_successor_but_never_arms_transient_reconnect() {
    // SAFETY: manager is retained until the end of the test; no worker is spawned.
    unsafe {
        let mut transport = HewTransport {
            ops: std::ptr::null(),
            r#impl: std::ptr::null_mut(),
        };
        let mgr = hew_connmgr_new(
            &raw mut transport,
            None,
            std::ptr::null_mut(),
            std::ptr::null_mut(),
            1,
        );
        let manager = &*mgr;
        let identity = test_node_identity(7);
        let old = ReconnectOwner {
            node_id: identity,
            session_incarnation: 1,
            publication_token: 40,
        };
        manager.claims.0.lock_or_recover().insert(
            identity,
            crate::peer_binding::LiveClaim {
                credential: None,
                route_slot: 7,
                session_incarnation: 2,
                conn_id: 8,
                publication_token: 42,
                state: ClaimState::Published,
                origin: ConnectionOrigin::Dialled,
                published_at: 0,
                commit_order: 0,
                superseding: None,
                predecessor: None,
            },
        );
        assert!(matches!(
            super::super::reconnect::seed_predecessor(manager, &old),
            super::super::reconnect::SeedNext::Wait
        ));
        manager
            .claims
            .0
            .lock_or_recover()
            .get_mut(&identity)
            .unwrap()
            .state = ClaimState::Retired;
        let super::super::reconnect::SeedNext::Reconnect(next) =
            super::super::reconnect::seed_predecessor(manager, &old)
        else {
            panic!("a retired publication is reconnected as its successor");
        };
        assert_eq!(next.session_incarnation, 2);
        assert_eq!(next.publication_token, 42);
        // Once membership retires the identity, the seed dials it afresh.
        let retired = manager.claims.0.lock_or_recover().remove(&identity);
        assert!(matches!(
            super::super::reconnect::seed_predecessor(manager, &old),
            super::super::reconnect::SeedNext::Fresh
        ));
        manager
            .claims
            .0
            .lock_or_recover()
            .insert(identity, retired.expect("claim"));
        manager
            .seed_identities
            .access(|identities| identities.push(identity));
        manager.reconnect_enabled.store(true, Ordering::Release);
        let mut actor = test_actor(8);
        actor.peer_identity = Some(identity);
        actor.reconnect = Some(ReconnectSettings {
            target_addr: "other-address".into(),
            max_retries: 5,
        });
        manager
            .connections
            .access(|connections| connections.push(actor));
        assert!(reconnect_plan(manager, 8).is_none());
        hew_connmgr_free(mgr);
    }
}

#[test]
fn connection_attempt_budget_uses_simulated_time_and_nested_scope_restores_it() {
    crate::run_in_isolated_test_process(
        "connection::tests::reconnect::connection_attempt_budget_uses_simulated_time_and_nested_scope_restores_it",
        "HEW_RECONNECT_DEADLINE_CLOCK_CHILD",
        check_nested_attempt_deadline,
    );
}

fn check_nested_attempt_deadline() {
    use crate::deterministic::{hew_simtime_advance_ms, hew_simtime_disable, hew_simtime_enable};
    use crate::transport::{connection_attempt_remaining, with_connection_attempt_deadline};
    hew_simtime_enable(1_000);
    assert_eq!(connection_attempt_remaining(), None);
    with_connection_attempt_deadline(|| {
        assert_eq!(connection_attempt_remaining(), Some(Duration::from_secs(2)));
        hew_simtime_advance_ms(1_999);
        with_connection_attempt_deadline(|| {
            assert_eq!(
                connection_attempt_remaining(),
                Some(Duration::from_millis(1))
            );
            hew_simtime_advance_ms(1);
            assert_eq!(connection_attempt_remaining(), Some(Duration::ZERO));
        });
        assert_eq!(connection_attempt_remaining(), Some(Duration::ZERO));
    });
    assert_eq!(connection_attempt_remaining(), None);
    hew_simtime_disable();
}
