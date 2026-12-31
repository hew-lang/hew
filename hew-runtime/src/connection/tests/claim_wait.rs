//! Admission waits on reserved `NodeId` claims.

use super::*;
use std::sync::mpsc::{channel, Receiver, Sender};

fn receive_before_backstop<T>(rx: &Receiver<T>) -> T {
    rx.recv_timeout(Duration::from_millis(CLAIM_RESERVE_WAIT_MS / 2))
        .expect("claim event must arrive before the admission backstop")
}

fn before_claim_backstop<T: Send>(f: impl FnOnce() -> T + Send) -> T {
    let (tx, rx) = channel();
    std::thread::scope(|scope| {
        scope.spawn(move || tx.send(f()).expect("claim result receiver"));
        receive_before_backstop(&rx)
    })
}

fn read_reserved_claim(mgr: &HewConnMgr, conn_id: c_int, token: u64, reserved: &Sender<()>) -> u16 {
    // The predicate runs under the claims mutex. Once Reserved is observed,
    // publish or abort can take that mutex only when the reader parks.
    wait_admitted_peer_node_id_for_conn(mgr, conn_id, token, |state| {
        if state == ClaimState::Reserved {
            reserved.send(()).expect("reservation observer");
        }
        state == ClaimState::Published
    })
}

fn resolve_waiting_claim(
    mgr: &HewConnMgr,
    conn_id: c_int,
    token: u64,
    resolve: impl FnOnce(),
) -> u16 {
    let (reserved_tx, reserved_rx) = channel();
    let (result_tx, result_rx) = channel();
    std::thread::scope(|scope| {
        scope.spawn(move || {
            let granted = read_reserved_claim(mgr, conn_id, token, &reserved_tx);
            result_tx.send(granted).expect("claim result receiver");
        });
        receive_before_backstop(&reserved_rx);
        resolve();
        receive_before_backstop(&result_rx)
    })
}

/// Shared scaffold for the admission-window (`Reserved → Published`) gate
/// tests: a manager with one Strict ACTIVE connection whose claim is still
/// `Reserved` by that connection, modelling the reader thread starting
/// before `publish_connection_established` resolves the claim.
fn with_reserved_strict_conn(
    node_id: u16,
    conn_id: c_int,
    token: u64,
    body: impl FnOnce(*mut HewConnMgr),
) {
    with_reserved_claim(node_id, conn_id, token, true, body);
}

/// Admission-window race (the lookup-unresolved CI failure): a control frame
/// arriving while this connection's OWN claim is still `Reserved` must WAIT
/// for the local publication and then be granted — not be dropped. The
/// non-waiting gate denies inside the window (that instant deny permanently
/// lost the peer's one-shot registry-gossip flush); the waiting gate blocks
/// on the claims condvar until `publish_claim` fires and then grants.
#[test]
fn reserved_claim_same_conn_wait_grants_after_publish() {
    with_reserved_strict_conn(5, 30, 77, |mgr| {
        // SAFETY: mgr is live for the whole closure.
        unsafe {
            // Pre-fix behaviour: the non-waiting gate denies mid-window.
            assert_eq!(
                authenticated_peer_node_id_for_conn(&*mgr, 30),
                0,
                "a Reserved claim carries no authority in the non-waiting gate"
            );
            let granted = resolve_waiting_claim(&*mgr, 30, 77, || {
                assert!(publish_claim(&*mgr, 5, 30, 77), "publication must be ours");
            });
            assert_eq!(
                granted, 5,
                "the waiting gate must grant once the local claim publishes"
            );
        }
    });
}

/// Fail-closed half of the admission-window wait: when the mid-window
/// admission ABORTS (install failure), the waiter must wake and deny — the
/// wait never fabricates authority for a connection that was never admitted.
#[test]
fn reserved_claim_same_conn_wait_denies_after_abort() {
    with_reserved_strict_conn(6, 40, 88, |mgr| {
        // SAFETY: mgr is live for the whole closure.
        unsafe {
            let granted = resolve_waiting_claim(&*mgr, 40, 88, || {
                abort_claim(&*mgr, 6, 40, 88, None);
            });
            assert_eq!(
                granted, 0,
                "an aborted admission must deny the waiting gate (fail-closed)"
            );
        }
    });
}

/// The wait applies ONLY to this connection's own in-flight admission: a
/// claim `Reserved` by a DIFFERENT connection (a superseding admission) is
/// denied immediately — no blocking, no authority.
#[test]
fn reserved_claim_other_conn_denied_without_wait() {
    with_reserved_strict_conn(7, 50, 99, |mgr| {
        // SAFETY: mgr is live for the whole closure.
        unsafe {
            // A second Strict ACTIVE conn 51 for the same node id, with NO
            // claim of its own — node 7's claim is Reserved by conn 50.
            let mut other = test_actor(51);
            other.peer_node_id = 7;
            other.state.store(CONN_STATE_ACTIVE, Ordering::Release);
            (&*mgr).connections.access(|conns| conns.push(other));

            let manager = &*mgr;
            assert_eq!(
                before_claim_backstop(|| wait_authenticated_peer_node_id_for_conn(
                    manager, 51, 100
                )),
                0,
                "a claim reserved by another connection must deny immediately"
            );
        }
    });
}

/// Pre-install admission window (the residual lookup-unresolved race):
/// `hew_connmgr_add` spawns the reader thread BEFORE
/// `install_connection_actor`, so a frame can be gated while the claim is
/// `Reserved` by this connection and the connections list does not yet
/// contain the connection at all. The gate must WAIT (keyed on the claim,
/// which reserve placed before the spawn), then grant once the install +
/// publication complete — a connections-list-first gate denies here and
/// permanently drops the peer's one-shot registry-gossip flush.
#[test]
fn reserved_claim_before_install_wait_grants_after_install_and_publish() {
    with_reserved_claim(8, 60, 111, false, |mgr| {
        // SAFETY: mgr is live for the whole closure.
        unsafe {
            let granted = resolve_waiting_claim(&*mgr, 60, 111, || {
                install_strict_conn(&*mgr, 8, 60, 111);
                assert!(publish_claim(&*mgr, 8, 60, 111), "publication must be ours");
            });
            assert_eq!(
                granted, 8,
                "the waiting gate must grant once install + publication complete"
            );
        }
    });
}

/// Fail-closed half of the pre-install window: when the admission aborts
/// before the connection is ever installed, the waiter must wake and deny —
/// the wait never fabricates authority for a connection that was never
/// admitted, installed, or published.
#[test]
fn reserved_claim_before_install_wait_denies_after_abort() {
    with_reserved_claim(9, 70, 122, false, |mgr| {
        // SAFETY: mgr is live for the whole closure.
        unsafe {
            let granted = resolve_waiting_claim(&*mgr, 70, 122, || {
                abort_claim(&*mgr, 9, 70, 122, None);
            });
            assert_eq!(
                granted, 0,
                "an admission aborted pre-install must deny the waiting gate"
            );
        }
    });
}

/// Generation separation on a REUSED transport `conn_id`: the TCP transport
/// recycles slot indices (`store_conn` hands out the first free slot), so a
/// stale reader — one still processing an already-read frame after its
/// connection was removed — can observe a SUCCESSOR admission's claim under
/// the same `conn_id`. The stale reader's gate carries its own (older)
/// publication token and must deny immediately: it never waits on, and
/// never adopts, the successor's authority, whether the successor's claim
/// is still Reserved or already Published.
#[test]
fn stale_token_on_reused_conn_id_denied_without_wait() {
    with_reserved_strict_conn(11, 80, 200, |mgr| {
        // SAFETY: mgr is live for the whole closure.
        unsafe {
            // Successor mid-admission (claim Reserved, token 200): the stale
            // reader (token 150) must deny without consuming the wait budget.
            let manager = &*mgr;
            assert_eq!(
                before_claim_backstop(|| wait_authenticated_peer_node_id_for_conn(
                    manager, 80, 150
                )),
                0,
                "a stale reader must not wait on a successor's Reserved claim"
            );

            // Successor fully admitted (claim Published, token 200): the
            // stale reader still denies; the successor itself grants.
            assert!(
                publish_claim(&*mgr, 11, 80, 200),
                "publication must be ours"
            );
            assert_eq!(
                wait_authenticated_peer_node_id_for_conn(&*mgr, 80, 150),
                0,
                "a stale reader must not adopt a successor's published authority"
            );
            assert_eq!(
                wait_authenticated_peer_node_id_for_conn(&*mgr, 80, 200),
                11,
                "the successor's own gate must grant after its publication"
            );
        }
    });
}

/// Removal must abort a pending reservation before it joins the installed
/// reader. The reader observes its own reservation under the claims mutex.
/// Its denial and the removal must finish before the admission backstop,
/// and a reconnect must find no dangling reservation.
#[test]
fn remove_during_admission_wait_resolves_promptly_and_cleans_claim() {
    with_reserved_claim(12, 90, 300, false, |mgr| {
        // SAFETY: mgr is live for the whole closure.
        unsafe {
            let (reserved_tx, reserved_rx) = channel();
            let (result_tx, result_rx) = channel();
            let waiter = SendConnMgr(mgr);
            let reader = std::thread::spawn(move || {
                let waiter = waiter;
                // SAFETY: the manager outlives the join hew_connmgr_remove
                // performs on this thread.
                let granted = read_reserved_claim(&*waiter.0, 90, 300, &reserved_tx);
                result_tx.send(granted).expect("reader result");
            });

            // Install the actor with the parked thread as its REAL reader
            // handle, exactly what hew_connmgr_remove must join.
            let mut actor = test_actor(90);
            actor.peer_node_id = 12;
            actor.peer_identity = Some(test_node_identity(12));
            actor.peer_session_incarnation = 1;
            actor.publication_token = 300;
            actor.state.store(CONN_STATE_ACTIVE, Ordering::Release);
            actor.reader_handle = Some(reader);
            (*mgr).connections.access(|conns| conns.push(actor));

            receive_before_backstop(&reserved_rx);
            let remover = SendConnMgr(mgr);
            let status = before_claim_backstop(move || {
                let remover = remover;
                hew_connmgr_remove(remover.0, 90)
            });
            assert_eq!(status, 0, "remove must succeed");
            let granted = result_rx.try_recv().expect("remove must join the reader");
            assert_eq!(
                granted, 0,
                "removal aborting the reservation must deny the waiting gate"
            );
            let (lock, _condvar) = &(*mgr).claims;
            assert!(
                lock.lock_or_recover()
                    .get(&test_node_identity(12))
                    .is_none(),
                "the aborted reservation must leave no dangling claim"
            );
        }
    });
}

/// The remove-side abort restores the same-credential claim this admission
/// superseded: when a reconnect's admission is removed before its
/// publication, the PREVIOUS owner's `Published` claim returns to the map
/// — authority falls back to the still-live prior connection instead of
/// evaporating.
#[test]
fn remove_before_publication_restores_superseded_claim() {
    with_reserved_claim(13, 95, 400, true, |mgr| {
        // SAFETY: mgr is live for the whole closure.
        unsafe {
            // The original connection 95 is fully admitted (Published).
            assert!(publish_claim(&*mgr, 13, 95, 400), "original must publish");

            // A same-credential reconnect (conn 96) reserves, superseding
            // the published claim, and installs — but is removed before
            // `publish_connection_established` runs.
            let superseded = match reserve_claim(&*mgr, 13, None, 96, 500) {
                ClaimReservation::Reserved { superseded, .. } => {
                    superseded.expect("reconnect must supersede the published claim")
                }
                ClaimReservation::Yielded(_) => panic!("no crossing dial in this test"),
                ClaimReservation::Rejected(detail) => {
                    panic!("same-credential reconnect must reserve: {detail}")
                }
            };
            install_strict_conn(&*mgr, 13, 96, 500);
            (*mgr).connections.access(|conns| {
                let conn = conns
                    .iter_mut()
                    .find(|c| c.conn_id == 96)
                    .expect("reconnect actor installed");
                *conn.superseded_claim.lock_or_recover() = Some(superseded);
            });

            assert_eq!(hew_connmgr_remove(mgr, 96), 0, "remove must succeed");

            let (lock, _condvar) = &(*mgr).claims;
            let guard = lock.lock_or_recover();
            let restored = guard
                .get(&test_node_identity(13))
                .expect("superseded claim must be restored");
            assert_eq!(
                restored.conn_id, 95,
                "restored claim owner is the original conn"
            );
            assert_eq!(restored.publication_token, 400);
            assert_eq!(restored.state, ClaimState::Published);
        }
    });
}

/// A replaced connection that drops while its replacement is still reserved
/// comes back retired when the replacement aborts, so the seed supervisor
/// dials a successor. Counterfactual: the abort restored the dead
/// connection's claim as published, and the seed waited on it forever.
/// [`remove_before_publication_restores_superseded_claim`] is the control:
/// a replaced connection that stays up gets its published claim back.
#[test]
fn abort_after_replaced_connection_dropped_restores_it_retired() {
    with_reserved_claim(17, 95, 400, true, |mgr| {
        // SAFETY: mgr is live for the whole closure.
        unsafe {
            assert!(publish_claim(&*mgr, 17, 95, 400), "original must publish");
            let superseded = match reserve_claim(&*mgr, 17, None, 96, 500) {
                ClaimReservation::Reserved { superseded, .. } => {
                    superseded.expect("reconnect must supersede the published claim")
                }
                ClaimReservation::Yielded(_) => panic!("no crossing dial in this test"),
                ClaimReservation::Rejected(detail) => {
                    panic!("same-credential reconnect must reserve: {detail}")
                }
            };
            // The original connection drops while the replacement is
            // provisional, then the replacement fails to settle.
            assert_eq!(hew_connmgr_remove(mgr, 95), 0, "remove must succeed");
            abort_claim(&*mgr, 17, 96, 500, Some(superseded));

            let owner = super::super::ReconnectOwner {
                node_id: test_node_identity(17),
                session_incarnation: 1,
                publication_token: 400,
            };
            let super::super::reconnect::SeedNext::Reconnect(next) =
                super::super::reconnect::seed_predecessor(&*mgr, &owner)
            else {
                panic!("the seed must reconnect a dropped connection's successor");
            };
            assert_eq!(next.session_incarnation, 1);
            assert_eq!(next.publication_token, 400);
        }
    });
}

/// A connection's monitor/link retirement fan-out must honour
/// the publication token. `retire_connection_publication` fires
/// `fan_out_monitor_lost_for_publication` (arming `MonitorLost` for pending
/// cross-node watchers owned by that publication) ONLY when the retiring connection is the
/// current publication owner. A superseded connection — one whose claim was
/// overwritten by a same-credential reconnect while the peer stays live under
/// the newer claim — retires nothing and must NOT drive the loss fan-out: the
/// peer is still reachable through its healthy replacement, so a `MonitorLost`
/// there is a false loss.
///
/// This drives `retire_connection_publication` directly against a registered
/// watcher — the observation point is connection-level (a superseded vs owning
/// retire of ONE peer's claim), which the §14 `sim_transport_property` harness
/// cannot express because it is transport-seam-only and brings up no `HewNode`.
/// A non-owner retire leaves the watcher pending; the subsequent owner retire
/// arms it, proving the gate discriminates on ownership, not merely that the
/// fan-out can fire.
#[test]
fn retire_fans_out_monitor_lost_only_for_the_owning_connection() {
    let _rt_guard = crate::runtime_test_guard();
    let rt = crate::runtime::rt_current_opt().expect("test guard installs a runtime");
    let peer: u16 = 42;
    let target = test_location(peer, 7);
    rt.monitors.insert_admitted_observation(
        1,
        target,
        crate::monitor::WatcherAction::Monitor {
            watcher_actor_id: 999,
        },
        crate::monitor::ObservationAuthority {
            grant: 1,
            publication: 400,
            watcher: test_location(43, 8),
        },
        None,
    );

    with_reserved_claim(peer, 95, 400, true, |mgr| {
        // SAFETY: mgr is live for the whole closure.
        unsafe {
            assert!(
                publish_claim(&*mgr, peer, 95, 400),
                "the owning connection's claim must publish"
            );
            let publication_sync = Arc::new(Mutex::new(()));

            // A superseded (non-owner) retire: `retire_claim` denies, so the
            // fan-out never runs and the watcher stays pending.
            retire_connection_publication(&*mgr, peer, 96, 500, &publication_sync);
            assert_eq!(
                rt.monitors.pending_observation_count(),
                1,
                "a superseded (non-owner) connection's retire must NOT fan out \
                 MonitorLost while the peer is live under a newer claim"
            );

            // The owning connection's retire: `retire_claim` grants, so the
            // fan-out arms the pending watcher with MonitorLost.
            retire_connection_publication(&*mgr, peer, 95, 400, &publication_sync);
            assert_eq!(
                rt.monitors.pending_observation_count(),
                0,
                "the owning connection's retire must fan out MonitorLost"
            );
        }
    });
}

/// Publish the installed connection `conn_id` to `peer` at session 1 through
/// the real publication path, which stages the member ALIVE.
unsafe fn publish_installed(
    mgr: &HewConnMgr,
    peer: u16,
    conn_id: c_int,
    token: u64,
    superseded: Option<crate::peer_binding::LiveClaim>,
) {
    let (sync, removed) = mgr.connections.access(|connections| {
        let connection = connections
            .iter()
            .find(|connection| connection.conn_id == conn_id)
            .expect("connection installed");
        (
            Arc::clone(&connection.publication_sync),
            Arc::clone(&connection.publication_removed),
        )
    });
    publish_connection_established(mgr, peer, conn_id, 0, token, &sync, &removed, superseded);
}

/// A connection manager on a cluster whose detector holds a dropped peer as
/// suspected, with a transport that records every frame sent.
pub(super) struct SuspicionRig {
    pub(super) mgr: *mut HewConnMgr,
    cluster: *mut crate::cluster::HewCluster,
    transport: *mut HewTransport,
    sends: *mut Mutex<Vec<(c_int, Vec<u8>)>>,
    _ops: Box<crate::transport::HewTransportOps>,
}

impl SuspicionRig {
    /// Publish `peer` on conn 95 (token 400) at session 1 and admit a
    /// monitor of one of its actors owned by that publication.
    pub(super) fn with_published_monitor(peer: u16) -> Self {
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
        let transport = Box::into_raw(Box::new(HewTransport {
            ops: &raw const *ops,
            r#impl: sends.cast(),
        }));
        let cfg = crate::cluster::ClusterConfig {
            local_node_id: 1,
            ..crate::cluster::ClusterConfig::default()
        };
        // SAFETY: cfg is valid for the call.
        let cluster = unsafe { crate::cluster::hew_cluster_new(&raw const cfg) };
        assert!(!cluster.is_null());
        // SAFETY: the rig owns the transport and cluster until it drops.
        let mgr = unsafe { hew_connmgr_new(transport, None, std::ptr::null_mut(), cluster, 1) };
        assert!(!mgr.is_null());
        // SAFETY: the manager and cluster were created above and live until drop.
        unsafe {
            install_strict_conn(&*mgr, peer, 95, 400);
            test_reserve_unverified(&*mgr, peer, 95, 400);
            publish_installed(&*mgr, peer, 95, 400, None);
            (*cluster).set_detector_driven(true);
        }
        let rt = crate::runtime::rt_current_opt().expect("the scheduler installs a runtime");
        rt.monitors.insert_admitted_observation(
            1,
            test_location(peer, 7),
            crate::monitor::WatcherAction::Monitor {
                watcher_actor_id: 999,
            },
            crate::monitor::ObservationAuthority {
                grant: 1,
                publication: 400,
                watcher: test_location(43, 8),
            },
            None,
        );
        Self {
            mgr,
            cluster,
            transport,
            sends,
            _ops: ops,
        }
    }

    /// The control frames of `kind` sent so far.
    pub(super) fn sent(&self, kind: u64) -> Vec<ControlFrame> {
        // SAFETY: the rig owns the send log.
        unsafe { &*self.sends }
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .iter()
            .filter_map(|(_, bytes)| match decode_wire_frame(bytes) {
                Ok(WireFrame::Control(control)) if control.ctrl_kind == kind => Some(control),
                _ => None,
            })
            .collect()
    }

    /// Monitor registrations sent on `conn`.
    fn monitor_reqs(&self, conn: c_int) -> usize {
        // SAFETY: the rig owns the send log.
        unsafe { &*self.sends }
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .iter()
            .filter(|(conn_id, bytes)| {
                *conn_id == conn
                    && matches!(
                        decode_wire_frame(bytes),
                        Ok(WireFrame::Control(control))
                            if control.ctrl_kind == crate::envelope::CTRL_MONITOR_REQ
                    )
            })
            .count()
    }

    /// Whether a monitor registration goes out on `conn`. Resumed
    /// registrations run on scheduler workers, so this waits for one.
    fn registers_monitor_on(&self, conn: c_int) -> bool {
        let deadline = std::time::Instant::now() + Duration::from_secs(10);
        loop {
            if self.monitor_reqs(conn) > 0 {
                return true;
            }
            if std::time::Instant::now() >= deadline {
                return false;
            }
            std::thread::sleep(Duration::from_millis(1));
        }
    }

    /// Admit `conn` (token `token`) for `peer` at session 1, replacing the
    /// current claim.
    fn reconnect(mgr: &HewConnMgr, peer: u16, conn: c_int, token: u64) {
        install_strict_conn(mgr, peer, conn, token);
        let superseded = test_reserve_unverified(mgr, peer, conn, token);
        // SAFETY: the connection was installed above on the live manager.
        unsafe { publish_installed(mgr, peer, conn, token, superseded) };
    }

    /// Remove conn 95, running `during` just after its claim retires and
    /// before it holds its observations.
    fn drop_original_with(&self, during: impl Fn(&HewConnMgr) + Send + Sync + 'static) {
        use super::super::admission_script::{self, Point};
        let manager = self.mgr as usize;
        let hook: admission_script::Hook = Arc::new(move |point, _| {
            if point == Point::Retired(95) {
                // SAFETY: the manager outlives the installed script.
                during(unsafe { &*(manager as *const HewConnMgr) });
            }
        });
        let script = admission_script::install(&[(self.mgr.cast_const(), hook)]);
        // SAFETY: the rig owns the live manager.
        let removed = unsafe { hew_connmgr_remove(self.mgr, 95) };
        assert_eq!(removed, 0, "remove must succeed");
        drop(script);
    }
}

impl Drop for SuspicionRig {
    fn drop(&mut self) {
        // SAFETY: the rig owns every pointer, and nothing else uses them now.
        unsafe {
            hew_connmgr_free(self.mgr);
            crate::cluster::hew_cluster_free(self.cluster);
            drop(Box::from_raw(self.transport));
            drop(Box::from_raw(self.sends));
        }
    }
}

/// The peer reconnects at the same session after its old connection retired
/// its claim but before that connection held its observations. The
/// replacement found nothing held to resume, so the retiring connection hands
/// what it holds to the replacement, which registers it with the peer again.
/// Counterfactual: the observation stayed held under the dead connection, so
/// the target's termination never reached the watcher while the replacement
/// stayed up.
#[test]
fn reconnect_before_retirement_holds_resumes_observations_on_the_successor() {
    // Workers run the resumed registration once its exchange settles, which
    // releases it; shutdown runs what is still queued.
    let _scheduler = crate::scheduler::RealSchedulerForTest::install();
    let rt = crate::runtime::rt_current_opt().expect("the scheduler installs a runtime");
    let peer: u16 = 44;
    let rig = SuspicionRig::with_published_monitor(peer);
    // SAFETY: the rig keeps the manager live.
    unsafe {
        rig.drop_original_with(move |mgr| SuspicionRig::reconnect(mgr, peer, 96, 500));
        assert!(
            rt.monitors
                .resume_held_owner(test_node_identity(peer), 1, 0)
                .is_empty(),
            "no observation may stay held under the retired connection"
        );
        assert!(
            rig.registers_monitor_on(96),
            "the replacement must register the held monitor with the peer again"
        );
        // The replacement drops before the peer answers, which settles the
        // registration in flight.
        assert_eq!(hew_connmgr_remove(rig.mgr, 96), 0, "remove must succeed");
    }
}

/// The retiring connection reads a published successor, which then drops
/// and retires completely before the hand-over reaches it. The successor's
/// retirement already held its own publication, so the hand-over must leave
/// everything held, and the next connection of the session registers the
/// monitor. Counterfactual: the hand-over resumed onto the dead successor,
/// took its hold with it and lost the registration on the closed connection,
/// so the monitor was neither held nor registered and never came back.
/// [`a_successor_that_drops_before_any_hand_over_leaves_the_monitor_held`] is
/// the control.
#[test]
fn a_hand_over_onto_a_successor_that_already_dropped_leaves_the_monitor_held() {
    let _scheduler = crate::scheduler::RealSchedulerForTest::install();
    let peer: u16 = 44;
    let identity = test_node_identity(peer);
    let rig = SuspicionRig::with_published_monitor(peer);
    // SAFETY: the rig keeps the manager live.
    unsafe {
        let manager = rig.mgr as usize;
        rig.drop_original_with(move |mgr| {
            SuspicionRig::reconnect(mgr, peer, 96, 500);
            // The original holds and reads conn 96 as its successor ...
            crate::hew_node::hold_observations_for_publication(identity, 1, 400);
            // ... conn 96 drops and retires completely ...
            assert_eq!(hew_connmgr_remove(manager as *mut HewConnMgr, 96), 0);
            // ... and only then does the hand-over run.
            crate::hew_node::resume_held_observations(mgr, identity, 1, 96, 500);
        });
        SuspicionRig::reconnect(&*rig.mgr, peer, 97, 600);
        assert!(
            rig.registers_monitor_on(97),
            "the monitor held through two drops must register on the next connection"
        );
        assert_eq!(hew_connmgr_remove(rig.mgr, 97), 0);
    }
}

/// Control for
/// [`a_hand_over_onto_a_successor_that_already_dropped_leaves_the_monitor_held`]:
/// without the late hand-over, the monitor stays held through both drops and
/// registers on the next connection.
#[test]
fn a_successor_that_drops_before_any_hand_over_leaves_the_monitor_held() {
    let _scheduler = crate::scheduler::RealSchedulerForTest::install();
    let peer: u16 = 44;
    let identity = test_node_identity(peer);
    let rig = SuspicionRig::with_published_monitor(peer);
    // SAFETY: the rig keeps the manager live.
    unsafe {
        let manager = rig.mgr as usize;
        rig.drop_original_with(move |mgr| {
            SuspicionRig::reconnect(mgr, peer, 96, 500);
            crate::hew_node::hold_observations_for_publication(identity, 1, 400);
            assert_eq!(hew_connmgr_remove(manager as *mut HewConnMgr, 96), 0);
        });
        SuspicionRig::reconnect(&*rig.mgr, peer, 97, 600);
        assert!(
            rig.registers_monitor_on(97),
            "the monitor held through two drops must register on the next connection"
        );
        assert_eq!(hew_connmgr_remove(rig.mgr, 97), 0);
    }
}

/// The retiring connection hands its observations to the successor, and the
/// successor's own resume then runs late against the same hold: the peer
/// receives exactly one registration.
#[test]
fn a_late_successor_resume_after_the_hand_over_registers_the_monitor_once() {
    let _scheduler = crate::scheduler::RealSchedulerForTest::install();
    let peer: u16 = 45;
    let identity = test_node_identity(peer);
    let rig = SuspicionRig::with_published_monitor(peer);
    // SAFETY: the rig keeps the manager live.
    unsafe {
        rig.drop_original_with(move |mgr| SuspicionRig::reconnect(mgr, peer, 96, 500));
        crate::hew_node::resume_held_observations(&*rig.mgr, identity, 1, 96, 500);
        assert!(
            rig.registers_monitor_on(96),
            "the monitor registers on conn 96"
        );
        // Removal waits for every claimed send, so the count is final.
        assert_eq!(hew_connmgr_remove(rig.mgr, 96), 0);
        assert_eq!(rig.monitor_reqs(96), 1, "exactly one registration");
    }
}

/// A replaced connection drops while its replacement is still reserved, and
/// the replacement then publishes: the observations move to the replacement
/// even though the replaced connection's retirement found nothing to retire.
#[test]
fn a_replaced_connection_that_drops_before_its_replacement_publishes_hands_over_its_monitor() {
    let _scheduler = crate::scheduler::RealSchedulerForTest::install();
    let peer: u16 = 46;
    let rig = SuspicionRig::with_published_monitor(peer);
    // SAFETY: the rig keeps the manager live.
    unsafe {
        let mgr = rig.mgr;
        install_strict_conn(&*mgr, peer, 96, 500);
        let superseded = test_reserve_unverified(&*mgr, peer, 96, 500);
        assert_eq!(hew_connmgr_remove(mgr, 95), 0);
        publish_installed(&*mgr, peer, 96, 500, superseded);
        assert!(
            rig.registers_monitor_on(96),
            "the monitor registers on conn 96"
        );
        let claim = (*mgr)
            .claims
            .0
            .lock_or_recover()
            .get(&test_node_identity(peer))
            .cloned()
            .expect("conn 96 holds the claim");
        assert_eq!((claim.conn_id, claim.state), (96, ClaimState::Published));
        assert_eq!(hew_connmgr_remove(mgr, 96), 0);
    }
}

/// A replaced connection drops while a replacement at a new session is
/// reserved, and the replacement aborts: the old session comes back retired,
/// not published, and may still reconnect.
#[test]
fn abort_of_a_new_session_after_the_replaced_connection_dropped_restores_it_retired() {
    with_reserved_claim(18, 95, 400, true, |mgr| {
        // SAFETY: mgr is live for the whole closure.
        unsafe {
            assert!(publish_claim(&*mgr, 18, 95, 400), "original must publish");
            let superseded = match reserve_identity_claim(
                &*mgr,
                test_node_identity(18),
                18,
                2,
                None,
                96,
                500,
                None,
                TEST_ADMISSION,
                Commit::Initiator(0),
            ) {
                ClaimReservation::Reserved { superseded, .. } => {
                    superseded.expect("the new session must supersede the published claim")
                }
                ClaimReservation::Yielded(_) => panic!("no crossing dial in this test"),
                ClaimReservation::Rejected(detail) => panic!("rejected: {detail}"),
            };
            assert_eq!(hew_connmgr_remove(mgr, 95), 0, "remove must succeed");
            abort_identity_claim(&*mgr, test_node_identity(18), 96, 500, Some(superseded));
            let claim = (*mgr)
                .claims
                .0
                .lock_or_recover()
                .get(&test_node_identity(18))
                .cloned()
                .expect("the old session's claim is restored");
            assert_eq!(
                (
                    claim.conn_id,
                    claim.publication_token,
                    claim.session_incarnation,
                    claim.state
                ),
                (95, 400, 1, ClaimState::Retired)
            );
            assert!(matches!(
                reserve_claim(&*mgr, 18, None, 97, 600),
                ClaimReservation::Reserved { .. }
            ));
        }
    });
}
