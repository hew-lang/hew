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
/// denied immediately — no blocking, no authority (D3 point 2 preserved).
#[test]
fn reserved_claim_other_conn_denied_without_wait() {
    with_reserved_strict_conn(7, 50, 99, |mgr| {
        // SAFETY: mgr is live for the whole closure.
        unsafe {
            // A second Strict ACTIVE conn 51 for the same node id, with NO
            // claim of its own — node 7's claim is Reserved by conn 50.
            let mut other = test_actor(51);
            other.peer_node_id = 7;
            other.posture = crate::peer_binding::Posture::Strict;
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
            actor.posture = crate::peer_binding::Posture::Strict;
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
/// superseded (D3): when a reconnect's admission is removed before its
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

/// Issue #2655: a connection's monitor/link retirement fan-out must honour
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
