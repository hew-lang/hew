//! `NodeId` claim reserve, publish, abort and retire lifecycle.

use super::*;

/// The publication token is the discriminator that makes
/// `(conn_id, publication_token)` an exact identity for one admission, and
/// transport `conn_id`s are recycled. A wrapping counter would eventually
/// reissue a token a paused teardown or supersede is still holding, and
/// that stale operation would then match an unrelated successor on the same
/// recycled id. So the generator must never reissue: it saturates and
/// refuses instead of wrapping, and the admission that cannot get a token
/// fails closed rather than proceeding with an ambiguous one.
///
/// Counterfactual: with the bare `fetch_add` back, the call at saturation
/// returns `Some(u64::MAX)` and the one after it hands out `0` again —
/// both assertions below fail.
#[test]
fn the_publication_token_never_wraps_back_onto_a_live_token() {
    let (mgr_ptr, transport) = claim_test_mgr();
    // SAFETY: the manager is live until `free_claim_test_mgr` below.
    let mgr = unsafe { &*mgr_ptr };

    let first = next_publication_token(mgr).expect("a fresh manager must issue a token");
    let second = next_publication_token(mgr).expect("a fresh manager must issue a token");
    assert!(
        second > first && first > 0,
        "tokens must be strictly increasing and never zero, got {first} then {second}"
    );

    // Park the generator at the end of the space.
    mgr.next_publication_token
        .store(u64::MAX, Ordering::Relaxed);
    assert_eq!(
        next_publication_token(mgr),
        None,
        "an exhausted generator must refuse rather than wrap"
    );
    assert_eq!(
        mgr.next_publication_token.load(Ordering::Relaxed),
        u64::MAX,
        "a refused issue must not advance the counter past the end"
    );
    assert_eq!(
        next_publication_token(mgr),
        None,
        "an exhausted generator must stay exhausted"
    );

    free_claim_test_mgr(mgr_ptr, transport);
}

// ---- NodeId claim state machine ----------------------------------------

/// Build a minimal manager for claim-machine unit tests: a stub transport
/// with all-`None` ops (its `close_conn` is a no-op) and no routing/cluster.
/// The claim helpers only touch `mgr.claims`, so this isolates the state
/// machine from routing/cluster side effects.
fn claim_test_mgr() -> (*mut HewConnMgr, *mut HewTransport) {
    let transport = Box::into_raw(Box::new(HewTransport {
        ops: std::ptr::null(),
        r#impl: std::ptr::null_mut(),
    }));
    // SAFETY: transport is a freshly-boxed valid pointer; routing/cluster null
    // is accepted by hew_connmgr_new.
    let mgr = unsafe {
        hew_connmgr_new(
            transport,
            None,
            std::ptr::null_mut(),
            std::ptr::null_mut(),
            1,
        )
    };
    assert!(!mgr.is_null());
    (mgr, transport)
}

fn free_claim_test_mgr(mgr: *mut HewConnMgr, transport: *mut HewTransport) {
    // SAFETY: both pointers were allocated in claim_test_mgr and are not
    // referenced after this call.
    unsafe {
        hew_connmgr_free(mgr);
        drop(Box::from_raw(transport));
    }
}

fn claim_snapshot(mgr: &HewConnMgr, node_id: u16) -> Option<LiveClaim> {
    mgr.claims
        .0
        .lock_or_recover()
        .get(&test_node_identity(node_id))
        .cloned()
}

#[test]
fn claim_reserve_publish_retire_exact_owner_lifecycle() {
    let (mgr_ptr, transport) = claim_test_mgr();
    // SAFETY: mgr_ptr is live until free below.
    let mgr = unsafe { &*mgr_ptr };
    let cred = Some(PeerCredential::Signer(crate::node_signer::test_public(7)));

    match reserve_claim(mgr, 42, cred.as_ref(), 100, 1) {
        ClaimReservation::Reserved { superseded, .. } => assert!(superseded.is_none()),
        ClaimReservation::Yielded(_) => panic!("no crossing dial in this test"),
        ClaimReservation::Rejected(d) => panic!("fresh reserve rejected: {d}"),
    }
    let reserved = claim_snapshot(mgr, 42).expect("claim should exist after reserve");
    assert_eq!(reserved.state, ClaimState::Reserved);
    assert_eq!(reserved.conn_id, 100);

    assert!(publish_claim(mgr, 42, 100, 1), "exact owner should publish");
    assert_eq!(
        claim_snapshot(mgr, 42).expect("claim persists").state,
        ClaimState::Published
    );

    assert!(retire_claim(mgr, 42, 100, 1), "exact owner should retire");
    assert_eq!(
        claim_snapshot(mgr, 42)
            .expect("retired claim remains as a replay fence")
            .state,
        ClaimState::Retired
    );
    free_claim_test_mgr(mgr_ptr, transport);
}

#[test]
fn retired_identity_claim_rejects_lower_session_and_allows_reconnect() {
    let (mgr_ptr, transport) = claim_test_mgr();
    // SAFETY: mgr_ptr is live until free below.
    let mgr = unsafe { &*mgr_ptr };
    let identity = test_node_identity(42);

    assert!(matches!(
        reserve_identity_claim(
            mgr,
            identity,
            42,
            7,
            None,
            100,
            1,
            None,
            TEST_ADMISSION,
            Commit::Initiator(0)
        ),
        ClaimReservation::Reserved {
            superseded: None,
            ..
        }
    ));
    assert!(publish_identity_claim(mgr, identity, 100, 1));
    assert!(retire_identity_claim(mgr, identity, 100, 1));

    assert!(matches!(
        reserve_identity_claim(
            mgr,
            identity,
            42,
            6,
            None,
            200,
            2,
            None,
            TEST_ADMISSION,
            Commit::Initiator(0)
        ),
        ClaimReservation::Rejected(_)
    ));

    let equal_superseded = match reserve_identity_claim(
        mgr,
        identity,
        42,
        7,
        None,
        200,
        2,
        None,
        TEST_ADMISSION,
        Commit::Initiator(0),
    ) {
        ClaimReservation::Reserved {
            superseded: Some(retired),
            ..
        } => retired,
        ClaimReservation::Reserved {
            superseded: None, ..
        } => {
            panic!("equal-session reconnect must retain the retired fence")
        }
        ClaimReservation::Yielded(_) => panic!("no crossing dial in this test"),
        ClaimReservation::Rejected(detail) => {
            panic!("equal-session reconnect must be admitted: {detail}")
        }
    };
    assert_eq!(equal_superseded.state, ClaimState::Retired);
    abort_identity_claim(mgr, identity, 200, 2, Some(equal_superseded));

    assert!(matches!(
        reserve_identity_claim(
            mgr,
            identity,
            42,
            8,
            None,
            300,
            3,
            None,
            TEST_ADMISSION,
            Commit::Initiator(0)
        ),
        ClaimReservation::Reserved {
            superseded: Some(LiveClaim {
                state: ClaimState::Retired,
                ..
            }),
            ..
        }
    ));

    free_claim_test_mgr(mgr_ptr, transport);
}

#[test]
fn claim_reserve_rejects_different_credential_over_published() {
    let (mgr_ptr, transport) = claim_test_mgr();
    // SAFETY: mgr_ptr live until free.
    let mgr = unsafe { &*mgr_ptr };
    let cred_a = Some(PeerCredential::Signer(crate::node_signer::test_public(
        0xAA,
    )));
    let cred_b = Some(PeerCredential::Signer(crate::node_signer::test_public(
        0xBB,
    )));

    // A owns 42, Published.
    assert!(matches!(
        reserve_claim(mgr, 42, cred_a.as_ref(), 100, 1),
        ClaimReservation::Reserved { .. }
    ));
    assert!(publish_claim(mgr, 42, 100, 1));

    // B presents a different credential for the same NodeId ⇒ reject.
    match reserve_claim(mgr, 42, cred_b.as_ref(), 200, 2) {
        ClaimReservation::Yielded(_) => panic!("no crossing dial in this test"),
        ClaimReservation::Rejected(detail) => {
            assert!(detail.contains("another credential"), "detail: {detail}");
        }
        ClaimReservation::Reserved { .. } => {
            panic!("different-credential reserve must be rejected fail-closed")
        }
    }
    // A's claim is untouched.
    let still = claim_snapshot(mgr, 42).expect("A's claim persists");
    assert_eq!(still.conn_id, 100);
    assert_eq!(still.publication_token, 1);
    assert_eq!(still.state, ClaimState::Published);
    assert_eq!(still.credential, cred_a);
    free_claim_test_mgr(mgr_ptr, transport);
}

#[test]
fn claim_reserve_supersedes_same_credential_and_abort_restores_it() {
    let (mgr_ptr, transport) = claim_test_mgr();
    // SAFETY: mgr_ptr live until free.
    let mgr = unsafe { &*mgr_ptr };
    let cred = Some(PeerCredential::Signer(crate::node_signer::test_public(
        0xCC,
    )));

    assert!(matches!(
        reserve_claim(mgr, 42, cred.as_ref(), 100, 1),
        ClaimReservation::Reserved { .. }
    ));
    assert!(publish_claim(mgr, 42, 100, 1));

    // Same-credential reconnect supersedes the live Published claim.
    let superseded = match reserve_claim(mgr, 42, cred.as_ref(), 200, 2) {
        ClaimReservation::Reserved { superseded, .. } => {
            superseded.expect("same-credential reconnect supersedes the old claim")
        }
        ClaimReservation::Yielded(_) => panic!("no crossing dial in this test"),
        ClaimReservation::Rejected(d) => panic!("same-credential reconnect rejected: {d}"),
    };
    assert_eq!(superseded.conn_id, 100);
    assert_eq!(superseded.state, ClaimState::Published);
    // Map now holds the new Reserved claim.
    let mid = claim_snapshot(mgr, 42).expect("new reservation present");
    assert_eq!(mid.conn_id, 200);
    assert_eq!(mid.state, ClaimState::Reserved);

    // Aborting the replacement restores the superseded Published claim —
    // never orphans it.
    abort_claim(mgr, 42, 200, 2, Some(superseded));
    let restored = claim_snapshot(mgr, 42).expect("superseded claim restored");
    assert_eq!(restored.conn_id, 100);
    assert_eq!(restored.state, ClaimState::Published);
    free_claim_test_mgr(mgr_ptr, transport);
}

#[test]
fn claim_abort_removes_fresh_reservation() {
    let (mgr_ptr, transport) = claim_test_mgr();
    // SAFETY: mgr_ptr live until free.
    let mgr = unsafe { &*mgr_ptr };
    assert!(matches!(
        reserve_claim(mgr, 7, None, 300, 5),
        ClaimReservation::Reserved { .. }
    ));
    abort_claim(mgr, 7, 300, 5, None);
    assert!(
        claim_snapshot(mgr, 7).is_none(),
        "aborting a fresh reservation leaves the map empty"
    );
    free_claim_test_mgr(mgr_ptr, transport);
}

#[test]
fn claim_retire_non_owner_removes_nothing() {
    let (mgr_ptr, transport) = claim_test_mgr();
    // SAFETY: mgr_ptr live until free.
    let mgr = unsafe { &*mgr_ptr };
    assert!(matches!(
        reserve_claim(mgr, 9, None, 100, 1),
        ClaimReservation::Reserved { .. }
    ));
    assert!(publish_claim(mgr, 9, 100, 1));
    // A different conn/token retires nothing and reports "not owner".
    assert!(!retire_claim(mgr, 9, 999, 42), "non-owner must not retire");
    assert!(
        claim_snapshot(mgr, 9).is_some(),
        "non-owner retire leaves the claim intact"
    );
    // The real owner retires.
    assert!(retire_claim(mgr, 9, 100, 1));
    assert_eq!(
        claim_snapshot(mgr, 9)
            .expect("retired claim remains as a replay fence")
            .state,
        ClaimState::Retired
    );
    free_claim_test_mgr(mgr_ptr, transport);
}

#[test]
fn claim_publish_aborts_when_superseded_in_reserve_window() {
    let (mgr_ptr, transport) = claim_test_mgr();
    // SAFETY: mgr_ptr live until free.
    let mgr = unsafe { &*mgr_ptr };
    let cred = Some(PeerCredential::Signer(crate::node_signer::test_public(
        0xDD,
    )));

    // A reserves + publishes.
    assert!(matches!(
        reserve_claim(mgr, 42, cred.as_ref(), 100, 1),
        ClaimReservation::Reserved { .. }
    ));
    assert!(publish_claim(mgr, 42, 100, 1));

    // A2 supersedes (same credential) → map owner is now A2's reservation.
    assert!(matches!(
        reserve_claim(mgr, 42, cred.as_ref(), 200, 2),
        ClaimReservation::Reserved { .. }
    ));

    // A's (late) publish must abort — it is no longer the map owner.
    assert!(
        !publish_claim(mgr, 42, 100, 1),
        "a superseded connection's publish must abort"
    );
    // A2 still owns the reservation, still Reserved (its own publish pending).
    let owner = claim_snapshot(mgr, 42).expect("A2 reservation present");
    assert_eq!(owner.conn_id, 200);
    assert_eq!(owner.state, ClaimState::Reserved);
    free_claim_test_mgr(mgr_ptr, transport);
}

#[test]
fn claim_reserve_waits_on_reserved_then_checks_predecessor() {
    use std::sync::atomic::{AtomicBool, Ordering};
    for publish_successor in [false, true] {
        let (mgr_ptr, transport) = claim_test_mgr();
        // SAFETY: the manager stays live until the waiter is joined below.
        let mgr = unsafe { &*mgr_ptr };
        assert!(matches!(
            reserve_claim(mgr, 42, None, 90, 90),
            ClaimReservation::Reserved { .. }
        ));
        assert!(publish_claim(mgr, 42, 90, 90));
        assert!(retire_claim(mgr, 42, 90, 90));
        let predecessor = ReconnectOwner {
            node_id: test_node_identity(42),
            session_incarnation: 1,
            publication_token: 90,
        };
        let ClaimReservation::Reserved { superseded, .. } = reserve_claim(mgr, 42, None, 100, 100)
        else {
            panic!("provisional successor must reserve the retired claim");
        };

        let mgr_addr = mgr_ptr as usize;
        let returned = Arc::new(AtomicBool::new(false));
        let returned_thread = Arc::clone(&returned);
        let waiter = std::thread::spawn(move || {
            // SAFETY: the test joins this thread before freeing the manager.
            let mgr = unsafe { &*(mgr_addr as *mut HewConnMgr) };
            let outcome = reserve_identity_claim(
                mgr,
                predecessor.node_id,
                42,
                1,
                None,
                200,
                200,
                Some(&predecessor),
                TEST_ADMISSION,
                Commit::Initiator(0),
            );
            returned_thread.store(true, Ordering::Release);
            matches!(outcome, ClaimReservation::Reserved { .. })
        });

        // The guarded retry must wait for the provisional admission's outcome.
        std::thread::sleep(std::time::Duration::from_millis(100));
        let blocked_until_resolution = !returned.load(Ordering::Acquire);
        if publish_successor {
            assert!(publish_claim(mgr, 42, 100, 100));
        } else {
            abort_claim(mgr, 42, 100, 100, superseded);
        }
        let reserved = waiter.join().expect("retry waiter must not panic");
        let owner = claim_snapshot(mgr, 42).expect("resolved claim must remain");
        free_claim_test_mgr(mgr_ptr, transport);

        assert!(
            blocked_until_resolution,
            "retry returned before the provisional claim resolved"
        );
        assert_eq!(reserved, !publish_successor);
        assert_eq!(owner.conn_id, if publish_successor { 100 } else { 200 });
        assert_eq!(
            owner.state,
            if publish_successor {
                ClaimState::Published
            } else {
                ClaimState::Reserved
            }
        );
    }
}

/// Many admissions race for the same
/// `NodeId`; exactly one may hold a Published claim at a time.
#[test]
fn claim_concurrent_reserve_publish_yields_exactly_one_owner() {
    let (mgr_ptr, transport) = claim_test_mgr();
    let mgr_addr = mgr_ptr as usize;
    let winners = Arc::new(std::sync::Mutex::new(Vec::<c_int>::new()));
    let mut handles = Vec::new();
    for i in 0u8..8 {
        let winners = Arc::clone(&winners);
        handles.push(std::thread::spawn(move || {
            // SAFETY: mgr stays live until join below.
            let mgr = unsafe { &*(mgr_addr as *mut HewConnMgr) };
            let conn_id = 1000 + c_int::from(i);
            let token = 1000 + u64::from(i);
            let cred = Some(PeerCredential::Signer(crate::node_signer::test_public(i)));
            match reserve_claim(mgr, 42, cred.as_ref(), conn_id, token) {
                ClaimReservation::Reserved { .. } => {
                    if publish_claim(mgr, 42, conn_id, token) {
                        winners.lock_or_recover().push(conn_id);
                    }
                }
                ClaimReservation::Yielded(_) => panic!("no crossing dial in this test"),
                ClaimReservation::Rejected(_) => {}
            }
        }));
    }
    for h in handles {
        h.join().expect("claim race thread should not panic");
    }
    // At most one Published owner at any time; whoever published is the sole
    // map owner. Distinct credentials mean losers were rejected, not queued.
    let winners = winners.lock_or_recover();
    assert!(
        winners.len() <= 1,
        "at most one connection may publish a NodeId claim, got {winners:?}"
    );
    // SAFETY: mgr_ptr live.
    let final_owner = claim_snapshot(unsafe { &*mgr_ptr }, 42);
    if let Some(owner) = final_owner {
        assert_eq!(owner.state, ClaimState::Published);
        if let Some(&w) = winners.first() {
            assert_eq!(owner.conn_id, w);
        }
    }
    drop(winners);
    free_claim_test_mgr(mgr_ptr, transport);
}

/// A waiter cannot reuse the original reservation's alias if a third
/// admission obtained it after abort and before the waiter reacquired the lock.
#[test]
fn waiting_admission_reselects_an_alias_after_an_abort() {
    use crate::cluster_admission::{authority_identity, issue, write_bundle, Admission};
    use crate::connection::admission_script::{install, Point};
    use crate::peer_binding::PeerAuthConfig;

    let directory = tempfile::tempdir().unwrap();
    let authority = directory.path().join("root");
    let bundle = directory.path().join("bundle");
    authority_identity(&authority).unwrap();
    let signer = crate::node_signer::NodeSigner::ephemeral().unwrap();
    write_bundle(&bundle, &issue(&authority, &signer.public()).unwrap()).unwrap();
    let mut config = PeerAuthConfig::default();
    config.admission = Some(Arc::new(Admission::load(&bundle).unwrap()));
    let (mgr_ptr, transport) = claim_test_mgr();
    // SAFETY: the newly allocated manager is exclusively owned until the
    // scoped waiter starts, and is freed only after that thread exits.
    let mgr = unsafe {
        (*mgr_ptr).auth = config.snapshot();
        &*mgr_ptr
    };
    assert!(matches!(
        reserve_claim(mgr, 2, None, 90, 90),
        ClaimReservation::Reserved { .. }
    ));
    let (reached, waiting) = std::sync::mpsc::channel();
    let script = install(&[(
        mgr_ptr,
        Arc::new(move |point, _| {
            if point == Point::WaitingForClaim {
                reached.send(()).unwrap();
            }
        }),
    )]);
    std::thread::scope(|scope| {
        let waiter = scope.spawn(|| {
            reserve_identity_claim(
                mgr,
                test_node_identity(2),
                0,
                1,
                None,
                100,
                100,
                None,
                TEST_ADMISSION,
                Commit::Initiator(0),
            )
        });
        waiting.recv_timeout(Duration::from_secs(2)).unwrap();
        // Model abort and reassignment in one lock interval so the test
        // always exercises the ordering that could duplicate slot 2.
        {
            let mut claims = mgr.claims.0.lock_or_recover();
            let mut replacement = claims.remove(&test_node_identity(2)).unwrap();
            replacement.conn_id = 101;
            replacement.publication_token = 101;
            claims.insert(test_node_identity(9), replacement);
        }
        mgr.claims.1.notify_all();
        assert!(matches!(
            waiter.join().unwrap(),
            ClaimReservation::Reserved { .. }
        ));
    });
    drop(script);
    assert_eq!(claim_snapshot(mgr, 9).unwrap().route_slot, 2);
    assert_eq!(claim_snapshot(mgr, 2).unwrap().route_slot, 3);
    free_claim_test_mgr(mgr_ptr, transport);
}

/// Alias exhaustion refuses a new identity while retained retired identities
/// keep their alias; a vacant local alias is never handed to a peer.
#[test]
fn route_alias_allocation_preserves_retired_identities_and_refuses_exhaustion() {
    use super::super::identity_claim::{select_route_alias, test_node_identity};
    let mut claims = std::collections::HashMap::new();
    for slot in 2..=u16::MAX {
        claims.insert(
            test_node_identity(slot),
            crate::peer_binding::LiveClaim {
                credential: None,
                route_slot: slot,
                session_incarnation: 1,
                conn_id: -1,
                publication_token: 1,
                state: crate::peer_binding::ClaimState::Retired,
                origin: ConnectionOrigin::Dialled,
                published_at: 0,
                commit_order: 0,
                superseding: None,
                predecessor: None,
            },
        );
    }
    let newcomer = crate::node_identity::NodeId::from_bytes([0xaa; 16]);
    assert_eq!(select_route_alias(&claims, 1, newcomer, 0), None);
    assert_eq!(
        select_route_alias(&claims, 1, test_node_identity(42), 0),
        Some(42)
    );
    claims.remove(&test_node_identity(42));
    assert_eq!(select_route_alias(&claims, 1, newcomer, 0), Some(42));
}

/// Reserve the peer's session-1 claim as an admission from `origin`.
fn reserve_crossing_claim(
    mgr: &HewConnMgr,
    origin: ConnectionOrigin,
    conn_id: c_int,
    token: u64,
) -> ClaimReservation {
    reserve_identity_claim(
        mgr,
        test_node_identity(42),
        42,
        1,
        None,
        conn_id,
        token,
        None,
        AdmissionStart::now(mgr, origin),
        Commit::Responder,
    )
}

fn publish_crossing_claim(mgr: &HewConnMgr, origin: ConnectionOrigin, conn_id: c_int, token: u64) {
    assert!(matches!(
        reserve_crossing_claim(mgr, origin, conn_id, token),
        ClaimReservation::Reserved { .. }
    ));
    assert!(publish_identity_claim(
        mgr,
        test_node_identity(42),
        conn_id,
        token
    ));
}

/// The deciding end of a crossing keeps the connection the lower `NodeId`
/// dialled. The test manager's `NodeId` sorts below the peer's, so its own
/// dial wins:
/// an accepted dial in flight when ours published yields to it, and our dial
/// in flight when the peer's published replaces that, whatever the reconnect
/// predecessor it carries.
#[test]
fn crossing_dial_keeps_the_lower_node_dial() {
    let (mgr_ptr, transport) = claim_test_mgr();
    // SAFETY: mgr_ptr is live until free below.
    let mgr = unsafe { &*mgr_ptr };
    let identity = test_node_identity(42);
    assert!(local_dials_first(
        mgr.local_identity.expect("test manager identity"),
        identity
    ));

    let accepted = AdmissionStart::now(mgr, ConnectionOrigin::Accepted);
    publish_crossing_claim(mgr, ConnectionOrigin::Dialled, 100, 5);
    // A reconnect to a different signer cannot adopt the connection that
    // won a simultaneous dial, even when both peers are authorized members.
    let unrelated = ReconnectOwner {
        node_id: test_node_identity(43),
        session_incarnation: 1,
        publication_token: 4,
    };
    assert!(
        matches!(
            reserve_identity_claim(
                mgr,
                identity,
                42,
                1,
                None,
                200,
                6,
                Some(&unrelated),
                accepted,
                Commit::Responder
            ),
            ClaimReservation::Rejected(_)
        ),
        "crossing dials must preserve the predecessor's identity"
    );
    match reserve_identity_claim(
        mgr,
        identity,
        42,
        1,
        None,
        200,
        6,
        None,
        accepted,
        Commit::Responder,
    ) {
        ClaimReservation::Yielded(winner) => assert_eq!(winner.publication_token, 5),
        ClaimReservation::Reserved { .. } => panic!("the peer's crossing dial replaced ours"),
        ClaimReservation::Rejected(detail) => panic!("crossing dial rejected: {detail}"),
    }
    let kept = claim_snapshot(mgr, 42).expect("our dial keeps the claim");
    assert_eq!((kept.conn_id, kept.state), (100, ClaimState::Published));

    assert!(retire_identity_claim(mgr, identity, 100, 5));
    let stale = ReconnectOwner {
        node_id: identity,
        session_incarnation: 1,
        publication_token: 5,
    };
    // The peer's dial reserved before ours began but published after: still a
    // crossing.
    assert!(matches!(
        reserve_crossing_claim(mgr, ConnectionOrigin::Accepted, 300, 7),
        ClaimReservation::Reserved { .. }
    ));
    let dialled = AdmissionStart::now(mgr, ConnectionOrigin::Dialled);
    assert!(publish_identity_claim(mgr, identity, 300, 7));
    match reserve_identity_claim(
        mgr,
        identity,
        42,
        1,
        None,
        400,
        8,
        Some(&stale),
        dialled,
        Commit::Responder,
    ) {
        ClaimReservation::Reserved { superseded, .. } => {
            assert_eq!(superseded.map(|claim| claim.conn_id), Some(300));
        }
        ClaimReservation::Yielded(_) => panic!("our crossing dial yielded to the peer's"),
        ClaimReservation::Rejected(detail) => panic!("our crossing dial rejected: {detail}"),
    }
    free_claim_test_mgr(mgr_ptr, transport);
}

/// The tie-break never pins a connection published before an admission began:
/// a later redial from the other end still replaces it, as it must replace a
/// half-open connection. A higher session always replaces, overlap or not.
#[test]
fn crossing_dial_tie_break_is_bounded_to_overlapping_admissions() {
    let (mgr_ptr, transport) = claim_test_mgr();
    // SAFETY: mgr_ptr is live until free below.
    let mgr = unsafe { &*mgr_ptr };
    let identity = test_node_identity(42);

    publish_crossing_claim(mgr, ConnectionOrigin::Dialled, 100, 5);
    match reserve_crossing_claim(mgr, ConnectionOrigin::Accepted, 200, 6) {
        ClaimReservation::Reserved { superseded, .. } => {
            assert_eq!(superseded.map(|claim| claim.conn_id), Some(100));
        }
        ClaimReservation::Yielded(_) => panic!("a later redial was pinned out"),
        ClaimReservation::Rejected(detail) => panic!("later redial rejected: {detail}"),
    }
    assert!(publish_identity_claim(mgr, identity, 200, 6));

    assert!(retire_identity_claim(mgr, identity, 200, 6));
    let higher = AdmissionStart::now(mgr, ConnectionOrigin::Accepted);
    publish_crossing_claim(mgr, ConnectionOrigin::Dialled, 300, 7);
    match reserve_identity_claim(
        mgr,
        identity,
        42,
        2,
        None,
        400,
        8,
        None,
        higher,
        Commit::Responder,
    ) {
        ClaimReservation::Reserved { superseded, .. } => {
            assert_eq!(superseded.map(|claim| claim.conn_id), Some(300));
        }
        ClaimReservation::Yielded(_) => panic!("a higher session yielded to an old one"),
        ClaimReservation::Rejected(detail) => panic!("higher session rejected: {detail}"),
    }
    free_claim_test_mgr(mgr_ptr, transport);
}

/// Under the responder-commit step the initiator keeps whichever connection
/// the responder committed last, in whatever order the commits arrive and
/// whichever end dialled it, so both ends keep the same one.
#[test]
fn initiator_keeps_the_last_responder_commit() {
    let (mgr_ptr, transport) = claim_test_mgr();
    // SAFETY: mgr_ptr is live until free below.
    let mgr = unsafe { &*mgr_ptr };
    let identity = test_node_identity(42);
    let reserve = |origin, conn_id, token, order| {
        reserve_identity_claim(
            mgr,
            identity,
            42,
            1,
            None,
            conn_id,
            token,
            None,
            AdmissionStart::now(mgr, origin),
            Commit::Initiator(order),
        )
    };

    // The later commit arrives first: the earlier one yields to it, even
    // though the earlier one was this node's own dial.
    assert!(matches!(
        reserve(ConnectionOrigin::Accepted, 100, 5, 20),
        ClaimReservation::Reserved {
            superseded: None,
            ..
        }
    ));
    assert!(publish_identity_claim(mgr, identity, 100, 5));
    match reserve(ConnectionOrigin::Dialled, 200, 6, 10) {
        ClaimReservation::Yielded(winner) => assert_eq!(winner.publication_token, 5),
        ClaimReservation::Reserved { .. } => panic!("an earlier commit replaced a later one"),
        ClaimReservation::Rejected(detail) => panic!("earlier commit rejected: {detail}"),
    }

    // A later commit replaces the kept connection, even one this node
    // accepted before its own dial began.
    match reserve(ConnectionOrigin::Dialled, 300, 7, 30) {
        ClaimReservation::Reserved { superseded, .. } => {
            assert_eq!(superseded.map(|claim| claim.conn_id), Some(100));
        }
        ClaimReservation::Yielded(_) => panic!("a later commit yielded"),
        ClaimReservation::Rejected(detail) => panic!("later commit rejected: {detail}"),
    }
    assert!(publish_identity_claim(mgr, identity, 300, 7));
    let kept = claim_snapshot(mgr, 42).expect("the last commit holds the claim");
    assert_eq!((kept.conn_id, kept.commit_order), (300, 30));
    free_claim_test_mgr(mgr_ptr, transport);
}

/// A reservation from a peer that restarted at a later session takes all
/// authority from the earlier session's connection at once, inbound and
/// outbound alike: that incarnation has gone, so it carries nothing while the
/// new connection settles.
#[test]
fn reservation_for_a_later_session_takes_the_old_connection_authority_at_once() {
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
    // SAFETY: test-owned pointers remain valid until the explicit cleanup.
    unsafe {
        let mgr = hew_connmgr_new(transport_ptr, None, std::ptr::null_mut(), cluster, 1);
        let mut old = test_actor(20);
        old.peer_node_id = 3;
        old.state.store(CONN_STATE_ACTIVE, Ordering::Release);
        (&*mgr).connections.access(|conns| conns.push(old));
        let old_token = test_publish_claim(&*mgr, 3, 20);
        let identity = test_node_identity(3);
        // A restarted peer (session 2) reserves conn 21.
        let new_token = next_publication_token(&*mgr).unwrap();
        let reserved = reserve_identity_claim(
            &*mgr,
            identity,
            3,
            2,
            None,
            21,
            new_token,
            None,
            TEST_ADMISSION,
            Commit::Responder,
        );
        assert!(matches!(reserved, ClaimReservation::Reserved { .. }));
        let inbound = authenticated_peer_node_id_for_conn(&*mgr, 20);
        let inbound_wait = wait_authenticated_peer_node_id_for_conn(&*mgr, 20, old_token);
        let outbound = claim_send(&*mgr, 20, None).is_some();
        let by_identity = claim_send_by_identity(&*mgr, identity, None).is_some();
        assert_eq!(
            (inbound, inbound_wait, outbound, by_identity),
            (0, 0, false, false),
            "the restarted peer's earlier connection carries nothing"
        );
        hew_connmgr_free(mgr);
        crate::cluster::hew_cluster_free(cluster);
        drop(Box::from_raw(transport_ptr));
    }
    drop(ops);
}
