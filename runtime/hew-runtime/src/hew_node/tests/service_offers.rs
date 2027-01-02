//! Session-scoped service offers, their acknowledgements and retractions.

use super::*;
use crate::envelope::{NodeSessionIdentity, ServiceOfferPayload};
use crate::lifetime::local_handles::HewLocalPidId;
use crate::monitor::{ObservationAuthority, WatcherAction};
use hew_codec::contract::{Key, Member, Shape, Table};
use std::time::Instant;

const HANDLER: &str = "tests.Counter.handle";

struct ReleaseGate(Arc<super::super::inbound::TestGate>);

impl Drop for ReleaseGate {
    fn drop(&mut self) {
        self.0.release();
    }
}

/// Wait for a cross-node effect; `false` when it did not happen in time.
fn eventually(mut ready: impl FnMut() -> bool) -> bool {
    let deadline = Instant::now() + Duration::from_secs(10);
    while Instant::now() < deadline {
        if ready() {
            return true;
        }
        thread::sleep(Duration::from_millis(5));
    }
    ready()
}

struct Pair {
    issuer: TestNode,
    recipient: TestNode,
    address: CString,
    actor: *mut crate::actor::HewActor,
}

impl Pair {
    fn start(issuer_slot: u16, recipient_slot: u16) -> Self {
        let (issuer, port, recipient, _) = start_authorized_tcp_pair(issuer_slot, recipient_slot);
        crate::pid::hew_pid_set_local_node(issuer_slot);
        let actor = spawn_remote_test_actor(noop_dispatch);
        inbound_test_codec(noop_dispatch, 0);
        let address = CString::new(format!("127.0.0.1:{port}")).unwrap();
        // SAFETY: both nodes stay live for the pair.
        unsafe {
            connect_with_retry(recipient.as_ptr(), &address);
            wait_for_handshake(recipient.as_ptr(), issuer.as_ptr());
            // No initial publisher may replay an offer after a test marks
            // its acknowledgement lost or pauses its successor publication.
            assert!((&*(*issuer.as_ptr()).conn_mgr)
                .wait_for_inbound_admissions_for_test(Duration::from_secs(10)));
        }
        Self {
            issuer,
            recipient,
            address,
            actor,
        }
    }

    fn issuer_manager(&self) -> &HewConnMgr {
        // SAFETY: the running issuer owns its manager for the pair's lifetime.
        unsafe { &*(*self.issuer.as_ptr()).conn_mgr }
    }

    fn recipient_manager(&self) -> &HewConnMgr {
        // SAFETY: the running recipient owns its manager for the pair's lifetime.
        unsafe { &*(*self.recipient.as_ptr()).conn_mgr }
    }

    fn issuer_id(&self) -> crate::node_identity::NodeId {
        // SAFETY: the issuer node is live.
        unsafe { (*self.issuer.as_ptr()).auth.node_identity().unwrap() }
    }

    fn recipient_id(&self) -> crate::node_identity::NodeId {
        // SAFETY: the recipient node is live.
        unsafe { (*self.recipient.as_ptr()).auth.node_identity().unwrap() }
    }

    /// The issuer's current connection to the recipient.
    fn issuer_connection(&self) -> ConnectionKey {
        let manager = self.issuer_manager();
        let claim = connection::claim_send_by_identity(manager, self.recipient_id(), None).unwrap();
        ConnectionKey::new(manager, claim.connection_id())
    }

    fn recipient_session(&self) -> NodeSessionIdentity {
        Self::node_session(&self.recipient)
    }

    fn issuer_session(&self) -> NodeSessionIdentity {
        Self::node_session(&self.issuer)
    }

    fn node_session(node: &TestNode) -> NodeSessionIdentity {
        // A live node's frozen auth snapshot owns its durable session. A
        // transport claim can disappear while a replacement is publishing.
        // SAFETY: the test retains this live node through the snapshot read.
        let auth = unsafe { &(*node.as_ptr()).auth };
        NodeSessionIdentity {
            node_id: auth.node_identity().unwrap(),
            session_incarnation: auth.session_incarnation().unwrap(),
        }
    }

    fn export(&self, request_id: u64) -> (super::super::service::ExportLease, ServiceOfferPayload) {
        let manager = self.issuer_manager();
        // SAFETY: the actor is live for the pair.
        let location =
            connection::local_location_for_actor(manager, unsafe { (*self.actor).id }).unwrap();
        manager
            .service_exports
            .export(
                self.recipient_session(),
                request_id,
                location,
                service_contract(HANDLER),
            )
            .unwrap()
    }

    fn register_receive(&self) -> Arc<PendingReply> {
        let manager = self.recipient_manager();
        let claim = connection::claim_send_by_identity(manager, self.issuer_id(), None).unwrap();
        let (_, pending) = reply_table().register_with_waker(
            ConnectionKey::new(manager, claim.connection_id()),
            None,
            PendingReplyKind::Import,
        );
        pending
    }

    /// Register a recipient-side wait for this issuer's offer.
    fn receive(&self) -> Arc<PendingReply> {
        let pending = self.register_receive();
        self.recipient_manager()
            .service_exports
            .receive(self.issuer_session(), service_contract(HANDLER), &pending)
            .unwrap();
        pending
    }

    fn admits(&self, grant: u64) -> bool {
        let manager = self.issuer_manager();
        let recipient = self.recipient_session();
        // SAFETY: the actor is live for the pair.
        let location =
            connection::local_location_for_actor(manager, unsafe { (*self.actor).id }).unwrap();
        manager
            .service_exports
            .claim_observation(location, recipient, grant, &AtomicBool::new(false), || ())
            .is_ok()
    }

    fn stop(self) {
        // SAFETY: the test released every grant and wait it registered.
        unsafe {
            assert_eq!(crate::actor::hew_actor_free(self.actor), 0);
            assert_eq!(hew_node_stop(self.recipient.as_ptr()), 0);
            assert_eq!(hew_node_stop(self.issuer.as_ptr()), 0);
        }
    }
}

fn imported(pending: &PendingReply) -> Option<u64> {
    let outcome = pending.outcome.lock().unwrap();
    let outcome = outcome.as_ref()?;
    assert_eq!(outcome.status, ReplyStatus::Success);
    Some(
        crate::envelope::decode_service_offer_payload(&outcome.data)
            .unwrap()
            .grant_id,
    )
}

/// The recipient imported a grant but its acknowledgement was lost with the
/// connection. The successor publication re-sends the same grant, the
/// recipient acknowledges it again without a second import, and the grant
/// stays live at the issuer.
#[test]
fn lost_offer_acknowledgement_survives_a_connection_replacement() {
    let _guard = crate::runtime_test_guard();
    let pair = Pair::start(375, 376);
    let issuer_manager = pair.issuer_manager();
    let original_connection = pair.issuer_connection();
    // Both waits are registered on the connection the replacement drops.
    let (request_id, offer_pending) = reply_table().register_with_waker(
        original_connection,
        None,
        PendingReplyKind::SessionOffer,
    );
    let (export, offer) = pair.export(request_id);
    issuer_manager
        .service_exports
        .mark_delivered_for_test(offer.grant_id);
    // The offer arrived and was imported; its acknowledgement never did.
    let first = pair.receive();
    pair.recipient_manager()
        .service_exports
        .offer(offer.clone(), true)
        .unwrap();
    assert_eq!(imported(&first), Some(offer.grant_id));
    let waiting = pair.receive();

    // Force both original readers' loss notifications before the successor
    // can acknowledge anything. These session-owned waits must survive.
    fail_remote_replies_for_connection(issuer_manager, original_connection.conn_id);
    fail_remote_replies_for_connection(pair.recipient_manager(), waiting.connection.conn_id);
    assert!(offer_pending.outcome.lock().unwrap().is_none());
    assert!(waiting.outcome.lock().unwrap().is_none());

    // SAFETY: both nodes stay live; this publishes a successor connection.
    unsafe { connect_with_retry(pair.recipient.as_ptr(), &pair.address) };
    assert!(
        eventually(|| offer_pending.outcome.lock().unwrap().is_some()),
        "the successor publication never acknowledged the re-sent offer"
    );
    let outcome = offer_pending.outcome.lock().unwrap().take().unwrap();
    assert_eq!(
        outcome.status,
        ReplyStatus::Success,
        "{:?}",
        outcome.ask_error
    );
    assert!(pair.admits(offer.grant_id), "the acknowledged grant closed");

    // The re-sent grant is not importable a second time: the receive that
    // waited across the replacement takes the next grant instead.
    assert!(!pair
        .recipient_manager()
        .service_exports
        .holds_offer(pair.issuer_session(), offer.grant_id));
    assert_eq!(imported(&waiting), None);
    let (next_export, next) = pair.export(request_id + 1_000_000);
    issuer_manager.service_exports.deliver(next.grant_id, None);
    assert!(eventually(|| imported(&waiting).is_some()));
    assert_eq!(imported(&waiting), Some(next.grant_id));
    drop((export, next_export));
    pair.stop();
}

/// A still-live imported grant must not become receivable again when newer
/// imports fill the bounded history, even if their retractions were lost.
#[test]
fn bounded_import_history_preserves_live_grant_deduplication() {
    let _guard = crate::runtime_test_guard();
    let pair = Pair::start(410, 411);
    let (original_export, original) = pair.export(90_000);
    let exports = &pair.recipient_manager().service_exports;
    let first = pair.receive();
    exports.offer(original.clone(), true).unwrap();
    assert_eq!(imported(&first), Some(original.grant_id));

    let mut capacity_refused = false;
    for index in 0..256 {
        let (temporary, offer) = pair.export(91_000 + index);
        let pending = pair.receive();
        match exports.offer(offer.clone(), true) {
            Ok(()) => assert_eq!(imported(&pending), Some(offer.grant_id)),
            Err(AskError::WorkerAtCapacity) => {
                capacity_refused = true;
                reply_table().fail(pending.request_id, AskError::LocalShutdown);
            }
            Err(error) => panic!("unexpected offer refusal: {error:?}"),
        }
        // Deliver directly and omit retraction, modelling a lost control frame.
        // The issuer keeps at most two live exports throughout the history.
        drop(temporary);
    }
    assert!(pair.admits(original.grant_id));
    let waiting = pair.receive();
    exports.offer(original.clone(), true).unwrap();
    let repeated = imported(&waiting);
    reply_table().fail(waiting.request_id, AskError::LocalShutdown);
    drop(original_export);
    pair.stop();
    assert_eq!(repeated, None, "an old live grant was imported twice");
    assert!(
        capacity_refused,
        "history capacity must use explicit backpressure"
    );
}

/// Capacity refusal preserves a queued offer and its receive registration;
/// retractions free space for both queued and subsequently arriving offers.
#[test]
fn import_history_capacity_preserves_queued_and_waiting_receives() {
    let _guard = crate::runtime_test_guard();
    let pair = Pair::start(412, 413);
    let exports = &pair.recipient_manager().service_exports;
    let issuer = pair.issuer_session();
    let mut remembered = Vec::new();
    for index in 0..256 {
        let (temporary, offer) = pair.export(100_000 + index);
        let pending = pair.receive();
        exports.offer(offer.clone(), true).unwrap();
        assert_eq!(imported(&pending), Some(offer.grant_id));
        remembered.push(offer.grant_id);
        // The issuer closes each grant, but the recipient misses retraction.
        drop(temporary);
    }

    let (queued_export, queued) = pair.export(110_000);
    exports.offer(queued.clone(), true).unwrap();
    exports.offer(queued.clone(), true).unwrap();
    let pending = pair.register_receive();
    assert_eq!(
        exports.receive(issuer, service_contract(HANDLER), &pending),
        Err(AskError::WorkerAtCapacity)
    );
    assert_eq!(imported(&pending), None);
    assert!(exports.holds_offer(issuer, queued.grant_id));
    exports.retract(issuer, remembered[0]);
    exports
        .receive(issuer, service_contract(HANDLER), &pending)
        .unwrap();
    assert_eq!(imported(&pending), Some(queued.grant_id));
    assert!(!exports.holds_offer(issuer, queued.grant_id));
    // Even at capacity, an imported duplicate is accepted without redelivery.
    exports.offer(queued.clone(), true).unwrap();

    let waiting = pair.receive();
    let (request_id, refused) = reply_table().register_with_waker(
        pair.issuer_connection(),
        None,
        PendingReplyKind::SessionOffer,
    );
    let (refused_export, refused_offer) = pair.export(request_id);
    pair.issuer_manager()
        .service_exports
        .deliver(refused_offer.grant_id, None);
    assert!(eventually(|| refused.outcome.lock().unwrap().is_some()));
    {
        let outcome = refused.outcome.lock().unwrap();
        let outcome = outcome.as_ref().unwrap();
        assert_eq!(outcome.status, ReplyStatus::Failed);
        assert_eq!(outcome.ask_error, AskError::WorkerAtCapacity);
    }
    assert_eq!(imported(&waiting), None);
    drop(refused_export);

    exports.retract(issuer, remembered[1]);
    let (request_id, accepted) = reply_table().register_with_waker(
        pair.issuer_connection(),
        None,
        PendingReplyKind::SessionOffer,
    );
    let (next_export, next) = pair.export(request_id);
    pair.issuer_manager()
        .service_exports
        .deliver(next.grant_id, None);
    assert!(eventually(|| imported(&waiting).is_some()));
    assert_eq!(imported(&waiting), Some(next.grant_id));
    assert!(eventually(|| accepted.outcome.lock().unwrap().is_some()));
    assert_eq!(
        accepted.outcome.lock().unwrap().as_ref().unwrap().status,
        ReplyStatus::Success
    );
    drop((queued_export, next_export));
    pair.stop();
}

/// A failed receive can retain its Arc until the caller releases the operation.
/// Its stale waiter must not strand another receive that is already waiting.
#[test]
fn stale_first_receive_does_not_strand_later_waiters() {
    let _guard = crate::runtime_test_guard();
    let pair = Pair::start(414, 415);
    let stale = pair.receive();
    let live = pair.receive();
    reply_table().fail(stale.request_id, AskError::LocalShutdown);
    let (export, offer) = pair.export(120_000);
    pair.recipient_manager()
        .service_exports
        .offer(offer.clone(), true)
        .unwrap();
    let received = imported(&live);
    reply_table().fail(live.request_id, AskError::LocalShutdown);
    drop(export);
    pair.stop();
    assert_eq!(
        received,
        Some(offer.grant_id),
        "a stale first wait must not strand a live receive"
    );
}

/// Closing a non-current node settles its own session offer without failing
/// an unrelated node's pending export in the same runtime.
#[test]
fn non_current_node_stop_settles_only_its_own_session_offer() {
    let _guard = crate::runtime_test_guard();
    for sent in [false, true] {
        let owner = Pair::start(416, 417);
        let (request_id, pending) = reply_table().register_with_waker(
            owner.issuer_connection(),
            None,
            PendingReplyKind::SessionOffer,
        );
        let (export, offer) = owner.export(request_id);
        let owner_gate = ReleaseGate(
            owner
                .issuer_manager()
                .service_exports
                .offer_send_gate_for_test(offer.grant_id),
        );
        owner_gate.0.arm(true);
        if sent {
            owner
                .issuer_manager()
                .service_exports
                .mark_delivered_for_test(offer.grant_id);
            owner
                .issuer_manager()
                .service_exports
                .observe_session(owner.recipient_session());
            assert!(owner_gate.0.wait_for_enter(Duration::from_secs(10)));
        }
        let other = Pair::start(418, 419);
        let (other_id, unrelated) = reply_table().register_with_waker(
            other.issuer_connection(),
            None,
            PendingReplyKind::SessionOffer,
        );
        let (other_export, other_offer) = other.export(other_id);
        let other_gate = ReleaseGate(
            other
                .issuer_manager()
                .service_exports
                .offer_send_gate_for_test(other_offer.grant_id),
        );
        other_gate.0.arm(true);
        other
            .issuer_manager()
            .service_exports
            .mark_delivered_for_test(other_offer.grant_id);
        // Active connections can precede the publication tail that replays
        // outstanding offers. Force that replay, holding sends so a real ACK
        // cannot complete either wait before its shutdown assertion.
        other
            .issuer_manager()
            .service_exports
            .observe_session(other.recipient_session());
        assert!(other_gate.0.wait_for_enter(Duration::from_secs(10)));
        with_current_node(|current| *current = other.issuer.as_ptr() as usize);
        let owner_addr = owner.issuer.as_ptr() as usize;
        let stopper = thread::spawn(move || {
            // SAFETY: the owner remains allocated until this thread is joined.
            unsafe { hew_node_stop(owner_addr as *mut HewNode) }
        });
        let settled = eventually(|| pending.outcome.lock().unwrap().is_some());
        let outcome = pending
            .outcome
            .lock()
            .unwrap()
            .as_ref()
            .map(|reply| (reply.status, reply.ask_error));
        // Closing the owner's export revokes its held send before settling
        // this wait. Release the gate so teardown can join all local work.
        owner_gate.0.release();
        let shutdown_code = stopper.join().expect("stop the non-current owner");
        let other_settled = unrelated.outcome.lock().unwrap().is_some();
        reply_table().fail(request_id, AskError::LocalShutdown);
        reply_table().fail(other_id, AskError::LocalShutdown);
        drop((export, other_export));
        other_gate.0.release();
        owner.stop();
        other.stop();
        assert_eq!(shutdown_code, 0);
        assert!(settled, "the owner's stop must settle its pending offer");
        assert_eq!(
            outcome,
            Some((ReplyStatus::Failed, AskError::LocalShutdown))
        );
        assert!(
            !other_settled,
            "an unrelated node's offer must stay pending"
        );
    }
}

/// A repeated offer is acknowledged without queueing or importing it twice,
/// and a different interface under the same grant is refused.
#[test]
fn duplicate_session_offer_is_deduplicated() {
    let _guard = crate::runtime_test_guard();
    let pair = Pair::start(377, 378);
    let (export, offer) = pair.export(5);
    let exports = &pair.recipient_manager().service_exports;
    exports.offer(offer.clone(), true).unwrap();
    exports.offer(offer.clone(), true).unwrap();
    let mut altered = offer.clone();
    altered
        .contract
        .operations
        .get_mut(HANDLER)
        .unwrap()
        .arguments
        .push("Private".into());
    assert!(exports.offer(altered.clone(), true).is_err());

    let first = pair.receive();
    assert_eq!(imported(&first), Some(offer.grant_id));
    // Once imported, a re-sent offer is still acknowledged but not queued.
    exports.offer(offer.clone(), true).unwrap();
    assert!(exports.offer(altered, true).is_err());
    let second = pair.receive();
    assert_eq!(imported(&second), None, "the grant was imported twice");
    reply_table().remove(second.request_id);
    drop(export);
    pair.stop();
}

/// An issuer that closes an export before the recipient receives it must not
/// leave the recipient a grant the issuer no longer admits.
#[test]
fn closed_export_queued_at_the_recipient_is_not_receivable() {
    let _guard = crate::runtime_test_guard();
    let pair = Pair::start(373, 374);
    let (export, offer) = pair.export(7);
    pair.issuer_manager()
        .service_exports
        .deliver(offer.grant_id, None);
    let issuer = pair.issuer_session();
    let recipient = &pair.recipient_manager().service_exports;
    assert!(eventually(|| recipient.holds_offer(issuer, offer.grant_id)));
    // The offer is queued; its issuer then closes the export.
    drop(export);
    assert!(
        eventually(|| !recipient.holds_offer(issuer, offer.grant_id)),
        "the retraction never reached the recipient"
    );
    let pending = pair.receive();
    assert_eq!(
        imported(&pending),
        None,
        "the recipient imported a grant its issuer already closed"
    );
    reply_table().remove(pending.request_id);
    pair.stop();
}

/// An issuer that sees its recipient without the service-session capability
/// sends neither a session-scoped offer nor a retraction. The recipient's
/// queued offer stays receivable after the close; the issuer refuses the grant.
#[test]
fn closed_grant_is_not_retracted_to_a_peer_without_service_sessions() {
    let _guard = crate::runtime_test_guard();
    let pair = Pair::start(379, 380);
    let _legacy =
        connection::clear_service_sessions_for_test(pair.issuer_manager(), pair.recipient_id());
    let issuer = pair.issuer_session();
    let exports = &pair.recipient_manager().service_exports;

    let (export, offer) = pair.export(9);
    pair.issuer_manager()
        .service_exports
        .deliver(offer.grant_id, None);
    // The peer received it as a publication-scoped offer.
    exports.offer(offer.clone(), false).unwrap();
    drop(export);

    // A publication-scoped frame sent after the close fences any retraction.
    let (fence_export, fence) = pair.export(10);
    let claim =
        connection::claim_send_by_identity(pair.issuer_manager(), pair.recipient_id(), None)
            .unwrap();
    assert!(!claim.service_sessions());
    let bytes = crate::envelope::encode_control_frame(&crate::envelope::ControlFrame {
        version: crate::envelope::WIRE_VERSION,
        ctrl_kind: crate::envelope::CTRL_SERVICE_OFFER,
        payload: crate::envelope::encode_service_offer_payload(&fence).unwrap(),
    })
    .unwrap();
    assert!(claim.queue(bytes));
    assert!(eventually(|| exports.holds_offer(issuer, fence.grant_id)));

    assert!(exports.holds_offer(issuer, offer.grant_id));
    assert!(!pair.admits(offer.grant_id));
    let pending = pair.receive();
    assert_eq!(imported(&pending), Some(offer.grant_id));
    drop(fence_export);
    pair.stop();
}

/// A recipient ignores a retraction from an issuer whose handshake did not set
/// the service-session capability; that issuer's closed grant stays queued.
#[test]
fn retraction_from_a_peer_without_service_sessions_is_ignored() {
    let _guard = crate::runtime_test_guard();
    let pair = Pair::start(385, 386);
    let _legacy =
        connection::clear_service_sessions_for_test(pair.recipient_manager(), pair.issuer_id());
    let issuer = pair.issuer_session();
    let exports = &pair.recipient_manager().service_exports;

    let (export, offer) = pair.export(13);
    pair.issuer_manager()
        .service_exports
        .deliver(offer.grant_id, None);
    assert!(eventually(|| exports.holds_offer(issuer, offer.grant_id)));
    drop(export);
    // An offer sent after the retraction on the same connection fences it.
    let (fence_export, fence) = pair.export(14);
    pair.issuer_manager()
        .service_exports
        .deliver(fence.grant_id, None);
    assert!(eventually(|| exports.holds_offer(issuer, fence.grant_id)));
    assert!(exports.holds_offer(issuer, offer.grant_id));
    drop(fence_export);
    pair.stop();
}

/// Membership burying a peer session fails the offers awaiting its
/// acknowledgement and the receives waiting on it with `Partition`, instead
/// of leaving them for a publication of that session that cannot come.
#[test]
fn buried_session_fails_its_pending_offers_and_receives() {
    let _guard = crate::runtime_test_guard();
    let pair = Pair::start(383, 384);
    let issuer_manager = pair.issuer_manager();
    // The issuer node is current; the burial is observed by its membership.
    let (request_id, offer_pending) = reply_table().register_with_waker(
        pair.issuer_connection(),
        None,
        PendingReplyKind::SessionOffer,
    );
    let (export, offer) = pair.export(request_id);
    issuer_manager
        .service_exports
        .mark_delivered_for_test(offer.grant_id);
    let recipient = pair.recipient_session();
    let (_, receive_pending) =
        reply_table().register_with_waker(pair.issuer_connection(), None, PendingReplyKind::Import);
    issuer_manager
        .service_exports
        .receive(recipient, service_contract(HANDLER), &receive_pending)
        .unwrap();

    // SAFETY: the issuer node and its cluster are live.
    let cluster = unsafe { &*(*pair.issuer.as_ptr()).cluster };
    // SAFETY: the recipient node is live.
    let recipient_slot = unsafe { (*pair.recipient.as_ptr()).route_slot };
    cluster.apply_swim_gossip(&[(
        recipient_slot,
        recipient.session_incarnation,
        crate::cluster::MEMBER_DEAD,
        u64::MAX / 2,
    )]);
    assert_eq!(
        cluster.member_state(recipient_slot),
        crate::cluster::MEMBER_DEAD
    );
    for pending in [&offer_pending, &receive_pending] {
        assert!(eventually(|| pending.outcome.lock().unwrap().is_some()));
        let outcome = pending.outcome.lock().unwrap().take().unwrap();
        assert_eq!(outcome.status, ReplyStatus::Failed);
        assert_eq!(outcome.ask_error, AskError::Partition);
    }
    drop(export);
    pair.stop();
}

/// Fill `pair`'s issuer with the recipient's lookup grants, up to the
/// per-recipient limit, and return how many it holds and the first of them.
fn exhaust_lookup_grants(pair: &Pair) -> (usize, u64) {
    let exports = &pair.issuer_manager().service_exports;
    let peer = pair.recipient_session();
    // SAFETY: the pair owns the live actor.
    let id = unsafe { (*pair.actor).id };
    let target = connection::local_location_for_actor(pair.issuer_manager(), id).unwrap();
    let mut first = 0;
    for request in 1..=256 {
        let pending = exports.begin_lookup(peer, request).unwrap();
        match exports.grant(
            peer,
            request,
            target,
            service_contract(HANDLER),
            None,
            Some(&pending),
        ) {
            Ok(offer) if request == 1 => first = offer.grant_id,
            Ok(_) => {}
            Err(AskError::WorkerAtCapacity) => break,
            Err(other) => panic!("unexpected refusal {other:?}"),
        }
    }
    let held = exports.lookup_count_for_test();
    assert!(held > 0 && pair.admits(first));
    (held, first)
}

/// The recipient stops without releasing its handles. Its departure frees the
/// issuer's slots, and the old grants answer as dead handles.
#[test]
fn a_recipient_that_leaves_frees_its_grants() {
    let _guard = crate::runtime_test_guard();
    let pair = Pair::start(703, 704);
    let exports = Arc::clone(&pair.issuer_manager().service_exports);
    let (export, _) = pair.export(900);
    let (_, grant) = exhaust_lookup_grants(&pair);
    let peer = pair.recipient_session();
    // SAFETY: no other thread uses the recipient after this stop.
    assert_eq!(unsafe { hew_node_stop(pair.recipient.as_ptr()) }, 0);
    assert!(eventually(|| exports.lookup_count_for_test() == 0));
    assert!(!exports.holds_grants_for_test(peer));
    // SAFETY: the pair owns the live actor.
    let id = unsafe { (*pair.actor).id };
    let target = connection::local_location_for_actor(pair.issuer_manager(), id).unwrap();
    assert_eq!(
        exports.claim_observation(target, peer, grant, &AtomicBool::new(false), || ()),
        Err(AskError::StaleRef)
    );
    drop(export);
    pair.stop();
}

/// An issuer that leaves is owed no release: what was kept for it goes, and
/// dropping one of its handles later keeps nothing new.
#[test]
fn an_issuer_that_leaves_is_owed_no_release() {
    let _guard = crate::runtime_test_guard();
    let pair = Pair::start(709, 710);
    let exports = Arc::clone(&pair.recipient_manager().service_exports);
    let issuer = pair.issuer_session();
    exports.relinquish(issuer, 1, true);
    assert_eq!(exports.lookup_release_sessions_for_test(), 1);

    // SAFETY: no other thread uses the issuer after this stop.
    assert_eq!(unsafe { hew_node_stop(pair.issuer.as_ptr()) }, 0);
    assert!(eventually(
        || exports.lookup_release_sessions_for_test() == 0
    ));
    exports.relinquish(issuer, 2, true);
    assert_eq!(exports.lookup_release_sessions_for_test(), 0);

    // Membership has forgotten it by then: a session that publishes again is a
    // member like any other.
    exports.observe_session(issuer);
    exports.relinquish(issuer, 3, true);
    assert_eq!(exports.lookup_release_sessions_for_test(), 1);
    pair.stop();
}

/// A member buried DEAD can refute and come back at the same session, so it
/// keeps its grants until membership retires it.
#[test]
fn a_buried_recipient_keeps_its_grants_until_it_is_retired() {
    let _guard = crate::runtime_test_guard();
    let pair = Pair::start(705, 706);
    let manager = pair.issuer_manager();
    let exports = &manager.service_exports;
    let peer = pair.recipient_session();
    let (held, grant) = exhaust_lookup_grants(&pair);

    // A session that publishes again after it was retired is a new member.
    exports.end_retired_session(peer);
    assert_eq!(exports.lookup_count_for_test(), held);

    let connection = connection::claim_send_by_identity(manager, pair.recipient_id(), None)
        .unwrap()
        .connection_id();
    // SAFETY: the running issuer owns this manager.
    unsafe { connection::hew_connmgr_remove((*pair.issuer.as_ptr()).conn_mgr, connection) };
    // SAFETY: the issuer node and its cluster are live.
    let cluster = unsafe { &*(*pair.issuer.as_ptr()).cluster };
    // SAFETY: the recipient node is live.
    let slot = unsafe { (*pair.recipient.as_ptr()).route_slot };
    cluster.apply_swim_gossip(&[(
        slot,
        peer.session_incarnation,
        crate::cluster::MEMBER_DEAD,
        u64::MAX / 2,
    )]);
    assert_eq!(cluster.member_state(slot), crate::cluster::MEMBER_DEAD);
    assert_eq!(exports.lookup_count_for_test(), held);
    assert!(pair.admits(grant));

    assert!(eventually(|| {
        connection::retire_departed_peers(manager, 0);
        connection::retire_departed_peers(manager, u64::MAX / 2);
        cluster.member_state(slot) == -1
    }));
    assert!(eventually(|| exports.lookup_count_for_test() == 0));
    pair.stop();
}

/// Membership callbacks settle the observing node's waits even when another
/// node in the same runtime is `CURRENT_NODE`.
#[test]
fn burial_settles_the_observing_nodes_receive() {
    let _guard = crate::runtime_test_guard();
    for terminal in [crate::cluster::MEMBER_DEAD, crate::cluster::MEMBER_LEFT] {
        let pair = Pair::start(387, 388);
        let waiting = pair.receive();
        let issuer = pair.issuer_session();
        // SAFETY: the recipient owns its live cluster throughout the test.
        let cluster = unsafe { &*(*pair.recipient.as_ptr()).cluster };
        // SAFETY: the issuer remains live and its route slot is immutable.
        let issuer_slot = unsafe { (*pair.issuer.as_ptr()).route_slot };
        cluster.apply_swim_gossip(&[(
            issuer_slot,
            issuer.session_incarnation,
            terminal,
            u64::MAX / 2,
        )]);
        assert_eq!(cluster.member_state(issuer_slot), terminal);
        {
            let outcome = waiting.outcome.lock().unwrap();
            let outcome = outcome
                .as_ref()
                .expect("the observing node's wait must settle");
            assert_eq!(outcome.status, ReplyStatus::Failed);
            assert_eq!(outcome.ask_error, AskError::Partition);
        }
        drop(waiting);
        pair.stop();
    }
}

/// A send admitted before export close may still be waiting for a pool worker
/// or the channel lock. It must not publish the closed grant afterwards.
#[test]
fn closing_an_export_with_a_delayed_offer_does_not_publish_it() {
    let _guard = crate::runtime_test_guard();
    let pair = Pair::start(389, 390);
    let waiting = pair.receive();
    let (export, offer) = pair.export(20);
    let manager = pair.issuer_manager();
    let gate = ReleaseGate(
        manager
            .service_exports
            .offer_send_gate_for_test(offer.grant_id),
    );
    gate.0.arm(true);
    manager.service_exports.deliver(offer.grant_id, None);
    assert!(gate.0.wait_for_enter(Duration::from_secs(10)));
    drop(export);
    let (next_export, next) = pair.export(21);
    manager.service_exports.deliver(next.grant_id, None);
    gate.0.release();
    assert!(eventually(|| imported(&waiting).is_some()));
    assert_eq!(
        imported(&waiting),
        Some(next.grant_id),
        "a closed grant must not be offered later"
    );
    drop(next_export);
    pair.stop();
}

/// A send the local pool cannot run reports a local capacity failure, never
/// the destination actor's death. Counterfactual: the refusal surfaced as
/// `SendFailed`, which callers receive as `ActorError.Dead`.
#[test]
fn send_without_a_pool_worker_reports_local_capacity() {
    let _guard = crate::runtime_test_guard();
    let pair = Pair::start(387, 388);
    let claim =
        connection::claim_send_by_identity(pair.issuer_manager(), pair.recipient_id(), None)
            .unwrap();
    // A runtime whose pool has no thread and cannot start one.
    let runtime = Box::new(crate::runtime::RuntimeInner::new(
        crate::scheduler::worker_less_scheduler(),
    ));
    // SAFETY: the runtime outlives the entered scope, which ends below.
    let entered = unsafe { crate::runtime::enter(&runtime) };
    // SAFETY: the entered runtime owns its live pool.
    unsafe { &*crate::blocking_pool::writer_pool_opt().unwrap() }.fail_thread_starts_for_test(true);
    let refused = claim.submit(0, || None, |_| {}).unwrap_err();
    drop(entered);
    assert_eq!(refused, AskError::WorkerAtCapacity);
    assert_eq!(
        refused.public_role(),
        Some(crate::internal::types::ActorErrorRole::RoutingFailed)
    );
    pair.stop();
}

/// The same two services can arrive in either order, including while the
/// client is already waiting. Neither import may consume the other's grant.
#[test]
fn independent_services_match_by_contract_in_both_directions() {
    let _guard = crate::runtime_test_guard();
    let pair = Pair::start(421, 422);
    let exports = &pair.recipient_manager().service_exports;
    let issuer = pair.issuer_session();
    let (first, mut a) = pair.export(130_001);
    let (second, mut b) = pair.export(130_002);
    a.contract = service_contract("vendor.A.read");
    b.contract = service_contract("vendor.B.read");
    let waiting = pair.register_receive();
    exports
        .receive(issuer, a.contract.clone(), &waiting)
        .unwrap();
    exports.offer(b.clone(), true).unwrap();
    assert_eq!(imported(&waiting), None);
    exports.offer(a.clone(), true).unwrap();
    assert_eq!(imported(&waiting), Some(a.grant_id));
    let (third, mut next) = pair.export(130_003);
    next.contract.clone_from(&a.contract);
    exports.offer(next.clone(), true).unwrap();
    let later = pair.register_receive();
    exports
        .receive(issuer, next.contract.clone(), &later)
        .unwrap();
    assert_eq!(imported(&later), Some(next.grant_id));
    let queued = pair.register_receive();
    exports
        .receive(issuer, b.contract.clone(), &queued)
        .unwrap();
    assert_eq!(imported(&queued), Some(b.grant_id));
    drop((first, second, third));
    pair.stop();
}

#[test]
fn additive_revisions_preserve_exact_matches_in_both_arrival_orders() {
    let _guard = crate::runtime_test_guard();
    let pair = Pair::start(423, 424);
    let exports = &pair.recipient_manager().service_exports;
    let issuer = pair.issuer_session();
    let old = service_contract("Store.read");
    let mut new = old.clone();
    new.extend(service_contract("Store.write")).unwrap();
    let (lease_a, mut a) = pair.export(131_001);
    let (lease_b, mut b) = pair.export(131_002);
    let (lease_c, mut c) = pair.export(131_003);
    a.contract.clone_from(&new);
    b.contract.clone_from(&old);
    c.contract.clone_from(&new);
    exports.offer(a.clone(), true).unwrap();
    exports.offer(b.clone(), true).unwrap();
    let exact = pair.register_receive();
    exports.receive(issuer, old.clone(), &exact).unwrap();
    assert_eq!(imported(&exact), Some(b.grant_id));
    let queued = pair.register_receive();
    exports.receive(issuer, old.clone(), &queued).unwrap();
    assert_eq!(imported(&queued), Some(a.grant_id));
    let waiting = pair.register_receive();
    exports.receive(issuer, old, &waiting).unwrap();
    exports.offer(c.clone(), true).unwrap();
    assert_eq!(imported(&waiting), Some(c.grant_id));
    drop((lease_a, lease_b, lease_c));
    pair.stop();
}

#[test]
fn structural_selection_preserves_priority_and_fifo_in_both_arrival_orders() {
    let _guard = crate::runtime_test_guard();
    let pair = Pair::start(425, 426);
    let exports = &pair.recipient_manager().service_exports;
    let issuer = pair.issuer_session();
    let mut v1 = service_contract(HANDLER);
    v1.operations
        .get_mut(HANDLER)
        .unwrap()
        .request
        .push("Value".into());
    v1.schemas.insert(
        "Value".into(),
        Shape::Record(Table {
            tagged: true,
            open: false,
            reserved: vec![],
            version: None,
            members: vec![Member {
                label: "value".into(),
                key: Key::Tag(1),
                flags: 0,
                value: "i64".into(),
            }],
        }),
    );
    v1.schemas.insert("i64".into(), Shape::Scalar(None));
    let mut v2 = v1.clone();
    v2.schemas
        .insert("Option<string>".into(), Shape::Option("string".into()));
    v2.schemas.insert("string".into(), Shape::Scalar(None));
    let Shape::Record(table) = v2.schemas.get_mut("Value").unwrap() else {
        unreachable!()
    };
    table.members.push(Member {
        label: "memo".into(),
        key: Key::Tag(2),
        flags: hew_codec::Member::ACCEPT_ABSENT | hew_codec::Member::OMIT_NULL,
        value: "Option<string>".into(),
    });
    let mut v3 = v2.clone();
    let Shape::Record(table) = v3.schemas.get_mut("Value").unwrap() else {
        unreachable!()
    };
    table.members[1].flags = 0;
    for exact in [false, true] {
        let mut candidates = vec![v2.clone(), v3.clone(), v2.clone()];
        if exact {
            candidates.push(v1.clone());
        }
        let winner = if exact { 3 } else { 0 };
        let mut grants = Vec::new();
        for candidate in &candidates {
            let (lease, mut offer) = pair.export(132_000);
            offer.contract.clone_from(candidate);
            exports.offer(offer.clone(), true).unwrap();
            grants.push((lease, offer));
        }
        let pending = pair.register_receive();
        exports.receive(issuer, v1.clone(), &pending).unwrap();
        assert_eq!(imported(&pending), Some(grants[winner].1.grant_id));
        for (_, offer) in grants {
            exports.retract(issuer, offer.grant_id);
        }
        let waits: Vec<_> = candidates
            .into_iter()
            .map(|candidate| {
                let wait = pair.register_receive();
                exports.receive(issuer, candidate, &wait).unwrap();
                wait
            })
            .collect();
        let (lease, mut offer) = pair.export(133_000);
        offer.contract.clone_from(&v1);
        exports.offer(offer.clone(), true).unwrap();
        for (index, wait) in waits.iter().enumerate() {
            assert_eq!(imported(wait), (index == winner).then_some(offer.grant_id));
            reply_table().remove(wait.request_id);
        }
        drop(lease);
    }
    pair.stop();
}

#[test]
fn local_export_checks_the_registered_contract_before_allocating_a_grant() {
    let _guard = crate::runtime_test_guard();
    let pair = Pair::start(427, 428);
    let manager = pair.issuer_manager();
    // SAFETY: the pair retains the live test actor for this lookup.
    let location =
        connection::local_location_for_actor(manager, unsafe { (*pair.actor).id }).unwrap();
    let mut wrong = service_contract(HANDLER);
    wrong
        .operations
        .get_mut(HANDLER)
        .unwrap()
        .arguments
        .push("Other".into());
    assert!(matches!(
        manager
            .service_exports
            .export(pair.recipient_session(), 147_001, location, wrong),
        Err(AskError::Refused)
    ));
    let (lease, offer) = pair.export(147_002);
    assert_eq!(offer.grant_id, 1);
    drop(lease);
    pair.stop();
}

#[test]
fn cluster_publication_checks_the_gossip_byte_limit_before_binding() {
    let _guard = crate::runtime_test_guard();
    let pair = Pair::start(375, 376);
    let limit = crate::envelope::MAX_REGISTRY_GOSSIP_NAME_BYTES;
    let boundary = "é".repeat(limit / 2);
    let oversized = format!("{boundary}a");
    for (name, visibility, expected) in [(&boundary, 1, 0), (&oversized, 1, 1), (&oversized, 0, 0)]
    {
        let text = hew_cabi::string::string_from_str(name);
        let mut publication = ptr::null_mut();
        // SAFETY: the pair keeps the actor live. The name and type are
        // borrowed for this call and the test owns every successful lease.
        unsafe {
            let token = crate::lifetime::live_actors::ActorIncarnation::of(pair.actor).token();
            let status = names::hew_node_publish(
                text,
                token,
                [1].as_ptr(),
                1,
                ptr::null(),
                0,
                visibility,
                ptr::null_mut(),
                &raw mut publication,
            );
            hew_cabi::string::string_release(text);
            assert_eq!(status, expected);
            assert_eq!(names::current(name).is_some(), expected == 0);
            names::hew_publication_close(publication);
        }
    }
    pair.stop();
}

fn publish_ledger(pair: &Pair) -> *mut names::HewPublication {
    publish_ledger_as(pair.actor)
}

fn publish_ledger_as(actor: *mut crate::actor::HewActor) -> *mut names::HewPublication {
    let data = service_contract(HANDLER).encode().unwrap();
    let name = hew_cabi::string::string_from_str("ledger");
    let mut publication = ptr::null_mut();
    // SAFETY: the caller holds the live actor, all descriptors are immutable and
    // the publication output is writable for the duration of the call.
    unsafe {
        let token = crate::lifetime::live_actors::ActorIncarnation::of(actor).token();
        assert_eq!(
            names::hew_node_publish(
                name,
                token,
                [1].as_ptr(),
                1,
                data.as_ptr(),
                data.len(),
                1,
                ptr::null_mut(),
                &raw mut publication
            ),
            0
        );
        hew_cabi::string::string_release(name);
    }
    publication
}

/// The gate that [`publish_held`]'s predicate blocks on.
static FILTER: std::sync::LazyLock<Arc<super::super::inbound::TestGate>> =
    std::sync::LazyLock::new(Arc::default);

/// Publish "held" behind a predicate that blocks in a foreign call while
/// [`FILTER`] is armed, and then admits.
fn publish_held(pair: &Pair) -> *mut names::HewPublication {
    use hew_cabi::callable::{HewCallableDescriptor, HewCallableValue};
    use hew_cabi::value::{HewTypeOwnershipKind, HewValueLayout};
    unsafe extern "C" fn hold(
        _: *mut c_void,
        _: *const *mut c_void,
        accepted: *mut c_void,
        _: *mut *mut c_void,
    ) -> i32 {
        FILTER.hit();
        // SAFETY: the publisher lends a writable Boolean result slot.
        unsafe { accepted.cast::<bool>().write(true) };
        0
    }
    const DESCRIPTOR: &HewCallableDescriptor = &HewCallableDescriptor {
        environment: &HewValueLayout {
            size: 0,
            align: 1,
            ownership_kind: HewTypeOwnershipKind::Plain,
            release_flags: 0,
            clone_fn: None,
            drop_fn: None,
            release_start: None,
            code_owner: ptr::null(),
            managed: ptr::null(),
        },
        invoke_borrow: None,
        invoke_once: None,
        invoke_borrow_sync: Some(hold),
        invoke_once_sync: None,
        specializations: ptr::null(),
    };
    let mut filter = HewCallableValue {
        environment: ptr::null_mut(),
        descriptor: DESCRIPTOR,
    };
    let data = service_contract(HANDLER).encode().unwrap();
    let name = hew_cabi::string::string_from_str("held");
    let mut held = ptr::null_mut();
    // SAFETY: the pair holds the actor, the static predicate has no captures
    // and the name, type slot and contract are borrowed only for publication.
    unsafe {
        let token = crate::lifetime::live_actors::ActorIncarnation::of(pair.actor).token();
        assert_eq!(
            names::hew_node_publish(
                name,
                token,
                [1].as_ptr(),
                1,
                data.as_ptr(),
                data.len(),
                2,
                &raw mut filter,
                &raw mut held
            ),
            0
        );
        hew_cabi::string::string_release(name);
    }
    held
}

/// Keep a predicate inside an uninterruptible foreign call. The same
/// connection must carry a release and an unrelated successful lookup
/// before the callback can return. No scheduling delay decides the result.
#[test]
fn blocked_filter_does_not_own_the_reader_or_issue_after_cancellation() {
    let _guard = crate::runtime_test_guard();
    let pair = Pair::start(691, 692);
    let ledger = publish_ledger(&pair);
    let held = publish_held(&pair);
    FILTER.arm(true);
    let release = ReleaseGate(Arc::clone(&FILTER));
    let exports = &pair.issuer_manager().service_exports;
    let (ready, waker) = crate::wake::blocking::Readiness::new();
    let acquire = |name| {
        lookup::RemoteLookup::start(
            pair.recipient_manager(),
            name,
            Some(service_contract(HANDLER)),
            &waker,
        )
        .unwrap()
    };
    let operation = acquire("held");
    assert!(FILTER.wait_until_entered());
    exports.lookup_released.arm(false);
    drop(operation);
    assert!(exports.lookup_released.wait_until_entered());
    let other = acquire("ledger");
    while !other.ready() {
        ready.wait();
    }
    let token = lookup::Lookup::Remote(other).take().unwrap();
    exports.lookup_released.arm(false);
    crate::actor_native::hew_actor_stop_native(token);
    assert!(exports.lookup_released.wait_until_entered());
    // SAFETY: the pair owns this live actor. A remote stop has no authority.
    let actor = unsafe { crate::lifetime::live_actors::ActorIncarnation::of(pair.actor) };
    assert!(names::live(actor.token()));
    crate::lifetime::local_handles::hew_actor_handle_release(token);
    drop(release);
    // SAFETY: the test owns both leases. The worker retains its own entry.
    unsafe {
        names::hew_publication_close(held);
        names::hew_publication_close(ledger);
    }
    assert_eq!(exports.lookup_count_for_test(), 0);
    pair.stop();
}

/// Losing the requester's connection and stopping the publisher each settle
/// the lookup's claim while its predicate is still blocked. Counterfactual:
/// both waited for the lookup to reach its limit and be recorded.
#[test]
fn a_blocked_filter_does_not_delay_connection_teardown() {
    for stops in [false, true] {
        let _guard = crate::runtime_test_guard();
        let pair = Pair::start(695, 696);
        let held = publish_held(&pair);
        // SAFETY: the running manager borrows its node's live registry.
        let observer = unsafe { &*pair.issuer_manager().registry }.observer();
        FILTER.arm(true);
        let release = ReleaseGate(Arc::clone(&FILTER));
        let (_, waker) = crate::wake::blocking::Readiness::new();
        let operation = lookup::RemoteLookup::start(
            pair.recipient_manager(),
            "held",
            Some(service_contract(HANDLER)),
            &waker,
        )
        .unwrap();
        assert!(FILTER.wait_until_entered());
        if stops {
            // SAFETY: this test owns the live issuer node.
            assert_eq!(unsafe { hew_node_stop(pair.issuer.as_ptr()) }, 0);
        } else {
            let connection = pair.issuer_connection().conn_id;
            // SAFETY: the issuer's manager stays live through the call.
            unsafe {
                connection::hew_connmgr_remove((*pair.issuer.as_ptr()).conn_mgr, connection);
            }
        }
        assert!(observer.filter_reasons_for_test().is_empty());
        drop(release);
        drop(operation);
        // SAFETY: the test owns this lease.
        unsafe { names::hew_publication_close(held) };
        pair.stop();
    }
}

/// Stopping a node settles its own lookups, running and queued, while their
/// predicate is still blocked. Counterfactual: they had no connection to
/// withdraw them, so they waited for the limit.
#[test]
fn a_blocked_filter_does_not_outlast_its_node() {
    let _guard = crate::runtime_test_guard();
    let pair = Pair::start(697, 698);
    let held = publish_held(&pair);
    // SAFETY: the running manager borrows its node's live registry.
    let observer = unsafe { &*pair.issuer_manager().registry }.observer();
    FILTER.arm(true);
    let release = ReleaseGate(Arc::clone(&FILTER));
    let (_, waker) = crate::wake::blocking::Readiness::new();
    let name = hew_cabi::string::string_from_str("held");
    // SAFETY: the name and waker are live for each call.
    let lookups: Vec<_> = (0..12)
        .map(|_| unsafe {
            lookup::hew_node_lookup_new(name, 1, ptr::null(), 0, -1, waker.descriptor())
        })
        .collect();
    assert!(FILTER.wait_until_entered());
    // SAFETY: this test owns the live issuer, which is the current node.
    assert_eq!(unsafe { hew_node_stop(pair.issuer.as_ptr()) }, 0);
    for call in lookups {
        let mut handle = 0_usize;
        // SAFETY: this test owns the call and the output is writable.
        unsafe {
            assert_eq!(super::super::remote_call::hew_remote_call_poll(call), 0);
            assert_eq!(
                super::super::remote_call::hew_remote_call_take(call, (&raw mut handle).cast()),
                AskError::StaleRef as i32
            );
            super::super::remote_call::hew_remote_call_free(call);
        }
    }
    assert!(observer.filter_reasons_for_test().is_empty());
    drop(release);
    // SAFETY: the test owns this lease and name.
    unsafe {
        hew_cabi::string::string_release(name);
        names::hew_publication_close(held);
    }
    pair.stop();
}

#[test]
fn one_recipient_cannot_consume_the_node_grant_pool() {
    let _guard = crate::runtime_test_guard();
    let pair = Pair::start(687, 688);
    let manager = pair.issuer_manager();
    let exports = &manager.service_exports;
    // SAFETY: the pair owns the live actor.
    let target =
        connection::local_location_for_actor(manager, unsafe { (*pair.actor).id }).unwrap();
    let grant = |recipient, id| exports.export(recipient, id, target, service_contract(HANDLER));
    let mut leases = Vec::new();
    for id in 1..=256 {
        match grant(pair.recipient_session(), id) {
            Ok((lease, _)) => leases.push(lease),
            Err(AskError::WorkerAtCapacity) => break,
            Err(other) => panic!("unexpected refusal {other:?}"),
        }
    }
    assert!(!leases.is_empty() && leases.len() < 256);
    let mut successor = pair.recipient_session();
    successor.session_incarnation += 1;
    assert!(matches!(
        grant(successor, 500),
        Err(AskError::WorkerAtCapacity)
    ));
    let (other, _) =
        grant(pair.issuer_session(), 501).expect("another identity still has capacity");
    drop(leases);
    drop(grant(pair.recipient_session(), 502).expect("released capacity"));
    drop(other);
    pair.stop();
}

#[test]
fn release_before_admission_prevents_a_late_grant() {
    let _guard = crate::runtime_test_guard();
    let pair = Pair::start(689, 690);
    let manager = pair.issuer_manager();
    let exports = &manager.service_exports;
    let peer = pair.recipient_session();
    let pending = exports.begin_lookup(peer, 123).unwrap();
    exports.release_lookup(peer, 123);
    // Even a retry with the same identifier cannot authorize the old request.
    let retry = exports.begin_lookup(peer, 123).unwrap();
    // SAFETY: the pair owns the live actor.
    let target =
        connection::local_location_for_actor(manager, unsafe { (*pair.actor).id }).unwrap();
    let grant = |token| {
        exports.grant(
            peer,
            123,
            target,
            service_contract(HANDLER),
            None,
            Some(token),
        )
    };
    assert!(matches!(grant(&pending), Err(AskError::Cancelled)));
    assert_eq!(exports.lookup_count_for_test(), 0);
    assert!(grant(&retry).is_ok());
    exports.release_lookup(peer, 123);
    assert_eq!(exports.lookup_count_for_test(), 0);
    pair.stop();
}

/// Pause the reader after admission but before the reply is sent. Cancelling
/// the operation must remove the pending waiter and return the issuer's grant,
/// even if the reply subsequently crosses the withdrawal on the wire.
#[test]
fn cancelling_a_lookup_releases_the_in_flight_grant() {
    let _guard = crate::runtime_test_guard();
    let pair = Pair::start(681, 682);
    let issuer = &pair.issuer_manager().service_exports;
    let contract = service_contract(HANDLER);
    let publication = publish_ledger(&pair);
    let (_, waker) = crate::wake::blocking::Readiness::new();
    issuer.lookup_issued.arm(true);
    issuer.lookup_released.arm(false);
    let release = ReleaseGate(Arc::clone(&issuer.lookup_issued));
    let operation =
        lookup::RemoteLookup::start(pair.recipient_manager(), "ledger", Some(contract), &waker)
            .unwrap();
    assert!(issuer.lookup_issued.wait_until_entered());
    assert!(!operation.ready());
    let request = operation.request_for_test();
    assert!(reply_table().pending.lock().unwrap().contains_key(&request));
    assert_eq!(issuer.lookup_count_for_test(), 1);
    drop(operation);
    assert!(!reply_table().pending.lock().unwrap().contains_key(&request));
    drop(release);
    assert!(issuer.lookup_released.wait_until_entered());
    assert_eq!(issuer.lookup_count_for_test(), 0);
    // A reply can also win the race and sit untaken in the operation.
    issuer.lookup_released.arm(false);
    let (ready, waker) = crate::wake::blocking::Readiness::new();
    let delivered = lookup::RemoteLookup::start(
        pair.recipient_manager(),
        "ledger",
        Some(service_contract(HANDLER)),
        &waker,
    )
    .unwrap();
    while !delivered.ready() {
        ready.wait();
    }
    assert_eq!(issuer.lookup_count_for_test(), 1);
    drop(delivered);
    assert!(issuer.lookup_released.wait_until_entered());
    assert_eq!(issuer.lookup_count_for_test(), 0);
    // SAFETY: this test owns the sole publication lease.
    unsafe { names::hew_publication_close(publication) };
    pair.stop();
}

/// A filtered lookup asks every enrolled peer. One that answers with a grant
/// that does not decode or verify counts as declining, so the lookup waits
/// for the publisher's own grant. Counterfactual: the first granted reply
/// ended the lookup with that peer's decode failure.
#[test]
fn an_invalid_grant_from_one_peer_waits_for_the_publisher() {
    unsafe extern "C" fn accept(
        _: *mut c_void,
        _: std::ffi::c_int,
        _: *const c_void,
        len: usize,
    ) -> std::ffi::c_int {
        std::ffi::c_int::try_from(len).unwrap_or(std::ffi::c_int::MAX)
    }
    let _guard = crate::runtime_test_guard();
    let pair = Pair::start(711, 712);
    let held = publish_held(&pair);
    let recipient = pair.recipient_manager();
    let ops = Box::new(crate::transport::HewTransportOps {
        connect: None,
        listen: None,
        accept: None,
        send: Some(accept),
        recv: None,
        close_conn: None,
        destroy: None,
    });
    let mut stand_in = StandIn {
        // SAFETY: the pair keeps its recipient live past this guard.
        manager: unsafe { (*pair.recipient.as_ptr()).conn_mgr },
        conn: 9_001,
        transport: Box::new(crate::transport::HewTransport {
            ops: &raw const *ops,
            r#impl: ptr::null_mut(),
        }),
        _ops: ops,
    };
    // A second enrolled peer that answers every lookup with an empty grant.
    let faulty = NodeSessionIdentity {
        node_id: crate::node_identity::NodeId::from_bytes([0x5a; 16]),
        session_incarnation: 1,
    };
    let publisher = connection::claim_send_by_identity(recipient, pair.issuer_id(), None)
        .unwrap()
        .connection_id();
    let conn = stand_in.conn;
    let token = connection::install_published_peer_for_test(
        recipient,
        conn,
        faulty,
        4_001,
        publisher,
        &raw mut *stand_in.transport,
    );
    FILTER.arm(true);
    let release = ReleaseGate(Arc::clone(&FILTER));
    let (ready, waker) = crate::wake::blocking::Readiness::new();
    let operation =
        lookup::RemoteLookup::start(recipient, "held", Some(service_contract(HANDLER)), &waker)
            .unwrap();
    let requests = operation.requests_for_test();
    assert_eq!(requests.len(), 2, "a filtered lookup asks both peers");
    // The publisher is inside its filter; the faulty peer grants first.
    assert!(FILTER.wait_until_entered());
    for request_id in requests {
        let control = crate::envelope::ControlFrame {
            version: crate::envelope::WIRE_VERSION,
            ctrl_kind: crate::envelope::CTRL_LOOKUP_RESULT,
            payload: crate::node_protocol_generated::LookupResult {
                request_id,
                status: 0,
                grant: Vec::new(),
            }
            .encode(hew_codec::Format::Cbor),
        };
        lookup::handle_frame(recipient, conn, token, faulty, &control);
    }
    assert!(
        !operation.ready(),
        "an invalid grant must not end the lookup while the publisher can answer"
    );
    drop(release);
    while !operation.ready() {
        ready.wait();
    }
    let handle = lookup::Lookup::Remote(operation)
        .take()
        .expect("the publisher's grant admits the lookup");
    crate::lifetime::local_handles::hew_actor_handle_release(handle);
    drop(stand_in);
    // SAFETY: the test owns this lease.
    unsafe { names::hew_publication_close(held) };
    pair.stop();
}

/// A stand-in peer connection on its own transport, removed from its manager
/// before that transport is freed, whether or not the test passes.
struct StandIn {
    manager: *mut HewConnMgr,
    conn: std::ffi::c_int,
    transport: Box<crate::transport::HewTransport>,
    _ops: Box<crate::transport::HewTransportOps>,
}

impl Drop for StandIn {
    fn drop(&mut self) {
        // SAFETY: the manager outlives this guard.
        unsafe { connection::hew_connmgr_remove(self.manager, self.conn) };
    }
}

#[test]
fn revoked_lookup_preserves_an_independent_session_grant() {
    let _guard = crate::runtime_test_guard();
    let pair = Pair::start(683, 684);
    let publication = publish_ledger(&pair);
    let issuer = &pair.issuer_manager().service_exports;
    let (readiness, waker) = crate::wake::blocking::Readiness::new();
    let acquire = |name, required| {
        let operation =
            lookup::RemoteLookup::start(pair.recipient_manager(), name, required, &waker).unwrap();
        while !operation.ready() {
            readiness.wait();
        }
        lookup::Lookup::Remote(operation)
    };
    assert_eq!(acquire("ledger", None).take(), Err(AskError::Refused));
    assert_eq!(acquire("absent", None).take(), Err(AskError::StaleRef));
    let handle = acquire("ledger", Some(service_contract(HANDLER)))
        .take()
        .unwrap();
    let descriptor = crate::lifetime::local_handles::current_imported_actor(handle).unwrap();
    let target = descriptor.identity();
    let grant = descriptor.grant_for_test();
    assert!(pair.admits(grant));
    assert!(!pair
        .recipient_manager()
        .service_exports
        .holds_offer(pair.issuer_session(), grant));
    let (independent, offer) = pair.export(222_111);
    // SAFETY: this test owns the sole publication lease.
    unsafe { names::hew_publication_close(publication) };
    let alive = AtomicBool::new(false);
    assert_eq!(
        issuer.claim_observation(target, pair.recipient_session(), grant, &alive, || ()),
        Err(AskError::StaleRef)
    );
    assert_eq!(
        issuer.claim_observation(target, pair.issuer_session(), grant, &alive, || ()),
        Err(AskError::Unauthorized)
    );
    assert!(pair.admits(offer.grant_id));
    drop(descriptor);
    crate::lifetime::local_handles::hew_actor_handle_release(handle);
    drop(independent);
    pair.stop();
}

/// An explicit export of a handle that a lookup returned keeps that lookup's
/// publication. The actor's own end leaves the export observable, and its
/// owner closing the name does not.
#[test]
fn an_exported_lookup_stays_observable_only_after_the_actors_own_end() {
    let _guard = crate::runtime_test_guard();
    let pair = Pair::start(721, 722);
    let exports = &pair.issuer_manager().service_exports;
    let peer = pair.recipient_session();
    // SAFETY: the pair owns the live actor.
    let (id, token) = unsafe {
        (
            (*pair.actor).id,
            crate::lifetime::live_actors::ActorIncarnation::of(pair.actor).token(),
        )
    };
    let target = connection::local_location_for_actor(pair.issuer_manager(), id).unwrap();
    for (request, by_actor) in [(1, true), (2, false)] {
        let authority = crate::lifetime::local_handles::PublicationAuthority::new(token);
        let offer = exports
            .grant(
                peer,
                request,
                target,
                service_contract(HANDLER),
                Some(authority.clone()),
                None,
            )
            .unwrap();
        let alive = AtomicBool::new(false);
        let observe =
            || exports.claim_observation(offer.target, peer, offer.grant_id, &alive, || ());
        assert_eq!(observe(), Ok(()));
        if by_actor {
            authority.end();
            assert_eq!(observe(), Ok(()));
        } else {
            authority.revoke();
            assert_eq!(observe(), Err(AskError::StaleRef));
        }
    }
    pair.stop();
}

/// A name moves to another actor and then its first actor stops. The grant
/// issued under the first publication then serves only to observe how that
/// actor ended, until its recipient returns it.
#[test]
fn an_actor_whose_name_moved_stays_observable_until_its_grant_returns() {
    let _guard = crate::runtime_test_guard();
    let pair = Pair::start(707, 708);
    let first = spawn_remote_test_actor(noop_dispatch);
    let displaced = publish_ledger_as(first);
    let (readiness, waker) = crate::wake::blocking::Readiness::new();
    let acquire = || {
        let operation = lookup::RemoteLookup::start(
            pair.recipient_manager(),
            "ledger",
            Some(service_contract(HANDLER)),
            &waker,
        )
        .unwrap();
        while !operation.ready() {
            readiness.wait();
        }
        lookup::Lookup::Remote(operation).take().unwrap()
    };
    let old = acquire();
    let publication = publish_ledger(&pair);
    let current = acquire();
    let descriptor = crate::lifetime::local_handles::current_imported_actor(old).unwrap();
    let (target, grant) = (descriptor.identity(), descriptor.grant_for_test());
    drop(descriptor);
    let issuer = &pair.issuer_manager().service_exports;
    assert_eq!(issuer.lookup_count_for_test(), 2);

    // SAFETY: the test owns this actor and does not use it again.
    assert_eq!(unsafe { crate::actor::hew_actor_free(first) }, 0);
    assert_eq!(issuer.lookup_count_for_test(), 2);
    let observe = || {
        issuer.claim_observation(
            target,
            pair.recipient_session(),
            grant,
            &AtomicBool::new(false),
            || (),
        )
    };
    assert_eq!(observe(), Ok(()));
    assert!(!pair.admits(grant));

    crate::lifetime::local_handles::hew_actor_handle_release(old);
    assert!(eventually(|| issuer.lookup_count_for_test() == 1));
    assert_eq!(observe(), Err(AskError::StaleRef));
    crate::lifetime::local_handles::hew_actor_handle_release(current);
    // SAFETY: this test owns both publication leases.
    unsafe {
        names::hew_publication_close(displaced);
        names::hew_publication_close(publication);
    }
    pair.stop();
}

/// Once a submission enters the mailbox, dropping the client's final
/// reference cannot withdraw it. Only the publisher controls revocation.
#[test]
fn queued_lookup_retains_publication_authority_after_client_release() {
    let _guard = crate::runtime_test_guard();
    let pair = Pair::start(685, 686);
    let publication = publish_ledger(&pair);
    let issuer = pair.issuer_manager();
    let (readiness, waker) = crate::wake::blocking::Readiness::new();
    let remote = lookup::RemoteLookup::start(
        pair.recipient_manager(),
        "ledger",
        Some(service_contract(HANDLER)),
        &waker,
    )
    .unwrap();
    while !remote.ready() {
        readiness.wait();
    }
    let handle = lookup::Lookup::Remote(remote).take().unwrap();
    let descriptor = crate::lifetime::local_handles::current_imported_actor(handle).unwrap();
    let grant = descriptor.grant_for_test();
    let connection = connection::claim_send_by_identity(issuer, pair.recipient_id(), None).unwrap();
    // SAFETY: the pair retains this actor while the request is queued.
    let actor = unsafe { crate::lifetime::live_actors::ActorIncarnation::of(pair.actor) };
    let admission = service::RemoteAdmission::new(
        issuer,
        descriptor.identity(),
        actor,
        pair.recipient_id(),
        connection.publication_token,
        grant,
        HANDLER,
    )
    .unwrap();
    drop(connection);
    issuer.service_exports.lookup_released.arm(false);
    drop(descriptor);
    crate::lifetime::local_handles::hew_actor_handle_release(handle);
    assert!(issuer.service_exports.lookup_released.wait_until_entered());
    assert!(!pair.admits(grant));
    assert_eq!(admission.claim(|| ()), Ok(()));
    // SAFETY: this test owns the sole publication lease.
    unsafe { names::hew_publication_close(publication) };
    assert_eq!(admission.claim(|| ()), Err(AskError::StaleRef));
    drop(admission);
    pair.stop();
}

/// Dropping a lookup handle while disconnected must replay its release once
/// the same peer session reconnects so the issuer's quota never leaks.
#[test]
fn lookup_release_replays_after_session_reconnect() {
    let _guard = crate::runtime_test_guard();
    let pair = Pair::start(691, 692);
    let publication = publish_ledger(&pair);
    let issuer = &pair.issuer_manager().service_exports;
    let (readiness, waker) = crate::wake::blocking::Readiness::new();
    let remote = lookup::RemoteLookup::start(
        pair.recipient_manager(),
        "ledger",
        Some(service_contract(HANDLER)),
        &waker,
    )
    .unwrap();
    while !remote.ready() {
        readiness.wait();
    }
    let handle = lookup::Lookup::Remote(remote).take().unwrap();
    assert_eq!(issuer.lookup_count_for_test(), 1);

    // Drop the recipient's active connection before releasing the handle so
    // the initial one-shot release cannot reach the issuer.
    let conn_id =
        connection::claim_send_by_identity(pair.recipient_manager(), pair.issuer_id(), None)
            .expect("recipient connection")
            .connection_id();
    // SAFETY: recipient manager is pinned for the lifetime of `pair`.
    unsafe { connection::hew_connmgr_remove((*pair.recipient.as_ptr()).conn_mgr, conn_id) };
    crate::lifetime::local_handles::hew_actor_handle_release(handle);
    assert_eq!(issuer.lookup_count_for_test(), 1);

    // Reconnect the same session; observe_session must replay the pending release.
    issuer.lookup_released.arm(false);
    // SAFETY: both nodes stay live; this publishes a successor connection.
    unsafe { connect_with_retry(pair.recipient.as_ptr(), &pair.address) };
    assert!(
        issuer.lookup_released.wait_until_entered(),
        "reconnecting the session must replay pending lookup releases"
    );
    assert!(eventually(|| issuer.lookup_count_for_test() == 0));

    // SAFETY: this test owns the sole publication lease.
    unsafe { names::hew_publication_close(publication) };
    pair.stop();
}

/// Grants of ended actors that a recipient has not returned give way to new
/// ones instead of using up its budget.
#[test]
fn grants_of_ended_actors_give_way_to_new_ones() {
    let _guard = crate::runtime_test_guard();
    let pair = Pair::start(715, 716);
    let manager = pair.issuer_manager();
    let exports = &manager.service_exports;
    let peer = pair.recipient_session();
    let mut request = 0;
    let mut grant = |actor: *mut crate::actor::HewActor| {
        request += 1;
        // SAFETY: the caller's actor is live.
        let (id, token) = unsafe {
            (
                (*actor).id,
                crate::lifetime::live_actors::ActorIncarnation::of(actor).token(),
            )
        };
        let target = connection::local_location_for_actor(manager, id).unwrap();
        let authority = crate::lifetime::local_handles::PublicationAuthority::new(token);
        let pending = exports.begin_lookup(peer, request).unwrap();
        let offer = exports.grant(
            peer,
            request,
            target,
            service_contract(HANDLER),
            Some(authority.clone()),
            Some(&pending),
        );
        exports.finish_lookup(peer, request, &pending);
        offer.map(|offer| (offer, authority))
    };
    let ended = spawn_remote_test_actor(noop_dispatch);
    let mut held = Vec::new();
    while let Ok(granted) = grant(ended) {
        held.push(granted);
    }
    assert!(held.len() > 1);
    assert!(grant(pair.actor).is_err());
    // The actor's end closes the names it was published under.
    // SAFETY: the test owns this actor and does not use it again.
    assert_eq!(unsafe { crate::actor::hew_actor_free(ended) }, 0);
    for (_, authority) in &held {
        authority.end();
    }
    assert_eq!(exports.lookup_count_for_test(), held.len());
    let observe = |index: usize| {
        let offer: &crate::envelope::ServiceOfferPayload = &held[index].0;
        let alive = AtomicBool::new(false);
        exports.claim_observation(offer.target, peer, offer.grant_id, &alive, || ())
    };
    grant(pair.actor).expect("an ended actor leaves room for a live one");
    // Only the oldest gave way.
    assert_eq!(exports.lookup_count_for_test(), held.len());
    assert_eq!(observe(0), Err(AskError::StaleRef));
    assert_eq!(observe(1), Ok(()));
    exports.release_lookup(peer, request);
    pair.stop();
}

/// A connected pair whose issuer published "ledger", and the waker that its
/// lookups share.
struct LedgerPair {
    pair: Pair,
    publication: *mut names::HewPublication,
    readiness: Arc<crate::wake::blocking::Readiness>,
    waker: crate::wake::OwnedWaker,
}

impl LedgerPair {
    fn start(issuer_slot: u16, recipient_slot: u16) -> Self {
        let pair = Pair::start(issuer_slot, recipient_slot);
        let publication = publish_ledger(&pair);
        let (readiness, waker) = crate::wake::blocking::Readiness::new();
        Self {
            pair,
            publication,
            readiness,
            waker,
        }
    }

    fn acquire(&self) -> Result<HewLocalPidId, AskError> {
        let operation = lookup::RemoteLookup::start(
            self.pair.recipient_manager(),
            "ledger",
            Some(service_contract(HANDLER)),
            &self.waker,
        )?;
        while !operation.ready() {
            self.readiness.wait();
        }
        lookup::Lookup::Remote(operation).take()
    }

    fn grants(&self) -> usize {
        self.pair
            .issuer_manager()
            .service_exports
            .lookup_count_for_test()
    }

    /// Register an observation made through `handle`, as an accepted setup does.
    fn observe(handle: HewLocalPidId, action: WatcherAction, publication: u64) -> u64 {
        let imported = crate::lifetime::local_handles::current_imported_actor(handle).unwrap();
        let monitors = &crate::runtime::rt_current().monitors;
        let id = monitors.next_observation_id().unwrap();
        monitors.insert_admitted_observation(
            id,
            imported.identity(),
            action,
            ObservationAuthority {
                grant: imported.grant_for_test(),
                publication,
                watcher: imported.identity(),
            },
            None,
        );
        monitors.hold_grant(id, imported.hold_grant());
        id
    }

    fn stop(self) {
        // SAFETY: this fixture owns the sole publication lease.
        unsafe { names::hew_publication_close(self.publication) };
        self.pair.stop();
    }
}

fn orders<T: Copy>(steps: &[T]) -> Vec<Vec<T>> {
    if steps.is_empty() {
        return vec![Vec::new()];
    }
    let mut all = Vec::new();
    for index in 0..steps.len() {
        let mut rest = steps.to_vec();
        let first = rest.remove(index);
        for mut order in orders(&rest) {
            order.insert(0, first);
            all.push(order);
        }
    }
    all
}

/// A handle and the observations made through it share one grant. It returns
/// once, with the last of them, whichever that is and however it ends.
#[test]
fn a_grant_returns_with_the_last_of_its_handle_and_observations() {
    #[derive(Clone, Copy, Debug)]
    enum Step {
        DropHandle,
        GiveUpHandle,
        CloseMonitor,
        LoseMonitor,
        Unlink,
        LoseLink,
    }
    use Step::{CloseMonitor, DropHandle, GiveUpHandle, LoseLink, LoseMonitor, Unlink};
    let _guard = crate::runtime_test_guard();
    let _scheduler = init_real_scheduler();
    let ledger = LedgerPair::start(717, 718);
    let peer = ledger.pair.issuer_session();
    let monitors = &crate::runtime::rt_current().monitors;
    let (closed_owner, lost_owner) = (900_001, 900_002);
    let mut actor = 900_000;
    for handle_step in [DropHandle, GiveUpHandle] {
        for order in orders(&[handle_step, CloseMonitor, LoseMonitor, Unlink, LoseLink]) {
            let handle = ledger.acquire().unwrap();
            let target = crate::lifetime::local_handles::current_imported_actor(handle)
                .unwrap()
                .identity();
            actor += 1;
            let monitor = WatcherAction::Monitor {
                watcher_actor_id: actor,
            };
            let link = |local_actor_id| WatcherAction::Link {
                local_actor_id,
                policy_tag: 0,
            };
            let closed = LedgerPair::observe(handle, monitor, closed_owner);
            LedgerPair::observe(handle, monitor, lost_owner);
            LedgerPair::observe(handle, link(actor), closed_owner);
            LedgerPair::observe(handle, link(actor + 1_000_000), lost_owner);
            let mut dropped = false;
            for (done, step) in order.iter().enumerate() {
                assert_eq!(ledger.grants(), 1, "{order:?} before step {done}");
                match step {
                    DropHandle => {
                        crate::lifetime::local_handles::hew_actor_handle_release(handle);
                        dropped = true;
                    }
                    GiveUpHandle => {
                        crate::lifetime::local_handles::current_imported_actor(handle)
                            .unwrap()
                            .release();
                    }
                    CloseMonitor => crate::monitor::hew_actor_demonitor(closed),
                    LoseMonitor => drop(monitors.take_monitor_downs_for_owner(
                        peer.node_id,
                        peer.session_incarnation,
                        lost_owner,
                    )),
                    Unlink => drop(monitors.remove_imported_links(actor, target)),
                    LoseLink => drop(monitors.take_link_downs_for_owner(
                        peer.node_id,
                        peer.session_incarnation,
                        lost_owner,
                    )),
                }
                if done + 1 < order.len() {
                    // A return is ahead of the next request on the connection.
                    let marker = ledger.acquire().unwrap();
                    assert_eq!(ledger.grants(), 2, "{order:?} after step {done}");
                    crate::lifetime::local_handles::hew_actor_handle_release(marker);
                    assert!(eventually(|| ledger.grants() == 1));
                }
            }
            assert!(eventually(|| ledger.grants() == 0), "{order:?} kept it");
            if !dropped {
                crate::lifetime::local_handles::hew_actor_handle_release(handle);
            }
        }
    }
    ledger.stop();
}

/// Observations alone can fill a recipient's budget. It then refuses lookups,
/// and each observation closed makes room for the lookup that follows it.
#[test]
fn closing_an_observation_in_a_full_table_makes_room_at_once() {
    let _guard = crate::runtime_test_guard();
    let ledger = LedgerPair::start(719, 720);
    let monitor = WatcherAction::Monitor {
        watcher_actor_id: 900_000,
    };
    let mut observations = std::collections::VecDeque::new();
    let refusal = loop {
        match ledger.acquire() {
            Ok(handle) => {
                assert_eq!(ledger.grants(), observations.len() + 1);
                observations.push_back(LedgerPair::observe(handle, monitor, 900_001));
                crate::lifetime::local_handles::hew_actor_handle_release(handle);
            }
            Err(error) => break error,
        }
    };
    assert_eq!(refusal, AskError::WorkerAtCapacity);
    let full = observations.len();
    assert!(full > 1);
    assert_eq!(ledger.grants(), full);
    for _ in 0..2 * full {
        crate::monitor::hew_actor_demonitor(observations.pop_front().unwrap());
        let handle = ledger
            .acquire()
            .expect("a closed monitor returned its grant");
        observations.push_back(LedgerPair::observe(handle, monitor, 900_001));
        crate::lifetime::local_handles::hew_actor_handle_release(handle);
        assert_eq!(ledger.acquire(), Err(AskError::WorkerAtCapacity));
        assert_eq!(ledger.grants(), full);
    }
    for observation in observations {
        crate::monitor::hew_actor_demonitor(observation);
    }
    assert!(eventually(|| ledger.grants() == 0));
    ledger.stop();
}

/// Closing a publication reclaims its lookup grants from the capacity budget
/// while preserving `Dead` (`StaleRef`) for retained stale handles.
#[test]
fn revoked_publication_reclaims_lookup_capacity_and_stays_dead() {
    let _guard = crate::runtime_test_guard();
    let pair = Pair::start(693, 694);
    let manager = pair.issuer_manager();
    let exports = &manager.service_exports;
    let peer = pair.recipient_session();
    // SAFETY: the pair owns the live actor.
    let target =
        connection::local_location_for_actor(manager, unsafe { (*pair.actor).id }).unwrap();
    // SAFETY: the pair owns the live actor.
    let actor_token =
        unsafe { crate::lifetime::live_actors::ActorIncarnation::of(pair.actor).token() };
    let mut authorities = Vec::new();
    let mut grants = Vec::new();
    for id in 1..=256 {
        let authority = crate::lifetime::local_handles::PublicationAuthority::new(actor_token);
        let pending = exports.begin_lookup(peer, id).unwrap();
        match exports.grant(
            peer,
            id,
            target,
            service_contract(HANDLER),
            Some(authority.clone()),
            Some(&pending),
        ) {
            Ok(offer) => {
                authorities.push(authority);
                grants.push(offer);
            }
            Err(AskError::WorkerAtCapacity) => {
                exports.finish_lookup(peer, id, &pending);
                break;
            }
            Err(other) => panic!("unexpected grant failure: {other:?}"),
        }
    }
    assert!(!grants.is_empty());
    // Revoke the first publication without releasing the client's handle.
    authorities[0].revoke();
    let revoked_grant = grants[0].grant_id;
    let pending = exports.begin_lookup(peer, 9_999).unwrap();
    let replacement = exports.grant(
        peer,
        9_999,
        target,
        service_contract(HANDLER),
        Some(crate::lifetime::local_handles::PublicationAuthority::new(
            actor_token,
        )),
        Some(&pending),
    );
    assert!(
        replacement.is_ok(),
        "revoking a publication must reclaim its lookup slot: {replacement:?}"
    );
    // Retained stale grant still answers Dead (`StaleRef`), never `Unauthorized`.
    let alive = AtomicBool::new(false);
    assert_eq!(
        exports.claim_observation(target, peer, revoked_grant, &alive, || ()),
        Err(AskError::StaleRef)
    );
    // A different peer still receives `Unauthorized`.
    assert_eq!(
        exports.claim_observation(target, pair.issuer_session(), revoked_grant, &alive, || ()),
        Err(AskError::Unauthorized)
    );
    for offer in &grants {
        exports.release_lookup(peer, offer.request_id);
    }
    exports.release_lookup(peer, 9_999);
    pair.stop();
}

/// Transport loss and deadline expiry on remote lookup must preserve
/// partition/timeout errors rather than collapsing into `NotFound` (`StaleRef`).
#[test]
fn remote_lookup_preserves_connection_drop_and_timeout_errors() {
    let _guard = crate::runtime_test_guard();
    let pair = Pair::start(697, 698);
    let issuer = &pair.issuer_manager().service_exports;
    let publication = publish_ledger(&pair);
    let (readiness, waker) = crate::wake::blocking::Readiness::new();
    issuer.lookup_issued.arm(true);
    let release = ReleaseGate(Arc::clone(&issuer.lookup_issued));
    let remote = lookup::RemoteLookup::start(
        pair.recipient_manager(),
        "ledger",
        Some(service_contract(HANDLER)),
        &waker,
    )
    .unwrap();
    assert!(issuer.lookup_issued.wait_until_entered());

    // Fail the pending connection on the recipient before the reply arrives.
    let conn_id =
        connection::claim_send_by_identity(pair.recipient_manager(), pair.issuer_id(), None)
            .expect("recipient connection")
            .connection_id();
    fail_remote_replies_for_connection(pair.recipient_manager(), conn_id);
    while !remote.ready() {
        readiness.wait();
    }
    assert_eq!(
        lookup::Lookup::Remote(remote).take(),
        Err(AskError::ConnectionDropped)
    );
    drop(release);

    // Timed-out lookup via hew_remote_call_take reports Timeout, not StaleRef.
    let (_, waker2) = crate::wake::blocking::Readiness::new();
    let remote2 = lookup::RemoteLookup::start(
        pair.recipient_manager(),
        "ledger",
        Some(service_contract(HANDLER)),
        &waker2,
    )
    .unwrap();
    let mut call = super::super::HewRemoteCall {
        route: super::super::RemoteCallRoute::Lookup(Box::new(lookup::Lookup::Remote(remote2))),
        timer: std::ptr::null_mut(),
        timed_out: true,
        deadline: crate::request_deadline::RequestDeadline::default(),
        dispatch: std::ptr::null(),
        msg_type: 0,
        reply_size: 0,
        failure: None,
        blocked: None,
    };
    let mut out_handle: usize = 0;
    // SAFETY: `call` and `out_handle` are valid for this call.
    let status = unsafe {
        super::super::remote_call::hew_remote_call_take(&raw mut call, (&raw mut out_handle).cast())
    };
    assert_eq!(status, AskError::Timeout as i32);

    // SAFETY: this test owns the sole publication lease.
    unsafe { names::hew_publication_close(publication) };
    pair.stop();
}

/// Retiring a session (SWIM burial) must not drop pending lookup releases
/// before same-session reconnect/readmission, and completed unsuccessful
/// lookups must not enqueue releases that could evict real handle releases.
#[test]
fn burial_and_denied_lookups_do_not_lose_pending_lookup_releases() {
    let _guard = crate::runtime_test_guard();
    let pair = Pair::start(699, 700);
    let publication = publish_ledger(&pair);
    let issuer = &pair.issuer_manager().service_exports;
    let recipient_exports = &pair.recipient_manager().service_exports;
    let (readiness, waker) = crate::wake::blocking::Readiness::new();
    let remote = lookup::RemoteLookup::start(
        pair.recipient_manager(),
        "ledger",
        Some(service_contract(HANDLER)),
        &waker,
    )
    .unwrap();
    while !remote.ready() {
        readiness.wait();
    }
    let handle = lookup::Lookup::Remote(remote).take().unwrap();
    assert_eq!(issuer.lookup_count_for_test(), 1);

    // Disconnect before releasing the handle, then bury the issuer session.
    let conn_id =
        connection::claim_send_by_identity(pair.recipient_manager(), pair.issuer_id(), None)
            .expect("recipient connection")
            .connection_id();
    // SAFETY: recipient manager is pinned for the lifetime of `pair`.
    unsafe { connection::hew_connmgr_remove((*pair.recipient.as_ptr()).conn_mgr, conn_id) };
    crate::lifetime::local_handles::hew_actor_handle_release(handle);
    recipient_exports.retire_session(pair.issuer_session());
    assert_eq!(issuer.lookup_count_for_test(), 1);

    // Reconnect and verify the release survives burial and reaches the issuer.
    issuer.lookup_released.arm(false);
    // SAFETY: both nodes stay live; this publishes a successor connection.
    unsafe { connect_with_retry(pair.recipient.as_ptr(), &pair.address) };
    assert!(issuer.lookup_released.wait_until_entered());
    assert!(eventually(|| issuer.lookup_count_for_test() == 0));

    // A denied lookup must not send or enqueue a spurious lookup release.
    let (ready2, waker2) = crate::wake::blocking::Readiness::new();
    let denied = lookup::RemoteLookup::start(
        pair.recipient_manager(),
        "absent-name",
        Some(service_contract(HANDLER)),
        &waker2,
    )
    .unwrap();
    while !denied.ready() {
        ready2.wait();
    }
    assert_eq!(
        lookup::Lookup::Remote(denied).take(),
        Err(AskError::StaleRef)
    );

    // SAFETY: this test owns the sole publication lease.
    unsafe { names::hew_publication_close(publication) };
    pair.stop();
}

/// Stateless lookup grant authentication preserves `Dead` (`StaleRef`) across
/// arbitrarily many revoked publications without retaining history.
#[test]
fn revoked_lookup_stays_dead_past_history_scale() {
    let _guard = crate::runtime_test_guard();
    let pair = Pair::start(701, 702);
    let manager = pair.issuer_manager();
    let exports = &manager.service_exports;
    let peer = pair.recipient_session();
    // SAFETY: the pair owns the live actor.
    let target =
        connection::local_location_for_actor(manager, unsafe { (*pair.actor).id }).unwrap();
    // SAFETY: the pair owns the live actor.
    let actor_token =
        unsafe { crate::lifetime::live_actors::ActorIncarnation::of(pair.actor).token() };

    let mut first_grant = 0;
    for id in 1..=4_100_u64 {
        let authority = crate::lifetime::local_handles::PublicationAuthority::new(actor_token);
        let pending = exports.begin_lookup(peer, id).unwrap();
        let offer = exports
            .grant(
                peer,
                id,
                target,
                service_contract(HANDLER),
                Some(authority.clone()),
                Some(&pending),
            )
            .expect("revoked publications free capacity immediately");
        if id == 1 {
            first_grant = offer.grant_id;
        }
        authority.revoke();
    }

    let alive = AtomicBool::new(false);
    assert_eq!(
        exports.claim_observation(target, peer, first_grant, &alive, || ()),
        Err(AskError::StaleRef),
        "first revoked lookup grant must still report Dead after 4,100 revocations"
    );
    assert_eq!(
        exports.claim_observation(target, pair.issuer_session(), first_grant, &alive, || ()),
        Err(AskError::Unauthorized),
        "a different peer must still receive Unauthorized"
    );
    pair.stop();
}

/// An already-expired lookup deadline must fail with `Timeout` (`Partition`),
/// never `StaleRef` (`NotFound`).
#[test]
fn expired_lookup_deadline_reports_timeout() {
    let _guard = crate::runtime_test_guard();
    let (_, waker) = crate::wake::blocking::Readiness::new();
    let name = hew_cabi::string::string_from_str("anything");
    // Deadline 0 is strictly in the past relative to monotonic clock.
    // SAFETY: `name` and `waker` are live for this call.
    let call =
        unsafe { lookup::hew_node_lookup_new(name, 1, std::ptr::null(), 0, 0, waker.descriptor()) };
    let mut out_handle: usize = 0;
    // SAFETY: `call` is owned by this test and `out_handle` is writable.
    let status = unsafe {
        super::super::remote_call::hew_remote_call_take(call, (&raw mut out_handle).cast())
    };
    // SAFETY: `call` and `name` are owned by this test.
    unsafe {
        super::super::remote_call::hew_remote_call_free(call);
        hew_cabi::string::string_release(name);
    }
    assert_eq!(status, AskError::Timeout as i32);
}

/// Disconnected handle releases stay in the unsent set until transmitted, so a
/// burst of >256 cancelled in-flight lookup releases cannot evict them.
#[test]
fn disconnected_handle_release_survives_pending_lookup_burst() {
    let _guard = crate::runtime_test_guard();
    let pair = Pair::start(703, 704);
    let publication = publish_ledger(&pair);
    let issuer = &pair.issuer_manager().service_exports;
    let recipient_exports = &pair.recipient_manager().service_exports;
    let (readiness, waker) = crate::wake::blocking::Readiness::new();
    let remote = lookup::RemoteLookup::start(
        pair.recipient_manager(),
        "ledger",
        Some(service_contract(HANDLER)),
        &waker,
    )
    .unwrap();
    while !remote.ready() {
        readiness.wait();
    }
    let handle = lookup::Lookup::Remote(remote).take().unwrap();
    assert_eq!(issuer.lookup_count_for_test(), 1);

    // Disconnect, release the acquired handle, then enqueue 260 pending
    // (unacquired) lookup releases for the same disconnected issuer.
    let conn_id =
        connection::claim_send_by_identity(pair.recipient_manager(), pair.issuer_id(), None)
            .expect("recipient connection")
            .connection_id();
    // SAFETY: recipient manager is pinned for the lifetime of `pair`.
    unsafe { connection::hew_connmgr_remove((*pair.recipient.as_ptr()).conn_mgr, conn_id) };
    crate::lifetime::local_handles::hew_actor_handle_release(handle);
    for burst_id in 50_000..50_260_u64 {
        recipient_exports.relinquish(pair.issuer_session(), burst_id, false);
    }
    assert_eq!(issuer.lookup_count_for_test(), 1);

    // Reconnect; the acquired handle's unsent release must survive the burst.
    // SAFETY: both nodes stay live; this publishes a successor connection.
    unsafe { connect_with_retry(pair.recipient.as_ptr(), &pair.address) };
    assert!(
        eventually(|| issuer.lookup_count_for_test() == 0),
        "acquired handle release must not be evicted by pending lookup releases"
    );

    // SAFETY: this test owns the sole publication lease.
    unsafe { names::hew_publication_close(publication) };
    pair.stop();
}

/// Wrapping the 31-bit lookup sequence rotates the signing key instead of
/// permanently disabling grants, while keeping earlier revoked grants `Dead`.
#[test]
fn lookup_sequence_wraparound_rotates_key_and_preserves_revoked_grants() {
    let _guard = crate::runtime_test_guard();
    let pair = Pair::start(705, 706);
    let manager = pair.issuer_manager();
    let exports = &manager.service_exports;
    let peer = pair.recipient_session();
    // SAFETY: the pair owns the live actor.
    let target =
        connection::local_location_for_actor(manager, unsafe { (*pair.actor).id }).unwrap();
    // SAFETY: the pair owns the live actor.
    let actor_token =
        unsafe { crate::lifetime::live_actors::ActorIncarnation::of(pair.actor).token() };

    exports.set_next_lookup_seq_for_test(0x7fff_ffff);
    let auth1 = crate::lifetime::local_handles::PublicationAuthority::new(actor_token);
    let p1 = exports.begin_lookup(peer, 1).unwrap();
    let grant1 = exports
        .grant(
            peer,
            1,
            target,
            service_contract(HANDLER),
            Some(auth1.clone()),
            Some(&p1),
        )
        .expect("final sequence grant must succeed");
    auth1.revoke();

    // Next grant wraps sequence and rotates the key rather than failing.
    let auth2 = crate::lifetime::local_handles::PublicationAuthority::new(actor_token);
    let p2 = exports.begin_lookup(peer, 2).unwrap();
    let grant2 = exports
        .grant(
            peer,
            2,
            target,
            service_contract(HANDLER),
            Some(auth2),
            Some(&p2),
        )
        .expect("wrapped sequence must rotate key and allocate new grant");
    assert_ne!(grant1.grant_id, grant2.grant_id);

    // Revoked grant from the previous key generation still reports Dead.
    let alive = AtomicBool::new(false);
    assert_eq!(
        exports.claim_observation(target, peer, grant1.grant_id, &alive, || ()),
        Err(AskError::StaleRef)
    );
    assert_eq!(
        exports.claim_observation(
            target,
            pair.issuer_session(),
            grant1.grant_id,
            &alive,
            || ()
        ),
        Err(AskError::Unauthorized)
    );
    exports.release_lookup(peer, 2);
    pair.stop();
}

/// Replaying an unsent acquired release when the recent ring is already full
/// must retain the newly transmitted release at the newest tail rather than
/// letting older entries evict it, and dropping handles from superseded
/// sessions must never recreate dead session queues.
#[test]
fn replay_retains_newest_release_and_ignores_superseded_sessions() {
    let _guard = crate::runtime_test_guard();
    let pair = Pair::start(707, 708);
    let recipient_exports = &pair.recipient_manager().service_exports;
    let issuer_session = pair.issuer_session();

    // Fill the recent_acquired ring to 256 while connected.
    for id in 1..=256_u64 {
        recipient_exports.relinquish(issuer_session, id, true);
    }

    // Disconnect and record a brand-new acquired release (257).
    let conn_id =
        connection::claim_send_by_identity(pair.recipient_manager(), pair.issuer_id(), None)
            .expect("recipient connection")
            .connection_id();
    // SAFETY: recipient manager is pinned for the lifetime of `pair`.
    unsafe { connection::hew_connmgr_remove((*pair.recipient.as_ptr()).conn_mgr, conn_id) };
    recipient_exports.relinquish(issuer_session, 257, true);

    // Reconnect and replay: 257 must remain in the recent_acquired ring.
    // SAFETY: both nodes stay live; this publishes a successor connection.
    unsafe { connect_with_retry(pair.recipient.as_ptr(), &pair.address) };
    assert!(
        recipient_exports.has_recent_acquired_release_for_test(issuer_session, 257),
        "newly transmitted acquired release must not be evicted by older ring entries"
    );

    // Supersede the issuer session; late drops for the old session must be ignored.
    let successor = NodeSessionIdentity {
        node_id: issuer_session.node_id,
        session_incarnation: issuer_session.session_incarnation + 1,
    };
    recipient_exports.observe_session(successor);
    assert_eq!(recipient_exports.lookup_release_sessions_for_test(), 0);
    recipient_exports.relinquish(issuer_session, 999, true);
    assert_eq!(
        recipient_exports.lookup_release_sessions_for_test(),
        0,
        "superseded session must not recreate unreplayable release queues"
    );
    pair.stop();
}
