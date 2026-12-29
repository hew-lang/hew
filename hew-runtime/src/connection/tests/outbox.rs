//! One connection's send queue: order, bounds, cancellation, and a peer that
//! stops reading while others do not.

use super::*;
use crate::connection::outbox::{Bound, QUEUE_LIMIT};
use crate::internal::types::AskError;
use std::collections::HashSet;

#[derive(Default)]
struct Wire {
    sent: Vec<(c_int, Vec<u8>)>,
    /// Peers that read nothing until they are removed from here.
    stalled: HashSet<c_int>,
    /// Connections with a write that has begun and is stalled.
    held: HashSet<c_int>,
    closed: HashSet<c_int>,
}

#[derive(Default)]
struct Peers {
    wire: Mutex<Wire>,
    changed: Condvar,
}

impl Peers {
    fn wait_until(&self, mut ready: impl FnMut(&Wire) -> bool) {
        let mut wire = self.wire.lock_or_recover();
        while !ready(&wire) {
            wire = self.changed.wait_or_recover(wire);
        }
    }

    fn stall(&self, conn: c_int) {
        self.wire.lock_or_recover().stalled.insert(conn);
    }

    fn resume(&self, conn: c_int) {
        self.wire.lock_or_recover().stalled.remove(&conn);
        self.changed.notify_all();
    }

    fn sent(&self, conn: c_int) -> Vec<Vec<u8>> {
        let wire = self.wire.lock_or_recover();
        wire.sent
            .iter()
            .filter(|(to, _)| *to == conn)
            .map(|(_, bytes)| bytes.clone())
            .collect()
    }
}

unsafe extern "C" fn peers_send(
    peers: *mut std::ffi::c_void,
    conn: c_int,
    data: *const std::ffi::c_void,
    len: usize,
) -> c_int {
    // SAFETY: the fixture installs its `Peers` as the transport.
    let peers = unsafe { &*peers.cast::<Peers>() };
    // SAFETY: the transport contract passes `len` readable bytes.
    let bytes = unsafe { std::slice::from_raw_parts(data.cast::<u8>(), len) }.to_vec();
    let mut wire = peers.wire.lock_or_recover();
    while wire.stalled.contains(&conn) && !wire.closed.contains(&conn) {
        wire.held.insert(conn);
        peers.changed.notify_all();
        wire = peers.changed.wait_or_recover(wire);
    }
    wire.held.remove(&conn);
    if wire.closed.contains(&conn) {
        return -1;
    }
    wire.sent.push((conn, bytes));
    peers.changed.notify_all();
    c_int::try_from(len).expect("test frames fit c_int")
}

unsafe extern "C" fn peers_close(peers: *mut std::ffi::c_void, conn: c_int) {
    // SAFETY: the fixture installs its `Peers` as the transport.
    let peers = unsafe { &*peers.cast::<Peers>() };
    peers.wire.lock_or_recover().closed.insert(conn);
    peers.changed.notify_all();
}

struct Fixture {
    mgr: *mut HewConnMgr,
    transport: *mut HewTransport,
    _ops: Box<crate::transport::HewTransportOps>,
    peers: Box<Peers>,
}

impl Fixture {
    fn new() -> Self {
        let peers = Box::<Peers>::default();
        let ops = Box::new(crate::transport::HewTransportOps {
            connect: None,
            listen: None,
            accept: None,
            send: Some(peers_send),
            recv: None,
            close_conn: Some(peers_close),
            destroy: None,
        });
        let transport = Box::into_raw(Box::new(HewTransport {
            ops: &raw const *ops,
            r#impl: std::ptr::from_ref::<Peers>(&peers).cast_mut().cast(),
        }));
        // SAFETY: the transport outlives the manager, which Drop frees first.
        let mgr = unsafe {
            hew_connmgr_new(
                transport,
                None,
                std::ptr::null_mut(),
                std::ptr::null_mut(),
                1,
            )
        };
        // SAFETY: nothing else uses the new manager yet.
        unsafe {
            (*mgr).local_identity = Some(test_node_identity(1));
            (*mgr).local_session_incarnation = Some(1);
        }
        Self {
            mgr,
            transport,
            _ops: ops,
            peers,
        }
    }

    fn manager(&self) -> &HewConnMgr {
        // SAFETY: the fixture owns the live manager.
        unsafe { &*self.mgr }
    }

    /// Publish a connection to the node at `slot`, returning its publication.
    fn connect(&self, slot: u16, conn: c_int) -> u64 {
        let mut actor =
            ConnectionActor::new(conn, Arc::new(ChannelProtection::queued_test_transport()));
        actor.peer_node_id = slot;
        actor.peer_feature_flags = HEW_FEATURE_SUPPORTS_GOSSIP;
        actor.state.store(CONN_STATE_ACTIVE, Ordering::Release);
        self.manager()
            .connections
            .access(|connections| connections.push(actor));
        test_publish_claim(self.manager(), slot, conn)
    }

    fn claim(&self, conn: c_int) -> SendClaim {
        claim_send(self.manager(), conn, None).expect("a published connection")
    }

    /// Stall `conn` with its first frame being written.
    fn stall(&self, conn: c_int) {
        self.peers.stall(conn);
        assert!(self.claim(conn).queue(vec![0]));
        self.peers.wait_until(|wire| wire.held.contains(&conn));
    }
}

impl Drop for Fixture {
    fn drop(&mut self) {
        // SAFETY: the fixture owns the manager and its transport.
        unsafe { free_test_manager_and_transport(self.mgr, self.transport) };
    }
}

#[test]
fn a_stalled_peer_holds_up_nobody_else_and_keeps_its_order() {
    let _guard = crate::runtime_test_guard();
    let fixture = Fixture::new();
    fixture.connect(2, 10);
    fixture.connect(3, 11);
    fixture.stall(10);

    for frame in 1..50 {
        assert!(fixture.claim(10).queue(vec![frame]));
    }
    assert!(fixture.claim(11).queue(vec![7]));
    fixture.peers.wait_until(|wire| !wire.sent.is_empty());
    assert_eq!(fixture.peers.sent(11), [[7]]);
    assert!(fixture.peers.sent(10).is_empty());

    fixture.peers.resume(10);
    fixture.peers.wait_until(|wire| wire.sent.len() == 51);
    assert_eq!(
        fixture.peers.sent(10),
        (0..50).map(|frame| vec![frame]).collect::<Vec<_>>()
    );
}

#[test]
fn failure_detector_messages_pass_a_full_queue_and_keep_the_newest() {
    let _guard = crate::runtime_test_guard();
    let fixture = Fixture::new();
    fixture.connect(2, 10);
    fixture.stall(10);
    let claim = fixture.claim(10);
    claim.channel().outbox.occupy_for_test(QUEUE_LIMIT);
    assert!(claim.clone().queue(vec![1]));
    for probe in 100..120 {
        assert!(claim.clone().queue_probe(vec![probe]));
    }

    fixture.peers.resume(10);
    fixture.peers.wait_until(|wire| wire.sent.len() == 18);
    let mut expected = vec![vec![0]];
    expected.extend((104..120).map(|probe| vec![probe]));
    expected.push(vec![1]);
    assert_eq!(fixture.peers.sent(10), expected);
}

#[test]
fn a_call_waits_for_room_and_is_woken_by_it() {
    let _guard = crate::runtime_test_guard();
    let fixture = Fixture::new();
    fixture.connect(2, 10);
    let claim = fixture.claim(10);
    let (readiness, waker) = crate::wake::blocking::Readiness::new();
    assert!(!claim.wait_as(1, &waker));

    claim.channel().outbox.occupy_for_test(QUEUE_LIMIT);
    assert!(claim.queue_full());
    assert!(claim.wait_as(1, &waker));
    claim.channel().outbox.vacate_for_test(QUEUE_LIMIT);
    assert!(readiness.wait_until(std::time::Instant::now() + Duration::from_mins(1)));
    assert!(!claim.wait_as(1, &waker));
}

/// A peer that sends requests and reads none of the refusals.
#[test]
fn unread_refusals_close_the_connection_and_release_every_frame() {
    let _guard = crate::runtime_test_guard();
    let fixture = Fixture::new();
    fixture.connect(2, 10);
    fixture.stall(10);
    let claim = fixture.claim(10);
    let payload = Arc::new(());
    let finished = Arc::new(AtomicUsize::new(0));
    let send = |size: usize| {
        let (held, done) = (Arc::clone(&payload), Arc::clone(&finished));
        claim.clone().submit(
            size,
            move || {
                drop(held);
                Some(vec![9])
            },
            move |result| {
                assert!(result.is_err());
                done.fetch_add(1, Ordering::SeqCst);
            },
        )
    };
    let half = QUEUE_LIMIT / 2;
    send(half).unwrap();
    assert_eq!(send(half), Err(AskError::ConnectionDropped));
    assert!(!claim.channel().valid());
    assert!(claim_send(fixture.manager(), 10, None).is_none());

    // What was queued fails once the held write ends.
    fixture.peers.resume(10);
    while finished.load(Ordering::SeqCst) == 0 {
        std::thread::yield_now();
    }
    assert_eq!(finished.load(Ordering::SeqCst), 1);
    drop(claim);
    assert_eq!(Arc::strong_count(&payload), 1);
    assert_eq!(fixture.peers.sent(10), [[0]]);
}

#[test]
fn a_cancelled_frame_leaves_the_queue_with_its_bytes() {
    let _guard = crate::runtime_test_guard();
    let fixture = Fixture::new();
    fixture.connect(2, 10);
    fixture.stall(10);
    let claim = fixture.claim(10);
    let payload = Arc::new(());
    let held = Arc::clone(&payload);
    let queued = claim
        .clone()
        .submit_admitted(
            QUEUE_LIMIT,
            move || {
                drop(held);
                Some(vec![1])
            },
            |_, _| panic!("a cancelled frame has no completion"),
        )
        .unwrap();
    assert!(claim.queue_full());
    queued.cancel();
    assert!(!claim.queue_full());
    assert_eq!(Arc::strong_count(&payload), 1);
    queued.cancel();

    assert!(claim.queue(vec![2]));
    fixture.peers.resume(10);
    fixture.peers.wait_until(|wire| wire.sent.len() == 2);
    assert_eq!(fixture.peers.sent(10), [[0], [2]]);
}

/// Without a runtime there is no pool thread, as when 64 others are taken.
#[test]
fn a_sender_that_waits_writes_for_itself() {
    let fixture = Fixture::new();
    fixture.connect(2, 10);
    assert!(fixture.claim(10).send_and_wait(vec![1]));
    assert_eq!(fixture.peers.sent(10), [[1]]);
}

/// Removing a connection frees its queue even though the peer never reads.
#[test]
fn removal_ends_a_stalled_write_and_fails_what_is_queued() {
    let _guard = crate::runtime_test_guard();
    let fixture = Fixture::new();
    fixture.connect(2, 10);
    fixture.stall(10);
    let (failed, seen) = std::sync::mpsc::channel();
    for _ in 0..3 {
        let failed = failed.clone();
        fixture
            .claim(10)
            .submit(
                1,
                || Some(vec![1]),
                move |result| failed.send(result.is_err()).unwrap(),
            )
            .unwrap();
    }
    drop(failed);
    // SAFETY: the fixture's manager is live.
    unsafe { hew_connmgr_remove(fixture.mgr, 10) };
    assert_eq!(seen.iter().collect::<Vec<_>>(), [true; 3]);
}

/// Peer 2 opens circuits to peers 3 and 4 through this node. Peer 3 stops
/// reading; the other circuit and the carrier they share go on.
#[test]
fn a_stalled_relay_destination_costs_only_its_own_circuit() {
    use crate::connection::relay::handle_control;
    use crate::envelope::{wire_session, CTRL_RELAY_CHUNK, CTRL_RELAY_CLOSE, CTRL_RELAY_OPEN};
    use crate::node_protocol_generated::{RelayChunk, RelayOpen};
    use hew_codec::Format::Cbor;

    let _guard = crate::runtime_test_guard();
    let fixture = Fixture::new();
    let source = fixture.connect(2, 10);
    fixture.connect(3, 11);
    fixture.connect(4, 12);
    fixture.stall(11);
    let session = |slot| {
        wire_session(crate::envelope::NodeSessionIdentity {
            node_id: test_node_identity(slot),
            session_incarnation: 1,
        })
    };
    let control = |kind, payload| {
        let frame = ControlFrame {
            version: WIRE_VERSION,
            ctrl_kind: kind,
            payload,
        };
        handle_control(fixture.mgr, 10, source, &frame);
    };
    let open = |circuit, target| {
        control(
            CTRL_RELAY_OPEN,
            RelayOpen {
                circuit,
                origin: session(2),
                target: session(target),
            }
            .encode(Cbor),
        );
    };
    let chunk = |circuit, offset, body: &[u8]| {
        control(
            CTRL_RELAY_CHUNK,
            RelayChunk {
                circuit,
                offset,
                body: body.to_vec(),
            }
            .encode(Cbor),
        );
    };
    let kinds = |conn| {
        fixture
            .peers
            .sent(conn)
            .iter()
            .filter_map(|bytes| match decode_wire_frame(bytes) {
                Ok(WireFrame::Control(control)) => Some(control.ctrl_kind),
                _ => None,
            })
            .collect::<Vec<_>>()
    };

    // The open to the stalled peer holds no lock that another open needs.
    open(1, 3);
    open(2, 4);
    chunk(1, 0, b"stalled");
    chunk(2, 0, b"healthy");
    fixture
        .peers
        .wait_until(|wire| wire.sent.iter().filter(|(conn, _)| *conn == 12).count() == 2);
    assert_eq!(kinds(12), [CTRL_RELAY_OPEN, CTRL_RELAY_CHUNK]);

    // A full destination closes the circuit that needs it, at both ends.
    fixture
        .claim(11)
        .channel()
        .outbox
        .occupy_for_test(QUEUE_LIMIT);
    chunk(1, 7, b"no room");
    chunk(2, 7, b"goes on");
    fixture
        .peers
        .wait_until(|wire| wire.sent.iter().filter(|(conn, _)| *conn == 12).count() == 3);
    fixture
        .peers
        .wait_until(|wire| wire.sent.iter().any(|(conn, _)| *conn == 10));
    assert_eq!(kinds(10), [CTRL_RELAY_CLOSE]);
    assert!(claim_send(fixture.manager(), 10, Some(source)).is_some());
    assert!(claim_send(fixture.manager(), 11, None).is_some());
}

/// Program work that fills the blocking pool must not silence this node.
#[test]
fn frames_go_out_while_every_blocking_thread_is_busy() {
    type Gate = Arc<(Mutex<bool>, Condvar)>;
    struct Open(Gate);
    impl Drop for Open {
        fn drop(&mut self) {
            *self.0 .0.lock_or_recover() = true;
            self.0 .1.notify_all();
        }
    }
    unsafe extern "C" fn hold(context: *mut std::ffi::c_void) {
        // SAFETY: the test gives each job its own boxed gate and sender.
        let (gate, entered) =
            *unsafe { Box::from_raw(context.cast::<(Gate, std::sync::mpsc::Sender<()>)>()) };
        entered.send(()).expect("the test waits for every thread");
        let mut open = gate.0.lock_or_recover();
        while !*open {
            open = gate.1.wait_or_recover(open);
        }
    }

    let _guard = crate::runtime_test_guard();
    let fixture = Fixture::new();
    fixture.connect(2, 10);
    let pool = crate::blocking_pool::shared_blocking_pool_opt().expect("a runtime pool");
    let gate = Gate::default();
    let _open = Open(Arc::clone(&gate));
    let (entered, busy) = std::sync::mpsc::channel::<()>();
    for _ in 0..crate::blocking_pool::HEW_BLOCKING_POOL_MAX {
        let job = Box::into_raw(Box::new((Arc::clone(&gate), entered.clone())));
        // SAFETY: the runtime owns the live pool, and each job owns its box.
        let status =
            unsafe { crate::blocking_pool::hew_blocking_pool_submit(pool, hold, job.cast()) };
        assert_eq!(status, 0);
    }
    for _ in 0..crate::blocking_pool::HEW_BLOCKING_POOL_MAX {
        busy.recv().expect("every thread takes a job");
    }

    let claim = fixture.claim(10);
    assert!(claim.clone().queue_probe(vec![1]));
    fixture.peers.wait_until(|wire| wire.sent.len() == 1);
    // A reply is queued as admitted work.
    claim
        .submit_admitted(1, || Some(vec![2]), |_, _| {})
        .expect("a reply is accepted");
    fixture.peers.wait_until(|wire| wire.sent.len() == 2);
    assert_eq!(fixture.peers.sent(10), [[1], [2]]);
}

#[test]
fn announced_names_do_not_count_as_unread_by_the_peer() {
    use crate::connection::gossip::{registry_gossip_intent, send_registry_intent};

    let _guard = crate::runtime_test_guard();
    let registry = crate::hew_node::HewRegistry::default();
    let fixture = Fixture::new();
    let publication = fixture.connect(2, 10);
    // SAFETY: nothing else uses the manager, and the registry outlives it.
    unsafe { (*fixture.mgr).registry = &raw const registry };
    fixture.stall(10);
    let claim = fixture.claim(10);
    // The peer's own bound has room for one more frame at most.
    claim
        .clone()
        .submit(QUEUE_LIMIT - 1024, || Some(vec![1]), |_| {})
        .expect("the bound still holds this frame");

    let location = test_location(1, 0x11);
    for name in 0..8 {
        let intent = registry_gossip_intent(format!("name{name}"), location, None, true)
            .expect("a valid name");
        assert_eq!(
            send_registry_intent(fixture.manager(), 10, publication, &intent, Bound::Sender),
            0
        );
    }
    assert!(claim.channel().valid());
    fixture.peers.resume(10);
    fixture.peers.wait_until(|wire| wire.sent.len() == 10);
}

/// A program that keeps changing its names, and a peer that reads too slowly.
#[test]
fn unread_name_changes_close_the_connection() {
    let _guard = crate::runtime_test_guard();
    let registry = crate::hew_node::HewRegistry::default();
    let fixture = Fixture::new();
    fixture.connect(2, 10);
    // SAFETY: nothing else uses the manager, and the registry outlives it.
    unsafe { (*fixture.mgr).registry = &raw const registry };
    fixture.stall(10);
    let claim = fixture.claim(10);
    // Room for a few more changes.
    claim
        .clone()
        .submit(QUEUE_LIMIT - 2048, || Some(vec![1]), |_| {})
        .expect("the bound still holds this frame");

    let location = test_location(1, 0x11);
    let sent = (0..8)
        // SAFETY: the fixture's manager outlives the call.
        .map(|_| unsafe {
            crate::connection::hew_connmgr_broadcast_registry_gossip(
                fixture.mgr,
                "name",
                location,
                true,
            )
        })
        .collect::<Vec<_>>();
    assert_eq!(sent.first(), Some(&1));
    assert_eq!(sent.last(), Some(&0));
    assert!(!claim.channel().valid());
    fixture.peers.resume(10);
}
