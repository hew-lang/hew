//! Bounded relay carriage for ordinary end-to-end admitted peer sessions.

use std::collections::{HashMap, VecDeque};
use std::ffi::c_int;
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::sync::{Arc, Mutex, Weak};
use std::time::{Duration, Instant};

use crate::envelope::{self, ControlFrame, NodeSessionIdentity};
use crate::node_identity::NodeId;
use crate::node_protocol_generated as wire;
use crate::peer_binding::{ClaimState, ConnectionOrigin};
use crate::set_last_error;
use crate::transport::{
    connection_attempt_remaining, with_connection_attempt_deadline, CONNECTION_ATTEMPT_TIMEOUT,
};
use crate::util::MutexExt;

use super::identity_claim::{local_dials_first, AdmissionStart};
use super::reconnect::{next_publication_token, track_worker};
use super::send::{claim_send, SendClaim};
use super::{HewConnMgr, ReconnectOwner, SendConnMgr};

pub(super) mod transport;
use transport::Endpoint;

const CHUNK_BYTES: usize = 32 * 1024;
/// Circuits that end at this node: one per peer it reaches through a relay.
/// Twice the 64-node design bound, because a circuit's slot stays taken until
/// its last reader and sender let go, which can be after its successor opens.
const MAX_ENDPOINTS: usize = 128;
/// Circuits one carrier may take part in. A carrier leads to one peer, so in
/// a cluster of `n` nodes at most `n - 2` circuits start or end there. The
/// limit is per carrier so that a node that every other seeds can still join
/// every pair of them.
const MAX_CARRIED: usize = 128;
/// Circuits forwarded between the same two carriers. Two members need one, or
/// briefly more while they replace it, so that neither can use up the other's
/// share.
const MAX_PAIRED: usize = 8;
/// How long a forwarded chunk waits for room on a carrier whose queue is full,
/// before its circuit is closed.
const FORWARD_WAIT: Duration = Duration::from_secs(1);
/// Opens a node may have under way at once; see [`OpenWindow`].
const OPENS: std::ops::RangeInclusive<usize> = 1..=16;
/// An open that takes longer than this, and than twice the fastest so far,
/// counts as a sign of overload. It is half the failure detector's probe
/// timeout; the fastest open tells a distant peer from a busy host.
const PROMPT_OPEN: Duration = Duration::from_millis(250);

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub(super) struct Carrier {
    pub(super) conn: c_int,
    pub(super) publication: u64,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
struct CircuitKey {
    carrier: Carrier,
    id: u64,
}

#[derive(Debug)]
struct Circuit {
    left: CircuitKey,
    right: Option<CircuitKey>,
    /// Present on a circuit that ends here, which is a connection with an id.
    /// A forwarded circuit is only the pair of keys.
    endpoint: Option<Arc<Endpoint>>,
    conn_id: c_int,
    closed: AtomicBool,
}

#[derive(Debug)]
struct Pending {
    generation: u64,
    expected: NodeSessionIdentity,
    circuit: Weak<Circuit>,
}

/// How many circuits this node opens at once.
///
/// Every member of a forming cluster opens a circuit to about half the others.
/// On hosts too slow for that many handshakes at once, all of them would run
/// out of time together and start over, for ever, and the failure detector's
/// probes would be late too. A session that opens promptly widens the window by
/// one, a slow one narrows it by one, and an attempt that runs out of time
/// halves it, so the members settle on a rate their hosts can carry.
#[derive(Debug)]
struct OpenWindow {
    size: usize,
    fastest: Duration,
}

impl Default for OpenWindow {
    fn default() -> Self {
        Self {
            size: *OPENS.start(),
            fastest: CONNECTION_ATTEMPT_TIMEOUT,
        }
    }
}

impl OpenWindow {
    fn finished(&mut self, attempt: Attempt) {
        self.size = match attempt {
            Attempt::Opened(took) => {
                self.fastest = self.fastest.min(took);
                if took <= PROMPT_OPEN.max(self.fastest * 2) {
                    self.size + 1
                } else {
                    self.size - 1
                }
            }
            Attempt::TimedOut => self.size / 2,
            Attempt::Refused => self.size,
        }
        .clamp(*OPENS.start(), *OPENS.end());
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Attempt {
    Opened(Duration),
    TimedOut,
    Refused,
}

#[derive(Debug, Default)]
struct State {
    closed: bool,
    circuits: HashMap<CircuitKey, Arc<Circuit>>,
    slots: Vec<Weak<Circuit>>,
    incoming_open: HashMap<Carrier, u64>,
    pending: HashMap<NodeId, Pending>,
    window: OpenWindow,
    /// Peers to open a circuit to once the window has room, oldest hint first.
    waiting: VecDeque<(Carrier, NodeSessionIdentity)>,
}

impl State {
    fn carried(&self, carrier: Carrier) -> usize {
        self.circuits
            .keys()
            .filter(|key| key.carrier == carrier)
            .count()
    }

    /// Circuits forwarded between `one` and `other`, whichever opened them.
    fn paired(&self, one: Carrier, other: Carrier) -> usize {
        let far = |key: &CircuitKey, circuit: &Circuit| {
            let right = circuit.right?;
            Some(if *key == right { circuit.left } else { right }.carrier)
        };
        self.circuits
            .iter()
            .filter(|(key, circuit)| key.carrier == one && far(key, circuit) == Some(other))
            .count()
    }

    /// Keep a hint until the window has room, replacing an older one for the
    /// same peer in place. Hints repeat, so one dropped here comes back.
    fn wait(&mut self, carrier: Carrier, expected: NodeSessionIdentity) {
        if let Some(waiting) = self
            .waiting
            .iter_mut()
            .find(|(_, waiting)| waiting.node_id == expected.node_id)
        {
            if waiting.1.session_incarnation <= expected.session_incarnation {
                *waiting = (carrier, expected);
            }
        } else if self.waiting.len() < MAX_ENDPOINTS {
            self.waiting.push_back((carrier, expected));
        }
    }

    /// The direct connection that `carrier`'s traffic leaves this node on.
    ///
    /// A relayed session can carry circuits too, but each one would add a
    /// layer of TLS and pass through the same relay twice. The relay that
    /// carries the session knows its members, so a circuit starts there.
    fn direct(&self, mut carrier: Carrier) -> Option<Carrier> {
        // A closed circuit may name a carrier whose slot was used again, so the
        // steps are bounded.
        for _ in 0..=self.slots.len() {
            if usize::try_from(carrier.conn).ok()? < crate::hew_node::listeners::DIRECT_SLOTS {
                return Some(carrier);
            }
            carrier = self
                .slots
                .iter()
                .filter_map(Weak::upgrade)
                .find(|circuit| circuit.conn_id == carrier.conn)?
                .left
                .carrier;
        }
        None
    }
}

#[derive(Debug, Default)]
pub(super) struct RelayHub {
    state: Mutex<State>,
    /// Allocating and queueing opens together preserves the per-carrier high-water fence.
    opens: Mutex<()>,
    pub(super) hint_cursor: AtomicUsize,
    full: crate::transport::FullTable,
}

impl RelayHub {
    fn report_full(&self) {
        self.full.refused(format_args!(
            "relayed session table is full; ignoring peers beyond {MAX_ENDPOINTS} relayed sessions"
        ));
    }

    fn install(
        &self,
        left: CircuitKey,
        right: Option<CircuitKey>,
        cancelled: &[Arc<AtomicBool>],
    ) -> Option<Arc<Circuit>> {
        let mut state = self.state.lock_or_recover();
        // Teardown sets the existing publication flag before taking this same
        // owner lock to close circuits. It either observes this installation,
        // or installation observes cancellation and refuses it.
        if state.closed
            || cancelled.iter().any(|flag| flag.load(Ordering::Acquire))
            || state.circuits.contains_key(&left)
            || right.is_some_and(|key| state.circuits.contains_key(&key))
        {
            return None;
        }
        if std::iter::once(left)
            .chain(right)
            .any(|key| state.carried(key.carrier) >= MAX_CARRIED)
            || right.is_some_and(|right| state.paired(left.carrier, right.carrier) >= MAX_PAIRED)
        {
            return None;
        }
        let slot = if right.is_none() {
            let slot = state
                .slots
                .iter()
                .position(|slot| slot.upgrade().is_none())
                .unwrap_or(state.slots.len());
            if slot >= MAX_ENDPOINTS {
                self.report_full();
                return None;
            }
            self.full.has_room();
            Some(slot)
        } else {
            None
        };
        let circuit = Arc::new(Circuit {
            conn_id: slot.map_or(Some(crate::transport::HEW_CONN_INVALID), |slot| {
                c_int::try_from(crate::hew_node::listeners::DIRECT_SLOTS + slot).ok()
            })?,
            left,
            right,
            endpoint: right.is_none().then(Arc::default),
            closed: AtomicBool::new(false),
        });
        match slot {
            Some(slot) if slot == state.slots.len() => state.slots.push(Arc::downgrade(&circuit)),
            Some(slot) => state.slots[slot] = Arc::downgrade(&circuit),
            None => {}
        }
        state.circuits.insert(left, Arc::clone(&circuit));
        if let Some(right) = right {
            state.circuits.insert(right, Arc::clone(&circuit));
        }
        Some(circuit)
    }

    fn accept_open(&self, key: CircuitKey, removed: &AtomicBool) -> bool {
        let mut state = self.state.lock_or_recover();
        if state.closed || removed.load(Ordering::Acquire) {
            return false;
        }
        let previous = state.incoming_open.entry(key.carrier).or_default();
        if key.id == 0 || key.id <= *previous {
            return false;
        }
        *previous = key.id;
        true
    }
}

fn local_session(manager: &HewConnMgr) -> Option<NodeSessionIdentity> {
    Some(NodeSessionIdentity {
        node_id: manager.local_identity?,
        session_incarnation: manager.local_session_incarnation?,
    })
}

/// The claim on a circuit's carrier, and `payload` framed for it.
fn carrier_frame(
    manager: &HewConnMgr,
    key: CircuitKey,
    kind: u64,
    payload: Vec<u8>,
) -> Option<(SendClaim, Vec<u8>)> {
    let claim = claim_send(manager, key.carrier.conn, Some(key.carrier.publication))?;
    let frame = envelope::encode_control_frame(&ControlFrame {
        version: envelope::WIRE_VERSION,
        ctrl_kind: kind,
        payload,
    })
    .ok()?;
    Some((claim, frame))
}

fn send_close(manager: &HewConnMgr, key: CircuitKey) {
    let payload = wire::RelayClose { circuit: key.id }.encode(hew_codec::Format::Cbor);
    if let Some((claim, frame)) = carrier_frame(manager, key, envelope::CTRL_RELAY_CLOSE, payload) {
        claim.queue(frame);
    }
}

fn close_circuit(manager: &HewConnMgr, circuit: &Arc<Circuit>, source: Option<Carrier>) {
    if circuit.closed.swap(true, Ordering::AcqRel) {
        return;
    }
    {
        let mut state = manager.relay.state.lock_or_recover();
        for key in [Some(circuit.left), circuit.right].into_iter().flatten() {
            if state
                .circuits
                .get(&key)
                .is_some_and(|current| Arc::ptr_eq(current, circuit))
            {
                state.circuits.remove(&key);
            }
        }
    }
    if let Some(endpoint) = &circuit.endpoint {
        endpoint.close();
    }
    for key in [Some(circuit.left), circuit.right].into_iter().flatten() {
        if source != Some(key.carrier) {
            send_close(manager, key);
        }
    }
}

pub(super) fn carrier_lost(manager: &HewConnMgr, conn: c_int, publication: u64) {
    let carrier = Carrier { conn, publication };
    let circuits = {
        let mut state = manager.relay.state.lock_or_recover();
        state.incoming_open.remove(&carrier);
        state
            .circuits
            .iter()
            .filter(|(key, _)| key.carrier == carrier)
            .map(|(_, circuit)| Arc::clone(circuit))
            .collect::<Vec<_>>()
    };
    for circuit in circuits {
        close_circuit(manager, &circuit, Some(carrier));
    }
}

pub(super) fn shutdown(manager: &HewConnMgr) {
    let circuits = {
        let mut state = manager.relay.state.lock_or_recover();
        state.closed = true;
        state.circuits.values().cloned().collect::<Vec<_>>()
    };
    for circuit in circuits {
        close_circuit(manager, &circuit, None);
    }
}

fn install_circuit(
    manager: &HewConnMgr,
    left: CircuitKey,
    right: Option<CircuitKey>,
) -> Option<Arc<Circuit>> {
    let left_owner = claim_send(manager, left.carrier.conn, Some(left.carrier.publication))?;
    let mut cancelled = vec![left_owner.publication_removed()];
    let right_owner = if let Some(right) = right {
        Some(claim_send(
            manager,
            right.carrier.conn,
            Some(right.carrier.publication),
        )?)
    } else {
        None
    };
    if let Some(owner) = &right_owner {
        cancelled.push(owner.publication_removed());
    }
    manager.relay.install(left, right, &cancelled)
}

fn predecessor(manager: &HewConnMgr, expected: NodeSessionIdentity) -> Option<ReconnectOwner> {
    let claims = manager.claims.0.lock_or_recover();
    let claim = claims.get(&expected.node_id)?;
    (claim.state == ClaimState::Retired
        && claim.session_incarnation == expected.session_incarnation)
        .then_some(ReconnectOwner {
            node_id: expected.node_id,
            session_incarnation: expected.session_incarnation,
            publication_token: claim.publication_token,
        })
}

fn admit(manager: *mut HewConnMgr, circuit: Arc<Circuit>, expected: NodeSessionIdentity) -> bool {
    // SAFETY: this worker is tracked until the manager joins it at shutdown.
    let manager_ref = unsafe { &*manager };
    let previous = predecessor(manager_ref, expected);
    let conn_id = circuit.conn_id;
    let admission = AdmissionStart::now(manager_ref, ConnectionOrigin::Relayed);
    with_connection_attempt_deadline(|| {
        let initiator = manager_ref
            .local_identity
            .is_some_and(|identity| local_dials_first(identity, expected.node_id));
        let Some(io) = transport::connection(manager, circuit, initiator) else {
            return false;
        };
        // SAFETY: the owned I/O lease, tracked worker and exact expected origin
        // remain live throughout the common direct/relayed admission transaction.
        unsafe {
            super::admission::add_connection_on_transport(
                manager,
                conn_id,
                io,
                Some(expected),
                previous.as_ref(),
                admission,
            )
        }
        .is_some()
    })
}

pub(super) fn observe_hint(
    manager: *mut HewConnMgr,
    carrier: Carrier,
    expected: NodeSessionIdentity,
) {
    // SAFETY: the calling carrier reader pins the manager while this worker is registered.
    let manager_ref = unsafe { &*manager };
    let Some(local) = local_session(manager_ref) else {
        return;
    };
    if manager_ref.reconnect_shutdown.load(Ordering::Acquire)
        || !manager_ref.auth.has_authority()
        || local.node_id.to_bytes() >= expected.node_id.to_bytes()
    {
        return;
    }
    {
        let claims = manager_ref.claims.0.lock_or_recover();
        if claims.get(&expected.node_id).is_some_and(|claim| {
            claim.session_incarnation > expected.session_incarnation
                || (claim.session_incarnation == expected.session_incarnation
                    && claim.state != ClaimState::Retired)
        }) {
            return;
        }
    }
    let Some(generation) = next_publication_token(manager_ref) else {
        return;
    };
    let (carrier, displaced) = {
        let mut state = manager_ref.relay.state.lock_or_recover();
        let Some(carrier) = state.direct(carrier) else {
            return;
        };
        if state.closed
            || state.pending.get(&expected.node_id).is_some_and(|pending| {
                pending.expected.session_incarnation >= expected.session_incarnation
            })
        {
            return;
        }
        let occupied = state
            .slots
            .iter()
            .filter(|slot| slot.upgrade().is_some())
            .count();
        let starting = state
            .pending
            .values()
            .filter(|pending| pending.circuit.upgrade().is_none())
            .count();
        if occupied + starting >= MAX_ENDPOINTS {
            manager_ref.relay.report_full();
            return;
        }
        if state.pending.len() >= state.window.size
            && !state.pending.contains_key(&expected.node_id)
        {
            state.wait(carrier, expected);
            return;
        }
        let displaced = state
            .pending
            .insert(
                expected.node_id,
                Pending {
                    generation,
                    expected,
                    circuit: Weak::new(),
                },
            )
            .and_then(|pending| pending.circuit.upgrade());
        (carrier, displaced)
    };
    if let Some(displaced) = displaced {
        close_circuit(manager_ref, &displaced, None);
    }
    let send = SendConnMgr(manager);
    if !track_worker(manager_ref, "hew-relay-admission", move || {
        hint_worker(&send, carrier, expected, local, generation);
    }) {
        let mut state = manager_ref.relay.state.lock_or_recover();
        if state
            .pending
            .get(&expected.node_id)
            .is_some_and(|pending| pending.generation == generation)
        {
            state.pending.remove(&expected.node_id);
        }
    }
}

/// Where [`OpenProbe`] parks a relay open.
#[cfg(test)]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum OpenPoint {
    /// Before the attempt starts.
    Start,
    /// Inside the attempt, once the open has found the node still running.
    Running,
}

/// Parks the next relay open at `at` and reports how it ended, so a test can
/// stop the node around it.
#[cfg(test)]
pub(crate) struct OpenProbe {
    pub(crate) at: OpenPoint,
    /// Receives the opening manager's address.
    pub(crate) entered: std::sync::mpsc::Sender<usize>,
    pub(crate) release: std::sync::mpsc::Receiver<()>,
    /// Receives how the open ended.
    pub(crate) ended: std::sync::mpsc::Sender<OpenEnd>,
    /// The result of writing the open, once it is queued.
    written: std::cell::Cell<Option<std::sync::mpsc::Receiver<bool>>>,
}

#[cfg(test)]
impl OpenProbe {
    pub(crate) fn new(
        at: OpenPoint,
        entered: std::sync::mpsc::Sender<usize>,
        release: std::sync::mpsc::Receiver<()>,
        ended: std::sync::mpsc::Sender<OpenEnd>,
    ) -> Self {
        Self {
            at,
            entered,
            release,
            ended,
            written: std::cell::Cell::new(None),
        }
    }
}

/// How a probed relay open ended.
#[cfg(test)]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct OpenEnd {
    pub(crate) refused: bool,
    /// Whether its open reached the relay.
    pub(crate) sent: bool,
}

#[cfg(test)]
pub(crate) static OPEN_PROBE: Mutex<Option<OpenProbe>> = Mutex::new(None);

#[cfg(test)]
thread_local! {
    static THIS_OPEN: std::cell::RefCell<Option<OpenProbe>> = const { std::cell::RefCell::new(None) };
}

#[cfg(test)]
fn park_open(at: OpenPoint, manager: &HewConnMgr) {
    THIS_OPEN.with_borrow(|probe| {
        if let Some(probe) = probe.as_ref().filter(|probe| probe.at == at) {
            let _ = probe.entered.send(std::ptr::from_ref(manager) as usize);
            let _ = probe.release.recv();
        }
    });
}

/// Tell the probe on this thread, if any, how writing its open ends.
#[cfg(test)]
fn report_open() -> impl FnOnce(Result<(), super::channel::ChannelError>) + Send {
    let (written, result) = std::sync::mpsc::channel();
    THIS_OPEN.with_borrow(|probe| {
        if let Some(probe) = probe {
            probe.written.set(Some(result));
        }
    });
    move |result| {
        let _ = written.send(result.is_ok());
    }
}

fn hint_worker(
    send: &SendConnMgr,
    carrier: Carrier,
    expected: NodeSessionIdentity,
    local: NodeSessionIdentity,
    generation: u64,
) {
    let manager = send.0;
    // SAFETY: this tracked worker is joined before the manager is freed.
    let manager_ref = unsafe { &*manager };
    #[cfg(test)]
    {
        let probe = OPEN_PROBE.lock_or_recover().take();
        THIS_OPEN.set(probe);
        park_open(OpenPoint::Start, manager_ref);
    }
    let started = Instant::now();
    let attempt = with_connection_attempt_deadline(|| {
        if open_origin(manager_ref, carrier, expected, local, generation)
            .is_some_and(|circuit| admit(manager, circuit, expected))
        {
            Attempt::Opened(started.elapsed())
        } else if connection_attempt_remaining().is_some_and(|left| left.is_zero()) {
            Attempt::TimedOut
        } else {
            Attempt::Refused
        }
    });
    #[cfg(test)]
    if let Some(probe) = THIS_OPEN.take() {
        let _ = probe.ended.send(OpenEnd {
            refused: attempt == Attempt::Refused,
            sent: probe
                .written
                .take()
                .is_some_and(|written| written.recv().unwrap_or(false)),
        });
    }
    let next = {
        let mut state = manager_ref.relay.state.lock_or_recover();
        if state
            .pending
            .get(&expected.node_id)
            .is_some_and(|pending| pending.generation == generation)
        {
            state.pending.remove(&expected.node_id);
        }
        state.window.finished(attempt);
        let room = state.window.size.saturating_sub(state.pending.len());
        let ready = room.min(state.waiting.len());
        state.waiting.drain(..ready).collect::<Vec<_>>()
    };
    for (carrier, expected) in next {
        observe_hint(manager, carrier, expected);
    }
}

fn open_origin(
    manager_ref: &HewConnMgr,
    carrier: Carrier,
    expected: NodeSessionIdentity,
    local: NodeSessionIdentity,
    generation: u64,
) -> Option<Arc<Circuit>> {
    if manager_ref.reconnect_shutdown.load(Ordering::Acquire) {
        return None;
    }
    #[cfg(test)]
    park_open(OpenPoint::Running, manager_ref);
    let _opens = manager_ref.relay.opens.lock_or_recover();
    claim_send(manager_ref, carrier.conn, Some(carrier.publication))?;
    let key = CircuitKey {
        carrier,
        id: next_publication_token(manager_ref)?,
    };
    let circuit = install_circuit(manager_ref, key, None)?;
    let retained = {
        let mut state = manager_ref.relay.state.lock_or_recover();
        state
            .pending
            .get_mut(&expected.node_id)
            .is_some_and(|pending| {
                if pending.generation != generation {
                    return false;
                }
                pending.circuit = Arc::downgrade(&circuit);
                true
            })
    };
    if !retained {
        close_circuit(manager_ref, &circuit, None);
        return None;
    }
    let payload = wire::RelayOpen {
        circuit: key.id,
        origin: envelope::wire_session(local),
        target: envelope::wire_session(expected),
    }
    .encode(hew_codec::Format::Cbor);
    if !carrier_frame(manager_ref, key, envelope::CTRL_RELAY_OPEN, payload).is_some_and(
        |(claim, frame)| {
            #[cfg(test)]
            let complete = report_open();
            #[cfg(not(test))]
            let complete = |_| {};
            claim
                .submit(frame.len(), move || Some(frame), complete)
                .is_ok()
        },
    ) {
        close_circuit(manager_ref, &circuit, None);
        return None;
    }
    Some(circuit)
}

fn admitted_worker(send: &SendConnMgr, circuit: Arc<Circuit>, expected: NodeSessionIdentity) {
    admit(send.0, circuit, expected);
}

pub(super) fn handle_control(
    manager: *mut HewConnMgr,
    conn: c_int,
    publication: u64,
    control: &ControlFrame,
) {
    if control.payload.len() > CHUNK_BYTES + 1024 {
        set_last_error("relay control exceeds its carriage bound");
        return;
    }
    let Some((_, peer)) =
        super::control::authenticated_peer_identity(manager, conn, publication, "relay")
    else {
        return;
    };
    // SAFETY: the authenticated calling reader pins this manager.
    let manager_ref = unsafe { &*manager };
    let carrier = Carrier { conn, publication };
    match control.ctrl_kind {
        envelope::CTRL_RELAY_OPEN => handle_open(manager, carrier, peer, &control.payload),
        envelope::CTRL_RELAY_CHUNK => handle_chunk(manager, carrier, &control.payload),
        envelope::CTRL_RELAY_CLOSE => {
            let Ok(close) = wire::RelayClose::decode(hew_codec::Format::Cbor, &control.payload)
            else {
                return;
            };
            let key = CircuitKey {
                carrier,
                id: close.circuit,
            };
            let circuit = manager_ref
                .relay
                .state
                .lock_or_recover()
                .circuits
                .get(&key)
                .cloned();
            if let Some(circuit) = circuit {
                close_circuit(manager_ref, &circuit, Some(carrier));
            }
        }
        _ => {}
    }
}

fn handle_open(
    manager: *mut HewConnMgr,
    carrier: Carrier,
    peer: NodeSessionIdentity,
    payload: &[u8],
) {
    // SAFETY: the authenticated caller reader pins this manager.
    let manager_ref = unsafe { &*manager };
    let conn = carrier.conn;
    let Ok(open) = wire::RelayOpen::decode(hew_codec::Format::Cbor, payload) else {
        return;
    };
    let (Ok(origin), Ok(target)) = (
        envelope::checked_session(&open.origin, 2),
        envelope::checked_session(&open.target, 3),
    ) else {
        return;
    };
    let Some(local) = local_session(manager_ref) else {
        return;
    };
    let key = CircuitKey {
        carrier,
        id: open.circuit,
    };
    let Some(carrier_owner) = claim_send(manager_ref, conn, Some(carrier.publication)) else {
        return;
    };
    if !manager_ref
        .relay
        .accept_open(key, &carrier_owner.publication_removed())
    {
        set_last_error("relay rejected a replayed circuit open");
        return;
    }
    if target == local {
        if origin.node_id.to_bytes() >= local.node_id.to_bytes() {
            send_close(manager_ref, key);
            return;
        }
        let Some(circuit) = install_circuit(manager_ref, key, None) else {
            send_close(manager_ref, key);
            return;
        };
        let work_circuit = Arc::clone(&circuit);
        let send = SendConnMgr(manager);
        if !track_worker(manager_ref, "hew-relay-admission", move || {
            admitted_worker(&send, work_circuit, origin);
        }) {
            close_circuit(manager_ref, &circuit, None);
        }
    } else {
        if origin != peer {
            set_last_error("relay open origin differs from its authenticated sender");
            send_close(manager_ref, key);
            return;
        }
        let Some(destination) =
            super::send::claim_send_by_identity(manager_ref, target.node_id, None)
        else {
            send_close(manager_ref, key);
            return;
        };
        if destination.peer_session() != target || destination.connection_id() == conn {
            send_close(manager_ref, key);
            return;
        }
        let _opens = manager_ref.relay.opens.lock_or_recover();
        let Some(id) = next_publication_token(manager_ref) else {
            send_close(manager_ref, key);
            return;
        };
        let right = CircuitKey {
            carrier: Carrier {
                conn: destination.connection_id(),
                publication: destination.publication_token,
            },
            id,
        };
        let Some(circuit) = install_circuit(manager_ref, key, Some(right)) else {
            send_close(manager_ref, key);
            return;
        };
        let payload = wire::RelayOpen {
            circuit: id,
            origin: open.origin,
            target: open.target,
        }
        .encode(hew_codec::Format::Cbor);
        if !carrier_frame(manager_ref, right, envelope::CTRL_RELAY_OPEN, payload)
            .is_some_and(|(claim, frame)| claim.queue(frame))
        {
            close_circuit(manager_ref, &circuit, None);
        }
    }
}

fn handle_chunk(manager: *mut HewConnMgr, carrier: Carrier, payload: &[u8]) {
    // SAFETY: the authenticated caller reader pins this manager.
    let manager_ref = unsafe { &*manager };
    let Ok(chunk) = wire::RelayChunk::decode(hew_codec::Format::Cbor, payload) else {
        return;
    };
    if chunk.body.is_empty() || chunk.body.len() > CHUNK_BYTES {
        return;
    }
    let key = CircuitKey {
        carrier,
        id: chunk.circuit,
    };
    let circuit = manager_ref
        .relay
        .state
        .lock_or_recover()
        .circuits
        .get(&key)
        .cloned();
    let Some(circuit) = circuit else {
        return;
    };
    if let Some(endpoint) = &circuit.endpoint {
        if !endpoint.push(chunk.offset, chunk.body) {
            close_circuit(manager_ref, &circuit, None);
        }
    } else {
        let destination = if key == circuit.left {
            circuit.right
        } else {
            Some(circuit.left)
        };
        if let Some(destination) = destination {
            let payload = wire::RelayChunk {
                circuit: destination.id,
                ..chunk
            }
            .encode(hew_codec::Format::Cbor);
            let frame = carrier_frame(
                manager_ref,
                destination,
                envelope::CTRL_RELAY_CHUNK,
                payload,
            );
            if !frame.is_some_and(|(claim, frame)| {
                claim.wait_for_room(FORWARD_WAIT)
                    && claim
                        .submit_admitted(frame.len(), move || Some(frame), |_, _| {})
                        .is_ok()
            }) {
                close_circuit(manager_ref, &circuit, None);
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn key(publication: u64, id: u64) -> CircuitKey {
        CircuitKey {
            carrier: Carrier {
                conn: 7,
                publication,
            },
            id,
        }
    }

    #[test]
    fn circuit_open_replay_is_bound_to_the_carrier_publication() {
        let hub = RelayHub::default();
        assert!(!hub.accept_open(key(1, 0), &AtomicBool::new(false)));
        assert!(hub.accept_open(key(1, 3), &AtomicBool::new(false)));
        assert!(!hub.accept_open(key(1, 3), &AtomicBool::new(false)));
        assert!(!hub.accept_open(key(1, 2), &AtomicBool::new(false)));
        assert!(hub.accept_open(key(1, 4), &AtomicBool::new(false)));
        assert!(hub.accept_open(key(2, 1), &AtomicBool::new(false)));
        assert!(!hub.accept_open(key(1, 3), &AtomicBool::new(false)));
    }

    #[test]
    fn retained_endpoint_prevents_slot_reuse_and_stale_key_adoption() {
        let hub = RelayHub::default();
        let first = hub.install(key(1, 1), None, &[]).unwrap();
        let mut circuits = vec![Arc::clone(&first)];
        for id in 2..=MAX_ENDPOINTS {
            circuits.push(hub.install(key(1, id as u64), None, &[]).unwrap());
        }
        assert!(hub.install(key(1, 1000), None, &[]).is_none());
        hub.state.lock_or_recover().circuits.remove(&first.left);
        assert!(hub.install(key(2, 1), None, &[]).is_none());
        circuits.remove(0);
        let previous_slot = first.conn_id;
        drop(first);
        let successor = hub.install(key(2, 1), None, &[]).unwrap();
        assert_eq!(successor.conn_id, previous_slot);
        assert!(!hub
            .state
            .lock_or_recover()
            .circuits
            .contains_key(&key(1, 1)));
        assert!(Arc::ptr_eq(
            &hub.state.lock_or_recover().circuits[&key(2, 1)],
            &successor,
        ));
    }

    /// Every node of a 64-node cluster seeds one of them, which then relays
    /// each pair of the other 63.
    #[test]
    fn one_relay_joins_every_pair_of_a_full_cluster() {
        let hub = RelayHub::default();
        let on = |conn, id| CircuitKey {
            carrier: Carrier {
                conn,
                publication: 1,
            },
            id,
        };
        let mut id = 0;
        for left in 0..63 {
            for right in left + 1..63 {
                id += 2;
                assert!(
                    hub.install(on(left, id), Some(on(right, id + 1)), &[])
                        .is_some(),
                    "pair {left}-{right}"
                );
            }
        }
        // Two members cannot take more circuits than they need.
        for _ in 1..MAX_PAIRED {
            id += 2;
            assert!(hub.install(on(1, id), Some(on(2, id + 1)), &[]).is_some());
        }
        for (one, other) in [(1, 2), (2, 1)] {
            id += 2;
            assert!(hub
                .install(on(one, id), Some(on(other, id + 1)), &[])
                .is_none());
        }
        // One carrier's share running out leaves every other carrier's alone.
        for right in 100.. {
            id += 2;
            if hub
                .install(on(0, id), Some(on(right, id + 1)), &[])
                .is_none()
            {
                break;
            }
        }
        assert_eq!(
            hub.state.lock_or_recover().carried(on(0, 0).carrier),
            MAX_CARRIED
        );
        assert!(hub.install(on(1, id + 2), None, &[]).is_some());
    }

    #[test]
    fn a_hint_over_a_relayed_session_opens_on_its_direct_carrier() {
        let hub = RelayHub::default();
        let direct = key(1, 1).carrier;
        let relayed = |circuit: &Circuit| Carrier {
            conn: circuit.conn_id,
            publication: 2,
        };
        let first = hub.install(key(1, 1), None, &[]).unwrap();
        let nested = CircuitKey {
            carrier: relayed(&first),
            id: 1,
        };
        let second = hub.install(nested, None, &[]).unwrap();
        let state = hub.state.lock_or_recover();
        assert_eq!(state.direct(direct), Some(direct));
        assert_eq!(state.direct(relayed(&first)), Some(direct));
        assert_eq!(state.direct(relayed(&second)), Some(direct));
        let gone = Carrier {
            conn: second.conn_id + 1,
            publication: 2,
        };
        assert_eq!(state.direct(gone), None);
        drop(state);

        // The first circuit's slot is used again by one that `second` carries:
        // following slots alone would go round for ever.
        hub.state.lock_or_recover().circuits.remove(&first.left);
        drop(first);
        let nested = CircuitKey {
            carrier: relayed(&second),
            id: 1,
        };
        let third = hub.install(nested, None, &[]).unwrap();
        let state = hub.state.lock_or_recover();
        assert_eq!(state.direct(relayed(&third)), None);
    }

    #[test]
    fn opens_that_run_out_of_time_narrow_the_window_and_waiting_peers_keep_their_turn() {
        let mut window = OpenWindow::default();
        let took = |millis| Attempt::Opened(Duration::from_millis(millis));
        for _ in 0..2 * OPENS.end() {
            window.finished(took(100));
        }
        window.finished(Attempt::Refused);
        assert_eq!(window.size, *OPENS.end());
        window.finished(Attempt::TimedOut);
        assert_eq!(window.size, OPENS.end() / 2);
        window.finished(took(300));
        assert_eq!(window.size, OPENS.end() / 2 - 1);
        for _ in 0..*OPENS.end() {
            window.finished(Attempt::TimedOut);
        }
        assert_eq!(window.size, *OPENS.start());
        // A distant peer is slow every time, which is no sign of overload.
        let mut distant = OpenWindow::default();
        for _ in 0..*OPENS.end() {
            distant.finished(took(800));
        }
        assert_eq!(distant.size, *OPENS.end());

        let session = |node: u8, session_incarnation| NodeSessionIdentity {
            node_id: NodeId::from_bytes([node; 16]),
            session_incarnation,
        };
        let carrier = key(1, 1).carrier;
        let mut state = State::default();
        for (node, incarnation) in [(1, 1), (2, 1), (1, 2), (2, 0)] {
            state.wait(carrier, session(node, incarnation));
        }
        assert_eq!(
            state.waiting,
            [(carrier, session(1, 2)), (carrier, session(2, 1))]
        );
    }

    #[test]
    fn cancelled_carrier_and_shutdown_refuse_late_circuit_installation() {
        let hub = RelayHub::default();
        let removed = Arc::new(AtomicBool::new(false));
        let flags = [Arc::clone(&removed)];
        let first = hub.install(key(1, 1), None, &flags).unwrap();
        removed.store(true, Ordering::Release);
        assert!(hub.install(key(1, 2), None, &flags).is_none());
        assert!(!hub.accept_open(key(1, 2), &removed));
        assert!(!hub
            .state
            .lock_or_recover()
            .incoming_open
            .contains_key(&key(1, 2).carrier));
        // Cancellation belongs to an exact publication, so a successor has
        // its own live flag and cannot receive the predecessor's stale key.
        let successor = [Arc::new(AtomicBool::new(false))];
        assert!(hub.install(key(2, 1), None, &successor).is_some());
        hub.state.lock_or_recover().closed = true;
        assert!(hub.install(key(2, 2), None, &successor).is_none());
        assert!(!hub.accept_open(key(2, 3), &AtomicBool::new(false)));
        assert_eq!(first.left, key(1, 1));
    }
    #[test]
    fn checked_relay_open_rejects_malformed_nested_sessions_and_full_input() {
        let session = wire::WireSession {
            node: vec![16; 16],
            incarnation: 1,
        };
        let open = wire::RelayOpen {
            circuit: 17,
            origin: session.clone(),
            target: session,
        };
        let encoded = open.encode(hew_codec::Format::Cbor);
        assert_eq!(
            wire::RelayOpen::decode(hew_codec::Format::Cbor, &encoded).unwrap(),
            open
        );
        // The nested origin map begins after the circuit and origin tags;
        // its two required fields end immediately before target tag 3.
        let mut unknown = encoded.clone();
        unknown[4] = 0xa3;
        unknown.splice(25..25, [9, 0]);
        let mut duplicate = encoded.clone();
        duplicate[4] = 0xa3;
        duplicate.splice(25..25, [2, 1]);
        let mut missing = encoded.clone();
        missing[4] = 0xa1;
        missing.drain(23..25);
        let mut wide = encoded.clone();
        wide.splice(24..25, [0x1b, 0, 0, 0, 1, 0, 0, 0, 0]);
        let mut negative = encoded.clone();
        negative[2] = 0x20;
        let mut trailing = encoded;
        trailing.push(0);
        for invalid in [unknown, duplicate, missing, wide, negative, trailing] {
            assert!(wire::RelayOpen::decode(hew_codec::Format::Cbor, &invalid).is_err());
        }
        let zero = wire::WireSession {
            node: vec![0; 16],
            incarnation: 1,
        };
        assert!(envelope::checked_session(&zero, 2).is_err());
        let zero_session = wire::WireSession {
            node: vec![16; 16],
            incarnation: 0,
        };
        assert!(envelope::checked_session(&zero_session, 2).is_err());
    }
}
