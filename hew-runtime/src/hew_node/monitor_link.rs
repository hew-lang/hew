//! Remote monitor and link setup, teardown and failure fan-out.

use super::{
    quarantine_evict, quarantine_insert, reply_table, reply_table_opt, with_current_node_read,
    AskError, ConnectionKey, HewNode, PendingReply, RemoteSetupKind, ReplyStatus, SendConnMgr,
    HEW_ERR_STALE_REF,
};
use crate::connection;
use crate::connection::HewConnMgr;
use crate::envelope::{MonitorDownPayload, MonitorReqPayload};
use crate::monitor::TerminalMonitorReason;
use crate::node_identity::Location;
use crate::routing;
use crate::set_last_error;
use std::ffi::c_int;
use std::sync::atomic::{AtomicU8, AtomicUsize, Ordering};
use std::sync::{Arc, Weak};

// ── Cross-node monitor ───────────────────────────────────────────────────────

use crate::actor_observe::HewNativeActorObservation;

/// A remote link this node cannot establish fires the link's partition
/// policy at once, exactly as a route lost after setup would.
fn link_unreachable(
    rt: &crate::runtime::RuntimeInner,
    ref_id: Option<u64>,
    local_actor_id: u64,
    target: Location,
    policy_tag: u8,
) -> i32 {
    let reason = crate::monitor::DownReason::MonitorLost as u32;
    let crash_kind = crate::internal::types::CrashKind::PartitionDetected.tag();
    let down = if let Some(ref_id) = ref_id {
        rt.monitors
            .deliver_link_down_to_ref(ref_id, target, 0, reason, crash_kind)
    } else {
        // Setup never registered the link, so no registry entry leaves its
        // exit pending.
        let down = crate::monitor::LinkDown {
            local_actor_id,
            target,
            reason: 0,
            end_reason: reason,
            crash_kind,
            policy_tag,
        };
        crate::link::expect_cross_node_exit(&down);
        Some(down)
    };
    if down.is_some() {
        let _ = crate::link::deliver_cross_node_link_exit(
            local_actor_id,
            target,
            0,
            reason,
            policy_tag,
            crash_kind,
        );
    }
    0
}

const SETUP_RACE_MONITOR: u8 = 1;
const SETUP_RACE_LINK: u8 = 2;
static SETUP_RACE_KIND: AtomicU8 = AtomicU8::new(0);
const REVERSE_LINK_SETUP_LIMIT: usize = 64;
static REVERSE_LINK_SETUP_ACTIVE: AtomicUsize = AtomicUsize::new(0);

struct ReverseLinkSetupGuard(Arc<AtomicUsize>);

impl Drop for ReverseLinkSetupGuard {
    fn drop(&mut self) {
        REVERSE_LINK_SETUP_ACTIVE.fetch_sub(1, Ordering::AcqRel);
        self.0.fetch_sub(1, Ordering::SeqCst);
    }
}

unsafe fn resolve_monitor_connection(node: &HewNode, target: Location) -> Result<c_int, c_int> {
    if node.conn_mgr.is_null() || node.routing_table.is_null() {
        set_last_error("cross-node monitor: node has no connection manager / routing table");
        return Err(-1);
    }
    // SAFETY: routing table pointer is valid while the node is running.
    match unsafe { routing::hew_routing_lookup_location(node.routing_table, target) } {
        routing::LocationRoute::Remote { conn, .. } => Ok(conn),
        routing::LocationRoute::Partition => {
            set_last_error("cross-node monitor: target identity is partitioned");
            Err(-1)
        }
        routing::LocationRoute::Local { .. } | routing::LocationRoute::StaleRef => {
            set_last_error("cross-node monitor: target Location is invalid or stale");
            Err(HEW_ERR_STALE_REF)
        }
    }
}

fn encode_node_control_frame(ctrl_kind: u64, payload: Vec<u8>) -> Option<Vec<u8>> {
    let frame = crate::envelope::ControlFrame {
        version: crate::envelope::WIRE_VERSION,
        ctrl_kind,
        payload,
    };
    match crate::envelope::encode_control_frame(&frame) {
        Ok(bytes) => Some(bytes),
        Err(err) => {
            set_last_error(format!(
                "cross-node monitor control frame encode failure: {err}"
            ));
            None
        }
    }
}

struct PreparedRemoteSetup {
    setup_id: u64,
    pending: Arc<PendingReply>,
    bytes: Vec<u8>,
}

fn prepare_acknowledged_setup_with_waker(
    conn_mgr: *mut HewConnMgr,
    conn_id: c_int,
    publication_token: u64,
    ctrl_kind: u64,
    kind: RemoteSetupKind,
    waker: Option<crate::wake::OwnedWaker>,
    encode_payload: impl FnOnce(u64) -> Result<Vec<u8>, crate::envelope::MonitorPayloadError>,
) -> Result<PreparedRemoteSetup, ()> {
    let (setup_id, pending) = reply_table().register_with_waker(
        ConnectionKey::new(conn_mgr, conn_id),
        waker,
        super::PendingReplyKind::Setup(kind, publication_token),
    );
    let payload = match encode_payload(setup_id) {
        Ok(payload) => payload,
        Err(err) => {
            reply_table().remove(setup_id);
            set_last_error(format!("remote setup payload encode failure: {err}"));
            return Err(());
        }
    };
    let Some(bytes) = encode_node_control_frame(ctrl_kind, payload) else {
        reply_table().remove(setup_id);
        return Err(());
    };
    Ok(PreparedRemoteSetup {
        setup_id,
        pending,
        bytes,
    })
}

unsafe fn acquire_reverse_link_setup(
    conn_mgr: *mut HewConnMgr,
) -> Result<ReverseLinkSetupGuard, u8> {
    let active = REVERSE_LINK_SETUP_ACTIVE.fetch_add(1, Ordering::AcqRel);
    if active >= REVERSE_LINK_SETUP_LIMIT {
        REVERSE_LINK_SETUP_ACTIVE.fetch_sub(1, Ordering::AcqRel);
        return Err(crate::envelope::SETUP_STATUS_RESOURCE_EXHAUSTED);
    }

    // SAFETY: the connection reader pins `conn_mgr` for this handler.
    let Some(per_mgr_active) = (unsafe { connection::hew_connmgr_inbound_ask_active(conn_mgr) })
    else {
        REVERSE_LINK_SETUP_ACTIVE.fetch_sub(1, Ordering::AcqRel);
        return Err(crate::envelope::SETUP_STATUS_TARGET_GONE);
    };
    // SAFETY: the connection reader pins `conn_mgr` for this handler.
    let Some(spawn_gate) = (unsafe { connection::hew_connmgr_inbound_spawn_closed_flag(conn_mgr) })
    else {
        REVERSE_LINK_SETUP_ACTIVE.fetch_sub(1, Ordering::AcqRel);
        return Err(crate::envelope::SETUP_STATUS_TARGET_GONE);
    };
    // SAFETY: the connection reader pins `conn_mgr` for this handler.
    let Some(shutdown) = (unsafe { connection::hew_connmgr_shutdown_flag(conn_mgr) }) else {
        REVERSE_LINK_SETUP_ACTIVE.fetch_sub(1, Ordering::AcqRel);
        return Err(crate::envelope::SETUP_STATUS_TARGET_GONE);
    };

    per_mgr_active.fetch_add(1, Ordering::SeqCst);
    if spawn_gate.load(Ordering::SeqCst) || shutdown.load(Ordering::SeqCst) {
        per_mgr_active.fetch_sub(1, Ordering::SeqCst);
        REVERSE_LINK_SETUP_ACTIVE.fetch_sub(1, Ordering::AcqRel);
        return Err(crate::envelope::SETUP_STATUS_TARGET_GONE);
    }
    Ok(ReverseLinkSetupGuard(per_mgr_active))
}

pub(crate) fn remote_setup_race_probe_wait(kind: RemoteSetupKind, target_actor_id: u64) {
    let enabled = crate::env::ENV_LOCK
        .read_access(|()| std::env::var("HEW_DIST_SETUP_RACE_PROBE").ok())
        .is_some_and(|value| value == "1");
    if !enabled {
        return;
    }
    let kind = match kind {
        RemoteSetupKind::Monitor => SETUP_RACE_MONITOR,
        RemoteSetupKind::Link => SETUP_RACE_LINK,
    };
    if SETUP_RACE_KIND
        .compare_exchange(0, kind, Ordering::AcqRel, Ordering::Acquire)
        .is_err()
    {
        return;
    }
    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(5);
    loop {
        let terminal =
            crate::lifetime::live_actors::with_actor_send_by_id(target_actor_id, |actor| {
                // SAFETY: the send pin keeps the actor allocation alive.
                let state = unsafe { (*actor).actor_state.load(Ordering::Acquire) };
                state == crate::internal::types::HewActorState::Stopped as i32
                    || state == crate::internal::types::HewActorState::Crashed as i32
            })
            .unwrap_or(true);
        if terminal || std::time::Instant::now() >= deadline {
            break;
        }
        std::thread::sleep(std::time::Duration::from_millis(1));
    }
    SETUP_RACE_KIND.store(0, Ordering::Release);
}

/// Test-only distributed setup-race seam. Inert unless
/// `HEW_DIST_SETUP_RACE_PROBE=1`.
#[no_mangle]
pub extern "C" fn hew_dist_setup_race_kind() -> i64 {
    let enabled = crate::env::ENV_LOCK
        .read_access(|()| std::env::var("HEW_DIST_SETUP_RACE_PROBE").ok())
        .is_some_and(|value| value == "1");
    if enabled {
        i64::from(SETUP_RACE_KIND.load(Ordering::Acquire))
    } else {
        0
    }
}

/// A notice from the observation protocol for the node that owns `recipient`.
enum ObservationNotice {
    Demonitor(MonitorReqPayload),
    MonitorDown(MonitorDownPayload),
    LinkDown(MonitorDownPayload),
}

impl ObservationNotice {
    fn terminal(
        ref_id: u64,
        target: Location,
        reason: TerminalMonitorReason,
        close_fault: Option<(i32, String)>,
        link: bool,
    ) -> Self {
        let payload = MonitorDownPayload {
            ref_id,
            target,
            reason: reason.state,
            end_reason: reason.end as u8,
            crash_kind: reason.crash_kind.cast_signed(),
            fault_code: (reason.code != 0).then_some(reason.code),
            close_fault,
        };
        if link {
            Self::LinkDown(payload)
        } else {
            Self::MonitorDown(payload)
        }
    }

    fn encode(&self, terminal_fault: bool) -> Option<Vec<u8>> {
        use crate::envelope::{
            encode_monitor_req_payload, encode_terminal_payload, CTRL_DEMONITOR, CTRL_LINK_DOWN,
            CTRL_MONITOR_DOWN,
        };
        let (kind, payload) = match self {
            Self::Demonitor(payload) => (CTRL_DEMONITOR, encode_monitor_req_payload(payload)),
            Self::MonitorDown(payload) => (
                CTRL_MONITOR_DOWN,
                encode_terminal_payload(payload, terminal_fault),
            ),
            Self::LinkDown(payload) => (
                CTRL_LINK_DOWN,
                encode_terminal_payload(payload, terminal_fault),
            ),
        };
        match payload {
            Ok(payload) => encode_node_control_frame(kind, payload),
            Err(err) => {
                set_last_error(format!("observation notice payload encode failure: {err}"));
                None
            }
        }
    }

    fn submit(self, claim: connection::SendClaim) {
        let terminal_fault = claim.terminal_fault();
        if let Some(bytes) = self.encode(terminal_fault) {
            claim.queue(bytes);
        }
    }
}

/// Deliver an observation notice to the node that owns `recipient`: this node
/// applies its own notice as its connection reader would, and any other node
/// receives the encoded control frame. Returns 0 on delivery, -1 otherwise (no
/// route, no manager, encode failure). Never panics; logs via `set_last_error`.
///
/// # Safety
///
/// `node` must be a valid running `HewNode` pointer.
unsafe fn send_observation_notice(
    node: &HewNode,
    recipient: Location,
    notice: ObservationNotice,
) -> c_int {
    if node.routing_table.is_null() {
        set_last_error("observation notice: node has no routing table");
        return -1;
    }
    // SAFETY: the routing table is valid while the node is running.
    match unsafe { routing::hew_routing_lookup_location(node.routing_table, recipient) } {
        routing::LocationRoute::Local { .. } => {
            apply_observation_notice(notice);
            return 0;
        }
        routing::LocationRoute::Remote { .. } => {}
        routing::LocationRoute::Partition => {
            set_last_error("observation notice: recipient identity is partitioned");
            return -1;
        }
        routing::LocationRoute::StaleRef => {
            set_last_error("observation notice: recipient Location is stale");
            return HEW_ERR_STALE_REF;
        }
    }
    // SAFETY: inherited node/routing validity from the caller.
    let conn_id = match unsafe { resolve_monitor_connection(node, recipient) } {
        Ok(conn_id) => conn_id,
        Err(error) => return error,
    };
    // SAFETY: `resolve_monitor_connection` checked the manager, which node pins.
    let manager = unsafe { &*node.conn_mgr };
    let Some(claim) = connection::claim_send_to_location(manager, conn_id, recipient) else {
        return -1;
    };
    let sent = notice
        .encode(claim.terminal_fault())
        .is_some_and(|bytes| claim.queue(bytes));
    if sent {
        0
    } else {
        -1
    }
}

/// Apply a notice this node addressed to itself.
fn apply_observation_notice(notice: ObservationNotice) {
    match notice {
        ObservationNotice::Demonitor(payload) => {
            if let Some(rt) = crate::runtime::rt_current_opt() {
                rt.monitors
                    .remove_remote_watcher(payload.target, payload.watcher, payload.ref_id);
            }
        }
        ObservationNotice::MonitorDown(payload) => handle_inbound_monitor_down(&payload),
        ObservationNotice::LinkDown(payload) => {
            handle_inbound_link_down(
                payload.ref_id,
                payload.target,
                payload.fault_code.unwrap_or_default(),
                u32::from(payload.end_reason),
                payload.crash_kind,
            );
        }
    }
}

pub(super) fn local_actor_location(
    node: &HewNode,
    actor_id: u64,
) -> Option<crate::node_identity::Location> {
    Location::direct(
        node.auth.node_identity()?,
        crate::pid::hew_pid_serial(actor_id),
        node.auth.session_incarnation()?,
    )
    .ok()
}

pub(crate) fn send_remote_demonitor(ref_id: u64, target: Location, watcher_actor_id: u64) {
    let Some(watcher) = with_current_node_read(|guard| {
        let node = *guard as *const HewNode;
        if node.is_null() {
            return None;
        }
        // SAFETY: the current-node read lock pins the node.
        let node = unsafe { &*node };
        local_actor_location(node, watcher_actor_id)
    }) else {
        set_last_error("remote demonitor: exact watcher Location is unavailable");
        return;
    };
    let notice = ObservationNotice::Demonitor(crate::envelope::MonitorReqPayload {
        grant_id: 0,
        watcher,
        ref_id,
        target,
        setup_id: 0,
    });
    with_current_node_read(|guard| {
        if *guard == 0 {
            return;
        }
        let node = *guard as *const HewNode;
        // SAFETY: read lock pins the current node pointer for this call.
        let node_ref = unsafe { &*node };
        // SAFETY: node_ref is valid for this call.
        let _ = unsafe { send_observation_notice(node_ref, target, notice) };
    });
}

/// Fan out a `CTRL_MONITOR_DOWN` to every remote node monitoring a locally-dying
/// actor (terminal sweep).
///
/// Called from `notify_monitors_on_death` (the `hew_actor_trap` terminal hook)
/// for a locally-owned actor: takes the target-side remote watchers for
/// `target_serial` and sends each watcher node a DOWN frame carrying its
/// `ref_id` and the terminal `reason`. This is the clean-exit AND crash path —
/// both route through the trap.
///
/// Fail-closed and reentrancy-tolerant: if no runtime / current node /
/// connection manager is installed (the trap can run with none — e.g. the
/// supervisor-cascade unit tests), it no-ops without sending or panicking,
/// exactly as the local sweep does. The remote watchers are still removed so a
/// later sweep finds nothing.
pub(crate) fn fan_out_remote_monitor_down(
    watchers: Vec<crate::monitor::RemoteWatcherTarget>,
    reason: TerminalMonitorReason,
    close_fault: Option<&(i32, String)>,
) {
    if watchers.is_empty() {
        return;
    }
    with_current_node_read(|guard| {
        if *guard == 0 {
            return;
        }
        let node = *guard as *const HewNode;
        // SAFETY: read lock pins the current node pointer for this call.
        let node_ref = unsafe { &*node };
        if node_ref.conn_mgr.is_null() || node_ref.routing_table.is_null() {
            return;
        }
        for watcher in watchers {
            let notice = ObservationNotice::terminal(
                watcher.ref_id,
                watcher.destination,
                reason,
                close_fault.cloned(),
                watcher.is_link,
            );
            if let Some(publication) = watcher.publication {
                // SAFETY: the current-node guard pins the manager during claim acquisition.
                let manager = unsafe { &*node_ref.conn_mgr };
                let Some(claim) = connection::claim_send_by_identity(
                    manager,
                    watcher.watcher.node(),
                    Some(publication),
                ) else {
                    continue;
                };
                notice.submit(claim);
            } else {
                // SAFETY: internal unbound observations retain their hosting boundary.
                let _ = unsafe { send_observation_notice(node_ref, watcher.watcher, notice) };
            }
        }
    });
}

/// A late subscription still observes a known terminal incarnation. Publish
/// its ordinary terminal event only after the target's native cleanup finished.
pub(crate) fn send_terminal_setup_notice(
    manager: *mut HewConnMgr,
    connection: c_int,
    publication: u64,
    ref_id: u64,
    target: Location,
    terminal: crate::monitor::RemoteTerminal,
    link: bool,
) {
    // SAFETY: the authenticated connection reader pins the manager here.
    let manager = unsafe { &*manager };
    let Some(claim) = connection::claim_send(manager, connection, Some(publication)) else {
        return;
    };
    ObservationNotice::terminal(ref_id, target, terminal.reason, terminal.close_fault, link)
        .submit(claim);
}

/// Handle an inbound `CTRL_LINK_REQ`: a remote node is linking one of
/// our local actors. Establishes the BIDIRECTIONAL cross-node link.
///
/// On the ORIGINAL request (`reciprocate == 1`):
/// 1. Register a target-side remote LINK watcher for our `target_serial` →
///    `(linker_node, ref_id)`, so when our actor dies the terminal sweep fans a
///    `CTRL_LINK_DOWN` to the linker (Direction 1: our death → crash the linker).
/// 2. Register a watcher-side LINK entry watching `(linker_node, linker_serial)`
///    keyed by a fresh reverse ref, action = crash OUR `target` actor per the
///    policy, so the linker's death crashes our actor (Direction 2 receive).
/// 3. Send a reverse `CTRL_LINK_REQ` (`reciprocate == 0`) back to the linker so
///    IT registers the target-side watcher that fans Direction 2's DOWN to us.
/// 4. Complete the original setup only after the reverse ACK arrives. The wait
///    runs off the connection reader so that reader remains free to consume it.
///
/// On the REVERSE request (`reciprocate == 0`): only step 1 — register the
/// target-side remote LINK watcher — and do NOT reciprocate again (bounding the
/// handshake to one round trip, never an infinite reciprocation).
///
/// Fail-closed: a no-runtime / no-current-node / no-route state no-ops without
/// panicking; the EXIT is only ever synthesized later for an entry THIS node
/// registered, so a forged frame cannot crash an actor this node never linked.
pub(crate) fn handle_inbound_link_req(
    payload: &crate::envelope::LinkReqPayload,
    selected: crate::lifetime::live_actors::ActorIncarnation,
    conn_mgr: *mut HewConnMgr,
    conn_id: c_int,
    claim_token: u64,
) -> Option<u8> {
    let Some(rt) = crate::runtime::rt_current_opt() else {
        set_last_error("handle_inbound_link_req: no runtime installed");
        return Some(crate::envelope::SETUP_STATUS_TARGET_GONE);
    };
    if payload.reciprocate == 0 {
        // Reverse request: target-side registration only; do not loop.
        return Some(
            match rt
                .monitors
                .register_reciprocal_watcher(selected, payload, claim_token)
            {
                crate::monitor::RemoteWatcherSetup::Registered => {
                    crate::envelope::SETUP_STATUS_ACCEPTED
                }
                crate::monitor::RemoteWatcherSetup::Terminal(reason) => {
                    send_terminal_setup_notice(
                        conn_mgr,
                        conn_id,
                        claim_token,
                        payload.ref_id,
                        payload.target,
                        reason,
                        true,
                    );
                    crate::envelope::SETUP_STATUS_ACCEPTED
                }
                crate::monitor::RemoteWatcherSetup::Refused => {
                    crate::envelope::SETUP_STATUS_REFUSED
                }
                crate::monitor::RemoteWatcherSetup::TargetGone => {
                    crate::envelope::SETUP_STATUS_TARGET_GONE
                }
            },
        );
    }

    handle_inbound_original_link_req(&rt, payload, selected, conn_mgr, conn_id, claim_token)
}

struct ReverseLinkSetup {
    ready: crate::wake::scheduled::ReadyState,
    state: std::sync::Mutex<Option<ReverseLinkSetupState>>,
}

struct ReverseLinkSetupState {
    prepared: PreparedRemoteSetup,
    payload: crate::envelope::LinkReqPayload,
    reverse_ref: u64,
    conn_mgr: SendConnMgr,
    owner: Weak<super::service::ServiceExports>,
    conn_id: c_int,
    publication: u64,
    timer: *mut crate::coro_sleep::HewCoroSleep,
    _guard: ReverseLinkSetupGuard,
}

// SAFETY: the manager pointer is only an identity, revalidated under the node
// registry before use. Scheduler polls serialize the timer through the mutex.
unsafe impl Send for ReverseLinkSetupState {}

impl Drop for ReverseLinkSetupState {
    fn drop(&mut self) {
        reply_table().remove(self.prepared.setup_id);
        if !self.timer.is_null() {
            // SAFETY: this state owns the unique timer handle.
            unsafe { crate::coro_sleep::hew_coro_sleep_free(self.timer) };
        }
    }
}

impl ReverseLinkSetup {
    fn descriptor(self: &Arc<Self>) -> crate::wake::HewWaker {
        unsafe extern "C" fn retain(context: *mut std::ffi::c_void) {
            // SAFETY: an existing Arc keeps this allocation live during retain.
            unsafe { Arc::increment_strong_count(context.cast::<ReverseLinkSetup>()) };
        }
        unsafe extern "C" fn release(context: *mut std::ffi::c_void) {
            // SAFETY: this callback receives one retained Arc reference.
            drop(unsafe { Arc::from_raw(context.cast::<ReverseLinkSetup>()) });
        }
        unsafe extern "C" fn wake(context: *mut std::ffi::c_void) {
            // SAFETY: this descriptor owns a live reference for the whole call.
            let job = unsafe { &*context.cast::<ReverseLinkSetup>() };
            if job.ready.notify() {
                // SAFETY: the descriptor remains live while retaining queued work.
                unsafe { Arc::increment_strong_count(context.cast::<ReverseLinkSetup>()) };
                // SAFETY: the increment above transfers one Arc to the queue.
                crate::wake::scheduled::enqueue(unsafe {
                    Arc::from_raw(context.cast::<ReverseLinkSetup>())
                });
            }
        }
        crate::wake::HewWaker {
            context: Arc::as_ptr(self).cast_mut().cast(),
            wake,
            retain,
            release,
        }
    }
}

impl crate::wake::scheduled::ReadyWork for ReverseLinkSetup {
    fn poll(self: Arc<Self>) {
        use crate::util::MutexExt;
        self.ready.begin();
        let completed = {
            let mut state = self.state.lock_or_recover();
            let operation = state.as_mut().expect("queued reverse setup owns its state");
            let outcome = operation.prepared.pending.outcome.lock_or_recover().take();
            // SAFETY: the state mutex serializes the unique timer operation.
            let expired = unsafe { crate::coro_sleep::hew_coro_sleep_status(operation.timer) } != 0;
            if outcome.is_none() && !expired {
                None
            } else {
                let status = outcome
                    .filter(|outcome| outcome.status == ReplyStatus::Success)
                    .and_then(|outcome| {
                        crate::envelope::decode_setup_result_payload(&outcome.data).ok()
                    })
                    .filter(|result| {
                        result.setup_id == operation.prepared.setup_id
                            && result.ref_id == operation.reverse_ref
                            && result.target == operation.payload.linker
                    })
                    .map_or(crate::envelope::SETUP_STATUS_TARGET_GONE, |result| {
                        result.status
                    });
                Some((state.take().expect("completed setup state"), status))
            }
        };
        let done = completed.is_some();
        if let Some((operation, status)) = completed {
            complete_inbound_link_setup(
                &operation.payload,
                operation.reverse_ref,
                status,
                operation.conn_mgr,
                &operation.owner,
                operation.conn_id,
                operation.publication,
            );
        }
        if self.ready.finish(done) {
            crate::wake::scheduled::enqueue(self);
        }
    }
}

#[expect(
    clippy::too_many_lines,
    reason = "one reciprocal setup owns reservation, publication and rollback"
)]
fn handle_inbound_original_link_req(
    rt: &crate::runtime::RuntimeInner,
    payload: &crate::envelope::LinkReqPayload,
    selected: crate::lifetime::live_actors::ActorIncarnation,
    conn_mgr: *mut HewConnMgr,
    conn_id: c_int,
    claim_token: u64,
) -> Option<u8> {
    use crate::util::MutexExt;
    // SAFETY: the connection reader pins the manager while reserving its drain owner.
    let guard = match unsafe { acquire_reverse_link_setup(conn_mgr) } {
        Ok(guard) => guard,
        Err(status) => return Some(status),
    };
    let Some(reverse_ref) = rt.monitors.next_observation_id() else {
        return Some(crate::envelope::SETUP_STATUS_RESOURCE_EXHAUSTED);
    };
    let job = Arc::new(ReverseLinkSetup {
        ready: crate::wake::scheduled::ReadyState::queued(),
        state: std::sync::Mutex::new(None),
    });
    let descriptor = job.descriptor();
    // SAFETY: job retains the descriptor allocation throughout registration.
    let waker = unsafe { crate::wake::OwnedWaker::retain(&descriptor) };
    let Ok(prepared) = prepare_acknowledged_setup_with_waker(
        conn_mgr,
        conn_id,
        claim_token,
        crate::envelope::CTRL_LINK_REQ,
        RemoteSetupKind::Link,
        Some(waker),
        |setup_id| {
            crate::envelope::encode_link_req_payload(&crate::envelope::LinkReqPayload {
                grant_id: payload.grant_id,
                reciprocal_ref: payload.ref_id,
                linker: payload.target,
                ref_id: reverse_ref,
                target: payload.linker,
                policy_tag: payload.policy_tag,
                reciprocate: 0,
                setup_id,
            })
        },
    ) else {
        return Some(crate::envelope::SETUP_STATUS_RESOURCE_EXHAUSTED);
    };
    rt.monitors.insert_admitted_observation(
        reverse_ref,
        payload.linker,
        crate::monitor::WatcherAction::Link {
            local_actor_id: selected.actor_id(),
            policy_tag: payload.policy_tag,
        },
        crate::monitor::ObservationAuthority {
            grant: payload.grant_id,
            publication: claim_token,
            watcher: payload.target,
        },
        None,
    );
    rt.monitors.set_peer_ref(reverse_ref, payload.ref_id);
    match rt.monitors.register_admitted_watcher(
        selected,
        payload.target,
        payload.linker,
        payload.ref_id,
        true,
        claim_token,
        reverse_ref,
    ) {
        crate::monitor::RemoteWatcherSetup::Registered => {}
        terminal => {
            reply_table().remove(prepared.setup_id);
            rt.monitors.remove_remote_observation(reverse_ref);
            return Some(match terminal {
                crate::monitor::RemoteWatcherSetup::Terminal(reason) => {
                    send_terminal_setup_notice(
                        conn_mgr,
                        conn_id,
                        claim_token,
                        payload.ref_id,
                        payload.target,
                        reason,
                        true,
                    );
                    crate::envelope::SETUP_STATUS_ACCEPTED
                }
                _ => crate::envelope::SETUP_STATUS_TARGET_GONE,
            });
        }
    }
    // SAFETY: timer retains this live descriptor separately.
    let timer =
        unsafe { crate::coro_sleep::hew_coro_sleep_new(4_000_000_000, &raw const descriptor) };
    let setup_id = prepared.setup_id;
    let bytes = prepared.bytes.clone();
    *job.state.lock_or_recover() = Some(ReverseLinkSetupState {
        prepared,
        payload: payload.clone(),
        reverse_ref,
        conn_mgr: SendConnMgr(conn_mgr),
        // SAFETY: the connection reader pins this manager during registration.
        owner: Arc::downgrade(unsafe { &(*conn_mgr).service_exports }),
        conn_id,
        publication: claim_token,
        timer,
        _guard: guard,
    });
    // SAFETY: the connection reader pins this manager during claim acquisition.
    let claim = unsafe {
        connection::claim_send_by_identity(&*conn_mgr, payload.linker.node(), Some(claim_token))
    };
    let table = Arc::clone(&rt.node.tables().reply_table);
    let completion = Arc::clone(&table);
    let submitted = claim.ok_or(AskError::SendFailed).and_then(|claim| {
        claim.submit(
            bytes.len(),
            move || {
                table
                    .pending
                    .lock_or_recover()
                    .contains_key(&setup_id)
                    .then_some(bytes)
            },
            move |result| {
                if result.is_err() {
                    completion.fail(setup_id, AskError::ConnectionDropped);
                }
            },
        )
    });
    if let Err(reason) = submitted {
        reply_table().fail(setup_id, reason);
    }
    crate::wake::scheduled::enqueue(job);
    None
}

/// Undo a link whose other half is not known to exist. The linked actor learns
/// that it lost its partner, unless its own node is stopping: that ends a link
/// without a notice, and the actor may still serve requests the node accepted.
fn rollback_inbound_link_setup(
    payload: &crate::envelope::LinkReqPayload,
    reverse_ref: u64,
    conn_mgr: SendConnMgr,
    owner: &Weak<super::service::ServiceExports>,
    publication: u64,
) {
    if with_setup_manager(conn_mgr, owner, |_| ()).is_none() {
        discard_inbound_link_setup(payload, reverse_ref, publication);
        return;
    }
    let Some(rt) = crate::runtime::rt_current_opt() else {
        return;
    };
    rt.monitors.retract_admitted_watcher(
        payload.target,
        payload.linker,
        payload.ref_id,
        publication,
    );
    if let Some(down) = rt.monitors.deliver_link_down_to_ref(
        reverse_ref,
        payload.linker,
        0,
        crate::monitor::DownReason::MonitorLost as u32,
        crate::internal::types::CrashKind::PartitionDetected.tag(),
    ) {
        let _ = crate::link::deliver_cross_node_link_exit(
            down.local_actor_id,
            down.target,
            down.reason,
            down.end_reason,
            down.policy_tag,
            down.crash_kind,
        );
    }
}

fn discard_inbound_link_setup(
    payload: &crate::envelope::LinkReqPayload,
    reverse_ref: u64,
    publication: u64,
) {
    let Some(rt) = crate::runtime::rt_current_opt() else {
        return;
    };
    rt.monitors.retract_admitted_watcher(
        payload.target,
        payload.linker,
        payload.ref_id,
        publication,
    );
    rt.monitors.remove_remote_observation(reverse_ref);
}

/// Deferred setup owns no node allocation. The registry pins a matching live
/// manager while `use_manager` runs; the canonical owner prevents address reuse
/// from turning an old setup into authority over a replacement node. `None`
/// means that the setup's own node has stopped or begun to.
fn with_setup_manager<R>(
    manager: SendConnMgr,
    owner: &Weak<super::service::ServiceExports>,
    use_manager: impl FnOnce(&HewConnMgr) -> R,
) -> Option<R> {
    super::with_known_nodes_opt(|nodes| {
        nodes
            .iter()
            .find_map(|known| {
                // SAFETY: the known-node registry excludes node teardown and removal.
                let node = unsafe { &*known.0 };
                if node.state.load(Ordering::Acquire) != super::NODE_STATE_RUNNING
                    || node.conn_mgr != manager.0
                {
                    return None;
                }
                // SAFETY: a running node owns its manager under this registry guard.
                let manager = unsafe { &*node.conn_mgr };
                owner
                    .ptr_eq(&Arc::downgrade(&manager.service_exports))
                    .then_some(manager)
            })
            .map(use_manager)
    })
    .flatten()
}

fn send_deferred_setup_control(
    manager: SendConnMgr,
    owner: &Weak<super::service::ServiceExports>,
    connection: c_int,
    publication: u64,
    kind: u64,
    payload: Vec<u8>,
) -> i32 {
    let Some(bytes) = encode_node_control_frame(kind, payload) else {
        return -1;
    };
    let claim = with_setup_manager(manager, owner, |manager| {
        connection::claim_send(manager, connection, Some(publication))
    })
    .flatten();
    if claim.is_some_and(|claim| claim.queue(bytes)) {
        0
    } else {
        -1
    }
}

fn send_reverse_unlink(
    payload: &crate::envelope::LinkReqPayload,
    reverse_ref: u64,
    conn_mgr: SendConnMgr,
    owner: &Weak<super::service::ServiceExports>,
    conn_id: c_int,
    claim_token: u64,
) {
    let unlink = crate::envelope::LinkReqPayload {
        grant_id: 0,
        reciprocal_ref: 0,
        linker: payload.target,
        ref_id: reverse_ref,
        target: payload.linker,
        policy_tag: payload.policy_tag,
        reciprocate: 0,
        setup_id: 0,
    };
    let bytes = match crate::envelope::encode_link_req_payload(&unlink) {
        Ok(bytes) => bytes,
        Err(err) => {
            set_last_error(format!(
                "reverse link cleanup payload encode failure: {err}"
            ));
            return;
        }
    };
    let _ = send_deferred_setup_control(
        conn_mgr,
        owner,
        conn_id,
        claim_token,
        crate::envelope::CTRL_UNLINK,
        bytes,
    );
}

pub(super) fn complete_inbound_link_setup(
    payload: &crate::envelope::LinkReqPayload,
    reverse_ref: u64,
    status: u8,
    conn_mgr: SendConnMgr,
    owner: &Weak<super::service::ServiceExports>,
    conn_id: c_int,
    claim_token: u64,
) {
    match status {
        crate::envelope::SETUP_STATUS_ACCEPTED => {}
        crate::envelope::SETUP_STATUS_RESOURCE_EXHAUSTED
        | crate::envelope::SETUP_STATUS_REFUSED => {
            discard_inbound_link_setup(payload, reverse_ref, claim_token);
            send_reverse_unlink(payload, reverse_ref, conn_mgr, owner, conn_id, claim_token);
        }
        _ => {
            rollback_inbound_link_setup(payload, reverse_ref, conn_mgr, owner, claim_token);
            send_reverse_unlink(payload, reverse_ref, conn_mgr, owner, conn_id, claim_token);
        }
    }

    // The original grant was admitted before reciprocal setup. A caller that
    // retired that registration may refuse the reverse request; this is not a
    // proved refusal of the original operation after publication.
    let status = if status == crate::envelope::SETUP_STATUS_REFUSED {
        crate::envelope::SETUP_STATUS_TARGET_GONE
    } else {
        status
    };

    let result =
        match crate::envelope::encode_setup_result_payload(&crate::envelope::SetupResultPayload {
            setup_id: payload.setup_id,
            ref_id: payload.ref_id,
            target: payload.target,
            status,
        }) {
            Ok(result) => result,
            Err(err) => {
                if status == crate::envelope::SETUP_STATUS_ACCEPTED {
                    rollback_inbound_link_setup(payload, reverse_ref, conn_mgr, owner, claim_token);
                    send_reverse_unlink(
                        payload,
                        reverse_ref,
                        conn_mgr,
                        owner,
                        conn_id,
                        claim_token,
                    );
                }
                set_last_error(format!("deferred link setup result encode failure: {err}"));
                return;
            }
        };
    if send_deferred_setup_control(
        conn_mgr,
        owner,
        conn_id,
        claim_token,
        crate::envelope::CTRL_LINK_SETUP_RESULT,
        result,
    ) != 0
        && status == crate::envelope::SETUP_STATUS_ACCEPTED
    {
        rollback_inbound_link_setup(payload, reverse_ref, conn_mgr, owner, claim_token);
        send_reverse_unlink(payload, reverse_ref, conn_mgr, owner, conn_id, claim_token);
    }
}

/// Handle an inbound `CTRL_MONITOR_DOWN`: a node owning an actor we monitor
/// reports its terminal state. Queue the DOWN for a monitor this node holds.
pub(crate) fn handle_inbound_monitor_down(payload: &crate::envelope::MonitorDownPayload) {
    let Some(rt) = crate::runtime::rt_current_opt() else {
        set_last_error("handle_inbound_monitor_down: no runtime installed");
        return;
    };
    if let Some(down) = rt
        .monitors
        .deliver_monitor_to_ref(payload.ref_id, payload.target)
    {
        rt.monitors.enqueue_terminal(
            down,
            payload.crash_kind.cast_unsigned(),
            payload.end_reason,
            payload.close_fault.clone(),
        );
    }
}

/// Handle an inbound `CTRL_LINK_DOWN`: a node owning an actor we LINK
/// reports it reached a terminal state. Fire the cross-node link cascade —
/// synthesize a `HewSysMsg::Exit` into the LOCAL linked actor's MAILBOX and crash it
/// when the peer crashed, keyed by the local actor id stored in our link entry.
///
/// A monitor DOWN queues a typed mailbox notification; a link DOWN carrying a
/// crash queues EXIT and crashes the linked actor. The EXIT is fired exactly once and
/// ONLY for a link entry THIS node registered AND ONLY when
/// `authenticated_peer` (the handshake-verified sender of the frame, resolved by
/// the connection layer) matches that entry's own linked-to node — so neither a
/// forged `ref_id` this node never linked NOR a genuinely-connected but
/// unrelated peer that merely guessed/learned a pending link `ref_id` can crash
/// an actor we linked to a DIFFERENT, still-alive peer.
pub(crate) fn handle_inbound_link_down(
    ref_id: u64,
    target: Location,
    reason: i32,
    end_reason: u32,
    crash_kind: i32,
) {
    let Some(rt) = crate::runtime::rt_current_opt() else {
        set_last_error("handle_inbound_link_down: no runtime installed");
        return;
    };
    // Links retain the original terminal classification. The separate cleanup
    // diagnostic is consumed only by completion observers (`stopped`).
    if let Some(down) = rt
        .monitors
        .deliver_link_down_to_ref(ref_id, target, reason, end_reason, crash_kind)
    {
        let _ = crate::link::deliver_cross_node_link_exit(
            down.local_actor_id,
            down.target,
            down.reason,
            down.end_reason,
            down.policy_tag,
            down.crash_kind,
        );
    }
}

/// Resolve monitor/link observations and watcher registrations owned by one
/// authenticated route publication. The observation table claims matching
/// entries under its lock; notifications and link cascades run after it drops.
pub(crate) fn fan_out_monitor_lost_for_member_owner(
    dead_node_id: u16,
    session_incarnation: Option<u32>,
    publication: Option<u64>,
) {
    let Some(session_incarnation) = session_incarnation else {
        return;
    };
    let dead_node = with_current_node_read(|guard| {
        let node = *guard as *const HewNode;
        if node.is_null() {
            return None;
        }
        // SAFETY: current-node read lock pins the node.
        unsafe { super::identity_for_route_slot(&*node, dead_node_id) }
    });
    let Some(dead_node) = dead_node else {
        return;
    };
    // Observations held since the connection dropped belong to the same
    // session and end with it.
    settle_held_observations(dead_node, session_incarnation);
    if let Some(publication) = publication {
        fan_out_monitor_lost_for_publication(dead_node, session_incarnation, publication);
    }
}

/// Settle observations and watcher registrations owned by one exact route
/// publication. Claim matching entries while holding the observation-table
/// lock, then deliver notifications and link cascades after releasing it.
pub(crate) fn fan_out_monitor_lost_for_publication(
    dead_node: crate::node_identity::NodeId,
    session_incarnation: u32,
    publication: u64,
) {
    let Some(rt) = crate::runtime::rt_current_opt() else {
        return;
    };
    let monitor_downs =
        rt.monitors
            .take_monitor_downs_for_owner(dead_node, session_incarnation, publication);
    for down in monitor_downs {
        rt.monitors.enqueue_lost(down);
    }
    let link_downs =
        rt.monitors
            .take_link_downs_for_owner(dead_node, session_incarnation, publication);
    for down in link_downs {
        let _ = crate::link::deliver_cross_node_link_exit(
            down.local_actor_id,
            down.target,
            down.reason,
            down.end_reason,
            down.policy_tag,
            down.crash_kind,
        );
    }
    let _ =
        rt.monitors
            .prune_remote_watchers_for_owner(dead_node, session_incarnation, publication);
}

/// A dropped connection is only a suspicion: the peer may come back at the
/// same session (HEW-DIST-SPEC §9). Hold the observations this publication
/// owns instead of ending them, and drop the peer's registrations here, which
/// it registers again when it comes back.
pub(crate) fn hold_observations_for_publication(
    node: crate::node_identity::NodeId,
    session_incarnation: u32,
    publication: u64,
) {
    let Some(rt) = crate::runtime::rt_current_opt() else {
        return;
    };
    rt.monitors
        .hold_owner(node, session_incarnation, publication);
    let _ = rt
        .monitors
        .prune_remote_watchers_for_owner(node, session_incarnation, publication);
}

/// The peer session was declared gone: end every observation held for it.
pub(crate) fn settle_held_observations(node: crate::node_identity::NodeId, session: u32) {
    let Some(rt) = crate::runtime::rt_current_opt() else {
        return;
    };
    for publication in rt.monitors.take_held_owner(node, session) {
        fan_out_monitor_lost_for_publication(node, session, publication);
    }
}

/// The peer came back at `session`: any earlier session of it has ended.
pub(crate) fn settle_held_observations_of_earlier_sessions(
    node: crate::node_identity::NodeId,
    session: u32,
) {
    let Some(rt) = crate::runtime::rt_current_opt() else {
        return;
    };
    for (earlier, publication) in rt.monitors.take_held_other_sessions(node, session) {
        fan_out_monitor_lost_for_publication(node, earlier, publication);
    }
}

/// The peer session came back on a new publication: move every held
/// observation to it and register each with the peer again. A target that
/// ended in the meantime answers with its ordinary terminal notice.
pub(crate) fn resume_held_observations(
    manager: &HewConnMgr,
    node: crate::node_identity::NodeId,
    session: u32,
    conn_id: c_int,
    publication: u64,
) {
    let Some(rt) = crate::runtime::rt_current_opt() else {
        return;
    };
    settle_held_observations_of_earlier_sessions(node, session);
    let conn_mgr = std::ptr::from_ref(manager).cast_mut();
    for observation in rt.monitors.resume_held_owner(node, session, publication) {
        resume_observation(conn_mgr, conn_id, publication, observation);
    }
}

pub(super) fn resume_observation(
    conn_mgr: *mut HewConnMgr,
    conn_id: c_int,
    publication: u64,
    observation: crate::monitor::ResumedObservation,
) {
    use crate::util::MutexExt;
    let job = Arc::new(ResumedSetup {
        ready: crate::wake::scheduled::ReadyState::queued(),
        state: std::sync::Mutex::new(None),
    });
    let descriptor = job.descriptor();
    // SAFETY: job retains the descriptor allocation throughout registration.
    let waker = unsafe { crate::wake::OwnedWaker::retain(&descriptor) };
    let authority = observation.authority;
    let (ctrl_kind, kind) = if observation.link_policy.is_some() {
        (crate::envelope::CTRL_LINK_REQ, RemoteSetupKind::Link)
    } else {
        (crate::envelope::CTRL_MONITOR_REQ, RemoteSetupKind::Monitor)
    };
    let Ok(prepared) = prepare_acknowledged_setup_with_waker(
        conn_mgr,
        conn_id,
        publication,
        ctrl_kind,
        kind,
        Some(waker),
        |setup_id| match observation.link_policy {
            // The peer's end of the link already exists: register only this
            // end's watcher, authorized by the peer's own observation.
            Some(policy_tag) => {
                crate::envelope::encode_link_req_payload(&crate::envelope::LinkReqPayload {
                    grant_id: authority.grant,
                    reciprocal_ref: observation.peer_ref,
                    linker: authority.watcher,
                    ref_id: observation.ref_id,
                    target: observation.target,
                    policy_tag,
                    reciprocate: 0,
                    setup_id,
                })
            }
            None => crate::envelope::encode_monitor_req_payload(&MonitorReqPayload {
                grant_id: authority.grant,
                watcher: authority.watcher,
                ref_id: observation.ref_id,
                target: observation.target,
                setup_id,
            }),
        },
    ) else {
        settle_resumed_observation(observation);
        return;
    };
    let setup_id = prepared.setup_id;
    let bytes = prepared.bytes.clone();
    *job.state.lock_or_recover() = Some(ResumedSetupState {
        prepared,
        observation,
    });
    // SAFETY: the publishing caller pins this manager.
    let claim = connection::claim_send(unsafe { &*conn_mgr }, conn_id, Some(publication));
    let table = Arc::clone(&crate::runtime::rt_current().node.tables().reply_table);
    let completion = Arc::clone(&table);
    let observed = crate::runtime::rt_current()
        .monitors
        .observation_check(observation.ref_id);
    let submitted = claim.ok_or(AskError::SendFailed).and_then(|claim| {
        claim.submit(
            bytes.len(),
            move || {
                // A close removes the observation, then sends its own frame,
                // which can go out before this one. The peer would then keep
                // the watcher. The channel's writer lock is held from this
                // check until this frame is written, so a close that goes
                // first is always seen here.
                let pending = table.pending.lock_or_recover().contains_key(&setup_id);
                (pending && observed()).then_some(bytes)
            },
            move |result| {
                if result.is_err() {
                    completion.fail(setup_id, AskError::ConnectionDropped);
                }
            },
        )
    });
    if let Err(reason) = submitted {
        reply_table().fail(setup_id, reason);
    }
    crate::wake::scheduled::enqueue(job);
}

/// A resumed observation whose peer cannot take it again: the target is gone
/// or the peer refused, so it ends as unreachable.
fn settle_resumed_observation(observation: crate::monitor::ResumedObservation) {
    let rt = crate::runtime::rt_current();
    match observation.link_policy {
        Some(policy_tag) => {
            let _ = link_unreachable(
                &rt,
                Some(observation.ref_id),
                observation.local_actor_id,
                observation.target,
                policy_tag,
            );
        }
        None => {
            if let Some(down) = rt
                .monitors
                .deliver_monitor_to_ref(observation.ref_id, observation.target)
            {
                rt.monitors.enqueue_lost(down);
            }
        }
    }
}

struct ResumedSetup {
    ready: crate::wake::scheduled::ReadyState,
    state: std::sync::Mutex<Option<ResumedSetupState>>,
}

struct ResumedSetupState {
    prepared: PreparedRemoteSetup,
    observation: crate::monitor::ResumedObservation,
}

impl Drop for ResumedSetupState {
    fn drop(&mut self) {
        reply_table().remove(self.prepared.setup_id);
    }
}

impl ResumedSetup {
    fn descriptor(self: &Arc<Self>) -> crate::wake::HewWaker {
        unsafe extern "C" fn retain(context: *mut std::ffi::c_void) {
            // SAFETY: an existing Arc keeps this allocation live during retain.
            unsafe { Arc::increment_strong_count(context.cast::<ResumedSetup>()) };
        }
        unsafe extern "C" fn release(context: *mut std::ffi::c_void) {
            // SAFETY: this callback receives one retained Arc reference.
            drop(unsafe { Arc::from_raw(context.cast::<ResumedSetup>()) });
        }
        unsafe extern "C" fn wake(context: *mut std::ffi::c_void) {
            // SAFETY: this descriptor owns a live reference for the whole call.
            let job = unsafe { &*context.cast::<ResumedSetup>() };
            if job.ready.notify() {
                // SAFETY: the descriptor remains live while retaining queued work.
                unsafe { Arc::increment_strong_count(context.cast::<ResumedSetup>()) };
                // SAFETY: the increment above transfers one Arc to the queue.
                crate::wake::scheduled::enqueue(unsafe {
                    Arc::from_raw(context.cast::<ResumedSetup>())
                });
            }
        }
        crate::wake::HewWaker {
            context: Arc::as_ptr(self).cast_mut().cast(),
            wake,
            retain,
            release,
        }
    }
}

impl crate::wake::scheduled::ReadyWork for ResumedSetup {
    fn poll(self: Arc<Self>) {
        use crate::util::MutexExt;
        self.ready.begin();
        let completed = {
            let mut state = self.state.lock_or_recover();
            match state.as_mut() {
                None => None,
                Some(operation) => {
                    let outcome = operation.prepared.pending.outcome.lock_or_recover().take();
                    outcome.map(|outcome| {
                        let operation = state.take().expect("completed resume state");
                        (operation, outcome)
                    })
                }
            }
        };
        let done = completed.is_some();
        if let Some((operation, outcome)) = completed {
            // A failed exchange means this publication dropped as well; its
            // retirement holds the observation again.
            if outcome.status == ReplyStatus::Success {
                let status = crate::envelope::decode_setup_result_payload(&outcome.data)
                    .ok()
                    .filter(|result| {
                        result.setup_id == operation.prepared.setup_id
                            && result.ref_id == operation.observation.ref_id
                            && result.target == operation.observation.target
                    })
                    .map_or(crate::envelope::SETUP_STATUS_TARGET_GONE, |result| {
                        result.status
                    });
                if status != crate::envelope::SETUP_STATUS_ACCEPTED {
                    settle_resumed_observation(operation.observation);
                }
            }
        }
        if self.ready.finish(done) {
            crate::wake::scheduled::enqueue(self);
        }
    }
}

/// Node-side reaction to a SWIM-DEAD verdict: settle pending asks and monitors
/// belonging to the captured owner, then quarantine only if that owner is still
/// current.
///
/// Publication ownership keeps a delayed verdict from resolving a successor's
/// asks; the session/publication pair scopes quarantine to the same connection.
pub(crate) fn fail_remote_and_quarantine(
    dead_node_id: u16,
    session: Option<u32>,
    publication: Option<u64>,
    dead_incarnation: u64,
) {
    let owner_snapshot = with_current_node_read(|guard| {
        let node = *guard as *const HewNode;
        if node.is_null() {
            return None;
        }
        // SAFETY: current-node read lock pins the cluster pointer.
        let node = unsafe { &*node };
        if node.conn_mgr.is_null() || node.cluster.is_null() {
            return None;
        }
        // SAFETY: node.cluster and node.conn_mgr remain live under the
        // current-node read lock.
        let (current_session, current_publication, _) =
            unsafe { &*node.cluster }.member_owner(dead_node_id);
        Some((
            node.conn_mgr.cast_const(),
            current_session == session && current_publication == publication,
        ))
    });
    let Some((conn_mgr, current_owner)) = owner_snapshot else {
        return;
    };

    if let Some(publication) = publication {
        if let Some(table) = reply_table_opt() {
            table.fail_asks_for_publication(conn_mgr, publication, AskError::Partition);
        }
    }
    if current_owner {
        quarantine_insert(dead_node_id, session, dead_incarnation);
    }
}

/// Node-side reaction to a strictly-higher-incarnation readmission: evict the
/// returned peer from the quarantine set so it is sendable again. The admission
/// gate (`cluster.rs`) has already proved the new incarnation is strictly higher,
/// so the node side only clears.
pub(crate) fn readmit_node_clear_quarantine(node_id: u16, session: Option<u32>, incarnation: u64) {
    quarantine_evict(node_id, session, incarnation);
}

pub(crate) fn poll_imported_observation(operation: &mut HewNativeActorObservation) -> bool {
    use crate::util::MutexExt;
    if operation.status.is_some() {
        return true;
    }
    let Some((setup_id, pending)) = &operation.transport.pending else {
        return false;
    };
    let outcome = pending.outcome.lock_or_recover().take();
    // SAFETY: this operation owns its timer until drop.
    let expired =
        unsafe { crate::coro_sleep::hew_coro_sleep_status(operation.transport.timer) } != 0;
    if outcome.is_none() && !expired {
        return false;
    }
    let status = outcome
        .and_then(|outcome| {
            if outcome.status != ReplyStatus::Success {
                return None;
            }
            crate::envelope::decode_setup_result_payload(&outcome.data).ok()
        })
        .filter(|result| {
            result.setup_id == *setup_id
                && result.ref_id == operation.ref_id
                && operation
                    .transport
                    .remote
                    .is_some_and(|(target, _)| result.target == target)
        })
        .map_or(crate::envelope::SETUP_STATUS_TARGET_GONE, |result| {
            result.status
        });
    reply_table().remove(*setup_id);
    operation.transport.pending = None;
    operation.status = Some(match status {
        crate::envelope::SETUP_STATUS_ACCEPTED => 0,
        crate::envelope::SETUP_STATUS_REFUSED => {
            -crate::internal::types::HEW_TRAP_ACTOR_SEND_FAILED
        }
        crate::envelope::SETUP_STATUS_RESOURCE_EXHAUSTED => {
            -crate::internal::types::HEW_TRAP_HEAP_EXCEEDED
        }
        _ => {
            let (target, _) = operation
                .transport
                .remote
                .expect("remote setup owns target");
            if operation.kind == 1 {
                let rt = crate::runtime::rt_current();
                link_unreachable(
                    &rt,
                    Some(operation.ref_id),
                    operation.actor_id,
                    target,
                    operation.transport.policy,
                );
            } else if let Some(down) = crate::runtime::rt_current()
                .monitors
                .deliver_monitor_to_ref(operation.ref_id, target)
            {
                // A target-gone ACK is conclusive only for an authorized live
                // publication. Transport loss and timeout remain unknown fate.
                crate::runtime::rt_current().monitors.enqueue_lost(down);
            }
            0
        }
    });
    if operation.status != Some(0) {
        if let Some(completion) = &operation.transport.completion {
            completion.finish(crate::internal::types::HEW_TRAP_ACTOR_SEND_FAILED);
        }
    }
    true
}

#[expect(
    clippy::too_many_lines,
    reason = "one observation owner captures grant, publication, readiness and expiry"
)]
pub(crate) unsafe fn start_imported_observation(
    operation: &mut HewNativeActorObservation,
    imported: &super::service_api::ImportedService,
    waker: *const crate::wake::HewWaker,
) {
    use crate::util::MutexExt;
    let result = super::service_api::with_imported_actor(imported, |manager, claim, offer| {
        let rt = crate::runtime::rt_current();
        let ref_id = rt
            .monitors
            .next_observation_id()
            .ok_or(AskError::WorkerAtCapacity)?;
        // A stopped observer outside actor dispatch uses its unique observation
        // id as a return endpoint; only links require a live actor endpoint.
        let watcher = connection::local_location_for_actor(manager, operation.actor_id)
            .or_else(|| {
                Location::direct(
                    offer.recipient.node_id,
                    ref_id,
                    offer.recipient.session_incarnation,
                )
                .ok()
            })
            .ok_or(AskError::StaleRef)?;
        let authority = crate::monitor::ObservationAuthority {
            grant: offer.grant_id,
            publication: claim.publication_token,
            watcher,
        };
        let setup_kind = if operation.kind == 1 {
            RemoteSetupKind::Link
        } else {
            RemoteSetupKind::Monitor
        };
        // SAFETY: the caller retains this descriptor throughout creation.
        let owned = unsafe { crate::wake::OwnedWaker::retain(&*waker) };
        let (setup_id, pending) = reply_table().register_with_waker(
            ConnectionKey::new(manager, claim.connection_id()),
            Some(owned),
            super::PendingReplyKind::Setup(setup_kind, claim.publication_token),
        );
        let encoded = (|| {
            let payload = if operation.kind == 1 {
                crate::envelope::encode_link_req_payload(&crate::envelope::LinkReqPayload {
                    grant_id: offer.grant_id,
                    reciprocal_ref: 0,
                    linker: watcher,
                    ref_id,
                    target: offer.target,
                    policy_tag: operation.transport.policy,
                    reciprocate: 1,
                    setup_id,
                })
            } else {
                crate::envelope::encode_monitor_req_payload(&crate::envelope::MonitorReqPayload {
                    grant_id: offer.grant_id,
                    watcher,
                    ref_id,
                    target: offer.target,
                    setup_id,
                })
            }
            .map_err(|_| AskError::EncodeFailed)?;
            encode_node_control_frame(
                if operation.kind == 1 {
                    crate::envelope::CTRL_LINK_REQ
                } else {
                    crate::envelope::CTRL_MONITOR_REQ
                },
                payload,
            )
            .ok_or(AskError::EncodeFailed)
        })();
        let bytes = match encoded {
            Ok(bytes) => bytes,
            Err(error) => {
                reply_table().remove(setup_id);
                return Err(error);
            }
        };
        rt.monitors.insert_admitted_observation(
            ref_id,
            offer.target,
            if operation.kind == 1 {
                crate::monitor::WatcherAction::Link {
                    local_actor_id: operation.actor_id,
                    policy_tag: operation.transport.policy,
                }
            } else {
                crate::monitor::WatcherAction::Monitor {
                    watcher_actor_id: operation.actor_id,
                }
            },
            authority,
            operation.transport.completion.clone(),
        );
        rt.monitors.hold_grant(ref_id, imported.hold_grant());
        operation.transport.remote = Some((offer.target, authority));
        operation.ref_id = ref_id;
        operation.transport.pending = Some((setup_id, pending));
        // SAFETY: the timer retains the descriptor; this operation owns its handle.
        operation.transport.timer =
            unsafe { crate::coro_sleep::hew_coro_sleep_new(5_000_000_000, waker) };
        let table = Arc::clone(&rt.node.tables().reply_table);
        let completion_table = Arc::clone(&table);
        if let Err(reason) = claim.submit(
            bytes.len(),
            move || {
                table
                    .pending
                    .lock_or_recover()
                    .contains_key(&setup_id)
                    .then_some(bytes)
            },
            move |result| {
                if result.is_err() {
                    completion_table.fail(setup_id, AskError::ConnectionDropped);
                }
            },
        ) {
            reply_table().fail(setup_id, reason);
        }
        Ok(())
    });
    if result == Err(AskError::ConnectionDropped) {
        // The imported owner and recipient session were validated before route
        // selection failed. Report lost reachability without publishing setup.
        let rt = crate::runtime::rt_current();
        if let Some(ref_id) = rt.monitors.next_observation_id() {
            operation.ref_id = ref_id;
            if operation.kind == 1 {
                link_unreachable(
                    &rt,
                    None,
                    operation.actor_id,
                    imported.identity(),
                    operation.transport.policy,
                );
            } else {
                rt.monitors.enqueue_lost(crate::monitor::MonitorDown {
                    completion: operation.transport.completion.clone(),
                    monitor_id: ref_id,
                    watcher_actor_id: operation.actor_id,
                    target: imported.identity(),
                });
            }
            operation.status = Some(0);
            return;
        }
    }
    if let Err(error) = result {
        operation.status = Some(-if error == AskError::WorkerAtCapacity {
            crate::internal::types::HEW_TRAP_HEAP_EXCEEDED
        } else {
            crate::internal::types::HEW_TRAP_ACTOR_SEND_FAILED
        });
        if let Some(completion) = &operation.transport.completion {
            completion.finish(crate::internal::types::HEW_TRAP_ACTOR_SEND_FAILED);
        }
    }
}

pub(crate) fn send_admitted_cleanup(
    target: Location,
    authority: crate::monitor::ObservationAuthority,
    ref_id: u64,
    link: bool,
) {
    with_current_node_read(|guard| {
        // SAFETY: the read guard pins the node and manager.
        let Some(node) = (unsafe { (*guard as *const HewNode).as_ref() }) else {
            return;
        };
        if node.conn_mgr.is_null() {
            return;
        }
        // SAFETY: the node read guard pins this manager.
        let manager = unsafe { &*node.conn_mgr };
        let Some(claim) =
            connection::claim_send_by_identity(manager, target.node(), Some(authority.publication))
        else {
            return;
        };
        let payload = if link {
            crate::envelope::encode_link_req_payload(&crate::envelope::LinkReqPayload {
                grant_id: authority.grant,
                reciprocal_ref: 0,
                linker: authority.watcher,
                ref_id,
                target,
                policy_tag: 0,
                reciprocate: 1,
                setup_id: 0,
            })
        } else {
            crate::envelope::encode_monitor_req_payload(&crate::envelope::MonitorReqPayload {
                grant_id: authority.grant,
                watcher: authority.watcher,
                ref_id,
                target,
                setup_id: 0,
            })
        };
        if let Some(bytes) = payload.ok().and_then(|payload| {
            encode_node_control_frame(
                if link {
                    crate::envelope::CTRL_UNLINK
                } else {
                    crate::envelope::CTRL_DEMONITOR
                },
                payload,
            )
        }) {
            claim.queue(bytes);
        }
    });
}

pub(crate) unsafe fn imported_actor_wait(
    imported: &super::service_api::ImportedService,
    waker: *const crate::wake::HewWaker,
) -> (
    Arc<crate::actor_native::NativeActorCompletion>,
    Box<HewNativeActorObservation>,
) {
    let completion = Arc::new(crate::actor_native::NativeActorCompletion::default());
    let mut operation = Box::new(HewNativeActorObservation {
        transport: crate::platform::host_io::RemoteActorObservation {
            completion: Some(completion.clone()),
            ..crate::platform::host_io::RemoteActorObservation::EMPTY
        },
        ref_id: 0,
        actor_id: 0,
        local_link: None,
        kind: 0,
        status: None,
        taken: false,
    });
    // SAFETY: the caller retains this descriptor throughout registration.
    unsafe { start_imported_observation(&mut operation, imported, waker) };
    (completion, operation)
}

/// Retire native setup ownership; return whether this was a remote observation.
pub(crate) fn retire_imported_observation(operation: &mut HewNativeActorObservation) -> bool {
    if let Some((setup_id, _)) = operation.transport.pending.take() {
        reply_table().remove(setup_id);
    }
    if !operation.transport.timer.is_null() {
        // SAFETY: this operation uniquely owns its timer.
        unsafe { crate::coro_sleep::hew_coro_sleep_free(operation.transport.timer) };
    }
    if let Some((target, authority)) = operation.transport.remote {
        if !operation.taken {
            crate::runtime::rt_current()
                .monitors
                .remove_remote_observation(operation.ref_id);
            send_admitted_cleanup(target, authority, operation.ref_id, operation.kind == 1);
        }
        true
    } else {
        false
    }
}

#[cfg(test)]
mod terminal_wire_tests {
    use super::*;
    use crate::envelope::{
        decode_control_frame, decode_terminal_payload, CTRL_LINK_DOWN, CTRL_MONITOR_DOWN,
    };
    use crate::internal::types::{ActorEndReason, HewActorState, HEW_TRAP_HEAP_EXCEEDED};
    use crate::node_identity::NodeId;
    use crate::node_protocol_generated::MonitorDown as LegacyDown;
    use hew_codec::Format;

    #[test]
    fn terminal_notices_round_trip_between_old_and_new_peers() {
        let target = Location::direct(NodeId::from_bytes([7; 16]), 42, 3).unwrap();
        for (link, kind) in [(false, CTRL_MONITOR_DOWN), (true, CTRL_LINK_DOWN)] {
            for (end, state, code) in [
                (ActorEndReason::Stopped, HewActorState::Stopped, 0),
                (ActorEndReason::Terminated, HewActorState::Stopped, 0),
                (
                    ActorEndReason::Crashed,
                    HewActorState::Crashed,
                    HEW_TRAP_HEAP_EXCEEDED,
                ),
            ] {
                let reason = TerminalMonitorReason::new(end, code);
                let notice = ObservationNotice::terminal(
                    17,
                    target,
                    reason,
                    Some((-7, "cleanup failed".into())),
                    link,
                );

                // The original strict codec and state check accept the new sender's frame.
                let frame = decode_control_frame(&notice.encode(false).unwrap()).unwrap();
                assert_eq!(frame.ctrl_kind, kind);
                let legacy = LegacyDown::decode(Format::Cbor, &frame.payload).unwrap();
                assert_eq!(legacy.reason.tag, 1);
                assert_eq!(legacy.reason.code, state as i32);

                // A legacy sender emits the original bytes and has no actor fault code.
                let old_bytes = legacy.encode(Format::Cbor);
                assert_eq!(old_bytes, frame.payload);
                let old = decode_terminal_payload(&old_bytes, false).unwrap();
                assert_eq!(old.ref_id, 17);
                assert_eq!(old.target, target);
                assert_eq!(old.reason, state as i32);
                assert_eq!(old.end_reason, end as u8);
                assert_eq!(old.crash_kind, reason.crash_kind.cast_signed());
                assert_eq!(old.close_fault, Some((-7, "cleanup failed".into())));
                assert_eq!(old.fault_code, None);

                let frame = decode_control_frame(&notice.encode(true).unwrap()).unwrap();
                assert_eq!(frame.ctrl_kind, kind);
                let new = decode_terminal_payload(&frame.payload, true).unwrap();
                assert_eq!(
                    new,
                    MonitorDownPayload {
                        fault_code: (code != 0).then_some(code),
                        ..old
                    }
                );
            }
        }
    }
}
