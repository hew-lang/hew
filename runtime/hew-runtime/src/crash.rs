//! Actor crash recording.
//!
//! An actor crash is recorded from its [`FailureRecord`]: the record raised
//! where the actor failed, completed with the actor's identity. The record is
//! printed once, kept in a ring of the 64 most recent crashes (`/api/crashes`)
//! and counted in the labelled crash metric.

use std::collections::VecDeque;
use std::sync::atomic::{AtomicBool, Ordering};

use crate::failure_record::{copy_name, FailureRecord};
use crate::lifetime::PoisonSafe;

// ── Crash ring ──────────────────────────────────────────────────────────

/// The most recent crashes, oldest first.
static RECENT_CRASHES: PoisonSafe<VecDeque<StoredCrash>> = PoisonSafe::new(VecDeque::new());

/// A crash-ring entry with its own source identity.
#[derive(Clone, Debug)]
pub struct StoredCrash {
    record: FailureRecord,
    // Shared allocations keep the pointers in every cloned record valid.
    _site_file: Option<std::sync::Arc<std::ffi::CString>>,
    _frame_names: [Option<std::sync::Arc<std::ffi::CString>>; crate::failure_record::MAX_FRAMES],
    _frame_files: [Option<std::sync::Arc<std::ffi::CString>>; crate::failure_record::MAX_FRAMES],
}

impl std::ops::Deref for StoredCrash {
    type Target = FailureRecord;

    fn deref(&self) -> &Self::Target {
        &self.record
    }
}

impl StoredCrash {
    /// The source file retained by this crash entry, if available.
    #[must_use]
    pub fn site_file(&self) -> Option<&str> {
        self.record.site_file()
    }
}

/// Maximum number of crashes to keep in the ring.
const MAX_CRASH_LOG_SIZE: usize = 64;

fn push_crash_to(log: &PoisonSafe<VecDeque<StoredCrash>>, record: &FailureRecord) {
    fn owned_text(source: *const std::ffi::c_char) -> Option<std::sync::Arc<std::ffi::CString>> {
        if source.is_null() {
            return None;
        }
        // SAFETY: the caller retains the failure and its source image while
        // the crash entry is made.
        let source = unsafe { std::ffi::CStr::from_ptr(source) };
        if source.to_bytes_with_nul().len() > 4096 {
            return None;
        }
        Some(std::sync::Arc::new(source.to_owned()))
    }
    let site_file = owned_text(record.site.file);
    let mut copy = *record;
    copy.site.file = site_file.as_ref().map_or(std::ptr::null(), |s| s.as_ptr());
    let mut names = std::array::from_fn(|_| None);
    let mut files = std::array::from_fn(|_| None);
    for (index, frame) in record.frames().iter().enumerate() {
        names[index] = owned_text(frame.hew_fn);
        files[index] = owned_text(frame.file);
        copy.frames[index].hew_fn = names[index]
            .as_ref()
            .map_or(std::ptr::null(), |s| s.as_ptr());
        copy.frames[index].file = files[index]
            .as_ref()
            .map_or(std::ptr::null(), |s| s.as_ptr());
    }
    log.access(|crashes| {
        while crashes.len() >= MAX_CRASH_LOG_SIZE {
            crashes.pop_front();
        }
        crashes.push_back(StoredCrash {
            record: copy,
            _site_file: site_file,
            _frame_names: names,
            _frame_files: files,
        });
    });
}

/// Fill the actor half of `record` from the running turn: identity, type,
/// handler, supervisor role, worker and the incarnation it replaced.
///
/// The construction a turn drives, a spawned actor's field initializers and
/// `init` and those of a spawned supervisor's children, runs under a context
/// of its own with no actor. Its fault ends the turn that spawned, so the
/// record names that turn (spec §5.8). A replacement answers a restart and no
/// turn asked for it, so its record names the role it was made for.
pub(crate) fn describe_current_actor(record: &mut FailureRecord) {
    let is_construction = |context: &crate::execution_context::HewExecutionContext| {
        context.actor.is_null() && context.task_scope.is_null()
    };
    let mut context = crate::execution_context::current_context();
    // SAFETY: the installed context is live until its matching restore.
    if unsafe { context.as_ref() }.is_some_and(is_construction) {
        if let Some(role) = crate::actor::AdoptionHold::role_under_replacement() {
            copy_name(&mut record.supervisor, &role.path());
            record.worker_id = crate::observe::current_worker_id();
            return;
        }
    }
    // SAFETY: the installed context, and each one it replaced, is live until
    // its matching restore.
    while let Some(current) = unsafe { context.as_ref() } {
        // A task carries its owner; whatever this thread ran before is not it.
        if !is_construction(current) {
            break;
        }
        context = current.prev_context;
    }
    if context.is_null() {
        return;
    }
    // SAFETY: a non-null canonical context is the live activation frame.
    let (actor, supervisor, child_index) = unsafe {
        (
            (*context).actor,
            (*context).parent_supervisor,
            (*context).supervisor_child_index,
        )
    };
    if actor.is_null() {
        return;
    }
    // SAFETY: the context's actor is live for the current turn.
    let (id, serial, dispatch) = unsafe {
        (
            (*actor).id,
            (*actor).spawn_serial(),
            (*actor).dispatch.map_or(0, |dispatch| dispatch as usize),
        )
    };
    // SAFETY: this is the active turn carrier, restored on every resume.
    let msg_type = unsafe { (*context).actor_message_type };
    describe_actor(record, id, msg_type, dispatch);
    record.actor.spawn_serial = serial;
    record.worker_id = crate::observe::current_worker_id();
    if !supervisor.is_null() {
        copy_name(
            &mut record.supervisor,
            &crate::supervisor::role_path(supervisor.cast(), child_index),
        );
        note_incarnation(
            record,
            crate::supervisor::supervisor_identity(supervisor.cast()),
            child_index,
        );
    }
}

/// Fill the actor identity of `record` from its id and dispatch registration.
fn describe_actor(record: &mut FailureRecord, id: u64, msg_type: i32, dispatch: usize) {
    record.actor.id = id;
    record.actor.msg_type = msg_type;
    // A supervisor's own actor has no dispatch function to name it.
    let name = match dispatch {
        0 => crate::actor_names::supervisor_name(id),
        dispatch => crate::actor_names::registered_type(dispatch),
    };
    copy_name(
        &mut record.actor.actor_type,
        name.as_deref().unwrap_or(crate::actor_names::UNNAMED),
    );
    if let Some(handler) = crate::actor_names::handler_name(dispatch, msg_type) {
        copy_name(&mut record.actor.handler, &handler);
    }
}

/// The last incarnation seen failing in each supervisor child slot, keyed by
/// the supervisor's identity, which a later supervisor at the same address
/// does not take. `(supervisor, child index)` to `(actor id, spawn serial)`.
type Incarnations = Vec<(
    (crate::lifetime::local_handles::HewLocalPidId, i32),
    (u64, u64),
)>;
static INCARNATIONS: PoisonSafe<Incarnations> = PoisonSafe::new(Vec::new());

/// Link a failing actor to the incarnation its supervisor slot held before,
/// then remember it as that slot's latest.
fn note_incarnation(
    record: &mut FailureRecord,
    supervisor: crate::lifetime::local_handles::HewLocalPidId,
    child_index: i32,
) {
    let slot = (supervisor, child_index);
    let current = (record.actor.id, record.actor.spawn_serial);
    INCARNATIONS.access(|incarnations| {
        match incarnations.iter_mut().find(|(key, _)| *key == slot) {
            Some((_, previous)) => {
                if previous.0 != current.0 {
                    record.actor.previous_id = previous.0;
                    record.actor.previous_spawn_serial = previous.1;
                    *previous = current;
                }
            }
            None => incarnations.push((slot, current)),
        }
    });
}

/// Record a logical actor failure caught by the scheduler's unwind boundary.
///
/// The failure was raised at its origin on this thread; its record is taken
/// from there and printed now unless the fault report already printed it.
/// A crash with no raised failure (a bare trap code) is described here.
/// `dispatch_ptr` is the crashing actor's dispatch function, the key of the
/// type and handler registries.
pub(crate) fn record_logical_crash(
    actor_id: u64,
    code: i32,
    msg_type: i32,
    dispatch_ptr: usize,
    link_target: Option<crate::monitor::HewNotificationTarget>,
) {
    let (mut record, printed, _owner) = crate::fault::take_crash_cause(code).unwrap_or_else(|| {
        let mut record = FailureRecord::new(code);
        let _ = crate::monotonic::monotonic_ns();
        record.wall_time_ns = crate::failure_record::wall_time_ns();
        record.build = crate::failure_record::build_info();
        crate::failure_record::publish_last_fault(&record);
        (record, false, None)
    });
    // The scheduler's identity of the failed turn is authoritative; the
    // origin may have run outside the turn's bookkeeping (a resumed frame).
    if record.actor.id != actor_id || record.actor.msg_type != msg_type {
        describe_actor(&mut record, actor_id, msg_type, dispatch_ptr);
    }
    if !printed {
        let mut text = vec![0u8; 16 * 1024];
        let len = crate::failure_record::format_into(&record, &mut text);
        text.truncate(len);
        text.extend_from_slice(link_origin(link_target).as_bytes());
        crate::output::write(crate::output::Stream::Err, &text);
    }
    crate::observe::record_actor_crash(
        record.kind_name(),
        crate::failure_record::padded_str(&record.actor.actor_type),
    );
    push_crash_to(&RECENT_CRASHES, &record);
}

/// The report line of a turn that answers a linked actor's crash.
pub(crate) fn link_origin(link_target: Option<crate::monitor::HewNotificationTarget>) -> String {
    let Some(target) = link_target else {
        return String::new();
    };
    if target.kind == crate::monitor::DOWN_TARGET_ROLE {
        return "hew:   while handling the crash of a linked supervised role\n".to_owned();
    }
    if target.kind != crate::monitor::DOWN_TARGET_LOCAL {
        return crate::platform::host_io::remote_crash_origin(link_target);
    }
    let peer = RECENT_CRASHES.access(|crashes| {
        crashes
            .iter()
            .rev()
            .map(|crash| &crash.actor)
            .find(|actor| crate::pid::hew_pid_serial(actor.id) == target.slot)
            .map(|actor| crate::failure_record::padded_str(&actor.actor_type).to_owned())
            .filter(|name| !name.is_empty())
    });
    format!(
        "hew:   while handling the crash of linked actor {}#{}\n",
        peer.as_deref().unwrap_or("Actor"),
        target.slot
    )
}

/// Record a fault-injected crash. Deliberately silent: a deterministic
/// simulation hook is the harness asking for a crash, not a program fault the
/// user has to diagnose, and the injecting frame has already released the
/// actor it would name.
pub(crate) fn record_injected_crash(actor_id: u64) {
    let mut record = FailureRecord::new(0);
    record.set_message("crash injected by the deterministic driver");
    record.actor.id = actor_id;
    record.wall_time_ns = crate::failure_record::wall_time_ns();
    crate::observe::record_actor_crash(record.kind_name(), "");
    push_crash_to(&RECENT_CRASHES, &record);
}

/// Record the crash of a role whose replacement failed before it was an actor.
pub(crate) fn record_role_crash(record: &FailureRecord) {
    crate::observe::record_actor_crash(record.kind_name(), "");
    push_crash_to(&RECENT_CRASHES, record);
}

/// Say why the process exits with status 1, once, when unrecovered actor
/// crashes decided it. A process that ends by SIGINT has no status to explain,
/// so its line only counts them.
pub(crate) fn report_unrecovered_exit() {
    static REPORTED: AtomicBool = AtomicBool::new(false);
    let count = crate::exit_status::unrecovered_crashes();
    if count == 0 || REPORTED.swap(true, Ordering::AcqRel) {
        return;
    }
    let noun = if count == 1 { "crash" } else { "crashes" };
    #[cfg(not(target_arch = "wasm32"))]
    let interrupted = crate::shutdown_signal::ends_by_interrupt();
    #[cfg(target_arch = "wasm32")]
    let interrupted = false;
    let exiting = if interrupted { "" } else { "exiting 1: " };
    crate::output::write(
        crate::output::Stream::Err,
        format!("hew: {exiting}{count} unrecovered actor {noun}\n").as_bytes(),
    );
}

/// The most recent crash, if any.
#[must_use]
pub fn last_crash() -> Option<StoredCrash> {
    RECENT_CRASHES.access(|crashes| crashes.back().cloned())
}

/// Every crash in the ring, oldest first.
#[must_use]
pub fn recent_crashes() -> Vec<StoredCrash> {
    RECENT_CRASHES.access(|crashes| crashes.iter().cloned().collect())
}

// ── C ABI functions ─────────────────────────────────────────────────────

/// The number of crashes in the ring.
///
/// # Safety
///
/// No preconditions.
#[must_use]
pub unsafe extern "C" fn hew_crash_log_count() -> i32 {
    crash_count_of(&RECENT_CRASHES)
}

fn crash_count_of(log: &PoisonSafe<VecDeque<StoredCrash>>) -> i32 {
    log.access(|crashes| i32::try_from(crashes.len()).expect("the ring holds 64 entries"))
}

/// The `/api/crashes` body: the ring, newest first.
#[cfg(feature = "profiler")]
#[must_use]
pub fn snapshot_crashes_json() -> String {
    // Seconds since process start, as the observe timeline shows them.
    let now_wall = crate::failure_record::wall_time_ns();
    let start_wall = now_wall.saturating_sub(crate::monotonic::monotonic_ns());
    let crashes: Vec<serde_json::Value> = recent_crashes()
        .iter()
        .rev()
        .map(|crash| {
            #[allow(
                clippy::cast_precision_loss,
                reason = "nanosecond precision loss is acceptable for display"
            )]
            let time_s = crash.wall_time_ns.saturating_sub(start_wall) as f64 / 1_000_000_000.0;
            serde_json::json!({
                "time_s": time_s,
                "actor_id": crash.actor.id.to_string(),
                "signal": crash.code,
                "trap_kind": crash.kind_name(),
                "msg_type": crash.actor.msg_type,
                "fault_addr": crash.signal.fault_addr.to_string(),
                "actor_type": crate::failure_record::padded_str(&crash.actor.actor_type),
                "handler": crate::failure_record::padded_str(&crash.actor.handler),
                "spawn_serial": crash.actor.spawn_serial.to_string(),
                "supervisor": crate::failure_record::padded_str(&crash.supervisor),
                "message": String::from_utf8_lossy(crash.message_bytes()),
                "file": crash.site_file(),
                "line": crash.site.line,
                "col": crash.site.col,
            })
        })
        .collect();
    serde_json::Value::Array(crashes).to_string()
}

#[cfg(test)]
mod tests {
    use super::*;

    fn crash(id: u64, code: i32) -> FailureRecord {
        let mut record = FailureRecord::new(code);
        record.actor.id = id;
        record
    }

    #[test]
    fn ring_keeps_the_newest_sixty_four() {
        let log = PoisonSafe::new(VecDeque::new());
        for id in 1..=70 {
            push_crash_to(&log, &crash(id, 202));
        }
        assert_eq!(crash_count_of(&log), 64);
        log.access(|crashes| {
            assert_eq!(crashes.front().unwrap().actor.id, 7);
            assert_eq!(crashes.back().unwrap().actor.id, 70);
        });
    }

    #[test]
    fn ring_retains_source_after_the_failure_owner_is_dropped() {
        let log = PoisonSafe::new(VecDeque::new());
        let source = std::ffi::CString::new("retired.hew").unwrap();
        let mut record = crash(1, 212);
        record.site.file = source.as_ptr();
        record.site.line = 4;
        record.push_frame(123);
        record.frames[0].hew_fn = source.as_ptr();
        push_crash_to(&log, &record);
        drop(source);
        log.access(|crashes| {
            let crash = crashes.back().unwrap();
            assert_eq!(crash.site_file(), Some("retired.hew"));
            assert_eq!(crash.site.line, 4);
            assert_eq!(
                // SAFETY: the crash entry owns its copied frame name.
                unsafe { std::ffi::CStr::from_ptr(crash.frames[0].hew_fn) }.to_bytes(),
                b"retired.hew"
            );
        });
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn ring_records_survive_poison() {
        let log: PoisonSafe<VecDeque<StoredCrash>> = PoisonSafe::new(VecDeque::new());
        let _ = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            log.access(|_| panic!("intentional poison"));
        }));
        assert!(log.is_poisoned_for_test());
        push_crash_to(&log, &crash(99, 7));
        assert_eq!(crash_count_of(&log), 1);
        log.access(|crashes| assert_eq!(crashes.back().unwrap().actor.id, 99));
    }

    #[test]
    fn a_restarted_slot_links_its_successor_to_the_crashed_incarnation() {
        let slot = (
            crate::lifetime::local_handles::HewLocalPidId::from_usize(0x5000),
            3,
        );
        let mut first = crash(10, 202);
        first.actor.spawn_serial = 100;
        note_incarnation(&mut first, slot.0, slot.1);
        assert_eq!(first.actor.previous_id, 0);

        // The same incarnation failing again is not a restart.
        let mut again = first;
        note_incarnation(&mut again, slot.0, slot.1);
        assert_eq!(again.actor.previous_id, 0);

        let mut successor = crash(11, 202);
        successor.actor.spawn_serial = 101;
        note_incarnation(&mut successor, slot.0, slot.1);
        assert_eq!(
            (
                successor.actor.previous_id,
                successor.actor.previous_spawn_serial
            ),
            (10, 100)
        );

        // The same slot of another supervisor starts its own lineage.
        let mut stranger = crash(12, 202);
        stranger.actor.spawn_serial = 102;
        let other = crate::lifetime::local_handles::HewLocalPidId::from_usize(0x5001);
        note_incarnation(&mut stranger, other, slot.1);
        assert_eq!(stranger.actor.previous_id, 0);

        // The ring still holds the predecessor's record after the restart.
        let log = PoisonSafe::new(VecDeque::new());
        push_crash_to(&log, &first);
        push_crash_to(&log, &successor);
        log.access(|crashes| {
            assert_eq!(crashes[0].actor.id, 10);
            assert_eq!(crashes[1].actor.previous_id, 10);
        });
    }
}
