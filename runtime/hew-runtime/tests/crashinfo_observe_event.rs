//! Integration: a divide-by-zero trap inside an actor dispatch surfaces on
//! the profiler/observe event surface with the canonical `trap_kind`
//! discriminator populated.
//!
//! Producer: `hew_runtime::crash::snapshot_crashes_json` (the JSON body
//! returned by the profiler's `/api/crashes` endpoint).
//! Consumer: `hew_observe::client::CrashEntry` (the typed row downstream
//! tools deserialize from that endpoint).
//!
//! Trap mechanism: the test's dispatch invokes
//! `hew_runtime::supervisor::hew_trap_with_code(HEW_TRAP_DIVIDE_BY_ZERO)`,
//! which is exactly the C-ABI entry-point codegen emits in the IR it
//! produces for `lhs / 0`. The caught-unwind recovery seam catches the trap,
//! `handle_crash_recovery_impl` builds a `FailureRecord` with
//! `signal = HEW_TRAP_DIVIDE_BY_ZERO`, and pushes it to the global crash
//! log that `snapshot_crashes_json` serializes.
//!
//! Gating: native actor unwind recovery is native-only. WASM has its own non-actor
//! `hew_trap_with_code` path (no recovery context, no crash record).
//! The producer-side `trap_kind` derivation lives in
//! `runtime/hew-runtime/src/crash.rs::snapshot_crashes_json`, behind the same
//! `profiler` feature it has always required.

#![cfg(all(not(target_arch = "wasm32"), feature = "profiler"))]
#![allow(
    clippy::undocumented_unsafe_blocks,
    reason = "Integration test — dispatch FFI is inherently raw"
)]

#[path = "common/testkit.rs"]
mod testkit;

use std::ffi::c_void;
use std::sync::Mutex;
use std::time::{Duration, Instant};

use hew_observe_protocol::CrashEntry as ObserveCrashEntry;
use hew_runtime::actor::hew_actor_send;
use hew_runtime::crash::{hew_crash_log_count, last_crash, snapshot_crashes_json};
use hew_runtime::deterministic::hew_deterministic_reset;
use hew_runtime::supervisor::{hew_trap_with_code, HEW_TRAP_DIVIDE_BY_ZERO};
use testkit::ensure_scheduler;

/// Process-global lock — `RECENT_CRASHES`, fault-injection table, and the
/// scheduler are shared with other integration tests in the same binary.
static TEST_LOCK: Mutex<()> = Mutex::new(());

/// Message type that triggers the divide-by-zero trap from within dispatch.
const MSG_DIV_BY_ZERO: i32 = 1;

unsafe extern "C-unwind" fn divide_by_zero_dispatch(
    _ctx: *mut hew_runtime::execution_context::HewExecutionContext,
    _state: *mut c_void,
    msg_type: i32,
    _data: *mut c_void,
    _data_size: usize,
    _borrow_mode: i32,
) -> *mut c_void {
    if msg_type == MSG_DIV_BY_ZERO {
        // Same C-unwind ABI seam codegen emits for
        // `Terminator::Trap { kind: DivideByZero }`. Never returns.
        unsafe {
            hew_trap_with_code(HEW_TRAP_DIVIDE_BY_ZERO);
        }
    }
    std::ptr::null_mut()
}

/// Wait for the global crash log to grow past `log_before`, then return the
/// newest report's `(actor_id, signal)`.
unsafe fn wait_for_new_crash(log_before: i32, timeout: Duration) -> Option<(u64, i32)> {
    let deadline = Instant::now() + timeout;
    loop {
        let count = unsafe { hew_crash_log_count() };
        if count > log_before {
            let report = last_crash().expect("the ring holds the new crash");
            return Some((report.actor.id, report.code));
        }
        if Instant::now() >= deadline {
            return None;
        }
        std::thread::sleep(Duration::from_millis(5));
    }
}

/// Gate test: a Hew-canonical divide-by-zero trap inside actor dispatch
/// surfaces on the profiler event surface with `trap_kind == "DivideByZero"`
/// AND the typed downstream `CrashEntry` consumer (`hew_observe::client`)
/// deserializes that field at the value level.
///
/// Steps:
/// 1. An actor spawns with `divide_by_zero_dispatch`.
/// 2. The actor is sent `MSG_DIV_BY_ZERO`, which calls
///    `hew_trap_with_code(HEW_TRAP_DIVIDE_BY_ZERO)`.
/// 3. The caught-unwind seam recovers, pushes a `FailureRecord` with
///    `signal = HEW_TRAP_DIVIDE_BY_ZERO` (202).
/// 4. `snapshot_crashes_json()` serializes the report; the new `trap_kind`
///    field resolves to `"DivideByZero"` via
///    `ExitReason::from_error_code(202).trap_kind_name()`.
/// 5. `serde_json::from_str::<Vec<CrashEntry>>` round-trips the body through
///    the observe consumer — the same struct downstream visualizers parse —
///    and the row that matches the actor's id has `trap_kind == "DivideByZero"`
///    and `signal == 202`.
#[test]
fn divide_by_zero_trap_surfaces_trap_kind_on_observe_event_surface() {
    let _guard = TEST_LOCK
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    ensure_scheduler();
    hew_deterministic_reset();

    let actor = testkit::TestActor::spawn(divide_by_zero_dispatch);
    let child = actor.as_ptr();
    unsafe {
        let original_id = (*child).id;

        #[allow(
            clippy::cast_sign_loss,
            reason = "hew_crash_log_count returns i32; the i32 form is what wait_for_new_crash compares"
        )]
        let log_before: i32 = hew_crash_log_count();

        // Trigger the trap.
        hew_actor_send(child, MSG_DIV_BY_ZERO, std::ptr::null_mut(), 0);

        let (crashed_id, crash_signal) = wait_for_new_crash(log_before, Duration::from_secs(5))
            .expect("crash report must appear within 5s of the divide-by-zero trap");
        assert_eq!(
            crashed_id, original_id,
            "the newest crash report must belong to the actor we trapped"
        );
        assert_eq!(
            crash_signal, HEW_TRAP_DIVIDE_BY_ZERO,
            "the crash record code must carry the canonical divide-by-zero trap code"
        );

        // ── Observe event surface assertion ─────────────────────────────────
        // The profiler's /api/crashes endpoint returns exactly this body.
        let body = snapshot_crashes_json();
        let entries: Vec<ObserveCrashEntry> = serde_json::from_str(&body)
            .unwrap_or_else(|err| panic!("observe CrashEntry deserialise failed: {err}\n{body}"));

        let observed = entries
            .iter()
            .find(|entry| entry.actor_id == original_id)
            .unwrap_or_else(|| {
                panic!(
                    "observe surface must include a CrashEntry for the trapped actor {original_id}; body was: {body}"
                )
            });

        assert_eq!(
            observed.trap_kind, "DivideByZero",
            "trap_kind on the observe event surface must resolve the canonical \
             discriminator (got {:?}; body was: {body})",
            observed.trap_kind,
        );
        assert_eq!(
            observed.signal, HEW_TRAP_DIVIDE_BY_ZERO,
            "raw signal field on the observe event surface must preserve the trap code"
        );
        assert_eq!(
            observed.actor_id, original_id,
            "observe event must carry the crashed actor's id"
        );
        assert!(
            observed.time_s > 0.0,
            "observe event must carry a monotonic timestamp (got {})",
            observed.time_s,
        );
    }

    hew_deterministic_reset();
}
