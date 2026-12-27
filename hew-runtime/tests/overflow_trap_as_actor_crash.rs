//! Integration test: a hardware overflow trap is process-fatal under RAII.
//!
//! Typed Hew failures unwind through generated cleanup edges and the scheduler
//! catch boundary. A synchronous hardware fault can interrupt an arbitrary
//! ownership operation, so the unwind-safe runtime deliberately handles it
//! with one async-signal-safe record and death by the original signal; it
//! never resumes the interrupted worker or longjmps across live Rust frames.
//!
//! Platform notes:
//! - x86-64 (Linux + macOS): `llvm.trap` → `ud2` → SIGILL (signal 4).
//! - aarch64: `llvm.trap` → `brk #1` → SIGILL or SIGTRAP (signals 4/5),
//!   according to the host kernel/debug environment.
//! - Windows: the vectored exception handler writes the same record and leaves
//!   the exception unhandled, so the process exits with its exception code.
//!
//! SIGTRAP is registered alongside SIGILL in `signal.rs::init_crash_handling`.
//! This death test exercises whichever signal the platform delivers and proves
//! the fatal boundary without terminating the Cargo test process.
//!
//! This exercises a native hardware trap. Checked Hew faults use the
//! runtime failure path on both native and WASI.

#![cfg(not(target_arch = "wasm32"))]
#![allow(
    clippy::undocumented_unsafe_blocks,
    reason = "Integration test — dispatch callbacks and supervisor FFI are inherently raw"
)]

#[path = "common/testkit.rs"]
mod testkit;

use std::ffi::c_void;
use std::sync::atomic::{AtomicI32, Ordering};
use std::sync::{Condvar, Mutex};
use std::time::{Duration, Instant};

use hew_runtime::actor::hew_actor_send;
use hew_runtime::deterministic::hew_deterministic_reset;
use hew_runtime::supervisor::{
    hew_supervisor_add_child_spec, hew_supervisor_get_child_wait, test_wait_for_restart,
    HewChildSpec,
};
use testkit::ensure_scheduler;

/// Global lock — shares global state (fault injection table, crash log) with
/// other tests in the same process.
static TEST_LOCK: std::sync::Mutex<()> = std::sync::Mutex::new(());

// ── Dispatch counter ─────────────────────────────────────────────────────────

struct DispatchSignal {
    count: Mutex<i32>,
    cond: Condvar,
}

impl DispatchSignal {
    const fn new() -> Self {
        Self {
            count: Mutex::new(0),
            cond: Condvar::new(),
        }
    }

    fn reset(&self) {
        *self.count.lock().unwrap() = 0;
    }

    fn record(&self) {
        let mut g = self.count.lock().unwrap();
        *g += 1;
        self.cond.notify_all();
    }

    fn wait_for(&self, target: i32, timeout: Duration) -> bool {
        let deadline = Instant::now() + timeout;
        let mut g = self.count.lock().unwrap();
        while *g < target {
            let rem = deadline.saturating_duration_since(Instant::now());
            if rem.is_zero() {
                return false;
            }
            let (new_g, res) = self.cond.wait_timeout(g, rem).unwrap();
            g = new_g;
            if res.timed_out() && *g < target {
                return false;
            }
        }
        true
    }
}

static DISPATCH_COUNT: AtomicI32 = AtomicI32::new(0);
static DISPATCH_SIGNAL: DispatchSignal = DispatchSignal::new();

/// Normal dispatch: counts and signals.
unsafe extern "C-unwind" fn counting_dispatch(
    _ctx: *mut hew_runtime::execution_context::HewExecutionContext,
    _state: *mut c_void,
    _msg_type: i32,
    _data: *mut c_void,
    _data_size: usize,
    _borrow_mode: i32,
) -> *mut c_void {
    DISPATCH_COUNT.fetch_add(1, Ordering::SeqCst);
    DISPATCH_SIGNAL.record();
    std::ptr::null_mut()
}

// ── Tests ─────────────────────────────────────────────────────────────────────

/// Core assertion: a real hardware trap terminates its subprocess through the
/// async-signal-safe fatal boundary.
///
/// Steps:
/// 1. Supervisor spawns a child actor.
/// 2. A normal message is delivered to confirm the actor is live.
/// 3. A trap message triggers `trapping_dispatch` — the actor executes a
///    real hardware trap; the handler reports it and re-raises the signal.
///
/// The child then waits for its own death. A child that survives the trap
/// exits zero once the wait ends, which the parent rejects as it would any
/// status other than the trap's.
#[test]
#[allow(
    clippy::too_many_lines,
    reason = "the death test defines its dispatch and both process roles inline"
)]
fn overflow_hardware_trap_is_process_fatal_under_unwind_safe_raii() {
    const CHILD_MARKER: &str = "HEW_OVERFLOW_HARDWARE_TRAP_CHILD";
    const STRATEGY_ONE_FOR_ONE: i32 = 0;
    const RESTART_PERMANENT: i32 = 0;
    const OVERFLOW_DROP_NEW: i32 = 1;
    const MSG_NORMAL: i32 = 1;
    const MSG_TRAP: i32 = 2;

    // Dispatch that selects behaviour based on message type:
    // MSG_NORMAL → count and signal; MSG_TRAP → execute hardware trap.
    unsafe extern "C-unwind" fn selectable_dispatch(
        _ctx: *mut hew_runtime::execution_context::HewExecutionContext,
        _state: *mut c_void,
        msg_type: i32,
        _data: *mut c_void,
        _data_size: usize,
        _borrow_mode: i32,
    ) -> *mut c_void {
        match msg_type {
            MSG_NORMAL => {
                DISPATCH_COUNT.fetch_add(1, Ordering::SeqCst);
                DISPATCH_SIGNAL.record();
            }
            MSG_TRAP => {
                // Real hardware trap — identical to what llvm.trap lowers to.
                #[cfg(target_arch = "x86_64")]
                unsafe {
                    std::arch::asm!("ud2", options(noreturn));
                }
                #[cfg(target_arch = "aarch64")]
                unsafe {
                    std::arch::asm!("brk #1", options(noreturn));
                }
                // Unreachable on supported targets, but satisfies the compiler
                // on targets where neither cfg branch fires (e.g. WASM, which
                // is already excluded by #![cfg(not(target_arch = "wasm32"))]).
                #[cfg(not(any(target_arch = "x86_64", target_arch = "aarch64")))]
                {
                    // Supported platforms are exhausted above. Panic to surface
                    // an unsupported-target error at test time.
                    panic!("overflow_trap test: unsupported target architecture");
                }
            }
            _ => {}
        }

        std::ptr::null_mut()
    }

    if std::env::var_os(CHILD_MARKER).is_none() {
        let executable = std::env::current_exe().expect("current test executable resolves");
        let output = std::process::Command::new(executable)
            .args([
                "overflow_hardware_trap_is_process_fatal_under_unwind_safe_raii",
                "--exact",
                "--nocapture",
            ])
            .env(CHILD_MARKER, "1")
            .output()
            .expect("hardware-trap child launches");
        #[cfg(unix)]
        let died_by_trap = {
            use std::os::unix::process::ExitStatusExt;
            matches!(output.status.signal(), Some(libc::SIGILL | libc::SIGTRAP))
        };
        // STATUS_ILLEGAL_INSTRUCTION or STATUS_BREAKPOINT, left unhandled.
        #[cfg(windows)]
        let died_by_trap = matches!(
            output.status.code().map(i32::cast_unsigned),
            Some(0xC000_001D | 0x8000_0003)
        );
        assert!(
            died_by_trap,
            "hardware trap must end the process by SIGILL/SIGTRAP, got {:?}; stdout:\n{}\nstderr:\n{}",
            output.status,
            String::from_utf8_lossy(&output.stdout),
            String::from_utf8_lossy(&output.stderr),
        );
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            stderr.contains("hew: failure: Signal"),
            "fatal signal handler must publish its async-signal-safe record: {stderr}"
        );
        assert!(
            !stderr.contains("panicked at"),
            "hardware faults must not be misrouted through the typed panic hook: {stderr}"
        );
        return;
    }

    let _guard = TEST_LOCK
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    ensure_scheduler();
    hew_deterministic_reset();
    DISPATCH_COUNT.store(0, Ordering::SeqCst);
    DISPATCH_SIGNAL.reset();

    let sup = testkit::TestSupervisor::new(STRATEGY_ONE_FOR_ONE, 5, 60);
    // SAFETY: sup wraps a live supervisor; all child-management FFI takes the
    // raw pointer directly. Pointers remain valid for the duration of this block.
    unsafe {
        let mut state: i32 = 0;
        let name = std::ffi::CString::new("trap-child").unwrap();
        let spec = HewChildSpec {
            name: name.as_ptr(),
            init_state: (&raw mut state).cast(),
            init_state_size: std::mem::size_of::<i32>(),
            dispatch: Some(selectable_dispatch),
            restart_policy: RESTART_PERMANENT,
            mailbox_capacity: -1,
            overflow: OVERFLOW_DROP_NEW,
            coalesce_match_fn: None,
            coalesce_fallback: OVERFLOW_DROP_NEW,
            message_drop_fn: None,
            sys_dispatch: None,
            cycle_capable: 0,
            lifecycle_fn: None,
            init_fn: None,
            config: std::ptr::null_mut(),
            config_size: 0,
        };
        assert_eq!(
            hew_supervisor_add_child_spec(sup.as_ptr(), &raw const spec),
            0,
            "add_child_spec must succeed"
        );
        assert_eq!(sup.start(), 0, "supervisor must start");

        // Step 1: wait for the child to be spawned.
        let child = hew_supervisor_get_child_wait(sup.as_ptr(), 0, 5_000);
        assert!(!child.is_null(), "child actor must be spawned within 5s");

        // Step 2: send a normal message — confirms the actor is live and
        // dispatch is wired before we exercise the trap path.
        hew_actor_send(child, MSG_NORMAL, std::ptr::null_mut(), 0);
        assert!(
            DISPATCH_SIGNAL.wait_for(1, Duration::from_secs(5)),
            "normal dispatch must fire at least once before trap (count={})",
            DISPATCH_COUNT.load(Ordering::SeqCst)
        );

        // Step 3: send a message that triggers the real hardware trap. The
        // trap ends this process, but the host's fault reporting can keep it
        // alive for seconds first (Windows Error Reporting does), so wait
        // well past that rather than racing it.
        hew_actor_send(child, MSG_TRAP, std::ptr::null_mut(), 0);
        std::thread::sleep(Duration::from_mins(1));
    }

    hew_deterministic_reset();
}

/// Regression guard: the existing fault-injection path is NOT broken by the
/// addition of SIGTRAP to the registered crash signals.
///
/// This mirrors `supervised_actor_crash_and_restart` from `supervision_lifecycle.rs`
/// but runs here to confirm there is no interaction between SIGTRAP registration
/// and the existing caught-unwind fault injection.
#[test]
fn fault_inject_crash_still_works_after_sigtrap_registration() {
    const STRATEGY_ONE_FOR_ONE: i32 = 0;
    const RESTART_PERMANENT: i32 = 0;
    const OVERFLOW_DROP_NEW: i32 = 1;

    let _guard = TEST_LOCK
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    ensure_scheduler();
    hew_deterministic_reset();
    DISPATCH_COUNT.store(0, Ordering::SeqCst);
    DISPATCH_SIGNAL.reset();

    let sup = testkit::TestSupervisor::new(STRATEGY_ONE_FOR_ONE, 5, 60);
    // SAFETY: sup and child actor pointers are valid for the duration of
    // this block; all FFI calls follow the runtime's ownership contract.
    unsafe {
        let mut state: i32 = 0;
        let name = std::ffi::CString::new("fault-inject-child").unwrap();
        let spec = HewChildSpec {
            name: name.as_ptr(),
            init_state: (&raw mut state).cast(),
            init_state_size: std::mem::size_of::<i32>(),
            dispatch: Some(counting_dispatch),
            restart_policy: RESTART_PERMANENT,
            mailbox_capacity: -1,
            overflow: OVERFLOW_DROP_NEW,
            coalesce_match_fn: None,
            coalesce_fallback: OVERFLOW_DROP_NEW,
            message_drop_fn: None,
            sys_dispatch: None,
            cycle_capable: 0,
            lifecycle_fn: None,
            init_fn: None,
            config: std::ptr::null_mut(),
            config_size: 0,
        };
        assert_eq!(
            hew_supervisor_add_child_spec(sup.as_ptr(), &raw const spec),
            0
        );
        assert_eq!(sup.start(), 0);

        let child = hew_supervisor_get_child_wait(sup.as_ptr(), 0, 5_000);
        assert!(!child.is_null(), "child must be spawned");
        let original_id = (*child).id;

        // Normal message to confirm dispatch works.
        hew_actor_send(child, 1, std::ptr::null_mut(), 0);
        assert!(
            DISPATCH_SIGNAL.wait_for(1, Duration::from_secs(5)),
            "initial dispatch must fire"
        );

        // Fault injection — exercises the language-unwind path, not the signal path.
        hew_runtime::deterministic::hew_fault_inject_crash(original_id, 1);
        hew_actor_send(child, 1, std::ptr::null_mut(), 0);

        let restart_count = test_wait_for_restart(sup.as_ptr(), 1, 5_000);
        assert!(
            restart_count >= 1,
            "supervisor must restart after fault-injected crash"
        );

        let restarted = hew_supervisor_get_child_wait(sup.as_ptr(), 0, 5_000);
        assert!(!restarted.is_null(), "restarted child must be available");
        assert_ne!(
            (*restarted).id,
            original_id,
            "restarted child must have a new identity"
        );

        let pre = DISPATCH_COUNT.load(Ordering::SeqCst);
        hew_actor_send(restarted, 1, std::ptr::null_mut(), 0);
        assert!(
            DISPATCH_SIGNAL.wait_for(pre + 1, Duration::from_secs(5)),
            "restarted actor must process messages after fault-inject path (pre={pre})"
        );
    }

    hew_deterministic_reset();
}
