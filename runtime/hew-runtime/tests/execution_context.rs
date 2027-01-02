#![cfg(not(target_arch = "wasm32"))]
#![expect(
    clippy::undocumented_unsafe_blocks,
    reason = "FFI diagnostics property suite exercises raw C ABI reader functions"
)]

use std::ffi::{c_int, CStr};
use std::ptr;
use std::sync::{Mutex, MutexGuard};

use hew_runtime::execution_context::{
    current_context, set_current_context, HewExecutionContext, EXECUTION_CONTEXT_NOT_INSTALLED,
};
use hew_runtime::{hew_clear_error, hew_last_error};
use proptest::prelude::*;

// Every test here uses tracing, whose enable flag is process-wide.
static TRACING_TEST_LOCK: Mutex<()> = Mutex::new(());

struct TracingEnabledGuard {
    previous: c_int,
    _lock: MutexGuard<'static, ()>,
}

impl TracingEnabledGuard {
    fn enable() -> Self {
        let lock = TRACING_TEST_LOCK
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let previous = hew_runtime::tracing::hew_trace_is_enabled();
        hew_runtime::tracing::hew_trace_enable(1);
        Self {
            previous,
            _lock: lock,
        }
    }
}

impl Drop for TracingEnabledGuard {
    fn drop(&mut self) {
        // Restore before releasing the lock, including when an assertion panics.
        hew_runtime::tracing::hew_trace_enable(self.previous);
    }
}

struct ContextResetGuard {
    previous: *mut HewExecutionContext,
}

impl ContextResetGuard {
    fn clear_current() -> Self {
        Self {
            previous: set_current_context(ptr::null_mut()),
        }
    }
}

impl Drop for ContextResetGuard {
    fn drop(&mut self) {
        let _ = set_current_context(self.previous);
        hew_clear_error();
    }
}

fn last_error_string() -> String {
    let ptr = hew_last_error();
    assert!(
        !ptr.is_null(),
        "ctx-null reader returned without a diagnostic"
    );
    unsafe { CStr::from_ptr(ptr) }
        .to_str()
        .expect("hew_last_error must be valid UTF-8")
        .to_owned()
}

fn assert_context_not_installed_error() {
    assert_eq!(last_error_string(), EXECUTION_CONTEXT_NOT_INSTALLED);
}

fn run_ctx_null_reader_case(case: u8) {
    let _guard = ContextResetGuard::clear_current();
    assert!(
        current_context().is_null(),
        "property case must start outside an execution context"
    );
    hew_clear_error();

    match case {
        0 => {
            assert_eq!(hew_runtime::actor::hew_actor_current_id(), -1);
            assert_context_not_installed_error();
        }
        1 => {
            assert!(hew_runtime::actor::hew_actor_self().is_null());
            assert_context_not_installed_error();
        }
        2 => {
            assert_eq!(hew_runtime::actor::hew_actor_self_pid(), 0);
            assert_context_not_installed_error();
        }
        3 => {
            hew_runtime::actor::hew_actor_self_stop();
            assert_context_not_installed_error();
        }
        4 => {
            assert!(unsafe {
                hew_runtime::task_scope::hew_task_scope_set_current(ptr::null_mut())
            }
            .is_null());
            assert_context_not_installed_error();
        }
        5 => {
            let mut out = hew_runtime::tracing::HewTraceContext {
                trace_id_hi: u64::MAX,
                trace_id_lo: u64::MAX,
                span_id: u64::MAX,
                parent_span_id: u64::MAX,
                flags: u8::MAX,
            };
            unsafe { hew_runtime::tracing::hew_trace_get_context(&raw mut out) };
            assert_eq!(out.trace_id_hi, 0);
            assert_eq!(out.trace_id_lo, 0);
            assert_eq!(out.span_id, 0);
            assert_eq!(out.parent_span_id, 0);
            assert_eq!(out.flags, 0);
            assert_context_not_installed_error();
        }
        6 => {
            let trace = hew_runtime::tracing::HewTraceContext {
                trace_id_hi: 1,
                trace_id_lo: 2,
                span_id: 3,
                parent_span_id: 4,
                flags: 1,
            };
            unsafe { hew_runtime::tracing::hew_trace_set_context(&raw const trace) };
            assert_context_not_installed_error();
        }
        7 => {
            let _tracing = TracingEnabledGuard::enable();
            hew_runtime::tracing::hew_trace_begin(11, 12);
            assert_context_not_installed_error();
        }
        8 => {
            let _tracing = TracingEnabledGuard::enable();
            hew_runtime::tracing::hew_trace_end(11, 12);
            assert_context_not_installed_error();
        }
        _ => unreachable!("case generator is bounded"),
    }
}

proptest! {
    #[test]
    fn ctx_null_readers_emit_typed_error(case in 0u8..9) {
        run_ctx_null_reader_case(case);
    }
}

#[test]
fn ctx_null_reader_catalog_covers_every_case() {
    for case in 0..9 {
        run_ctx_null_reader_case(case);
    }
}

// An actor's end is often published after its last turn, so the event is
// recorded rather than refused.
#[test]
fn lifecycle_event_without_a_context_is_recorded() {
    let _guard = ContextResetGuard::clear_current();
    let _tracing = TracingEnabledGuard::enable();
    hew_runtime::tracing::hew_trace_reset(); // also switches tracing off
    hew_runtime::tracing::hew_trace_enable(1);
    hew_clear_error();

    hew_runtime::tracing::hew_trace_lifecycle(11, hew_runtime::tracing::SPAN_STOP);

    assert!(hew_last_error().is_null());
    let events = hew_runtime::tracing::drain_events(16);
    assert_eq!(events.len(), 1);
    assert_eq!(events[0].actor_id, 11);
    assert_eq!(events[0].event_type, hew_runtime::tracing::SPAN_STOP);
    assert_eq!(events[0].span_id, 0);
}
