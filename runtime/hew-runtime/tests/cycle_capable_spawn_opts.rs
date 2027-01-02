#![expect(
    clippy::undocumented_unsafe_blocks,
    reason = "FFI spawn tests assert raw ABI state directly"
)]

use std::ffi::c_void;
use std::ptr;

use hew_runtime::actor::{hew_actor_free, hew_actor_spawn_opts, HewActorOpts};

unsafe extern "C-unwind" fn noop_dispatch(
    _ctx: *mut hew_runtime::execution_context::HewExecutionContext,
    _state: *mut c_void,
    _msg_type: i32,
    _data: *mut c_void,
    _size: usize,
    _borrow_mode: i32,
) -> *mut c_void {
    std::ptr::null_mut()
}

/// Spawning an actor records it in the runtime-owned
/// live-actor registry, which resolves through `rt_current()` and fails closed
/// when no runtime is installed. `hew_sched_init` installs the process-wide
/// default runtime and is idempotent (a second call is a no-op), so each test
/// calls this first. The runtime is intentionally never torn down — it persists
/// for the whole test binary, shared across tests.
fn ensure_runtime() {
    hew_runtime::scheduler::hew_sched_init();
}

fn spawn_with_cycle_flag(cycle_capable: i32) -> *mut hew_runtime::actor::HewActor {
    let opts = HewActorOpts {
        init_state: ptr::null_mut(),
        state_size: 0,
        dispatch: Some(noop_dispatch),
        mailbox_capacity: 0,
        overflow: 0,
        coalesce_match_fn: None,
        coalesce_fallback: 0,
        message_drop_fn: None,
        budget: 0,
        cycle_capable,
    };

    unsafe { hew_actor_spawn_opts(&raw const opts) }
}

#[test]
fn spawn_opts_accepts_nonzero_cycle_capable_bit() {
    ensure_runtime();
    let actor = spawn_with_cycle_flag(1);
    assert!(!actor.is_null(), "cycle-capable spawn opts should succeed");
    assert_eq!(unsafe { hew_actor_free(actor) }, 0);
}

#[test]
fn spawn_opts_accepts_zero_cycle_capable_default() {
    ensure_runtime();
    let actor = spawn_with_cycle_flag(0);
    assert!(!actor.is_null(), "non-cycle spawn opts should succeed");
    assert_eq!(unsafe { hew_actor_free(actor) }, 0);
}
