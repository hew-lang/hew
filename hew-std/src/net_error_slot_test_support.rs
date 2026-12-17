//! Shared `#[cfg(test)]` scaffolding for tests that install a runtime, the
//! TLS/SMTP/QUIC actor-scoped last-error regression tests (#2659) among them.

use std::ffi::c_void;

use hew_runtime::actor::{self, HewActor};
use hew_runtime::{scheduler, set_current_context, HewExecutionContext};

/// Run `body`, the body of the test whose full path is `test`, in a process of
/// its own with `env` added. A runtime is process-wide: while one stops, and
/// after its cleanup, every other test's listener would be refused.
pub(crate) fn run_in_isolated_test_process(test: &str, env: &[(&str, &str)], body: impl FnOnce()) {
    const ISOLATED: &str = "HEW_STD_ISOLATED_TEST";
    if std::env::var_os(ISOLATED).is_some_and(|isolated| isolated == test) {
        body();
        return;
    }
    let output = std::process::Command::new(std::env::current_exe().expect("test binary"))
        .args([test, "--exact", "--nocapture", "--test-threads=1"])
        .env(ISOLATED, test)
        .envs(env.iter().copied())
        .output()
        .expect("spawn isolated test process");
    assert!(
        output.status.success() && String::from_utf8_lossy(&output.stdout).contains("1 passed"),
        "isolated test process failed for {test} (status: {:?})\nstdout:\n{}\nstderr:\n{}",
        output.status.code(),
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr),
    );
}

/// Installs a scheduler for as long as it lives. Its test runs in a process of
/// its own (see [`run_in_isolated_test_process`]).
pub(crate) struct NetErrorSlotRuntimeGuard(());

impl NetErrorSlotRuntimeGuard {
    pub(crate) fn new() -> Self {
        assert_eq!(scheduler::hew_sched_init(), 0);
        Self(())
    }
}

impl Drop for NetErrorSlotRuntimeGuard {
    fn drop(&mut self) {
        scheduler::hew_sched_shutdown();
        scheduler::hew_runtime_cleanup();
    }
}

/// Spawn a minimal, never-scheduled actor solely to obtain a stable,
/// dereferenceable actor identity for `hew_actor_current_id()`. The dispatch
/// stub is never invoked — this actor receives no messages.
pub(crate) fn spawn_error_slot_test_actor() -> *mut HewActor {
    unsafe extern "C-unwind" fn noop_dispatch(
        _ctx: *mut HewExecutionContext,
        _state: *mut c_void,
        _msg_type: i32,
        _data: *mut c_void,
        _data_size: usize,
        _borrow_mode: i32,
    ) -> *mut c_void {
        std::ptr::null_mut()
    }

    // SAFETY: null state / size 0 is a documented no-state spawn.
    unsafe { actor::hew_actor_spawn(std::ptr::null_mut(), 0, Some(noop_dispatch)) }
}

/// RAII actor-execution-context install/restore guard. Restoration happens
/// in `Drop`, not only after a closure returns normally — Rust runs `Drop`
/// impls while unwinding, so a panic while `actor` is installed still
/// restores the previous thread-local context before the unwind continues.
/// A guard-based bracket (rather than install-call-restore) means a later
/// test on the same OS thread never observes a stale actor pointer left
/// installed by a panicked predecessor.
pub(crate) struct ActorContextGuard {
    // Owns the installed context's backing storage for the guard's whole
    // lifetime; `set_current_context` only stores the pointer, so this must
    // outlive every access made while it is installed.
    _ctx: Box<HewExecutionContext>,
    prev: *mut HewExecutionContext,
}

impl ActorContextGuard {
    pub(crate) fn install(actor: *mut HewActor) -> Self {
        let mut ctx = Box::new(HewExecutionContext {
            actor,
            ..Default::default()
        });
        let ctx_ptr: *mut HewExecutionContext = &raw mut *ctx;
        let prev = set_current_context(ctx_ptr);
        Self { _ctx: ctx, prev }
    }
}

impl Drop for ActorContextGuard {
    fn drop(&mut self) {
        let _ = set_current_context(self.prev);
    }
}

/// Install `actor` as the current dispatch's actor for the duration of `f`
/// — the same install/restore bracket codegen places around every real
/// dispatch (`hew_context_install`/`hew_context_restore`) — so
/// `hew_actor_current_id()` resolves to `actor`'s id inside `f` exactly as
/// it would mid-dispatch. Context restoration is unwind-safe: it happens in
/// `ActorContextGuard::drop`, which still runs if `f` panics.
pub(crate) fn with_actor_context<R>(actor: *mut HewActor, f: impl FnOnce() -> R) -> R {
    let _guard = ActorContextGuard::install(actor);
    f()
}

/// Record the error on one worker and inspect the same actor on another.
/// The actor is never scheduled, so only one worker can access it at a time.
pub(crate) fn across_workers(record: impl FnOnce(), check: impl FnOnce() + Send) {
    let actor = spawn_error_slot_test_actor();
    assert!(!actor.is_null());
    with_actor_context(actor, record);
    let address = actor as usize;
    std::thread::scope(|scope| {
        scope.spawn(move || with_actor_context(address as *mut HewActor, check));
    });
    // SAFETY: the worker has joined and this test owns the unscheduled actor.
    unsafe {
        actor::hew_actor_stop(actor);
        assert_eq!(actor::hew_actor_free(actor), 0);
    }
}
