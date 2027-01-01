//! Canonical per-dispatch execution context carrier.
//!
//! `HewExecutionContext` is the substrate for runtime readers that need
//! per-dispatch state. Reader sites fail closed when the scheduler has not
//! installed this carrier.
#![allow(
    clippy::module_name_repetitions,
    reason = "Runtime ABI substrate names intentionally carry the Hew prefix."
)]

use std::ffi::c_void;
use std::ptr;

use crate::actor::HewActor;
use crate::tracing::HewTraceContext;

pub use crate::cancel_token::HewCancellationToken as HewCancelToken;
pub use crate::task_scope::HewTaskScope;

pub const EXECUTION_CONTEXT_NOT_INSTALLED: &str = "execution context not installed";

/// Opaque actor-state-lock seat reserved for the D24-1 lock migration.
#[derive(Debug)]
pub enum HewActorStateLockState {}

/// Bound actor stream whose terminal outcome is published by the scheduler
/// activation after any supervisor crash ruling has been published.
#[derive(Debug, Default)]
pub struct DeferredActorStream(Option<std::sync::Arc<crate::channel_core::ChannelCore>>);

impl DeferredActorStream {
    pub(crate) fn set(&mut self, core: std::sync::Arc<crate::channel_core::ChannelCore>) {
        self.0 = Some(core);
    }

    pub(crate) fn take(&mut self) -> Option<std::sync::Arc<crate::channel_core::ChannelCore>> {
        self.0.take()
    }
}

impl Drop for DeferredActorStream {
    fn drop(&mut self) {
        if let Some(core) = self.0.take() {
            core.finish_actor_stream_result(None);
        }
    }
}

/// `flags` bit indicating the current dispatch consumed the reply-channel
/// sender-side reference (i.e. user code called `hew_reply`). Read by the
/// scheduler after dispatch to decide whether to publish a fallback reply.
pub const HEW_CTX_FLAG_REPLY_CHANNEL_CONSUMED: u32 = 1 << 0;

/// `flags` bit proving that the current native execution stack is enclosed by
/// a runtime-owned `catch_unwind` boundary.
///
/// An actor pointer alone is not this proof: synchronous lifecycle hooks install
/// an actor context so `hew_actor_self()` works, but they run on
/// the spawning stack and have no scheduler recovery frame beneath them. Starting
/// a Rust unwind there crosses the generated entry frame and aborts the process
/// before Hew can preserve its documented exit status. Scheduler dispatch,
/// continuation resume, and terminate callbacks set this bit only on contexts
/// whose user-code call is immediately enclosed by `catch_unwind`.
pub const HEW_CTX_FLAG_UNWIND_BOUNDARY_INSTALLED: u32 = 1 << 1;

/// Canonical per-dispatch carrier installed in worker-local TLS.
#[repr(C)]
#[derive(Debug)]
pub struct HewExecutionContext {
    /// Actor currently being dispatched.
    pub actor: *mut HewActor,
    /// Snapshotted actor ID for readers that must avoid chasing `actor`.
    pub actor_id: u64,
    /// Snapshotted parent supervisor pointer, or null for unsupervised actors.
    pub parent_supervisor: *mut c_void,
    /// Snapshotted child index in the parent supervisor.
    pub supervisor_child_index: i32,
    /// Runtime context flags. Bit 0 ([`HEW_CTX_FLAG_REPLY_CHANNEL_CONSUMED`])
    /// is set when the current dispatch consumed the reply channel by calling
    /// `hew_reply`. Remaining bits are reserved until reader migration lands.
    pub flags: u32,
    /// Cooperative cancellation token for the dispatch, or null when absent.
    pub cancel_token: *mut HewCancelToken,
    /// Active structured-concurrency task scope, or null when absent.
    pub task_scope: *mut HewTaskScope,
    /// Trace context active for this dispatch.
    pub trace: HewTraceContext,
    /// Previous canonical context for nested dispatch restoration.
    pub prev_context: *mut HewExecutionContext,
    /// Reserved D24-1 actor-state-lock seat.
    pub lock_seat: *mut HewActorStateLockState,
    /// Reply channel for the message currently being dispatched, or null for
    /// fire-and-forget sends. Owned by the per-dispatch carrier so nested
    /// dispatch (worker A mid-select → worker B inner ask) restores the
    /// outer arm's channel via the `prev_context` chain.
    pub reply_channel: *mut c_void,
    /// Checked native completion, consumed by the activation's scheduler.
    /// The slot releases an unconsumed owner during exceptional teardown.
    pub checked_fault: crate::actor_native::CheckedActorFault,
    /// Identity of the sender of this turn's delivery.
    pub caller: crate::actor_caller::HewCallerStamp,
    /// Incoming completion budget; expiry does not cancel this actor turn.
    pub request_deadline: crate::request_deadline::RequestDeadline,
    /// Borrowed explicit account during typed release. A null pointer leaves
    /// dispatch lookup active; a pointer to `None` is explicitly unbounded.
    pub value_owner: *const Option<crate::owned_value_budget::ValueOwner>,
    /// Message identity of this actor turn, including after suspension, or
    /// [`NO_MESSAGE`] in a hook.
    pub actor_message_type: i32,
    /// Linked peer whose exit is being delivered in this turn, if any.
    pub actor_link_target: Option<crate::monitor::HewNotificationTarget>,
    /// Wait record of the task being polled, or null outside a task.
    pub task_wait: *const crate::actor_native::wait_graph::TaskWait,
    /// The running generator's count of its open task scopes, or null outside a
    /// generator's body.
    pub generator_scopes: *const std::sync::atomic::AtomicUsize,
    /// Bound actor stream awaiting terminal fault publication after crash ruling.
    pub deferred_actor_stream: DeferredActorStream,
    /// Immutable incoming delivery, independent of this dispatch span.
    pub incoming: crate::call_metadata::DeliveryContext,
}

/// The message type of an execution that handles no message. Declared handlers
/// number theirs from zero.
pub(crate) const NO_MESSAGE: i32 = -1;

impl Default for HewExecutionContext {
    fn default() -> Self {
        Self {
            actor: std::ptr::null_mut(),
            actor_id: 0,
            parent_supervisor: std::ptr::null_mut(),
            supervisor_child_index: 0,
            flags: 0,
            cancel_token: std::ptr::null_mut(),
            task_scope: std::ptr::null_mut(),
            trace: HewTraceContext::default(),
            prev_context: std::ptr::null_mut(),
            lock_seat: std::ptr::null_mut(),
            reply_channel: std::ptr::null_mut(),
            checked_fault: crate::actor_native::CheckedActorFault::default(),
            caller: crate::actor_caller::HewCallerStamp::default(),
            request_deadline: crate::request_deadline::RequestDeadline::default(),
            value_owner: std::ptr::null(),
            actor_message_type: NO_MESSAGE,
            actor_link_target: None,
            task_wait: std::ptr::null(),
            generator_scopes: std::ptr::null(),
            deferred_actor_stream: DeferredActorStream::default(),
            incoming: crate::call_metadata::DeliveryContext::default(),
        }
    }
}

/// Install `ctx` as the current canonical execution context.
///
/// Returns the previously installed context so callers can restore it after the
/// dispatch boundary exits. Passing null clears the current context.
#[must_use]
pub fn set_current_context(ctx: *mut HewExecutionContext) -> *mut HewExecutionContext {
    crate::turn_poll::replace_dispatch_context(ctx)
}

/// Return the current canonical execution context for this thread.
///
/// Returns null outside a scheduler dispatch boundary.
#[must_use]
pub fn current_context() -> *mut HewExecutionContext {
    crate::turn_poll::current_dispatch_context()
}

/// Whether this stack is enclosed by a live runtime-owned unwind boundary.
///
/// The scheduler dispatch carrier owns the boundary marker. This is the only
/// function that answers whether a typed language unwind may start here.
#[must_use]
pub(crate) fn current_context_can_unwind() -> bool {
    let ctx = current_context();
    if ctx.is_null() {
        return false;
    }
    // SAFETY: a non-null current context is live until its matching restore.
    unsafe { ((*ctx).flags & HEW_CTX_FLAG_UNWIND_BOUNDARY_INSTALLED) != 0 }
}

/// Whether this stack is inside an actor dispatch. A process root task that has
/// suspended runs under a task context whose actor slot is null; that is not a
/// dispatch.
#[must_use]
pub(crate) fn current_context_is_actor_dispatch() -> bool {
    let ctx = current_context();
    if ctx.is_null() {
        return false;
    }
    // SAFETY: a non-null current context is live until its matching restore.
    unsafe { !(*ctx).actor.is_null() }
}

/// Whether the running code is work the program accepted: an actor's turn, a
/// task such a turn started, or the child construction a supervisor's turn
/// drives. `main`, its tasks, and code outside every invocation are not.
#[must_use]
pub(crate) fn current_work_is_accepted() -> bool {
    let mut current = current_context();
    // SAFETY: the installed context, and each one it replaced, is live until
    // its matching restore.
    while let Some(context) = unsafe { current.as_ref() } {
        if !context.actor.is_null() || context.actor_id != 0 {
            return true;
        }
        if !context.task_scope.is_null() {
            // A task carries its owner; whatever this thread ran before is
            // not it.
            return false;
        }
        current = context.prev_context;
    }
    false
}

#[must_use]
pub(crate) fn require_current_context() -> *mut HewExecutionContext {
    let ctx = current_context();
    if ctx.is_null() {
        crate::set_last_error(EXECUTION_CONTEXT_NOT_INSTALLED);
    }
    ctx
}

// ── Reply-channel readers (ctx-backed, target-neutral) ─────────────────
//
// The reply channel for the currently-dispatched message
// lives on `HewExecutionContext::reply_channel`, and the "consumed" bit lives
// in `HewExecutionContext::flags` under `HEW_CTX_FLAG_REPLY_CHANNEL_CONSUMED`.
// Nested dispatch (worker A asks worker B mid-select on native; nested
// ask/await on WASM) restores the outer arm's reply channel via the
// `prev_context` chain — no thread-local backing store survives on either
// target.

/// Get the reply channel for the currently-dispatched message.
///
/// Returns null if no reply channel is set (fire-and-forget send) or if no
/// execution context is installed; the latter records a fail-closed
/// diagnostic via [`require_current_context`]. Called from codegen-emitted
/// dispatch functions on both native and WASM targets.
#[no_mangle]
pub extern "C" fn hew_get_reply_channel() -> *mut c_void {
    let ctx = require_current_context();
    if ctx.is_null() {
        return ptr::null_mut();
    }
    // SAFETY: scheduler-installed contexts remain valid for the lifetime of
    // the dispatch; `require_current_context` returned non-null.
    unsafe { (*ctx).reply_channel }
}

/// Mark the current dispatch's reply channel as consumed if it matches `ch`.
///
/// An inner-ctx dispatch consuming its own channel cannot flip the outer
/// ctx's consumed bit because we only flip the bit on the currently-installed
/// ctx and only when the channels match.
pub(crate) fn mark_current_reply_channel_consumed(ch: *mut c_void) {
    if ch.is_null() {
        return;
    }
    let ctx = current_context();
    if ctx.is_null() {
        return;
    }
    // SAFETY: scheduler-installed contexts remain valid for the lifetime of
    // the dispatch; the current-context pointer is non-null per the guard.
    unsafe {
        if (*ctx).reply_channel == ch {
            (*ctx).flags |= HEW_CTX_FLAG_REPLY_CHANNEL_CONSUMED;
        }
    }
}

/// Read the actor identity from the handler's installed execution context.
#[no_mangle]
pub extern "C" fn hew_context_actor_id() -> u64 {
    let ctx = require_current_context();
    if ctx.is_null() {
        return 0;
    }
    // SAFETY: the scheduler-installed context is live during this handler.
    unsafe { (*ctx).actor_id }
}

/// Read the handler's parent supervisor, or null for an unsupervised actor.
#[no_mangle]
pub extern "C" fn hew_context_supervisor() -> *mut c_void {
    let ctx = require_current_context();
    if ctx.is_null() {
        return ptr::null_mut();
    }
    // SAFETY: the scheduler-installed context is live during this handler.
    unsafe { (*ctx).parent_supervisor }
}

/// Read the active trace span without changing the handler's trace context.
#[no_mangle]
pub extern "C" fn hew_context_trace_span() -> u64 {
    let ctx = require_current_context();
    if ctx.is_null() {
        return 0;
    }
    // SAFETY: the scheduler-installed context is live during this handler.
    let context = unsafe { &*ctx };
    let span = context.trace.span_id;
    if span == 0 || span != context.incoming.trace.span_id {
        return span;
    }
    // Unrecorded dispatch forwards the original span. Project the receiver's
    // identity only if the handler reads @trace_span. Adding the actor's
    // non-zero 48-bit serial modulo 2^64 - 1 skips zero and stays stable on
    // resume, even when a different worker picks up the continuation.
    let (local, carry) = span.overflowing_add(crate::pid::hew_pid_serial(context.actor_id));
    local + u64::from(carry)
}

#[cfg(test)]
pub(crate) struct TestExecutionContext {
    ctx: *mut HewExecutionContext,
    prev: *mut HewExecutionContext,
}

#[cfg(test)]
impl TestExecutionContext {
    pub(crate) fn install(ctx: HewExecutionContext) -> Self {
        let boxed = Box::new(ctx);
        let raw = Box::into_raw(boxed);
        debug_assert_ne!(raw, ptr::null_mut());
        let prev = set_current_context(raw);
        // SAFETY: raw points to the boxed context owned by this guard.
        unsafe {
            (*raw).prev_context = prev;
        }
        Self { ctx: raw, prev }
    }
}

#[cfg(test)]
impl Drop for TestExecutionContext {
    fn drop(&mut self) {
        let restored = set_current_context(self.prev);
        debug_assert_eq!(restored, self.ctx);
        // SAFETY: self.ctx came from Box::into_raw in install and is dropped once here.
        unsafe {
            drop(Box::from_raw(self.ctx));
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::thread;

    struct ContextResetGuard;

    impl ContextResetGuard {
        fn new() -> Self {
            let _ = set_current_context(ptr::null_mut());
            Self
        }
    }

    impl Drop for ContextResetGuard {
        fn drop(&mut self) {
            let _ = set_current_context(ptr::null_mut());
        }
    }

    /// Accepted work is an actor's turn, a task of one, and what a supervisor's
    /// turn constructs. `main`, its tasks, and code outside every invocation
    /// are not, whatever the driver ran before them on this thread.
    #[test]
    fn accepted_work_is_a_turn_and_whatever_runs_for_it() {
        let _guard = ContextResetGuard::new();
        let actor = ptr::dangling_mut::<HewActor>();
        let scope = ptr::dangling_mut::<HewTaskScope>();
        assert!(!current_work_is_accepted(), "no invocation");
        {
            let _main = TestExecutionContext::install(HewExecutionContext::default());
            assert!(!current_work_is_accepted(), "`main`");
            {
                let _turn = TestExecutionContext::install(HewExecutionContext {
                    actor,
                    actor_id: 7,
                    ..HewExecutionContext::default()
                });
                assert!(current_work_is_accepted(), "a turn the driver runs");
                {
                    let _child = TestExecutionContext::install(HewExecutionContext::default());
                    assert!(current_work_is_accepted(), "what it constructs");
                }
                let _task = TestExecutionContext::install(HewExecutionContext {
                    task_scope: scope,
                    ..HewExecutionContext::default()
                });
                assert!(!current_work_is_accepted(), "a task of `main`");
            }
            let _task = TestExecutionContext::install(HewExecutionContext {
                actor_id: 7,
                task_scope: scope,
                ..HewExecutionContext::default()
            });
            assert!(current_work_is_accepted(), "a turn's task");
        }
    }

    #[test]
    fn install_restore_round_trip() {
        let _runtime_guard = crate::runtime_test_guard();
        let _context_guard = ContextResetGuard::new();
        let parent = ptr::dangling_mut::<u8>().cast();
        let mut ctx_a = HewExecutionContext {
            actor_id: 42,
            parent_supervisor: parent,
            ..HewExecutionContext::default()
        };
        ctx_a.trace.span_id = 7;
        let ctx_a_ptr = (&raw mut ctx_a);

        assert!(set_current_context(ctx_a_ptr).is_null());
        assert_eq!(current_context(), ctx_a_ptr);
        assert_eq!(hew_context_actor_id(), 42);
        assert_eq!(hew_context_supervisor(), parent);
        assert_eq!(hew_context_trace_span(), 7);
        assert_eq!(set_current_context(ptr::null_mut()), ctx_a_ptr);
        assert!(current_context().is_null());
        assert_eq!(hew_context_actor_id(), 0);
        assert!(hew_context_supervisor().is_null());
        assert_eq!(hew_context_trace_span(), 0);
    }

    #[test]
    fn nested_install_restores_previous_context() {
        let _runtime_guard = crate::runtime_test_guard();
        let _context_guard = ContextResetGuard::new();
        let mut ctx_a = HewExecutionContext::default();
        let mut ctx_b = HewExecutionContext::default();
        let outer_context = &raw mut ctx_a;
        let nested_context = &raw mut ctx_b;

        let prev_a = set_current_context(outer_context);
        assert!(prev_a.is_null());

        let prev_b = set_current_context(nested_context);
        assert_eq!(prev_b, outer_context);
        assert_eq!(current_context(), nested_context);

        assert_eq!(set_current_context(prev_b), nested_context);
        assert_eq!(current_context(), outer_context);

        assert_eq!(set_current_context(prev_a), outer_context);
        assert!(current_context().is_null());
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn current_context_is_null_on_non_dispatch_thread() {
        let _runtime_guard = crate::runtime_test_guard();
        let _context_guard = ContextResetGuard::new();

        thread::spawn(|| {
            assert!(current_context().is_null());
        })
        .join()
        .expect("thread must not panic");
    }

    #[test]
    fn nested_dispatch_restores_outer_reply_channel() {
        // Install ctx A (reply_channel=ch_A), then ctx B
        // (prev=A, reply_channel=ch_B). After clearing B, the current
        // context's reply_channel must be ch_A again — i.e. nested dispatch
        // cannot clobber the outer arm's reply channel.
        let _runtime_guard = crate::runtime_test_guard();
        let _context_guard = ContextResetGuard::new();

        let ch_a: *mut c_void = 0x0A0A_0A0A_usize as *mut c_void;
        let ch_b: *mut c_void = 0x0B0B_0B0B_usize as *mut c_void;

        let mut ctx_a = HewExecutionContext {
            reply_channel: ch_a,
            ..HewExecutionContext::default()
        };
        let outer = &raw mut ctx_a;
        let mut ctx_b = HewExecutionContext {
            reply_channel: ch_b,
            // Inner dispatch records its prev pointer, mirroring the scheduler.
            prev_context: outer,
            ..HewExecutionContext::default()
        };
        let inner = &raw mut ctx_b;

        let prev_a = set_current_context(outer);
        assert!(prev_a.is_null());
        // SAFETY: outer points to the live stack slot for ctx_a.
        assert_eq!(unsafe { (*current_context()).reply_channel }, ch_a);

        let prev_b = set_current_context(inner);
        assert_eq!(prev_b, outer);
        // SAFETY: inner points to the live stack slot for ctx_b.
        assert_eq!(unsafe { (*current_context()).reply_channel }, ch_b);

        // Clear B by restoring its prev — outer's reply_channel must survive.
        let restored = set_current_context(prev_b);
        assert_eq!(restored, inner);
        assert_eq!(current_context(), outer);
        // SAFETY: outer points to the live stack slot for ctx_a.
        assert_eq!(unsafe { (*current_context()).reply_channel }, ch_a);

        let _ = set_current_context(prev_a);
    }
}
