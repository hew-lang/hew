//! Canonical per-dispatch execution context carrier.
//!
//! `HewExecutionContext` is the substrate for runtime readers that need
//! per-dispatch state. Reader sites fail closed when the scheduler has not
//! installed this carrier.
#![allow(
    clippy::module_name_repetitions,
    reason = "Runtime ABI substrate names intentionally carry the Hew prefix."
)]

use std::cell::Cell;
use std::cell::RefCell;
use std::ffi::c_void;
use std::mem::offset_of;
use std::ptr;

use crate::actor::HewActor;
use crate::tracing::HewTraceContext;

pub use crate::cancel_token::HewCancellationToken as HewCancelToken;
pub use crate::task_scope::HewTaskScope;

pub const EXECUTION_CONTEXT_NOT_INSTALLED: &str = "execution context not installed";
pub const EXECUTION_CONTEXT_NOT_INSTALLED_AT_SPAWN: &str =
    "execution context not installed at spawn site";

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

/// Target-architecture-aware byte size of [`HewExecutionContext`].
///
/// Derived from `size_of` rather than a literal so the value is correct on
/// both 64-bit native targets and 32-bit wasm32 targets despite their
/// different pointer sizes and padding.
pub const HEW_CTX_SIZE: usize = std::mem::size_of::<HewExecutionContext>();

/// Byte offset of [`HewExecutionContext::actor`].
pub const HEW_CTX_OFFSET_ACTOR: usize = offset_of!(HewExecutionContext, actor);
/// Byte offset of [`HewExecutionContext::actor_id`].
pub const HEW_CTX_OFFSET_ACTOR_ID: usize = offset_of!(HewExecutionContext, actor_id);
/// Byte offset of [`HewExecutionContext::parent_supervisor`].
pub const HEW_CTX_OFFSET_PARENT_SUPERVISOR: usize =
    offset_of!(HewExecutionContext, parent_supervisor);
/// Byte offset of [`HewExecutionContext::supervisor_child_index`].
///
/// Pointer-width-aware: 24 on 64-bit targets, 20 on 32-bit targets (wasm32).
/// The previous hardcoded literal `24` caused compile-time assertion failures
/// when building for wasm32; `offset_of!` is self-maintaining across widths.
pub const HEW_CTX_OFFSET_SUPERVISOR_CHILD_INDEX: usize =
    offset_of!(HewExecutionContext, supervisor_child_index);
/// Byte offset of [`HewExecutionContext::flags`].
pub const HEW_CTX_OFFSET_FLAGS: usize = offset_of!(HewExecutionContext, flags);
/// Byte offset of [`HewExecutionContext::cancel_token`].
pub const HEW_CTX_OFFSET_CANCEL_TOKEN: usize = offset_of!(HewExecutionContext, cancel_token);
/// Byte offset of [`HewExecutionContext::task_scope`].
pub const HEW_CTX_OFFSET_TASK_SCOPE: usize = offset_of!(HewExecutionContext, task_scope);
/// Byte offset of [`HewExecutionContext::trace`].
pub const HEW_CTX_OFFSET_TRACE: usize = offset_of!(HewExecutionContext, trace);
/// Byte offset of [`HewTraceContext::span_id`] within the trace context.
pub const HEW_TRACE_OFFSET_SPAN_ID: usize = offset_of!(HewTraceContext, span_id);
/// Byte offset of [`HewExecutionContext::trace.span_id`].
pub const HEW_CTX_OFFSET_TRACE_SPAN: usize = HEW_CTX_OFFSET_TRACE + HEW_TRACE_OFFSET_SPAN_ID;
/// Byte offset of [`HewExecutionContext::prev_context`].
pub const HEW_CTX_OFFSET_PREV_CONTEXT: usize = offset_of!(HewExecutionContext, prev_context);
/// Byte offset of [`HewExecutionContext::lock_seat`].
pub const HEW_CTX_OFFSET_LOCK_SEAT: usize = offset_of!(HewExecutionContext, lock_seat);
/// Byte offset of [`HewExecutionContext::reply_channel`].
pub const HEW_CTX_OFFSET_REPLY_CHANNEL: usize = offset_of!(HewExecutionContext, reply_channel);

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
///
/// [`HewTraceContext`] is embedded by value and is 40 bytes on all targets
/// (only `u64`/`u8` fields — no pointers). The pre-trace lanes that precede it
/// contain pointer-sized fields whose offsets are therefore target-dependent.
/// All layout values below are derived from `offset_of!` / `size_of!` and
/// reflect the compiler-computed layout for each target:
///
/// | Lane | Native 64-bit | wasm32 32-bit |
/// |------|--------------|---------------|
/// | `trace` start | 56 | 40 |
/// | post-trace start (`prev_context`) | 96 | 80 |
///
/// The shift between targets originates in the pre-trace pointer fields:
/// `actor` (ptr) → `actor_id` (u64, align-padded to 8) → `parent_supervisor`
/// (ptr, 8 bytes on 64-bit / 4 bytes on wasm32) → `supervisor_child_index`
/// and every subsequent field moves 4 bytes earlier on wasm32.
/// Use [`HEW_CTX_OFFSET_TRACE`] and [`HEW_CTX_SIZE`] for portable access.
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

thread_local! {
    static CURRENT_EXECUTION_CONTEXT: Cell<*mut HewExecutionContext> = const {
        Cell::new(ptr::null_mut())
    };
}

/// Install `ctx` as the current canonical execution context.
///
/// Returns the previously installed context so callers can restore it after the
/// dispatch boundary exits. Passing null clears the current context.
#[must_use]
pub fn set_current_context(ctx: *mut HewExecutionContext) -> *mut HewExecutionContext {
    CURRENT_EXECUTION_CONTEXT.with(|current| current.replace(ctx))
}

/// Return the current canonical execution context for this thread.
///
/// Returns null outside a scheduler dispatch boundary.
#[must_use]
pub fn current_context() -> *mut HewExecutionContext {
    CURRENT_EXECUTION_CONTEXT.with(Cell::get)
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

/// Install a codegen-built execution context as the current canonical context,
/// returning the previously installed one for the caller to restore.
///
/// Lifecycle hooks (`init()` / `#[on(start)]`) run synchronously on the
/// spawning thread, outside any dispatch frame. A suspending hook reads
/// `hew_actor_self()` to arm its readiness source, so without an installed
/// context its timer would wake the wrong actor and the hook never resume.
/// The spawn site brackets the hook ramp with this and
/// [`hew_context_restore`], as the scheduler does for each dispatch.
///
/// `ctx` is the codegen-built context carrier (the `HEW_CTX_SIZE` stack array whose
/// `actor`/`actor_id` fields the lifecycle site populated). Reinterpreted as a
/// `*mut HewExecutionContext`; only the fields the hook body reads
/// (`actor` via `hew_actor_self`) are load-bearing across the install.
pub extern "C" fn hew_context_install(ctx: *mut c_void) -> *mut c_void {
    set_current_context(ctx.cast::<HewExecutionContext>()).cast::<c_void>()
}

/// Restore a previously installed execution context (the value
/// [`hew_context_install`] returned). Pairs 1:1 with each install.
pub extern "C" fn hew_context_restore(prev: *mut c_void) {
    let _ = set_current_context(prev.cast::<HewExecutionContext>());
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

/// A single open reply-channel swap recorded on the per-worker swap stack.
///
/// The suspendable-callee driver (`Terminator::SuspendingCallClosure`) brackets
/// each SYNCHRONOUS child-advancing call (the closure-invoke ramp and every
/// `hew_cont_resume`) with a swap so the child closure coroutine's `Return` arm
/// (`hew_get_reply_channel` + `hew_reply`) deposits onto the driver-owned
/// channel rather than the ambient actor channel. The swap is a SCOPED TRANSFER
/// of BOTH the `reply_channel` pointer AND the consumed bit: the child's
/// `hew_reply` flips the consumed bit on the currently-installed context, so the
/// bracket must save the outer dispatch's consumed state on entry and restore it
/// on exit, otherwise the child's consumption corrupts the outer dispatch's
/// fallback/orphan-reply routing (the scheduler reads that bit to decide whether
/// to publish the outer ask's fallback reply).
pub(crate) struct ReplyChannelSwap {
    /// The context the swap mutated; restoration targets this exact context.
    ctx: *mut HewExecutionContext,
    /// The outer reply channel to restore on exit.
    saved_channel: *mut c_void,
    /// The outer consumed bit to restore on exit.
    saved_consumed: bool,
    /// The driver-owned channel installed for the bracket. Freed only on the
    /// trap/cancel/unwind edge (`hew_context_reply_channel_swap_unwind`); the
    /// normal-return pop leaves it live for the codegen finish/abandon teardown.
    #[cfg_attr(
        target_arch = "wasm32",
        allow(dead_code, reason = "read only by the native-only crash unwind path")
    )]
    driver_channel: *mut c_void,
}

thread_local! {
    /// Per-worker stack of open reply-channel swaps. Nesting arises when a child
    /// closure body itself drives another suspending closure synchronously before
    /// it parks; each bracket pushes on entry and pops on exit, so the stack is
    /// empty whenever a dispatch returns to the scheduler on the normal path.
    static REPLY_CHANNEL_SWAP_STACK: RefCell<Vec<ReplyChannelSwap>> =
        const { RefCell::new(Vec::new()) };
}

/// Restore the outer reply-channel pointer AND consumed bit recorded by `swap`.
fn restore_reply_channel_swap(swap: &ReplyChannelSwap) {
    if swap.ctx.is_null() {
        return;
    }
    // SAFETY: the swap recorded the exact context it mutated; that context is
    // still backed by live dispatch storage on this worker (the swap window
    // never spans a park, and the crash path runs on the same worker frame).
    unsafe {
        (*swap.ctx).reply_channel = swap.saved_channel;
        if swap.saved_consumed {
            (*swap.ctx).flags |= HEW_CTX_FLAG_REPLY_CHANNEL_CONSUMED;
        } else {
            (*swap.ctx).flags &= !HEW_CTX_FLAG_REPLY_CHANNEL_CONSUMED;
        }
    }
}

/// Open a scoped reply-channel swap: install `ch` as the current context's
/// reply channel, clear the consumed bit so the child's deposit starts from a
/// clean slate, and push the saved outer pointer + consumed bit onto the
/// per-worker swap stack for later restoration.
///
/// No-op if no execution context is installed.
pub extern "C" fn hew_context_reply_channel_swap_push(ch: *mut c_void) {
    let ctx = current_context();
    if ctx.is_null() {
        return;
    }
    // SAFETY: scheduler-installed contexts remain valid for the lifetime of the
    // dispatch; the current-context pointer is non-null per the guard.
    let (saved_channel, saved_consumed) = unsafe {
        let saved_channel = (*ctx).reply_channel;
        let saved_consumed = ((*ctx).flags & HEW_CTX_FLAG_REPLY_CHANNEL_CONSUMED) != 0;
        (*ctx).reply_channel = ch;
        (*ctx).flags &= !HEW_CTX_FLAG_REPLY_CHANNEL_CONSUMED;
        (saved_channel, saved_consumed)
    };
    REPLY_CHANNEL_SWAP_STACK.with(|stack| {
        stack.borrow_mut().push(ReplyChannelSwap {
            ctx,
            saved_channel,
            saved_consumed,
            driver_channel: ch,
        });
    });
}

/// Close the innermost reply-channel swap on the NORMAL-return edge: pop the
/// stack and restore the outer reply-channel pointer + consumed bit. The
/// driver-owned channel is left live for the codegen finish/abandon teardown.
///
/// No-op if the stack is empty (defensive; the codegen brackets are balanced).
pub extern "C" fn hew_context_reply_channel_swap_pop() {
    let swap = REPLY_CHANNEL_SWAP_STACK.with(|stack| stack.borrow_mut().pop());
    if let Some(swap) = swap {
        restore_reply_channel_swap(&swap);
    }
}

/// Unwind ALL open reply-channel swaps on the trap/cancel/unwind edge.
///
/// A child closure that logically unwinds mid-call bypasses the
/// codegen swap-pop and the driver-channel teardown, leaving the outer context
/// pointing at the driver channel and the driver channel's refs live. Both
/// sibling scheduler exit edges call this BEFORE they read the dispatch reply
/// channel, so the outer reply routing is restored and the driver channels are
/// torn down exactly once:
/// * the fresh-dispatch `catch_unwind` recovery edge, and
/// * the resumed-dispatch `catch_unwind` recovery edge.
///
/// The child never deposited (it trapped/unwound), so both the retained sender
/// ref and the creator ref are released, matching the codegen abandon path.
/// Reply routing and every driver channel are restored/torn down before the
/// scheduler's subsequent frame-registry drain invokes typed cleanup in stable
/// LIFO order before raw reclamation. Resumed-root typed entries run in that
/// drain even though its raw allocation remains excluded until
/// `abandon_resuming_after_crash`.
///
/// The normal-return edge already popped its own frames, so the stack is
/// empty there and nothing is restored or freed twice.
pub(crate) fn reply_channel_swap_unwind() {
    let swaps = REPLY_CHANNEL_SWAP_STACK.with(|stack| std::mem::take(&mut *stack.borrow_mut()));

    // Restore all routing and tear down every driver-owned channel. Typed
    // destruction is owned by the tracked-frame registry and runs afterward.
    for swap in swaps.iter().rev() {
        restore_reply_channel_swap(swap);
        if !swap.driver_channel.is_null() {
            // SAFETY: `driver_channel` is a live `HewReplyChannel` created by the
            // driver via `hew_reply_channel_new` and retained once; teardown
            // cancels and releases both refs, matching the abandon path.
            unsafe { teardown_driver_channel(swap.driver_channel) };
        }
    }
}

/// Test-only: current depth of the per-worker reply-channel swap stack. A
/// non-zero depth after a dispatch returns to the scheduler signals a swap that
/// leaked across an exit edge (the bug the trap/unwind unwinders close).
#[cfg(test)]
pub(crate) fn reply_channel_swap_stack_depth() -> usize {
    REPLY_CHANNEL_SWAP_STACK.with(|stack| stack.borrow().len())
}

/// Cancel + free both refs of a driver-owned reply channel on the crash edge.
unsafe fn teardown_driver_channel(ch: *mut c_void) {
    let typed = ch.cast();
    // SAFETY: caller guarantees `ch` is a live driver-owned reply channel.
    unsafe {
        crate::reply_channel::hew_reply_channel_cancel(typed);
        crate::reply_channel::hew_reply_channel_free(typed);
        crate::reply_channel::hew_reply_channel_free(typed);
    }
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

/// Return the current execution context pointer for use in codegen-emitted
/// terminate trampolines. Called from `__terminate_<Actor>` C-ABI functions
/// that bridge from the runtime's `fn(*mut c_void)` terminate-fn ABI to the
/// `fn(*mut HewExecutionContext)` `ActorHandler` ABI. The context is guaranteed
/// non-null when called from within `call_terminate_fn`, which installs it
/// before invoking the terminate callback.
///
/// # Safety
///
/// Must be called from a codegen-emitted terminate trampoline invoked by
/// `call_terminate_fn`. The returned pointer is valid for the duration of
/// the terminate callback and must not be stored beyond that scope.
#[must_use]
pub unsafe extern "C" fn hew_require_execution_context() -> *mut HewExecutionContext {
    require_current_context()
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

const _: () = {
    // All HEW_CTX_OFFSET_* constants are now defined via offset_of!, so the
    // offset equalities are trivially true. The non-trivial invariants that
    // must hold on every supported target are:
    //
    // 1. HEW_CTX_OFFSET_TRACE_SPAN must equal trace-base plus span_id offset
    //    inside HewTraceContext (both sides independently derived).
    // 2. struct alignment must be 8 (u64 fields in HewTraceContext impose this
    //    on both 64-bit native and wasm32 targets).
    assert!(
        offset_of!(HewExecutionContext, trace) + offset_of!(HewTraceContext, span_id)
            == HEW_CTX_OFFSET_TRACE_SPAN
    );
    assert!(std::mem::align_of::<HewExecutionContext>() == 8);
};

/// The dispatch state of a turn that parks, which the thread hands to the
/// next turn it runs clear (see [`crate::turn_poll`]).
pub(crate) struct ParkedDispatch {
    pub(crate) context: *mut HewExecutionContext,
    pub(crate) swaps: Vec<ReplyChannelSwap>,
}

/// Take this thread's dispatch state for a turn about to park.
pub(crate) fn take_for_park() -> ParkedDispatch {
    ParkedDispatch {
        context: set_current_context(ptr::null_mut()),
        swaps: REPLY_CHANNEL_SWAP_STACK.with(|stack| std::mem::take(&mut *stack.borrow_mut())),
    }
}

/// Give a resumed turn back the dispatch state it parked with.
pub(crate) fn restore_after_park(parked: ParkedDispatch) {
    let _ = set_current_context(parked.context);
    REPLY_CHANNEL_SWAP_STACK.with(|stack| *stack.borrow_mut() = parked.swaps);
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

    /// Each `HEW_CTX_OFFSET_*` constant must equal the `offset_of!` value for
    /// the corresponding field on every supported target.
    ///
    /// This repeats the compile-time block's equality as a test, making a
    /// mismatch visible in test output even
    /// when building for a target that cannot run the compile-time assertions
    /// in cross-compiled mode.
    #[test]
    fn compile_time_offset_invariants_match_offset_of_macro() {
        assert_eq!(offset_of!(HewExecutionContext, actor), HEW_CTX_OFFSET_ACTOR);
        assert_eq!(
            offset_of!(HewExecutionContext, actor_id),
            HEW_CTX_OFFSET_ACTOR_ID
        );
        assert_eq!(
            offset_of!(HewExecutionContext, parent_supervisor),
            HEW_CTX_OFFSET_PARENT_SUPERVISOR
        );
        assert_eq!(
            offset_of!(HewExecutionContext, supervisor_child_index),
            HEW_CTX_OFFSET_SUPERVISOR_CHILD_INDEX
        );
        assert_eq!(offset_of!(HewExecutionContext, flags), HEW_CTX_OFFSET_FLAGS);
        assert_eq!(
            offset_of!(HewExecutionContext, cancel_token),
            HEW_CTX_OFFSET_CANCEL_TOKEN
        );
        assert_eq!(
            offset_of!(HewExecutionContext, task_scope),
            HEW_CTX_OFFSET_TASK_SCOPE
        );
        assert_eq!(offset_of!(HewExecutionContext, trace), HEW_CTX_OFFSET_TRACE);
        assert_eq!(
            offset_of!(HewExecutionContext, trace) + offset_of!(HewTraceContext, span_id),
            HEW_CTX_OFFSET_TRACE_SPAN
        );
        assert_eq!(
            offset_of!(HewExecutionContext, prev_context),
            HEW_CTX_OFFSET_PREV_CONTEXT
        );
        assert_eq!(
            offset_of!(HewExecutionContext, lock_seat),
            HEW_CTX_OFFSET_LOCK_SEAT
        );
        assert_eq!(
            offset_of!(HewExecutionContext, reply_channel),
            HEW_CTX_OFFSET_REPLY_CHANNEL
        );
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

    #[test]
    fn execution_context_size_matches_ctx_size_constant() {
        // HEW_CTX_SIZE is now derived from size_of rather than a literal, so
        // this assertion holds without target-specific size literals.
        assert_eq!(std::mem::size_of::<HewExecutionContext>(), HEW_CTX_SIZE);
    }

    /// A scoped reply-channel swap must transfer both the reply-channel
    /// pointer and the consumed bit, so the child closure's `hew_reply` cannot
    /// mark the outer dispatch consumed and suppress its fallback reply.
    #[test]
    fn scoped_swap_isolates_child_consumed_bit_from_outer() {
        let _runtime_guard = crate::runtime_test_guard();
        let _context_guard = ContextResetGuard::new();

        let outer_ch: *mut c_void = 0x0A0A_0A0A_usize as *mut c_void;
        let driver_ch: *mut c_void = 0x0D0D_0D0D_usize as *mut c_void;

        let mut ctx = HewExecutionContext {
            reply_channel: outer_ch,
            ..HewExecutionContext::default()
        };
        let ctx_ptr = &raw mut ctx;
        let prev = set_current_context(ctx_ptr);
        assert!(prev.is_null());

        // The outer dispatch has NOT consumed its reply channel yet.
        // SAFETY: ctx_ptr is the live stack slot installed above.
        let initial_flags = unsafe { (*ctx_ptr).flags };
        assert_eq!(initial_flags & HEW_CTX_FLAG_REPLY_CHANNEL_CONSUMED, 0);

        hew_context_reply_channel_swap_push(driver_ch);
        // SAFETY: ctx_ptr is the live installed context.
        unsafe {
            assert_eq!(
                (*ctx_ptr).reply_channel,
                driver_ch,
                "push installs driver ch"
            );
            assert_eq!(
                (*ctx_ptr).flags & HEW_CTX_FLAG_REPLY_CHANNEL_CONSUMED,
                0,
                "push clears the consumed bit for a clean child deposit"
            );
        }

        // The child closure's `Return` arm deposits onto the driver channel,
        // flipping the consumed bit on the currently-installed (outer) context.
        mark_current_reply_channel_consumed(driver_ch);
        // SAFETY: ctx_ptr is the live installed context.
        let after_deposit = unsafe { (*ctx_ptr).flags };
        assert_ne!(
            after_deposit & HEW_CTX_FLAG_REPLY_CHANNEL_CONSUMED,
            0,
            "child deposit marks the installed context consumed"
        );

        hew_context_reply_channel_swap_pop();
        // SAFETY: ctx_ptr is the live installed context.
        unsafe {
            assert_eq!(
                (*ctx_ptr).reply_channel,
                outer_ch,
                "pop restores the outer reply channel"
            );
            assert_eq!(
                (*ctx_ptr).flags & HEW_CTX_FLAG_REPLY_CHANNEL_CONSUMED,
                0,
                "pop restores the outer consumed bit — the child's consumption is \
                 isolated from the outer dispatch (SEC-1)"
            );
        }
        assert_eq!(
            REPLY_CHANNEL_SWAP_STACK.with(|stack| stack.borrow().len()),
            0,
            "the swap stack is drained after a balanced push/pop"
        );

        let _ = set_current_context(prev);
    }

    #[test]
    fn nested_swap_pop_restores_reply_channels_in_lifo_order() {
        let _runtime_guard = crate::runtime_test_guard();
        let _context_guard = ContextResetGuard::new();
        let ambient = 0x0A0A_0A0A_usize as *mut c_void;
        let outer = 0x0B0B_0B0B_usize as *mut c_void;
        let inner = 0x0C0C_0C0C_usize as *mut c_void;
        let mut ctx = HewExecutionContext {
            reply_channel: ambient,
            ..HewExecutionContext::default()
        };
        let prev = set_current_context(&raw mut ctx);

        hew_context_reply_channel_swap_push(outer);
        hew_context_reply_channel_swap_push(inner);
        assert_eq!(ctx.reply_channel, inner);
        assert_eq!(reply_channel_swap_stack_depth(), 2);

        hew_context_reply_channel_swap_pop();
        assert_eq!(
            ctx.reply_channel, outer,
            "popping the inner swap must restore the enclosing driver channel"
        );
        assert_eq!(reply_channel_swap_stack_depth(), 1);

        hew_context_reply_channel_swap_pop();
        assert_eq!(
            ctx.reply_channel, ambient,
            "popping the outer swap must restore the ambient dispatch channel"
        );
        assert_eq!(reply_channel_swap_stack_depth(), 0);
        let _ = set_current_context(prev);
    }

    /// SEC-2 regression: a child closure that unwinds mid-call bypasses
    /// the codegen swap-pop and driver-channel teardown. The scheduler crash-
    /// recovery edge must unwind every open swap BEFORE it reads the dispatch
    /// reply channel, so the outer reply routing is restored AND the driver-
    /// owned channel is torn down exactly once (no leak, no reply to the wrong
    /// channel).
    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    fn crash_unwind_restores_outer_routing_and_frees_driver_channel() {
        let _runtime_guard = crate::runtime_test_guard();
        let _context_guard = ContextResetGuard::new();

        let baseline = crate::reply_channel::active_channel_count();

        // The driver creates the channel (creator ref) and retains one sender
        // ref, exactly as the SuspendingCallClosure driver does.
        let driver_ch = crate::reply_channel::hew_reply_channel_new();
        assert!(!driver_ch.is_null());
        // SAFETY: driver_ch was just created and is live.
        unsafe { crate::reply_channel::hew_reply_channel_retain(driver_ch) };
        assert_eq!(
            crate::reply_channel::active_channel_count(),
            baseline + 1,
            "driver channel is live (new + retain = one active channel, two refs)"
        );

        let outer_ch: *mut c_void = 0x0A0A_0A0A_usize as *mut c_void;
        let mut ctx = HewExecutionContext {
            reply_channel: outer_ch,
            ..HewExecutionContext::default()
        };
        let ctx_ptr = &raw mut ctx;
        let prev = set_current_context(ctx_ptr);
        assert!(prev.is_null());

        hew_context_reply_channel_swap_push(driver_ch.cast());
        // SAFETY: ctx_ptr is the live installed context.
        let installed = unsafe { (*ctx_ptr).reply_channel };
        assert_eq!(installed, driver_ch.cast());

        // The child traps WITHOUT depositing (no `hew_reply`): the swap stays
        // open and both channel refs stay live. The crash-recovery edge unwinds.
        reply_channel_swap_unwind();

        // SAFETY: ctx_ptr is the live installed context.
        let restored = unsafe { (*ctx_ptr).reply_channel };
        assert_eq!(
            restored, outer_ch,
            "unwind restores the outer reply channel so the crash fallback routes \
             to the real outer ask, not the driver channel (SEC-2)"
        );
        assert_eq!(
            REPLY_CHANNEL_SWAP_STACK.with(|stack| stack.borrow().len()),
            0,
            "unwind drains every open swap"
        );
        assert_eq!(
            crate::reply_channel::active_channel_count(),
            baseline,
            "unwind tears the driver channel down exactly once — no channel ref leak"
        );

        let _ = set_current_context(prev);
    }

    /// The driver unconditionally retains one sender ref. A unit or
    /// never-returning closure body deposits nothing, so the unit finish path
    /// must release both the retained sender ref and the creator ref;
    /// releasing only one leaks the channel.
    #[test]
    #[cfg(not(target_arch = "wasm32"))]
    fn unit_suspending_closure_finish_releases_both_channel_refs() {
        let _runtime_guard = crate::runtime_test_guard();

        let baseline = crate::reply_channel::active_channel_count();

        // Driver setup for a unit closure: new (creator ref) + retain (sender ref).
        let ch = crate::reply_channel::hew_reply_channel_new();
        assert!(!ch.is_null());
        // SAFETY: ch was just created and is live.
        unsafe { crate::reply_channel::hew_reply_channel_retain(ch) };

        // Freeing only one ref leaves the channel live.
        // SAFETY: ch is live; this releases the creator ref only.
        unsafe { crate::reply_channel::hew_reply_channel_free(ch) };
        assert_eq!(
            crate::reply_channel::active_channel_count(),
            baseline + 1,
            "releasing only one ref leaks the channel (the pre-fix unit finish bug)"
        );

        // The unit finish path releases the second (retained sender) ref.
        // SAFETY: ch still holds one ref; this releases it, reclaiming the channel.
        unsafe { crate::reply_channel::hew_reply_channel_free(ch) };
        assert_eq!(
            crate::reply_channel::active_channel_count(),
            baseline,
            "the unit finish path's two frees reclaim the channel exactly once (CODE-1)"
        );
    }
}
