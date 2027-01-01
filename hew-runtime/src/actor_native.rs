//! Checked completion at the existing actor dispatch boundary.
//!
//! The execution context owns a returned logical fault until its scheduler
//! activation consumes it. Generated callbacks retain the nullable continuation
//! ABI and never encode a fault as a continuation or unwind a native frame.

use std::ptr;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::Arc;

use crate::execution_context::HewExecutionContext;
use crate::fault::HewFault;
use crate::lifetime::live_actors::ActorIncarnation;

#[path = "actor_native_cleanup.rs"]
pub(crate) mod cleanup;
pub use cleanup::HewNativeCrashContext;
#[path = "actor_native_close.rs"]
mod close;
pub(crate) use close::{
    finish_actor_terminal, finish_native_terminal, finish_native_terminal_after_terminate,
};
pub use close::{
    hew_actor_stop_native, hew_actor_terminate_native, hew_actor_wait_free, hew_actor_wait_new,
    hew_actor_wait_poll, hew_actor_wait_take_fault, HewNativeActorWait, NativeActorCompletion,
};
pub(crate) use close::{role_wait, EndCause, NativeActor, NativeWaitTarget};
#[path = "actor_native_wait_graph.rs"]
pub(crate) mod wait_graph;

unsafe extern "C" fn wake_actor(context: *mut std::ffi::c_void) {
    // SAFETY: each descriptor retains the immutable incarnation allocation.
    wake_turn(unsafe { *context.cast::<ActorIncarnation>() });
}

/// Resume an actor's parked handler.
#[inline]
fn wake_turn(target: ActorIncarnation) {
    wait_graph::ready(target);
    crate::resume::enqueue_resume_by_incarnation(target);
}

unsafe extern "C" fn retain_actor_wake(context: *mut std::ffi::c_void) {
    // SAFETY: the descriptor's owner keeps an Arc reference live during retain.
    unsafe { Arc::increment_strong_count(context.cast::<ActorIncarnation>()) };
}

unsafe extern "C" fn release_actor_wake(context: *mut std::ffi::c_void) {
    // SAFETY: consumes exactly one reference acquired by descriptor retention.
    unsafe { Arc::decrement_strong_count(context.cast::<ActorIncarnation>()) };
}

/// Create a handler invocation whose readiness resumes its exact actor turn.
/// Operations may retain the wake target after the invocation or actor is gone;
/// the live incarnation registry rejects those late notifications.
///
/// # Safety
/// The current execution context must belong to the live actor dispatch that
/// owns this invocation. Release the state only after destroying its frame.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_coro_state_new() -> *mut crate::coro_state::HewCoroState {
    let context = crate::execution_context::current_context();
    // SAFETY: the generated dispatch adapter runs under its live context.
    let context = unsafe { &*context };
    // A direct (non-resumable) handler that already lazily opened its actor
    // invocation during a stackful poll or wait hands that same invocation to
    // the reply-wait coroutine rather than allocating a second one.
    let existing = crate::turn_poll::published_invocation();
    if !existing.is_null() && !context.actor.is_null() {
        // SAFETY: the current dispatch pins its actor.
        let actor = unsafe { &*context.actor };
        if actor
            .checked_invocation
            .load(std::sync::atomic::Ordering::Acquire)
            == existing.cast()
        {
            crate::turn_poll::publish_invocation(ptr::null_mut());
            return existing;
        }
    }
    // SAFETY: the current dispatch pins both actor and cancellation ancestry.
    unsafe {
        let state = new_actor_state(context.actor, context.cancel_token);
        let execution = (*state).execution_mut();
        execution.actor_message_type = context.actor_message_type;
        execution.set_actor_link_target(context.actor_link_target);
        execution.actor_caller = context.caller;
        execution.incoming.clone_from(&context.incoming);
        execution.trace = context.trace;
        state
    }
}

/// Return this thread's published invocation, lazily opening the running
/// actor's checked invocation when a direct (non-resumable) handler reaches a
/// stackful poll or wait for the first time.
///
/// Direct handlers skip creating `HewCoroState` up front; allocating it here on
/// the cold path preserves exact cancellation, stop, deadline, budget, trace,
/// and wait-graph semantics without touching `coro_state.rs`.
pub(crate) fn ensure_direct_actor_invocation() -> *mut crate::coro_state::HewCoroState {
    let published = crate::turn_poll::published_invocation();
    if !published.is_null() {
        return published;
    }
    let ctx = crate::execution_context::current_context();
    if ctx.is_null() {
        return ptr::null_mut();
    }
    // SAFETY: `ctx` is the live installed execution context.
    let ctx_ref = unsafe { &*ctx };
    if ctx_ref.actor.is_null()
        || !ctx_ref.task_scope.is_null()
        || (ctx_ref.flags & crate::execution_context::HEW_CTX_FLAG_UNWIND_BOUNDARY_INSTALLED) == 0
    {
        return ptr::null_mut();
    }
    // SAFETY: the installed dispatch context retains its actor.
    let actor = unsafe { &*ctx_ref.actor };
    if !actor
        .checked_invocation
        .load(std::sync::atomic::Ordering::Acquire)
        .is_null()
    {
        return ptr::null_mut();
    }
    if actor
        .native
        .as_ref()
        .is_some_and(|native| native.cleanup.is_driving())
    {
        return ptr::null_mut();
    }
    // SAFETY: this dispatch exclusively owns the actor turn and has no checked
    // invocation yet.
    let state = unsafe { hew_actor_coro_state_new() };
    crate::turn_poll::publish_invocation(state);
    state
}

/// Associate one generated actor stream handler with its exact output sink.
/// The retained channel registration owns cancellation and a wake target, not
/// this state pointer or the generated coroutine frame.
///
/// # Safety
/// `state` must be the live invocation for the current exclusive actor turn;
/// `sink` must be that handler's live, channel-backed final `Sink<T>` argument.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_coro_bind_stream(
    state: *mut crate::coro_state::HewCoroState,
    sink: *mut crate::stream::HewSink,
) {
    if state.is_null() || sink.is_null() {
        std::process::abort();
    }
    // SAFETY: the generated adapter retains this body-owned sink through bind.
    let Some(core) = (unsafe { crate::stream::clone_sink_channel_core(sink) }) else {
        std::process::abort();
    };
    // SAFETY: caller retains the invocation and exclusively owns its context.
    if !unsafe { (&mut *state).bind_actor_stream(core) } {
        std::process::abort();
    }
}

fn normalize_actor_stream_cancellation(
    state: &crate::coro_state::HewCoroState,
    fault: Box<HewFault>,
    external_trap: bool,
    stronger_stop: bool,
) -> Option<Box<HewFault>> {
    if fault.code() != crate::fault::HEW_FAULT_CANCELLED || external_trap || stronger_stop {
        return Some(fault);
    }
    let reader_closed = state
        .execution()
        .actor_stream()
        .is_some_and(|binding| binding.cancellation.caused_cancellation(state));
    if !reader_closed {
        return Some(fault);
    }
    // SAFETY: this cancellation is the exact reader-close request; cleanup
    // diagnostics remain owned by and are returned from the normalizer.
    let normalized = unsafe { crate::fault::hew_fault_finish_cleanup(Box::into_raw(fault)) };
    if normalized.is_null() {
        None
    } else {
        // SAFETY: the cleanup normalizer returned one unique fault owner.
        Some(unsafe { Box::from_raw(normalized) })
    }
}

unsafe fn new_actor_state(
    actor: *mut crate::actor::HewActor,
    token: *mut crate::cancel_token::HewCancellationToken,
) -> *mut crate::coro_state::HewCoroState {
    // SAFETY: activation ownership keeps the actor alive during capture.
    let incarnation = unsafe { ActorIncarnation::of(actor) };
    // SAFETY: as above; the incarnation's identity fields never change, so
    // one wake target serves every turn.
    let target = match unsafe { (*actor).native.as_ref() } {
        Some(completion) => completion
            .turn_wake
            .get_or_init(|| Arc::new(incarnation))
            .clone(),
        None => Arc::new(incarnation),
    };
    let waker = crate::wake::HewWaker {
        context: Arc::as_ptr(&target).cast_mut().cast(),
        wake: wake_actor,
        retain: retain_actor_wake,
        release: release_actor_wake,
    };
    // SAFETY: the local Arc and current context retain both inputs for creation.
    let state = unsafe { crate::coro_state::hew_coro_state_new(&raw const waker, token) };
    // SAFETY: the new invocation belongs exclusively to this strict actor turn.
    unsafe {
        let execution = (*state).execution_mut();
        execution.actor_turn = *target;
        execution.value_owner = (*actor)
            .native
            .as_ref()
            .and_then(|native| native.cleanup.value_owner.clone());
        execution.rc_owner = (*actor)
            .native
            .as_ref()
            .map(|native| native.cleanup.rc.clone());
    }
    // SAFETY: this activation owns the actor and its one strict turn. The
    // adapter clears the borrowed slot after child completion under the same
    // activation ownership, before another turn can start.
    unsafe { &*actor }
        .checked_invocation
        .store(state.cast(), std::sync::atomic::Ordering::Release);
    state
}

/// The running actor's cleanup queue, with room taken for one more owner.
pub(crate) fn open_cleanup_queue<'a>() -> Option<&'a cleanup::Cleanup> {
    // SAFETY: `hew_actor_self()` is null or the live actor installed on this
    // dispatch thread's execution context, which outlives the dispatch.
    let native = unsafe { crate::actor::hew_actor_self().as_ref()?.native.as_ref()? };
    native.cleanup.register().then_some(&native.cleanup)
}

pub(crate) unsafe fn new_cleanup_state(
    actor: &crate::actor::HewActor,
) -> *mut crate::coro_state::HewCoroState {
    // SAFETY: the exclusive cleanup activation retains the actor; cleanup
    // begins fresh cancellation ancestry while preserving readiness identity.
    unsafe { new_actor_state(ptr::from_ref(actor).cast_mut(), ptr::null_mut()) }
}

/// Complete a checked actor invocation after its generated frame is destroyed.
/// Stream reader-close cancellation is normalized only for the exact bound
/// producer token; cleanup faults remain the actor's checked failure.
///
/// # Safety
/// `state` is the current actor activation's live invocation. Its frame has
/// been destroyed. `fault` is null or its unique logical fault owner, which is
/// relinquished here.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_coro_finish(
    state: *mut crate::coro_state::HewCoroState,
    fault: *mut HewFault,
) {
    if state.is_null() {
        std::process::abort();
    }
    let context = crate::execution_context::current_context();
    // SAFETY: the generated adapter has returned under its exclusive actor
    // activation, keeping both context and invocation live.
    let context_ref = unsafe { &*context };
    // SAFETY: the exclusive activation retains its actor through completion.
    let actor = unsafe { &*context_ref.actor };
    // SAFETY: the caller transfers the one optional fault owner.
    let fault = if fault.is_null() {
        None
    } else {
        // SAFETY: caller transfers the unique non-null fault owner.
        Some(unsafe { Box::from_raw(fault) })
    };
    let fault = if let Some(current_fault) = fault {
        let external_trap = actor.external_trap.code().is_some();
        // SAFETY: actor belongs to the current activation, which pins mailbox.
        let stopped = unsafe { crate::mailbox::mailbox_stop_requested(actor.mailbox.cast()) };
        let shutdown = crate::fault::cancelled_by_shutdown(current_fault.code());
        // SAFETY: state remains live until after normalization and detachment.
        normalize_actor_stream_cancellation(
            unsafe { &*state },
            current_fault,
            external_trap,
            stopped || shutdown,
        )
    } else {
        None
    };
    // SAFETY: the invocation owns its bound pipe until state teardown.
    if let Some(binding) = unsafe { &*state }.execution().actor_stream() {
        if fault.is_some() {
            // Defer terminal stream publication until the activation publishes
            // any supervisor crash ruling, matching ordinary trapped replies.
            // SAFETY: `context` is the live dispatch context for this turn.
            unsafe {
                (*context)
                    .deferred_actor_stream
                    .set(std::sync::Arc::clone(&binding.core));
            }
        } else {
            binding.core.finish_actor_stream_result(None);
        }
    }
    let actor_state = &actor.checked_invocation;
    if actor_state
        .compare_exchange(
            state.cast(),
            ptr::null_mut(),
            std::sync::atomic::Ordering::AcqRel,
            std::sync::atomic::Ordering::Acquire,
        )
        .is_err()
    {
        std::process::abort();
    }
    // SAFETY: its LLVM frame is already destroyed and the exact actor slot is
    // detached; dropping state unregisters only its channel association.
    unsafe { crate::coro_state::hew_coro_state_free(state) };
    // SAFETY: resume installs a fresh context before entering generated code.
    unsafe { hew_actor_dispatch_set_fault(context, fault.map_or(ptr::null_mut(), Box::into_raw)) };
}

/// The running turn's count of its open task scopes. A scope that one of the
/// turn's tasks opens is that task's to close, and has no count.
fn turn_scopes() -> Option<&'static AtomicUsize> {
    // SAFETY: an installed context and the actor it names are live. Each
    // caller is done with the count before the turn it runs in ends.
    unsafe {
        crate::execution_context::current_context()
            .as_ref()
            .filter(|context| context.task_scope.is_null())
            .and_then(|context| context.actor.as_ref())
            .and_then(|actor| actor.native.as_ref())
            .map(|native| &native.cleanup.turn_scopes)
    }
}

/// The count that an open task scope is part of.
#[derive(Debug)]
pub(crate) enum ScopeCount {
    None,
    /// The actor's, which outlives every scope of its turn.
    Turn(*const AtomicUsize),
    /// The generator's whose body opened it. Such a scope stays open between
    /// reads, so the turn that closes it may be another actor's.
    Generator(*const AtomicUsize),
}

impl ScopeCount {
    /// Count a task scope that the running code opens.
    pub(crate) fn open() -> Self {
        let turn = turn_scopes();
        if let Some(turn) = turn {
            turn.fetch_add(1, Ordering::Relaxed);
        }
        // SAFETY: an installed context is live, and so is the generator whose
        // body it runs.
        let generator = unsafe {
            crate::execution_context::current_context()
                .as_ref()
                .and_then(|context| context.generator_scopes.as_ref())
        };
        if let Some(generator) = generator {
            generator.fetch_add(1, Ordering::Relaxed);
            return Self::Generator(generator);
        }
        turn.map_or(Self::None, |turn| Self::Turn(turn))
    }

    /// Stop counting the scope, which the running code closes.
    ///
    /// # Safety
    /// The turn or the generator that opened the scope is live.
    pub(crate) unsafe fn close(&self) {
        // SAFETY: forwarded from the caller.
        unsafe {
            match *self {
                Self::None => {}
                Self::Turn(turn) => {
                    (*turn).fetch_sub(1, Ordering::Relaxed);
                }
                Self::Generator(generator) => {
                    (*generator).fetch_sub(1, Ordering::Relaxed);
                    if let Some(turn) = turn_scopes() {
                        turn.fetch_sub(1, Ordering::Relaxed);
                    }
                }
            }
        }
    }
}

/// Count a generator's open scopes as the running turn's while `body` runs its
/// code. A trap in that code leaves them counted.
pub(crate) fn lend_scopes_to_turn<R>(generator: &AtomicUsize, body: impl FnOnce() -> R) -> R {
    let open = generator.load(Ordering::Relaxed);
    if open != 0 {
        if let Some(turn) = turn_scopes() {
            turn.fetch_add(open, Ordering::Relaxed);
        }
    }
    let result = body();
    let open = generator.load(Ordering::Relaxed);
    if open != 0 {
        if let Some(turn) = turn_scopes() {
            turn.fetch_sub(open, Ordering::Relaxed);
        }
    }
    result
}

/// End the invocation of a turn that a trap unwound. The generated adapter,
/// which otherwise ends it in [`hew_actor_coro_finish`], was unwound with the
/// handler, and an actor with an open invocation never finishes stopping.
///
/// Tasks of an open scope borrow their inputs from the stack that is gone, so
/// the program cannot go on while any may still run.
///
/// # Safety
/// The caller owns the actor's activation, the turn's stack is gone, and the
/// turn's execution context is still installed.
pub(crate) unsafe fn retire_unwound_turn(actor: &crate::actor::HewActor) {
    let state = actor
        .checked_invocation
        .swap(ptr::null_mut(), std::sync::atomic::Ordering::AcqRel)
        .cast::<crate::coro_state::HewCoroState>();
    let native = actor.native.as_ref();
    if let Some(owner) = native.and_then(|native| native.cleanup.value_owner.as_ref()) {
        owner.lose_turn();
    }
    if native.is_some_and(|native| {
        native
            .cleanup
            .turn_scopes
            .load(std::sync::atomic::Ordering::Relaxed)
            != 0
    }) {
        crate::output::flush();
        eprintln!("fatal: a runtime fault ended a handler whose tasks may still run");
        std::process::abort();
    }
    // Ordinary code on this thread no longer belongs to the invocation.
    crate::turn_poll::publish_invocation(ptr::null_mut());
    if state.is_null() {
        return;
    }
    // SAFETY: the activation owned this detached invocation. Its stream stays
    // with the context until the activation publishes the crash.
    unsafe {
        if let Some(binding) = (*state).execution().actor_stream() {
            (*crate::execution_context::current_context())
                .deferred_actor_stream
                .set(Arc::clone(&binding.core));
        }
        crate::coro_state::hew_coro_state_free(state);
    }
}

/// Request cooperative cleanup while preserving the scheduler's strict turn.
///
/// # Safety
/// The caller owns the actor activation, keeping its invocation and current
/// token stable during this call. External stoppers must latch mailbox stop
/// and wake the actor.
pub(crate) unsafe fn cancel_checked_turn(actor: &crate::actor::HewActor) -> bool {
    let state = actor
        .checked_invocation
        .load(std::sync::atomic::Ordering::Acquire);
    if state.is_null() {
        return false;
    }
    // SAFETY: activation ownership keeps the borrowed invocation state live.
    unsafe { crate::coro_state::hew_coro_state_cancel(state.cast()) };
    true
}

/// Restore the actor's outer checked invocation after a terminal-hook poll.
#[derive(Debug)]
pub(crate) struct CheckedInvocationBinding<'a> {
    actor: &'a crate::actor::HewActor,
    previous: *mut std::ffi::c_void,
}

impl Drop for CheckedInvocationBinding<'_> {
    fn drop(&mut self) {
        self.actor
            .checked_invocation
            .store(self.previous, std::sync::atomic::Ordering::Release);
    }
}

/// Lend the current terminal hook to activation-owned stop polling.
/// # Safety
/// The caller exclusively owns the activation and keeps both invocations live
/// until this binding is restored, before destroying the hook invocation.
pub(crate) unsafe fn bind_checked_invocation(
    actor: &crate::actor::HewActor,
    state: *mut crate::coro_state::HewCoroState,
) -> CheckedInvocationBinding<'_> {
    let previous = actor
        .checked_invocation
        .swap(state.cast(), std::sync::atomic::Ordering::AcqRel);
    CheckedInvocationBinding { actor, previous }
}

/// Whether a crash that another thread asks for would cancel what this
/// activation waits on: the handler's own wait, before any cancellation. What
/// cleanup waits on outlasts the crash.
pub(crate) fn crash_cuts_wait(actor: &crate::actor::HewActor) -> bool {
    let turn = actor
        .checked_invocation
        .load(std::sync::atomic::Ordering::Acquire);
    cleanup::handler_owns_turn(actor)
        // SAFETY: the running activation keeps its invocation state live.
        && !unsafe { crate::coro_state::cancel_requested(turn.cast()) }
}

/// Observe a latched terminal request while the current strict turn computes in
/// `running`, null when the code belongs to no invocation.
///
/// Only the turn's own code observes it. Cleanup finishes what it starts, and a
/// request it saw for the turn would still end a handler whose result is ready:
/// the turn answers for itself at its next safepoint or wait, if it has one.
///
/// # Safety
/// `running` is null or the live invocation this thread runs.
pub(crate) unsafe fn poll_turn_stop(running: *const crate::coro_state::HewCoroState) {
    // A supervised start installs its own carrier while the caller's turn
    // waits in init. Observe the same actor that registered the wait, even
    // inside that carrier. A task still owns its independent cancellation.
    let Some(actor) = crate::turn_wait::turn_actor() else {
        return;
    };
    // SAFETY: this is the activation owner, which pins the mailbox and the
    // checked invocation.
    if unsafe { turn_stop_requested(actor) && runs_turn_body(actor, running) } {
        // SAFETY: this is the activation owner, not an external stopper.
        unsafe {
            cancel_checked_turn(actor);
        }
    }
}

/// Whether `running` is the turn's own code, not its cleanup.
///
/// # Safety
/// The caller owns the activation, which keeps the checked invocation live, and
/// `running` is null or the live invocation this thread runs.
pub(crate) unsafe fn runs_turn_body(
    actor: &crate::actor::HewActor,
    running: *const crate::coro_state::HewCoroState,
) -> bool {
    if crate::turn_poll::suppressed() {
        return false;
    }
    let turn = checked_turn(actor);
    if running.is_null() || turn.is_null() || ptr::eq(running, turn) {
        return true;
    }
    // A terminal hook is a turn of its own, inside the actor's release.
    // SAFETY: both invocations are live.
    unsafe { (*running).execution().cleanup_level <= (*turn).execution().cleanup_level }
}

/// Record, as the code in `running` gives way at a safepoint, whether the turn
/// it runs for is in its cleanup.
///
/// # Safety
/// `running` is the live invocation this thread runs.
pub(crate) unsafe fn note_yield(running: *const crate::coro_state::HewCoroState) {
    let Some(actor) = crate::turn_wait::turn_actor() else {
        return;
    };
    // SAFETY: this is the activation owner, which pins the checked invocation.
    unsafe {
        if let Some(turn) = checked_turn(actor).as_ref() {
            let in_cleanup = !runs_turn_body(actor, running);
            turn.execution().yielded_in_cleanup.set(in_cleanup);
        }
    }
}

/// Whether the parked turn of `actor` gave way in its cleanup, so that it must
/// go on before it can be cancelled. A close has no waits: it parks only where
/// it gives way, and its wake comes at once.
///
/// # Safety
/// The caller owns the activation, which keeps the checked invocation live.
pub(crate) unsafe fn yielded_in_cleanup(actor: &crate::actor::HewActor) -> bool {
    // SAFETY: forwarded from the caller.
    unsafe { checked_turn(actor).as_ref() }
        .is_some_and(|turn| turn.execution().yielded_in_cleanup.get())
}

/// As [`yielded_in_cleanup`], for the resume that goes on with the cleanup.
///
/// # Safety
/// As [`yielded_in_cleanup`].
pub(crate) unsafe fn resume_in_cleanup(actor: &crate::actor::HewActor) -> bool {
    // SAFETY: forwarded from the caller.
    unsafe { checked_turn(actor).as_ref() }
        .is_some_and(|turn| turn.execution().yielded_in_cleanup.take())
}

fn checked_turn(actor: &crate::actor::HewActor) -> *const crate::coro_state::HewCoroState {
    actor
        .checked_invocation
        .load(std::sync::atomic::Ordering::Acquire)
        .cast()
}

/// Whether a poll of the running turn of `actor` would cancel it for a stop:
/// the actor runs, and a stop is asked of it, or a termination once its
/// terminal hooks run. A graceful stop admits terminal hooks; only forced
/// termination cancels them. Mandatory release callbacks retain their
/// independent ancestry.
///
/// # Safety
/// The caller owns the activation, which pins the mailbox.
pub(crate) unsafe fn turn_stop_requested(actor: &crate::actor::HewActor) -> bool {
    if actor.actor_state.load(std::sync::atomic::Ordering::Acquire)
        != crate::internal::types::HewActorState::Running as i32
    {
        return false;
    }
    let terminal_cleanup = actor
        .native
        .as_ref()
        .is_some_and(|native| native.cleanup.terminal_in_progress());
    // SAFETY: the caller's activation ownership pins the mailbox.
    unsafe {
        if terminal_cleanup {
            crate::mailbox::mailbox_terminate_requested(actor.mailbox.cast())
        } else {
            crate::mailbox::mailbox_stop_requested(actor.mailbox.cast())
        }
    }
}

/// Finish the process root after its source cleanup and child joins complete.
/// Queued actor work and supervisor decisions use the existing shutdown path.
#[no_mangle]
pub extern "C" fn hew_native_runtime_finish(source_status: i32) -> i32 {
    crate::program_end::request_if_root_failed();
    let shutdown_status = drain_to_quiescence();
    let status = if source_status != 0 {
        crate::platform::host_io::normalize_main_status(source_status)
    } else if shutdown_status != 0 {
        1
    } else {
        crate::exit_status::hew_runtime_exit_status()
    };
    if source_status == 0 && status != 0 {
        crate::crash::report_unrecovered_exit();
    }
    crate::output::flush();
    crate::test_report::finish(status);
    status
}

/// Run every actor to a stop and reclaim the runtime, returning a non-zero
/// status when shutdown itself failed.
///
/// Native processes use the shutdown phase machine. WASI drives the same
/// supervisor and actor terminal owners inline, then closes local admission
/// and verifies that all routes and teardown leases have drained.
fn drain_to_quiescence() -> i32 {
    crate::platform::executor::drain_to_quiescence()
}

/// Allocate a generated state or message wrapper with the native allocator.
/// Allocation failure has the same process-fatal policy as other value buffers.
#[no_mangle]
#[must_use]
pub extern "C" fn hew_actor_payload_alloc(size: usize) -> *mut std::ffi::c_void {
    crate::mem::buf_alloc(size) // ALLOCATOR-PAIRING: GlobalAlloc
}

/// Allocate an unpublished message wrapper, preserving the source on failure.
#[no_mangle]
#[must_use]
pub extern "C" fn hew_actor_payload_try_alloc(size: usize) -> *mut std::ffi::c_void {
    crate::mem::buf_try_alloc(size) // ALLOCATOR-PAIRING: GlobalAlloc
}

/// Release a wrapper handed out by [`hew_actor_payload_alloc`] or
/// [`hew_actor_payload_try_alloc`].
///
/// Generated code calls this to discard an actor's state wrapper when `init`
/// or `start` faults before the actor is published.
///
/// # Safety
///
/// `payload` must be null, or a live wrapper from the two allocators above.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_payload_free(payload: *mut std::ffi::c_void) {
    // SAFETY: caller guarantees the wrapper came from the payload allocator.
    unsafe { crate::mem::buf_free(payload) }; // ALLOCATOR-PAIRING: GlobalAlloc
}

/// A one-way submission's outcome as generated code reads it. `Accepted` and
/// `Discarded` both mean the destination owns the typed fields; every other
/// status leaves them with the caller.
#[repr(i32)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum HewSubmitStatus {
    /// A waiting submission found the mailbox still full.
    Pending = -1,
    Accepted = 0,
    Full = 1,
    Closed = 2,
    Oom = 3,
    /// The destination took and discarded the message under its declaration.
    Discarded = 4,
    /// A supervised role whose restart budget is spent took no message; the
    /// message stays with the caller. Generated role sends answer it before
    /// reaching the runtime.
    RoleSpent = 5,
    /// The runtime is shutting down and refused this root submission; the
    /// message stays with the caller.
    ShuttingDown = 6,
}

/// Non-waiting ingress retains the message on any refusal. Replacement
/// accepts it and only a declared incoming discard reports `Discarded`.
pub(crate) fn submission_status(outcome: crate::mailbox::SendOutcome) -> HewSubmitStatus {
    use crate::mailbox::SendOutcome;
    match outcome {
        SendOutcome::Enqueued | SendOutcome::Coalesced => HewSubmitStatus::Accepted,
        SendOutcome::Dropped => HewSubmitStatus::Discarded,
        SendOutcome::Failed | SendOutcome::WouldWait | SendOutcome::TransferPending => {
            HewSubmitStatus::Full
        }
        SendOutcome::Closed => HewSubmitStatus::Closed,
        SendOutcome::Oom => HewSubmitStatus::Oom,
        SendOutcome::ShuttingDown => HewSubmitStatus::ShuttingDown,
        SendOutcome::DroppedOld => {
            unreachable!("a `drop_old` coalesce fallback enqueues rather than reporting eviction")
        }
    }
}

/// Try to transfer a generated message wrapper into its exact destination,
/// answering a [`HewSubmitStatus`] without waiting for capacity.
///
/// # Safety
/// `caller` points to a live sender with its snapshot borrowed through this call.
/// `payload` is an unpublished malloc wrapper containing shallowly transferred
/// typed fields. Acceptance or discard consumes those fields; rejection frees
/// only the wrapper bytes, leaving the original typed message with the caller.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_submit_native(
    token: crate::lifetime::local_handles::HewLocalPidId,
    message: i32,
    payload: *mut std::ffi::c_void,
    size: usize,
    drop_payload: crate::mailbox::HewMsgEnvelopeDropFn,
    payload_release: Option<hew_cabi::value::HewValueReleaseStart>,
    caller: *const crate::actor_caller::HewSender,
    payload_layout: *const hew_cabi::value::HewValueLayout,
) -> i32 {
    // SAFETY: forwards the unpublished wrapper and typed ownership contract.
    unsafe {
        submit_native(
            token,
            message,
            payload,
            size,
            drop_payload,
            false,
            payload_release,
            *caller,
            payload_layout,
        )
    }
}

/// Submit an attachment close event after queued data without capacity refusal.
///
/// # Safety
/// `caller` points to a live sender with its snapshot borrowed through this call.
/// The wrapper is uniquely owned, with the same contract as native submission.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_submit_native_terminal(
    token: crate::lifetime::local_handles::HewLocalPidId,
    message: i32,
    payload: *mut std::ffi::c_void,
    size: usize,
    drop_payload: crate::mailbox::HewMsgEnvelopeDropFn,
    payload_release: Option<hew_cabi::value::HewValueReleaseStart>,
    caller: *const crate::actor_caller::HewSender,
    payload_layout: *const hew_cabi::value::HewValueLayout,
) -> i32 {
    // SAFETY: forwards the unpublished wrapper and typed ownership contract.
    unsafe {
        submit_native(
            token,
            message,
            payload,
            size,
            drop_payload,
            true,
            payload_release,
            *caller,
            payload_layout,
        )
    }
}

#[expect(
    clippy::too_many_arguments,
    reason = "complete compiler-private payload admission and cleanup contract"
)]
pub(crate) unsafe fn submit_native(
    token: crate::lifetime::local_handles::HewLocalPidId,
    message: i32,
    payload: *mut std::ffi::c_void,
    size: usize,
    drop_payload: crate::mailbox::HewMsgEnvelopeDropFn,
    terminal: bool,
    payload_release: Option<hew_cabi::value::HewValueReleaseStart>,
    caller: crate::actor_caller::HewSender,
    payload_layout: *const hew_cabi::value::HewValueLayout,
) -> i32 {
    if payload.is_null() {
        return HewSubmitStatus::Oom as i32;
    }
    // SAFETY: the wrapper is uniquely owned until the mailbox accepts it.
    let envelope =
        unsafe { crate::mailbox::hew_msg_envelope_new(payload, size, Some(drop_payload)) };
    if envelope.is_null() {
        // SAFETY: the source still owns all typed fields in the unpublished wrapper.
        unsafe {
            crate::mem::buf_free(payload); // ALLOCATOR-PAIRING: GlobalAlloc
        }
        return HewSubmitStatus::Oom as i32;
    }
    // SAFETY: attach the selected consuming callback before publication.
    unsafe {
        submit_native_envelope(
            token,
            message,
            envelope,
            terminal,
            payload_release,
            caller,
            payload_layout,
        )
    }
}

/// Inline-SBO variant of [`hew_actor_submit_native`] copying `size` bytes from
/// a caller stack wrapper directly into the envelope's inline buffer.
///
/// # Safety
/// `src` points to `size` initialized wrapper bytes live for this call.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_submit_native_inline(
    token: crate::lifetime::local_handles::HewLocalPidId,
    message: i32,
    src: *const std::ffi::c_void,
    size: usize,
    drop_payload: crate::mailbox::HewMsgEnvelopeDropFn,
    payload_release: Option<hew_cabi::value::HewValueReleaseStart>,
    caller: *const crate::actor_caller::HewSender,
    payload_layout: *const hew_cabi::value::HewValueLayout,
) -> i32 {
    // SAFETY: forwards the stack-wrapper borrow and typed ownership contract.
    unsafe {
        submit_native_inline(
            token,
            message,
            src,
            size,
            drop_payload,
            false,
            payload_release,
            *caller,
            payload_layout,
        )
    }
}

/// Inline-SBO variant of [`hew_actor_submit_native_terminal`].
///
/// # Safety
/// `src` points to `size` initialized wrapper bytes live for this call.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_submit_native_terminal_inline(
    token: crate::lifetime::local_handles::HewLocalPidId,
    message: i32,
    src: *const std::ffi::c_void,
    size: usize,
    drop_payload: crate::mailbox::HewMsgEnvelopeDropFn,
    payload_release: Option<hew_cabi::value::HewValueReleaseStart>,
    caller: *const crate::actor_caller::HewSender,
    payload_layout: *const hew_cabi::value::HewValueLayout,
) -> i32 {
    // SAFETY: forwards the stack-wrapper borrow and typed ownership contract.
    unsafe {
        submit_native_inline(
            token,
            message,
            src,
            size,
            drop_payload,
            true,
            payload_release,
            *caller,
            payload_layout,
        )
    }
}

#[expect(
    clippy::too_many_arguments,
    reason = "complete compiler-private payload admission and cleanup contract"
)]
unsafe fn submit_native_inline(
    token: crate::lifetime::local_handles::HewLocalPidId,
    message: i32,
    src: *const std::ffi::c_void,
    size: usize,
    drop_payload: crate::mailbox::HewMsgEnvelopeDropFn,
    terminal: bool,
    payload_release: Option<hew_cabi::value::HewValueReleaseStart>,
    caller: crate::actor_caller::HewSender,
    payload_layout: *const hew_cabi::value::HewValueLayout,
) -> i32 {
    if src.is_null() {
        return HewSubmitStatus::Oom as i32;
    }
    // SAFETY: copies `size` bytes synchronously from `src` into the envelope.
    let envelope =
        unsafe { crate::mailbox::hew_msg_envelope_new_inline(src, size, Some(drop_payload)) };
    if envelope.is_null() {
        return HewSubmitStatus::Oom as i32;
    }
    // SAFETY: envelope is uniquely owned by this submission attempt.
    unsafe {
        submit_native_envelope(
            token,
            message,
            envelope,
            terminal,
            payload_release,
            caller,
            payload_layout,
        )
    }
}

unsafe fn submit_native_envelope(
    token: crate::lifetime::local_handles::HewLocalPidId,
    message: i32,
    envelope: *mut crate::mailbox::HewMsgEnvelope,
    terminal: bool,
    payload_release: Option<hew_cabi::value::HewValueReleaseStart>,
    caller: crate::actor_caller::HewSender,
    payload_layout: *const hew_cabi::value::HewValueLayout,
) -> i32 {
    // SAFETY: attach the selected consuming callback before publication.
    unsafe {
        (*envelope).delivery = crate::call_metadata::DeliveryContext::capture(caller.metadata);
        (*envelope).release_start = payload_release;
        crate::cow_envelope::set_layout(envelope, payload_layout);
    };
    // SAFETY: the envelope is unpublished and transfers only on admission.
    let outcome = unsafe {
        if terminal {
            crate::actor::submit_native_terminal(token, message, envelope)
        } else {
            crate::actor::try_submit_native_envelope(token, message, envelope, caller.stamp)
        }
    };
    let status = match submission_status(outcome) {
        status @ (HewSubmitStatus::Accepted | HewSubmitStatus::Discarded) => return status as i32,
        status => status as i32,
    };
    // SAFETY: admission failed without publishing or aliasing. The source retains
    // the typed fields; discard only shallow wrapper/envelope storage.
    unsafe {
        crate::cow_envelope::discard_unpublished_shallow(envelope);
    }
    status
}

/// One pointer-sized owning slot in the opaque runtime execution context.
#[repr(transparent)]
#[derive(Debug)]
pub struct CheckedActorFault(*mut HewFault);

impl Default for CheckedActorFault {
    fn default() -> Self {
        Self(ptr::null_mut())
    }
}

impl CheckedActorFault {
    /// Transfer the current fault to the scheduler, leaving the slot empty.
    pub(crate) fn take(&mut self) -> Option<Box<HewFault>> {
        let fault = std::mem::replace(&mut self.0, ptr::null_mut());
        if fault.is_null() {
            None
        } else {
            // SAFETY: this slot owns the allocation and has relinquished it.
            Some(unsafe { Box::from_raw(fault) })
        }
    }
}

impl Drop for CheckedActorFault {
    fn drop(&mut self) {
        // Also release a fault if activation setup or lock teardown fails.
        drop(self.take());
    }
}

/// Transfer one checked handler fault into its current execution context.
///
/// # Safety
/// `ctx` must be the live, exclusively accessed dispatch context supplied to
/// this handler. `fault` must be a unique owner from the native fault API or
/// null. The caller relinquishes it, including on a secondary failure.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_dispatch_set_fault(
    ctx: *mut HewExecutionContext,
    fault: *mut HewFault,
) {
    // If a direct handler lazily opened a checked invocation during a stackful
    // poll or wait, retire it through `hew_actor_coro_finish` before storing
    // the fault on `ctx`.
    let published = crate::turn_poll::published_invocation();
    if !published.is_null() {
        // SAFETY: `ctx` is the live dispatch context supplied by the adapter.
        let actor = unsafe { (*ctx).actor };
        if !actor.is_null()
            // SAFETY: `ctx` retains its live actor for the dispatch.
            && unsafe { &*actor }
                .checked_invocation
                .load(std::sync::atomic::Ordering::Acquire)
                == published.cast()
        {
            crate::turn_poll::publish_invocation(ptr::null_mut());
            // SAFETY: `published` is this actor's live lazy invocation;
            // `hew_actor_coro_finish` clears `checked_invocation` and frees it
            // before re-entering `hew_actor_dispatch_set_fault`.
            unsafe { hew_actor_coro_finish(published, fault) };
            return;
        }
    }
    // SAFETY: the generated dispatch adapter supplies its live context.
    let ctx = unsafe { &mut *ctx };
    // SAFETY: the context slot and argument are distinct optional owners.
    ctx.checked_fault.0 = unsafe { crate::fault::hew_fault_combine(ctx.checked_fault.0, fault) };
}

pub(crate) enum DispatchFailure {
    Checked(Box<HewFault>),
    Unwind(Box<dyn std::any::Any + Send>),
}

/// Join the callback's continuation result with its owned checked completion.
///
/// # Safety
/// `ctx` must remain the exclusively accessed current activation context.
pub(crate) unsafe fn dispatch_result(
    ctx: *mut HewExecutionContext,
    outcome: std::thread::Result<*mut std::ffi::c_void>,
) -> Result<*mut std::ffi::c_void, DispatchFailure> {
    match outcome {
        Err(payload) => Err(DispatchFailure::Unwind(payload)),
        Ok(handle) => {
            // SAFETY: the callback returned and this activation owns the slot.
            let fault = unsafe { (*ctx).checked_fault.take() }.and_then(|fault| {
                // SAFETY: the returned dispatch context still owns this actor.
                unsafe { normalize_dispatch_completion(ctx, fault) }
            });
            match fault {
                None => Ok(handle),
                Some(fault) => {
                    if !handle.is_null() {
                        eprintln!("fatal: actor dispatch returned both a fault and a continuation");
                        std::process::abort();
                    }
                    Err(DispatchFailure::Checked(fault))
                }
            }
        }
    }
}

/// Complete a refused delivery after the wrapper has released its owned values.
/// Cleanup faults retain their ordinary actor-failure behaviour; a cleanup
/// fault that only records an expected stop leaves the refusal to the caller.
///
/// # Safety
/// The caller exclusively owns this installed activation and its fault.
pub(crate) unsafe fn normalize_dispatch_completion(
    ctx: *mut HewExecutionContext,
    fault: Box<HewFault>,
) -> Option<Box<HewFault>> {
    // SAFETY: this activation owns its actor. The turn may still end without a
    // fault, but it did not handle its message.
    if let Some(actor) = unsafe { (*ctx).actor.as_ref() } {
        actor.turn().edge.end(false);
    }
    if fault.code() != crate::fault::HEW_FAULT_REFUSED {
        // SAFETY: this activation owns its actor and fault.
        let fault = unsafe { normalize_stopped_turn((*ctx).actor, fault) };
        if fault.is_none() {
            // SAFETY: the context retains its current reply sender.
            unsafe { publish_unreplied_cancellation(ctx) };
        }
        return fault;
    }
    if let Some(fault) = fault.without_primary() {
        // SAFETY: this activation owns the remaining cleanup failure.
        if let Some(fault) = unsafe { normalize_stopped_turn((*ctx).actor, Box::new(fault)) } {
            return Some(fault);
        }
    }
    // SAFETY: the context retains its current reply sender until publication.
    let channel: *mut crate::reply_channel::HewReplyChannel =
        unsafe { (*ctx).reply_channel.cast() };
    if !channel.is_null() && !crate::activation::current_reply_channel_consumed_on(ctx) {
        // SAFETY: a refused wrapper never initialized a success reply. Publishing
        // the classified empty completion retires this one sender reference.
        unsafe {
            crate::reply_channel::hew_reply_channel_mark_failed(
                channel,
                crate::internal::types::HEW_REPLY_FAIL_REFUSED,
            );
            let _ = crate::reply_channel::hew_reply(channel, ptr::null_mut(), 0);
        }
    }
    // SAFETY: this activation exclusively owns the execution context.
    if let Some(stream) = unsafe { (*ctx).deferred_actor_stream.take() } {
        stream.finish_actor_stream_terminal(crate::internal::types::AskError::Refused, None);
    }
    None
}

/// Resolve the caller of a turn that a stop or shutdown cancelled before it
/// replied, whether it completes on resume after parking or without ever
/// parking, such as an accept refused because shutdown had already closed
/// listener admission. Without this, the ordinary return of a turn that never
/// parked would leave the caller waiting on a reply that never comes.
///
/// # Safety
/// `ctx` is the exclusively owned current activation context.
unsafe fn publish_unreplied_cancellation(ctx: *mut HewExecutionContext) {
    // SAFETY: the context retains its current reply sender until publication.
    let channel: *mut crate::reply_channel::HewReplyChannel =
        unsafe { (*ctx).reply_channel.cast() };
    if !channel.is_null() && !crate::activation::current_reply_channel_consumed_on(ctx) {
        // SAFETY: the turn never published; this retires its one sender reference.
        unsafe { crate::reply_channel::hew_reply_channel_publish_cancelled(channel) };
    }
    // SAFETY: this activation exclusively owns the execution context.
    if let Some(stream) = unsafe { (*ctx).deferred_actor_stream.take() } {
        stream.finish_actor_stream_terminal(crate::internal::types::AskError::ActorStopped, None);
    }
}

/// Remove an expected stop's cancellation after its checked source cleanup,
/// preserving any destructor failure carried as a secondary diagnostic.
///
/// # Safety
/// The caller owns the actor activation and this unique returned fault.
pub(crate) unsafe fn normalize_stopped_turn(
    actor: *mut crate::actor::HewActor,
    fault: Box<HewFault>,
) -> Option<Box<HewFault>> {
    if fault.code() != crate::fault::HEW_FAULT_CANCELLED
        || !(crate::fault::cancelled_by_shutdown(fault.code())
            // SAFETY: this activation owns the live actor and its mailbox.
            || unsafe { crate::mailbox::mailbox_stop_requested((*actor).mailbox.cast()) }
            // SAFETY: as above.
            || unsafe { crate::mailbox::mailbox_turn_cancelled((*actor).mailbox.cast()) })
    {
        return Some(fault);
    }
    // SAFETY: normalization consumes and returns unique optional fault owners.
    let fault = unsafe { crate::fault::hew_fault_finish_cleanup(Box::into_raw(fault)) };
    if fault.is_null() {
        None
    } else {
        // SAFETY: normalization returned one uniquely owned fault.
        Some(unsafe { Box::from_raw(fault) })
    }
}

/// Preserve the checked diagnostic when an unhandled actor fault reaches its
/// existing scheduler crash and supervisor boundary.
pub(crate) fn report_checked_failure(fault: &HewFault) -> i32 {
    // SAFETY: the returned fault remains owned during this reporting borrow.
    let _ = unsafe { crate::fault::hew_fault_report(fault) };
    fault.code()
}

/// Preserve a checked actor fault across cleanup and terminal observation.
pub(crate) fn report_actor_failure(actor: &crate::actor::HewActor, fault: HewFault) -> i32 {
    if let Some(native) = &actor.native {
        native.record_fault(fault)
    } else {
        report_checked_failure(&fault)
    }
}

/// Finish the matching native completion or legacy unwind cleanup boundary.
///
/// # Safety
/// This scheduler activation must exclusively own `actor` and its dispatch
/// cleanup scope; generated native code has already run its checked cleanup.
pub(crate) unsafe fn finish_dispatch_failure(
    actor: *mut crate::actor::HewActor,
    failure: DispatchFailure,
) -> i32 {
    match failure {
        DispatchFailure::Checked(fault) => {
            // SAFETY: the completed activation retains the exact incarnation.
            report_actor_failure(unsafe { &*actor }, *fault)
        }
        DispatchFailure::Unwind(payload) => {
            // SAFETY: this activation caught the unwind under its own context.
            unsafe { retire_unwound_turn(&*actor) };
            let code = payload
                .downcast_ref::<crate::actor::HewPanic>()
                .map_or(101, |panic| panic.code);
            crate::util::quarantine_panic_payload(payload);
            code
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::internal::types::HewActorState;
    use std::ffi::c_void;

    struct OwnedTestCoroState(*mut crate::coro_state::HewCoroState);

    impl std::ops::Deref for OwnedTestCoroState {
        type Target = crate::coro_state::HewCoroState;

        fn deref(&self) -> &Self::Target {
            // SAFETY: `OwnedTestCoroState` uniquely owns a live invocation until `Drop`.
            unsafe { &*self.0 }
        }
    }

    impl std::ops::DerefMut for OwnedTestCoroState {
        fn deref_mut(&mut self) -> &mut Self::Target {
            // SAFETY: `OwnedTestCoroState` uniquely owns a live invocation until `Drop`.
            unsafe { &mut *self.0 }
        }
    }

    impl Drop for OwnedTestCoroState {
        fn drop(&mut self) {
            // SAFETY: `self.0` was allocated by `hew_coro_state_new` and is owned uniquely.
            unsafe { crate::coro_state::hew_coro_state_free(self.0) };
        }
    }

    fn stream_invocation(
        core: Arc<crate::channel_core::ChannelCore>,
    ) -> (OwnedTestCoroState, Arc<crate::wake::blocking::Readiness>) {
        let (ready, waker) = crate::wake::blocking::Readiness::new();
        // SAFETY: the state retains this live waker descriptor.
        let state =
            unsafe { crate::coro_state::hew_coro_state_new(waker.descriptor(), ptr::null_mut()) };
        assert!(!state.is_null());
        let mut state = OwnedTestCoroState(state);
        assert!(state.bind_actor_stream(core));
        (state, ready)
    }

    #[test]
    fn actor_stream_close_cancels_only_its_bound_invocation() {
        let _guard = crate::runtime_test_guard();
        let core = Arc::new(crate::channel_core::ChannelCore::new(1));
        let (state, ready) = stream_invocation(Arc::clone(&core));

        core.close_stream();

        assert_eq!(
            // SAFETY: this test owns the live invocation throughout the query.
            unsafe { crate::coro_state::hew_coro_state_is_cancelled(&raw const *state) },
            1
        );
        assert!(ready.take_ready());
        let cancellation = crate::fault::hew_fault_new(crate::fault::HEW_FAULT_CANCELLED);
        assert!(normalize_actor_stream_cancellation(
            &state,
            // SAFETY: the freshly allocated fault has one owner, transferred here.
            unsafe { Box::from_raw(cancellation) },
            false,
            false,
        )
        .is_none());
    }

    #[test]
    fn actor_stream_close_keeps_cleanup_fault_and_obeys_stop_precedence() {
        let _guard = crate::runtime_test_guard();
        let core = Arc::new(crate::channel_core::ChannelCore::new(1));
        let (state, _ready) = stream_invocation(Arc::clone(&core));
        core.close_stream();
        // SAFETY: these two fresh fault owners are distinct and transferred.
        let combined = unsafe {
            crate::fault::hew_fault_combine(
                crate::fault::hew_fault_new(crate::fault::HEW_FAULT_CANCELLED),
                crate::fault::hew_fault_new(212),
            )
        };
        let preserved = normalize_actor_stream_cancellation(
            &state,
            // SAFETY: combine returned one unique fault owner, transferred here.
            unsafe { Box::from_raw(combined) },
            false,
            false,
        )
        .expect("cleanup failure survives stream cancellation");
        assert_eq!(preserved.code(), 212);

        let cancellation = crate::fault::hew_fault_new(crate::fault::HEW_FAULT_CANCELLED);
        let stopped = normalize_actor_stream_cancellation(
            &state,
            // SAFETY: the freshly allocated fault has one owner, transferred here.
            unsafe { Box::from_raw(cancellation) },
            false,
            true,
        )
        .expect("actor stop remains authoritative after reader close");
        assert_eq!(stopped.code(), crate::fault::HEW_FAULT_CANCELLED);
    }

    #[test]
    fn actor_stop_that_wins_before_stream_close_is_not_relabelled() {
        let _guard = crate::runtime_test_guard();
        let core = Arc::new(crate::channel_core::ChannelCore::new(1));
        let (state, _ready) = stream_invocation(Arc::clone(&core));
        // SAFETY: this test owns the live invocation; stop wins its token CAS.
        unsafe { crate::coro_state::hew_coro_state_cancel(&raw const *state) };
        core.close_stream();

        let cancellation = crate::fault::hew_fault_new(crate::fault::HEW_FAULT_CANCELLED);
        let preserved = normalize_actor_stream_cancellation(
            &state,
            // SAFETY: the freshly allocated fault has one owner, transferred here.
            unsafe { Box::from_raw(cancellation) },
            false,
            false,
        )
        .expect("the actor's earlier stop reason wins");
        assert_eq!(preserved.code(), crate::fault::HEW_FAULT_CANCELLED);
    }

    #[test]
    fn checked_waker_retains_incarnation_after_invocation_and_actor_replacement() {
        let _guard = crate::runtime_test_guard();
        let scheduler = crate::scheduler::NoWorkerSchedulerForTest::install();
        let actor = crate::test_actor::TrackedTestActor::install_parked();
        let mut context = HewExecutionContext {
            actor: actor.ptr(),
            ..HewExecutionContext::default()
        };
        let previous = crate::execution_context::set_current_context(&raw mut context);
        // SAFETY: the fixture owns the installed actor context and invocation.
        // The retained operation descriptor outlives both, as a late I/O wake can.
        let operation = unsafe {
            let state = hew_actor_coro_state_new();
            let operation =
                crate::wake::OwnedWaker::retain(&*crate::coro_state::hew_coro_state_waker(state));
            operation.wake();
            crate::test_actor::assert_woken(&scheduler, &actor, "checked handler");
            hew_actor_coro_finish(state, ptr::null_mut());
            operation
        };
        assert_eq!(
            crate::execution_context::set_current_context(previous),
            &raw mut context
        );
        actor.reincarnate_parked();
        operation.wake();
        crate::test_actor::assert_not_woken(&scheduler, &actor, "checked handler");
    }

    unsafe extern "C-unwind" fn checked_failure(
        ctx: *mut HewExecutionContext,
        state: *mut c_void,
        _message: i32,
        _data: *mut c_void,
        _size: usize,
        _borrow_mode: i32,
    ) -> *mut c_void {
        // SAFETY: the fixture supplies a live scalar state and dispatch context.
        unsafe {
            *state.cast::<i64>() = 7;
            hew_actor_dispatch_set_fault(ctx, crate::fault::hew_fault_new(202));
        }
        ptr::null_mut()
    }

    #[test]
    fn checked_dispatch_crashes_and_completes_its_reply_without_unwinding() {
        let _guard = crate::runtime_test_guard();
        let _scheduler = crate::scheduler::NoWorkerSchedulerForTest::install();
        let baseline = crate::reply_channel::active_channel_count();
        let channel = crate::reply_channel::hew_reply_channel_new();
        assert!(!channel.is_null());
        let mut state = 3_i64;
        let mut actor = crate::test_actor::stub_actor();
        actor.state = (&raw mut state).cast();
        actor.state_size = std::mem::size_of::<i64>();
        actor.dispatch = Some(checked_failure);
        // SAFETY: all allocations and both reply references remain live until
        // this single synchronous scheduler activation finishes.
        unsafe {
            let mailbox = crate::mailbox::hew_mailbox_new();
            assert!(!mailbox.is_null());
            actor.mailbox = mailbox.cast();
            crate::reply_channel::hew_reply_channel_retain(channel);
            assert_eq!(
                crate::mailbox::hew_mailbox_send_with_reply(
                    mailbox.cast(),
                    1,
                    ptr::null_mut(),
                    0,
                    channel.cast(),
                ),
                0
            );
            crate::scheduler::activate_actor_for_test(&raw mut actor);
            assert_eq!(
                actor.actor_state.load(Ordering::Acquire),
                crate::internal::types::HewActorState::Crashed as i32
            );
            assert_eq!(actor.error_code.load(Ordering::Acquire), 202);
            assert_eq!(state, 7);
            assert!(!actor.state_drop_consumed.load(Ordering::Acquire));
            assert_eq!(crate::reply_channel::ref_count_for_test(channel), 1);
            assert!(crate::reply_channel::hew_reply_channel_is_ready(channel));
            crate::reply_channel::hew_reply_channel_free(channel);
            crate::mailbox::hew_mailbox_free(mailbox);
        }
        assert_eq!(crate::reply_channel::active_channel_count(), baseline);
        assert!(crate::execution_context::current_context().is_null());
    }

    unsafe extern "C-unwind" fn unwound_with_open_invocation(
        ctx: *mut HewExecutionContext,
        _state: *mut c_void,
        _message: i32,
        _data: *mut c_void,
        _size: usize,
        _borrow_mode: i32,
    ) -> *mut c_void {
        // SAFETY: the activation installed this live context and its actor.
        unsafe {
            let invocation = hew_actor_coro_state_new();
            assert_eq!(
                (*(*ctx).actor).checked_invocation.load(Ordering::Acquire),
                invocation.cast()
            );
        }
        panic!("a trap that no generated frame caught");
    }

    unsafe extern "C-unwind" fn unwound_with_open_scope(
        ctx: *mut HewExecutionContext,
        state: *mut c_void,
        message: i32,
        data: *mut c_void,
        size: usize,
        borrow_mode: i32,
    ) -> *mut c_void {
        // SAFETY: the activation installed this live context and its actor.
        unsafe {
            crate::task_scope::checked::hew_checked_scope_new(ptr::null_mut());
            unwound_with_open_invocation(ctx, state, message, data, size, borrow_mode)
        }
    }

    fn run_one_turn(dispatch: crate::internal::types::HewDispatchFn, end: HewActorState) {
        let _guard = crate::runtime_test_guard();
        let _scheduler = crate::scheduler::NoWorkerSchedulerForTest::install();
        let mut state = 3_i64;
        let mut actor = crate::test_actor::stub_actor();
        actor.native = Some(NativeActor::default());
        actor.state = (&raw mut state).cast();
        actor.state_size = std::mem::size_of::<i64>();
        actor.dispatch = Some(dispatch);
        // SAFETY: the actor and its mailbox outlive this one synchronous
        // activation.
        unsafe {
            let mailbox = crate::mailbox::hew_mailbox_new();
            assert!(!mailbox.is_null());
            actor.mailbox = mailbox.cast();
            assert_eq!(
                crate::mailbox::hew_mailbox_send(mailbox, 1, ptr::null_mut(), 0),
                0
            );
            crate::scheduler::activate_actor_for_test(&raw mut actor);
            assert_eq!(actor.actor_state.load(Ordering::Acquire), end as i32);
            assert!(actor.checked_invocation.load(Ordering::Acquire).is_null());
            crate::mailbox::hew_mailbox_free(mailbox);
        }
        assert!(crate::execution_context::current_context().is_null());
        assert!(crate::turn_poll::published_invocation().is_null());
    }

    unsafe extern "C-unwind" fn direct_turn_whose_reply_waits(
        _ctx: *mut HewExecutionContext,
        _state: *mut c_void,
        _message: i32,
        _data: *mut c_void,
        _size: usize,
        _borrow_mode: i32,
    ) -> *mut c_void {
        let opened = ensure_direct_actor_invocation();
        assert!(!opened.is_null());
        // SAFETY: the activation installed this turn's context and actor.
        unsafe {
            let adopted = hew_actor_coro_state_new();
            assert_eq!(adopted, opened);
            hew_actor_coro_finish(adopted, ptr::null_mut());
        }
        ptr::null_mut()
    }

    /// Counterfactual: the reply opened a second invocation and leaked the one
    /// that the handler's wait had opened.
    #[test]
    fn waiting_reply_adopts_the_invocation_its_handler_opened() {
        run_one_turn(direct_turn_whose_reply_waits, HewActorState::Idle);
    }

    /// Counterfactual: the invocation stayed attached to the crashed actor, so
    /// waiting for the actor to finish stopping never completed.
    #[test]
    fn unwound_turn_leaves_no_open_invocation() {
        run_one_turn(unwound_with_open_invocation, HewActorState::Crashed);
    }

    /// Counterfactual: the actor's state was torn down under tasks that still
    /// ran, and they read their inputs from the freed stack.
    #[test]
    fn unwound_turn_with_an_open_task_scope_ends_the_program() {
        let name = "actor_native::tests::unwound_turn_with_an_open_task_scope_ends_the_program";
        if std::env::var("HEW_DEATH_TEST").is_ok_and(|value| value == name) {
            run_one_turn(unwound_with_open_scope, HewActorState::Crashed);
            return;
        }
        let run = std::process::Command::new(std::env::current_exe().unwrap())
            .args([name, "--exact", "--nocapture", "--test-threads=1"])
            .env("HEW_DEATH_TEST", name)
            .output()
            .unwrap();
        let stderr = String::from_utf8_lossy(&run.stderr);
        assert!(!run.status.success(), "{stderr}");
        assert!(stderr.contains("whose tasks may still run"), "{stderr}");
    }

    unsafe extern "C-unwind" fn cancelled_by_shutdown_before_reply(
        ctx: *mut HewExecutionContext,
        _state: *mut c_void,
        _message: i32,
        _data: *mut c_void,
        _size: usize,
        _borrow_mode: i32,
    ) -> *mut c_void {
        // A wait refused because shutdown already began: the turn takes its
        // cancellation edge without parking and never reaches its reply.
        // SAFETY: the fixture supplies a live dispatch context.
        unsafe {
            hew_actor_dispatch_set_fault(
                ctx,
                crate::fault::hew_fault_new(crate::fault::HEW_FAULT_CANCELLED),
            );
        }
        ptr::null_mut()
    }

    /// Counterfactual: the normalized stop cancellation completed the turn as
    /// an ordinary return, which drops an unconsumed reply, so the caller of a
    /// handler cancelled before it parked waited forever.
    #[test]
    fn shutdown_cancellation_before_park_resolves_its_caller() {
        let _guard = crate::runtime_test_guard();
        let _scheduler = crate::scheduler::NoWorkerSchedulerForTest::install();
        crate::runtime::rt_current()
            .shutdown_phase
            .store(crate::shutdown::PHASE_DRAIN, Ordering::Release);
        let baseline = crate::reply_channel::active_channel_count();
        let channel = crate::reply_channel::hew_reply_channel_new();
        assert!(!channel.is_null());
        let mut state = 3_i64;
        let mut actor = crate::test_actor::stub_actor();
        actor.state = (&raw mut state).cast();
        actor.state_size = std::mem::size_of::<i64>();
        actor.dispatch = Some(cancelled_by_shutdown_before_reply);
        let to = ptr::from_ref(&state) as usize;
        actor.turn().edge.begin(
            crate::edges::Sent::at(100),
            crate::actor_caller::HewCallerStamp::default(),
            to,
            1,
            150,
        );
        // SAFETY: all allocations and both reply references remain live until
        // this single synchronous scheduler activation finishes.
        unsafe {
            let mailbox = crate::mailbox::hew_mailbox_new();
            assert!(!mailbox.is_null());
            actor.mailbox = mailbox.cast();
            crate::reply_channel::hew_reply_channel_retain(channel);
            assert_eq!(
                crate::mailbox::hew_mailbox_send_with_reply(
                    mailbox.cast(),
                    1,
                    ptr::null_mut(),
                    0,
                    channel.cast(),
                ),
                0
            );
            crate::scheduler::activate_actor_for_test(&raw mut actor);
            assert_ne!(
                actor.actor_state.load(Ordering::Acquire),
                crate::internal::types::HewActorState::Crashed as i32,
                "an expected shutdown cancellation is not a crash"
            );
            assert_eq!(crate::reply_channel::ref_count_for_test(channel), 1);
            assert!(crate::reply_channel::hew_reply_channel_is_ready(channel));
            assert_eq!(
                crate::reply_channel::hew_reply_channel_failure_kind(channel),
                crate::internal::types::HEW_REPLY_FAIL_CANCELLED
            );
            crate::reply_channel::hew_reply_channel_free(channel);
            crate::mailbox::hew_mailbox_free(mailbox);
        }
        let edges = crate::edges::snapshot();
        let (_, counts) = edges.iter().find(|(key, _)| key.to == to).unwrap();
        assert_eq!((counts.failed, counts.handled.count()), (1, 0));
        assert_eq!(crate::reply_channel::active_channel_count(), baseline);
        assert!(crate::execution_context::current_context().is_null());
    }

    unsafe extern "C-unwind" fn refused_with_shutdown_cleanup(
        ctx: *mut HewExecutionContext,
        _state: *mut c_void,
        _message: i32,
        _data: *mut c_void,
        _size: usize,
        _borrow_mode: i32,
    ) -> *mut c_void {
        // A refused delivery whose argument cleanup observed the shutdown's
        // cancellation: the refusal carries it as its only cleanup diagnostic.
        // SAFETY: the fixture supplies a live dispatch context and transfers
        // two distinct fresh fault owners.
        unsafe {
            hew_actor_dispatch_set_fault(
                ctx,
                crate::fault::hew_fault_combine(
                    crate::fault::hew_fault_new(crate::fault::HEW_FAULT_REFUSED),
                    crate::fault::hew_fault_new(crate::fault::HEW_FAULT_CANCELLED),
                ),
            );
        }
        ptr::null_mut()
    }

    /// Counterfactual: normalizing the expected cleanup cancellation completed
    /// the refused turn as an ordinary return, which publishes nothing, so its
    /// caller waited forever.
    #[test]
    fn refused_turn_with_expected_cleanup_cancellation_resolves_its_caller() {
        let _guard = crate::runtime_test_guard();
        let _scheduler = crate::scheduler::NoWorkerSchedulerForTest::install();
        crate::runtime::rt_current()
            .shutdown_phase
            .store(crate::shutdown::PHASE_DRAIN, Ordering::Release);
        let baseline = crate::reply_channel::active_channel_count();
        let channel = crate::reply_channel::hew_reply_channel_new();
        assert!(!channel.is_null());
        let mut state = 3_i64;
        let mut actor = crate::test_actor::stub_actor();
        actor.state = (&raw mut state).cast();
        actor.state_size = std::mem::size_of::<i64>();
        actor.dispatch = Some(refused_with_shutdown_cleanup);
        // SAFETY: all allocations and both reply references remain live until
        // this single synchronous scheduler activation finishes.
        unsafe {
            let mailbox = crate::mailbox::hew_mailbox_new();
            assert!(!mailbox.is_null());
            actor.mailbox = mailbox.cast();
            crate::reply_channel::hew_reply_channel_retain(channel);
            assert_eq!(
                crate::mailbox::hew_mailbox_send_with_reply(
                    mailbox.cast(),
                    1,
                    ptr::null_mut(),
                    0,
                    channel.cast(),
                ),
                0
            );
            crate::scheduler::activate_actor_for_test(&raw mut actor);
            assert_ne!(
                actor.actor_state.load(Ordering::Acquire),
                crate::internal::types::HewActorState::Crashed as i32,
                "an expected cleanup cancellation is not a crash"
            );
            assert_eq!(crate::reply_channel::ref_count_for_test(channel), 1);
            assert!(crate::reply_channel::hew_reply_channel_is_ready(channel));
            assert_eq!(
                crate::reply_channel::hew_reply_channel_failure_kind(channel),
                crate::internal::types::HEW_REPLY_FAIL_REFUSED
            );
            crate::reply_channel::hew_reply_channel_free(channel);
            crate::mailbox::hew_mailbox_free(mailbox);
        }
        assert_eq!(crate::reply_channel::active_channel_count(), baseline);
        assert!(crate::execution_context::current_context().is_null());
    }

    unsafe extern "C-unwind" fn checked_resume(frame: *mut c_void) {
        // SAFETY: the scheduler owns this live scratch frame and installs the
        // resumed actor's context before invoking its continuation.
        unsafe {
            let frame = &mut *frame.cast::<crate::coro_exec::test_support::ScratchFrame>();
            frame.resumes.fetch_add(1, Ordering::AcqRel);
            frame.resume = None;
            let context = crate::execution_context::current_context();
            *(*context).actor.as_ref().unwrap().state.cast::<i64>() = 7;
            hew_actor_dispatch_set_fault(context, crate::fault::hew_fault_new(202));
        }
    }

    #[test]
    fn checked_resume_crashes_and_retires_reply_after_normal_frame_cleanup() {
        let _guard = crate::runtime_test_guard();
        let _scheduler = crate::scheduler::NoWorkerSchedulerForTest::install();
        let baseline = crate::reply_channel::active_channel_count();
        let channel = crate::reply_channel::hew_reply_channel_new();
        assert!(!channel.is_null());
        let mut state = 3_i64;
        let mut actor = crate::test_actor::stub_actor();
        let mut frame = crate::coro_exec::test_support::ScratchFrameOwner::new(1);
        frame.resume = Some(checked_resume);
        actor.state = (&raw mut state).cast();
        actor.state_size = std::mem::size_of::<i64>();
        actor
            .suspended_cont
            .store(frame.handle(), Ordering::Release);
        actor.cont_tag.store(
            crate::internal::types::ContTag::Parked as i32,
            Ordering::Release,
        );
        actor.actor_state.store(
            crate::internal::types::HewActorState::Runnable as i32,
            Ordering::Release,
        );
        // SAFETY: the fixture owns the frame and mailbox, and transfers one
        // retained reply reference to the parked actor before resuming it.
        unsafe {
            let mailbox = crate::mailbox::hew_mailbox_new();
            assert!(!mailbox.is_null());
            actor.mailbox = mailbox.cast();
            crate::reply_channel::hew_reply_channel_retain(channel);
            actor
                .suspended_reply_channel
                .store(channel.cast(), Ordering::Release);
            crate::scheduler::activate_actor_for_test(&raw mut actor);
            assert_eq!(
                actor.actor_state.load(Ordering::Acquire),
                crate::internal::types::HewActorState::Crashed as i32
            );
            assert_eq!(actor.error_code.load(Ordering::Acquire), 202);
            assert_eq!(state, 7);
            assert!(!actor.state_drop_consumed.load(Ordering::Acquire));
            assert_eq!(frame.resumes.load(Ordering::Acquire), 1);
            assert_eq!(frame.destroyed.load(Ordering::Acquire), 1);
            assert!(frame.heap_guard.load(Ordering::Acquire).is_null());
            assert!(actor.suspended_cont.load(Ordering::Acquire).is_null());
            assert!(actor
                .suspended_reply_channel
                .load(Ordering::Acquire)
                .is_null());
            assert_eq!(crate::reply_channel::ref_count_for_test(channel), 1);
            assert_eq!(
                crate::reply_channel::hew_reply_channel_failure_kind(channel),
                crate::internal::types::HEW_REPLY_FAIL_HANDLER_TRAPPED
            );
            assert!(crate::reply_channel::hew_reply_channel_is_ready(channel));
            crate::reply_channel::hew_reply_channel_free(channel);
            crate::mailbox::hew_mailbox_free(mailbox);
        }
        assert_eq!(crate::reply_channel::active_channel_count(), baseline);
        assert!(crate::execution_context::current_context().is_null());
    }

    unsafe extern "C-unwind" fn resume_checked_cleanup(frame: *mut c_void) {
        // SAFETY: the fixture's scheduler owns this scratch frame and installs
        // its actor context. The first cleanup poll deliberately stays pending.
        unsafe {
            let frame = &mut *frame.cast::<crate::coro_exec::test_support::ScratchFrame>();
            let actor = &*(*crate::execution_context::current_context()).actor;
            let state = actor.checked_invocation.load(Ordering::Acquire).cast();
            assert_eq!(crate::coro_state::hew_coro_state_is_cancelled(state), 1);
            if frame.resumes.fetch_add(1, Ordering::AcqRel) == 1 {
                crate::coro_state::hew_coro_state_publish(
                    state,
                    crate::coro_state::CoroStatus::Cancelled as i32,
                );
                hew_actor_coro_finish(state, ptr::null_mut());
                frame.resume = None;
            }
        }
    }

    #[test]
    fn checked_stop_keeps_turn_until_pending_cleanup_finishes() {
        let _guard = crate::runtime_test_guard();
        let _scheduler = crate::scheduler::NoWorkerSchedulerForTest::install();
        let (_, waker) = crate::wake::blocking::Readiness::new();
        let mut actor = crate::test_actor::stub_actor();
        let mut frame = crate::coro_exec::test_support::ScratchFrameOwner::new(1);
        frame.resume = Some(resume_checked_cleanup);
        // SAFETY: all fixture resources remain locally owned until scheduler
        // completion; the frame relinquishes its state on its terminal poll.
        unsafe {
            let state = crate::coro_state::hew_coro_state_new(waker.descriptor(), ptr::null_mut());
            actor
                .checked_invocation
                .store(state.cast(), Ordering::Release);
            actor
                .suspended_cont
                .store(frame.handle(), Ordering::Release);
            actor.cont_tag.store(
                crate::internal::types::ContTag::Parked as i32,
                Ordering::Release,
            );
            actor.actor_state.store(
                crate::internal::types::HewActorState::Runnable as i32,
                Ordering::Release,
            );
            let mailbox = crate::mailbox::hew_mailbox_new();
            actor.mailbox = mailbox.cast();
            crate::mailbox::mailbox_close(mailbox);
            crate::mailbox::mailbox_request_stop(mailbox);
            crate::scheduler::activate_actor_for_test(&raw mut actor);
            assert_eq!(frame.resumes.load(Ordering::Acquire), 1);
            assert_eq!(frame.destroyed.load(Ordering::Acquire), 0);
            assert_eq!(
                actor.actor_state.load(Ordering::Acquire),
                crate::internal::types::HewActorState::Suspended as i32
            );
            assert!(!actor.checked_invocation.load(Ordering::Acquire).is_null());
            actor.actor_state.store(
                crate::internal::types::HewActorState::Runnable as i32,
                Ordering::Release,
            );
            crate::scheduler::activate_actor_for_test(&raw mut actor);
            assert_eq!(frame.resumes.load(Ordering::Acquire), 2);
            assert_eq!(frame.destroyed.load(Ordering::Acquire), 1);
            assert_eq!(
                actor.actor_state.load(Ordering::Acquire),
                crate::internal::types::HewActorState::Stopped as i32
            );
            assert!(actor.checked_invocation.load(Ordering::Acquire).is_null());
            assert!(actor.suspended_cont.load(Ordering::Acquire).is_null());
            crate::mailbox::hew_mailbox_free(mailbox);
        }
    }

    #[derive(Clone, Copy, Default)]
    struct ExternalTrapHooks {
        calls: usize,
        drops: usize,
    }

    unsafe extern "C" fn external_trap_hook(
        context: *mut c_void,
        _fault: *mut *mut c_void,
        invocation: *mut c_void,
    ) -> *mut c_void {
        // SAFETY: terminal cleanup retains the context and initialized state.
        let context = unsafe { &mut *context.cast::<super::HewNativeCrashContext>() };
        // SAFETY: the fixture lends this exact scalar record until hook drain.
        let state = unsafe { &mut *context.state.cast::<ExternalTrapHooks>() };
        assert_eq!(context.kind, crate::internal::types::CrashKind::Crashed);
        assert_eq!(crate::actor_caller::current_stage(), None);
        assert_eq!(
            // SAFETY: the hook retains its origin snapshot throughout the call.
            unsafe { crate::failure_snapshot::hew_failure_snapshot_stage(context.failure) },
            1
        );
        assert_eq!(state.calls, 0);
        assert_eq!(state.drops, 0);
        // SAFETY: the context retains its failure through the hook.
        let message =
            unsafe { crate::failure_snapshot::hew_failure_snapshot_message(context.failure) };
        // SAFETY: the accessor returns one managed string owner.
        assert!(!unsafe { hew_cabi::string::string_as_str(message) }.is_empty());
        // SAFETY: release that owner after the read.
        unsafe { hew_cabi::string::string_release(message) };
        state.calls += 1;
        context.action = crate::supervisor::CRASH_ACTION_GIVE_UP;
        // SAFETY: this synchronous callback owns its supplied invocation.
        unsafe { crate::coro_state::hew_coro_state_finish(invocation.cast(), 0) };
        ptr::null_mut()
    }

    unsafe extern "C" fn external_trap_state_drop(state: *mut c_void) {
        // SAFETY: the fixture keeps this initialized state live through terminal cleanup.
        let state = unsafe { &mut *state.cast::<ExternalTrapHooks>() };
        assert_eq!(state.calls, 1);
        assert_eq!(state.drops, 0);
        state.drops += 1;
    }

    /// The request lands after the activation looked for one and before it
    /// goes idle, so the requester sees a running actor and wakes nobody.
    #[test]
    fn external_trap_beside_an_actor_going_idle_still_crashes() {
        fn trap_running_actor(actor: *mut crate::actor::HewActor) {
            // SAFETY: the hook runs inside the activation that owns the actor.
            unsafe { crate::actor::trap_live_actor(actor, 91) };
        }
        struct ClearHook;
        impl Drop for ClearHook {
            fn drop(&mut self) {
                crate::activation::ACTIVATE_PRE_REENQUEUE_HOOK.access(|hook| *hook = None);
            }
        }

        let _guard = crate::runtime_test_guard();
        let _scheduler = crate::scheduler::NoWorkerSchedulerForTest::install();
        let mut actor = crate::test_actor::stub_actor();
        actor.native = Some(super::NativeActor::default());
        actor.actor_state.store(
            crate::internal::types::HewActorState::Runnable as i32,
            Ordering::Release,
        );
        // SAFETY: this fixture exclusively owns its actor and mailbox.
        unsafe {
            let mailbox = crate::mailbox::hew_mailbox_new();
            actor.mailbox = mailbox.cast();
            let _clear = ClearHook;
            crate::activation::ACTIVATE_PRE_REENQUEUE_HOOK
                .access(|hook| *hook = Some(trap_running_actor));

            crate::scheduler::activate_actor_for_test(&raw mut actor);
            assert_eq!(
                actor.actor_state.load(Ordering::Acquire),
                crate::internal::types::HewActorState::Runnable as i32,
                "nobody is left to publish the crash"
            );
            crate::scheduler::activate_actor_for_test(&raw mut actor);
            assert_eq!(
                actor.actor_state.load(Ordering::Acquire),
                crate::internal::types::HewActorState::Crashed as i32,
                "the crash was recorded as a clean stop"
            );
            assert_eq!(actor.error_code.load(Ordering::Acquire), 91);
            // The queued turns refer to the actor.
            crate::scheduler::release_queue_for_test();
            crate::mailbox::hew_mailbox_free(mailbox);
        }
    }

    #[test]
    fn external_trap_drains_a_parked_checked_turn_before_crashing() {
        let _guard = crate::runtime_test_guard();
        let _scheduler = crate::scheduler::NoWorkerSchedulerForTest::install();
        let (_, waker) = crate::wake::blocking::Readiness::new();
        let mut actor = crate::test_actor::stub_actor();
        let mut hooks = ExternalTrapHooks::default();
        actor.state = (&raw mut hooks).cast();
        actor.state_drop_fn = Some(external_trap_state_drop);
        actor.state_size = std::mem::size_of::<ExternalTrapHooks>();
        actor.native = Some(super::NativeActor::with_crash(Some(external_trap_hook)));

        let mut frame = crate::coro_exec::test_support::ScratchFrameOwner::new(1);
        frame.resume = Some(resume_checked_cleanup);
        // SAFETY: this fixture exclusively owns its actor, invocation, frame,
        // and mailbox until the checked cancellation has completed.
        unsafe {
            let state = crate::coro_state::hew_coro_state_new(waker.descriptor(), ptr::null_mut());
            actor
                .checked_invocation
                .store(state.cast(), Ordering::Release);
            actor
                .suspended_cont
                .store(frame.handle(), Ordering::Release);
            actor.cont_tag.store(
                crate::internal::types::ContTag::Parked as i32,
                Ordering::Release,
            );
            actor.actor_state.store(
                crate::internal::types::HewActorState::Suspended as i32,
                Ordering::Release,
            );
            let mailbox = crate::mailbox::hew_mailbox_new();
            actor.mailbox = mailbox.cast();

            actor
                .native
                .as_ref()
                .unwrap()
                .turn
                .delivery
                .set(Some(crate::actor_caller::DeliveryStage::In));
            crate::actor::trap_live_actor(&raw mut actor, 91);
            assert_eq!(
                actor.actor_state.load(Ordering::Acquire),
                crate::internal::types::HewActorState::Runnable as i32,
                "the external trap defers terminal publication until cleanup"
            );
            assert_eq!(actor.external_trap.code(), Some(91));

            crate::scheduler::activate_actor_for_test(&raw mut actor);
            assert_eq!(frame.resumes.load(Ordering::Acquire), 1);
            assert_eq!(
                actor.actor_state.load(Ordering::Acquire),
                crate::internal::types::HewActorState::Suspended as i32,
                "the first cancellation poll remains live"
            );
            assert!(!actor.checked_invocation.load(Ordering::Acquire).is_null());
            assert_eq!((hooks.calls, hooks.drops), (0, 0));
            assert_eq!(
                actor
                    .native
                    .as_ref()
                    .and_then(|native| native.completion.answer.get().copied()),
                None
            );

            actor.actor_state.store(
                crate::internal::types::HewActorState::Runnable as i32,
                Ordering::Release,
            );
            crate::scheduler::activate_actor_for_test(&raw mut actor);
            assert_eq!(frame.resumes.load(Ordering::Acquire), 2);
            assert_eq!(frame.destroyed.load(Ordering::Acquire), 1);
            assert_eq!((hooks.calls, hooks.drops), (0, 0));
            crate::scheduler::activate_actor_for_test(&raw mut actor);
            assert_eq!(
                actor.actor_state.load(Ordering::Acquire),
                crate::internal::types::HewActorState::Crashed as i32,
                "terminal cleanup publishes the original crash after its hook"
            );
            assert_eq!(actor.error_code.load(Ordering::Acquire), 91);
            assert!(actor.checked_invocation.load(Ordering::Acquire).is_null());
            assert!(actor.suspended_cont.load(Ordering::Acquire).is_null());
            assert_eq!(actor.external_trap.code(), None);
            assert_eq!((hooks.calls, hooks.drops), (1, 1));
            assert_eq!(
                actor
                    .native
                    .as_ref()
                    .and_then(|native| native.completion.answer.get().copied()),
                Some(crate::supervision::Answer::GiveUp)
            );
            super::finish_native_terminal(&actor);
            assert_eq!((hooks.calls, hooks.drops), (1, 1));
            // The queued turns refer to the actor.
            crate::scheduler::release_queue_for_test();
            crate::mailbox::hew_mailbox_free(mailbox);
        }
    }
}
