//! Drive a process root task using the shared continuation and wake substrate.
//! Scheduler startup, actor draining and shutdown belong to the process entry.

use crate::cancel_token::{
    hew_cancel_token_new_child, hew_cancel_token_release, HewCancellationToken,
};
use crate::coro_state::{
    hew_coro_state_free, hew_coro_state_new, hew_coro_state_status, CoroStatus, HewCoroState,
};
use crate::execution_context::{current_context, set_current_context, HewExecutionContext};
use crate::fault::HewFault;
use crate::wake::blocking::Readiness;
use crate::wake::HewWaker;
use std::ffi::c_void;

mod poll;
pub(crate) use poll::poll_root;

/// Whether the running code is a process root task's own body, which this
/// thread resumes directly: no scheduler worker is needed to wake it.
pub(crate) fn current_context_is_process_root() -> bool {
    let context = current_context();
    !context.is_null() && crate::turn_poll::current_root_context() == context
}

/// Whether the running code is a process root's own body, or what that body
/// drives on its thread in a context of its own, such as a generator.
pub(crate) fn runs_in_process_root_body() -> bool {
    let root = crate::turn_poll::current_root_context();
    let mut current = current_context();
    while !root.is_null() && !current.is_null() {
        if current == root {
            return true;
        }
        // SAFETY: the installed context, and each one it replaced, is live
        // until its matching restore.
        current = unsafe { (*current).prev_context };
    }
    false
}

/// Whether the running code belongs to a process root and not to an actor's
/// turn: the root's body, a task, or what either one drives in a context of
/// its own, such as a generator. The caller has ruled out accepted work.
pub(crate) fn current_work_is_process_roots() -> bool {
    let root = crate::turn_poll::current_root_context();
    let mut current = current_context();
    while !current.is_null() {
        // SAFETY: the installed context, and each one it replaced, is live
        // until its matching restore.
        let context = unsafe { &*current };
        if current == root || !context.task_scope.is_null() {
            return true;
        }
        current = context.prev_context;
    }
    false
}

/// Run `body` as the body of a process root task on this thread.
#[cfg(test)]
pub(crate) fn as_process_root_for_test<R>(body: impl FnOnce() -> R) -> R {
    let mut context = HewExecutionContext::default();
    let previous = set_current_context(&raw mut context);
    let enclosing_root = crate::turn_poll::replace_root_context(&raw mut context);
    let result = body();
    let _ = crate::turn_poll::replace_root_context(enclosing_root);
    let _ = set_current_context(previous);
    result
}

/// A generated adapter invokes the exact typed main body. Synchronous bodies
/// publish their checked outcome and return null; resumable bodies return the
/// actual LLVM continuation, including when they completed during the ramp.
pub type HewRootStart = unsafe extern "C" fn(
    *mut c_void,
    *mut c_void,
    *mut *mut HewFault,
    *mut HewCoroState,
) -> *mut c_void;

/// Stable execution storage for a root or host invocation. Each entry restores
/// the surrounding thread context before returning to its driver.
#[derive(Debug)]
pub(crate) struct RootExecution {
    context: HewExecutionContext,
    state: *mut HewCoroState,
    token: *mut HewCancellationToken,
}

impl RootExecution {
    /// # Safety
    /// The wake descriptor obeys its retained-callback lifetime contract.
    /// Destroy every child frame and operation before dropping this execution.
    pub(crate) unsafe fn new(waker: &HewWaker) -> Self {
        let previous = current_context();
        let parent_token = if previous.is_null() {
            std::ptr::null_mut()
        } else {
            // SAFETY: the enclosing invocation remains live during construction.
            unsafe { (*previous).cancel_token }
        };
        // SAFETY: the optional parent token is borrowed from that live context.
        let token = unsafe { hew_cancel_token_new_child(parent_token) };
        let context = HewExecutionContext {
            cancel_token: token,
            ..HewExecutionContext::default()
        };
        // SAFETY: this execution owns its token and retains the wake descriptor.
        let state = unsafe { hew_coro_state_new(waker, token) };
        // SAFETY: this execution owns the fresh state, and nothing has read it.
        unsafe {
            let execution = (*state).execution_mut();
            execution.cleanup_level = crate::turn_poll::cleanup_level();
            if previous.is_null() {
                execution.value_owner = crate::owned_value_budget::ValueOwner::for_root();
            }
        }
        Self {
            context,
            state,
            token,
        }
    }

    /// Enter for one start, resume or cleanup poll. No reference to the thread's
    /// enclosing context is kept while control is back in the host event loop.
    pub(crate) fn enter<R>(&mut self, run: impl FnOnce(*mut HewCoroState) -> R) -> R {
        struct RestoreContext {
            previous: *mut HewExecutionContext,
            enclosing_root: *mut HewExecutionContext,
        }
        impl Drop for RestoreContext {
            fn drop(&mut self) {
                let _ = crate::turn_poll::replace_root_context(self.enclosing_root);
                let _installed = set_current_context(self.previous);
            }
        }
        let previous = current_context();
        self.context.prev_context = previous;
        let context = &raw mut self.context;
        let _previous = set_current_context(context);
        let enclosing_root = crate::turn_poll::replace_root_context(context);
        let restore = RestoreContext {
            previous,
            enclosing_root,
        };
        let result = run(self.state);
        drop(restore);
        self.context.prev_context = std::ptr::null_mut();
        result
    }

    pub(crate) fn pending(&self) -> bool {
        // SAFETY: this execution owns its live invocation record.
        (unsafe { hew_coro_state_status(self.state) }) == CoroStatus::Pending as i32
    }

    pub(crate) fn cancel(&self) {
        if self.pending() {
            // SAFETY: this execution owns the ancestor token and its child state.
            // Cancelling the ancestor also covers work launched from its carrier.
            unsafe {
                crate::cancel_token::hew_cancel_token_cancel(
                    self.token,
                    crate::fault::HEW_FAULT_CANCELLED,
                );
                crate::coro_state::hew_coro_state_cancel(self.state);
            }
        }
    }
}

impl Drop for RootExecution {
    fn drop(&mut self) {
        // SAFETY: the driver destroys every frame and operation before dropping
        // this execution storage, just as at the synchronous root boundary.
        unsafe {
            hew_coro_state_free(self.state);
            hew_cancel_token_release(self.token);
        }
    }
}

/// Run one checked root task on the process thread. It installs a task context,
/// retains the parent cancellation ancestry, and restores the previous context
/// after typed completion and frame destruction. It never starts a scheduler.
///
/// # Safety
/// `start` must obey [`HewRootStart`]'s generated adapter contract and never
/// unwind. `result_out` must have the exact main return layout (or be null for
/// unit); `fault_out` must be a writable pointer slot. Output storage stays live
/// until this call returns. This function must not run on an actor worker.
#[no_mangle]
pub unsafe extern "C" fn hew_coro_run_root(
    start: HewRootStart,
    arguments: *mut c_void,
    result_out: *mut c_void,
    fault_out: *mut *mut HewFault,
) -> i32 {
    // A program with no actors never starts the scheduler, so the process
    // thread's first root is where its faults become reportable.
    crate::platform::executor::init_root_crash_handling();
    // SAFETY: the root closure drains and destroys its frame before returning.
    unsafe {
        with_root_invocation(|state, readiness| {
            drive_root(start, arguments, result_out, fault_out, state, readiness)
        })
    }
}

/// Run a hook body, such as an authored `clone`, to its end from code that
/// cannot suspend. A hook never waits, so a body that suspends has only yielded
/// at a poll and is resumed at once. It belongs to the invocation that is
/// running on this thread, whose cancellation its polls observe.
///
/// Nothing else runs meanwhile. The caller is in the middle of a copy, which
/// another actor on this thread must not enter.
///
/// # Safety
/// `start`, `arguments` and both outputs obey [`hew_coro_run_root`]'s contract.
#[no_mangle]
pub unsafe extern "C" fn hew_coro_run_hook(
    start: HewRootStart,
    arguments: *mut c_void,
    result_out: *mut c_void,
    fault_out: *mut *mut HewFault,
) -> i32 {
    let deferred = crate::turn_poll::suppressed();
    // SAFETY: the frame is destroyed before its state.
    let drive = |state| unsafe {
        if deferred {
            crate::coro_state::hew_coro_safepoint_suppress(state);
        }
        let mut frame = start(arguments, result_out, fault_out, state);
        loop {
            if let Some(status) = poll_root(&mut frame, state, true) {
                if deferred {
                    crate::coro_state::hew_coro_safepoint_restore(state);
                }
                return status;
            }
        }
    };
    // SAFETY: a published invocation is live while its segment runs; a direct
    // actor handler lazily opens its invocation so authored hooks inherit its
    // deadline, cancellation, and budget.
    if let Some(parent) = unsafe { crate::actor_native::ensure_direct_actor_invocation().as_ref() }
    {
        if deferred {
            // A deferred region runs its copies to their end although its
            // function is unwinding, as a close does.
            // SAFETY: as above; `drive` destroys the frame before the free.
            return unsafe {
                let state = crate::coro_state::hew_coro_state_cleanup_child(parent);
                let execution = (*state).execution_mut();
                execution.value_owner = crate::owned_value_budget::current_owner();
                // The region itself still sees its function's deadline.
                execution.request_deadline = crate::request_deadline::RequestDeadline::ambient();
                execution
                    .io_deadline
                    .set(parent.execution().io_deadline.get());
                let status = drive(state);
                hew_coro_state_free(state);
                status
            };
        }
        // SAFETY: the parent stays live underneath this call.
        let mut child = unsafe { crate::coro_state::operation_child(parent) };
        // A release may run this for another account than its caller's.
        child.execution_mut().value_owner = crate::owned_value_budget::current_owner();
        return drive(&raw mut child);
    }
    let (_readiness, waker) = Readiness::new();
    // SAFETY: the waker outlives the state, which `drive` finishes with.
    unsafe {
        let state = hew_coro_state_new(waker.descriptor(), std::ptr::null_mut());
        let status = drive(state);
        hew_coro_state_free(state);
        status
    }
}

/// Enter the shared host/root context until all invocation children are drained.
/// # Safety
/// `run` must finish all child frames before returning and must not unwind.
pub(crate) unsafe fn with_root_invocation(
    run: impl FnOnce(*mut HewCoroState, &Readiness) -> i32,
) -> i32 {
    let (readiness, waker) = Readiness::new();
    // SAFETY: readiness owns the retained wake target throughout the invocation.
    let mut execution = unsafe { RootExecution::new(waker.descriptor()) };
    execution.enter(|state| run(state, &readiness))
}

unsafe fn drive_root(
    start: HewRootStart,
    arguments: *mut c_void,
    result_out: *mut c_void,
    fault_out: *mut *mut HewFault,
    state: *mut HewCoroState,
    readiness: &Readiness,
) -> i32 {
    // SAFETY: the driver keeps the invocation and its token live throughout.
    let token = unsafe { crate::coro_state::hew_coro_state_token(state) };
    // The process's outermost root is `main`, which a shutdown deadline can
    // cancel at its suspensions and safepoints.
    // SAFETY: as above.
    let main = unsafe { crate::program_end::MainRoot::enter(token, readiness) };
    // The root body runs on a pooled stack, as scheduler turns do. Even if a
    // host C caller invoked `hew_coro_run_callable` or `main`, `root_segment`
    // switches onto a fresh pooled fiber stack with no generated or foreign
    // frames beneath `body`, so `Some(base)` is valid for both start and polls.
    let mut frame = root_segment(state, main, readiness, |base| {
        let _turn_code = crate::turn_poll::open_turn_code!(Some(base));
        // SAFETY: caller supplies the generated adapter and correctly typed slots.
        unsafe { start(arguments, result_out, fault_out, state) }
    });
    let mut ready = false;
    loop {
        let polled = root_segment(state, main, readiness, |base| {
            // SAFETY: this driver owns the frame/state and consumes one wake
            // per poll; `root_segment` switched onto a fresh fiber stack so
            // `Some(base)` proves no generated or foreign frames sit below.
            unsafe {
                poll::poll_root_with(&mut frame, state, ready, |handle| {
                    crate::cont::resume_with_base(handle, Some(base));
                })
            }
        });
        // Each poll returns with no Hew frame live on the process thread.
        crate::stack_limit::rearm();
        if let Some(status) = polled {
            if let Some(main) = main {
                main.finish(status != 0);
            }
            return status;
        }
        if let Some(main) = &main {
            main.park(readiness);
        } else {
            let _blocks = crate::program_end::MainBlocks::begin();
            readiness.wait();
        }
        ready = true;
    }
}

/// Run one segment of a root on a pooled stack.
///
/// On the single-thread driver every participant shares the process thread,
/// so the segment is a turn that a poll may park. The root then waits for its
/// turn in the schedule, exactly as when it yields at a resumable safepoint,
/// and resumes where it parked. Elsewhere the root has the thread to itself
/// and its polls do not park. Either way a wait in an ordinary function parks
/// the segment, and the root waits on its readiness until the wait is woken,
/// as at a resumable suspension.
/// `state` is the root's live invocation, which the caller keeps live.
fn root_segment<R>(
    state: *mut HewCoroState,
    main: Option<crate::program_end::MainRoot>,
    readiness: &Readiness,
    body: impl FnOnce(&crate::fiber::TurnBase) -> R,
) -> R {
    // A synchronous body runs as the root's invocation: its polls observe
    // the root's cancellation, as a resumable body's own polls do.
    let body = move |base: &crate::fiber::TurnBase| {
        let outer = crate::turn_poll::publish_invocation(state);
        let result = body(base);
        crate::turn_poll::publish_invocation(outer);
        result
    };
    let outer = crate::turn_poll::enter_root();
    let yields = crate::driver::active();
    let mut result = None;
    let mut turn = if yields {
        crate::fiber::run_turn(|base| result = Some(body(base)))
    } else {
        crate::fiber::run_waiting_turn(|base| result = Some(body(base)))
    };
    while let crate::fiber::Turn::Parked(parked) = turn {
        // SAFETY: the root driver keeps the invocation and its waker live.
        let waker = unsafe {
            crate::wake::OwnedWaker::retain(&*crate::coro_state::hew_coro_state_waker(state))
        };
        // A turn parked at a poll is ready at once, as is one whose wait was
        // woken while it parked; otherwise the wake readies the root.
        let ready_now = match crate::turn_poll::take_wait_park() {
            Some(signal) => !signal.arm(crate::turn_poll::Deliver::Waker(Box::new(waker.clone()))),
            None => true,
        };
        if ready_now {
            waker.wake();
        } else {
            parked.trim_stack();
        }
        drop(waker);
        if ready_now {
            crate::turn_poll::note_parked(1);
        }
        if let Some(main) = main {
            main.park(readiness);
        } else {
            let _blocks = crate::program_end::MainBlocks::begin();
            readiness.wait();
        }
        if ready_now {
            crate::turn_poll::note_parked(-1);
        }
        turn = parked.resume();
    }
    crate::turn_poll::leave_root(outer);
    result.expect("a finished root segment stored its result")
}

/// Drive an erased callable at an explicit synchronous hosting boundary.
///
/// # Safety
/// The invocation adapter, environment, argument pointers and output slots must
/// obey `HewCallableInvoke`'s exact typed ownership contract. As with the process
/// root driver, this function must not run on an actor worker.
pub unsafe extern "C" fn hew_coro_run_callable(
    invoke: hew_cabi::callable::HewCallableInvoke,
    environment: *mut c_void,
    argument_slots: *const *mut c_void,
    result_out: *mut c_void,
    fault_out: *mut *mut c_void,
) -> i32 {
    struct Arguments {
        invoke: hew_cabi::callable::HewCallableInvoke,
        environment: *mut c_void,
        slots: *const *mut c_void,
    }
    unsafe extern "C" fn start(
        arguments: *mut c_void,
        result: *mut c_void,
        fault: *mut *mut HewFault,
        state: *mut HewCoroState,
    ) -> *mut c_void {
        // SAFETY: the hosting call retains this exact argument bundle and all
        // invocation inputs until the shared root driver finishes.
        unsafe {
            let args = &*arguments.cast::<Arguments>();
            (args.invoke)(
                args.environment,
                args.slots,
                result,
                fault.cast(),
                state.cast(),
            )
        }
    }
    let mut args = Arguments {
        invoke,
        environment,
        slots: argument_slots,
    };
    // SAFETY: the caller supplies the invocation contract; the bundle remains
    // on this stack until the shared driver has destroyed the finished frame.
    unsafe { hew_coro_run_root(start, (&raw mut args).cast(), result_out, fault_out.cast()) }
}

#[cfg(all(test, not(target_arch = "wasm32")))]
mod tests {
    use super::*;
    use crate::cancel_token::{ancestry_load, hew_cancel_token_cancel};
    use crate::coro_state::{
        hew_coro_state_enter_token, hew_coro_state_finish, hew_coro_state_is_cancelled,
        hew_coro_state_leave_token, hew_coro_state_token,
    };

    /// A chain of hooks, each run by the one before it, as an authored
    /// `clone` of a linked structure runs the `clone` of the next link.
    struct Nest {
        remaining: usize,
        /// Tokens and subscriptions along the innermost hook's ancestry.
        load: (usize, usize),
        /// What the innermost hook does; it ends with the status returned.
        innermost: fn(*mut HewCoroState, &mut Nest) -> i32,
        cancelled: bool,
        parent_token: *mut crate::cancel_token::HewCancellationToken,
    }

    /// One hook of the chain. Each ends with the status of the one it runs,
    /// and passes its fault on, as a copy that fails fails its caller.
    unsafe extern "C" fn nested_hook(
        arguments: *mut c_void,
        _result: *mut c_void,
        fault: *mut *mut HewFault,
        state: *mut HewCoroState,
    ) -> *mut c_void {
        let nest = arguments.cast::<Nest>();
        // SAFETY: the test owns the chain's record and runs it on this thread;
        // no reference to it is held across the nested hook.
        unsafe {
            let outer = crate::turn_poll::publish_invocation(state);
            let (tokens, subscriptions, _) = ancestry_load(hew_coro_state_token(state));
            (*nest).load = (tokens, subscriptions);
            let status = if (*nest).remaining == 0 {
                let status = ((*nest).innermost)(state, &mut *nest);
                if status != 0 {
                    *fault = crate::fault::hew_fault_new(status);
                }
                status
            } else {
                (*nest).remaining -= 1;
                hew_coro_run_hook(nested_hook, arguments, std::ptr::null_mut(), fault)
            };
            crate::turn_poll::publish_invocation(outer);
            hew_coro_state_finish(state, status);
        }
        std::ptr::null_mut()
    }

    /// Run `depth` nested hooks inside a parent invocation; return the chain's
    /// record, its status, and whether the parent is cancelled after it.
    fn run_nest(
        depth: usize,
        innermost: fn(*mut HewCoroState, &mut Nest) -> i32,
    ) -> (Nest, i32, bool) {
        let (_ready, waker) = Readiness::new();
        // SAFETY: the test owns the parent, publishes it while the hooks run
        // and frees it after the last hook has gone.
        unsafe {
            let parent = hew_coro_state_new(waker.descriptor(), std::ptr::null_mut());
            let token = hew_coro_state_token(parent);
            let before = ancestry_load(token);
            let mut nest = Nest {
                remaining: depth,
                load: (0, 0),
                innermost,
                cancelled: false,
                parent_token: token,
            };
            let outer = crate::turn_poll::publish_invocation(parent);
            let mut fault = std::ptr::null_mut();
            let status = hew_coro_run_hook(
                nested_hook,
                (&raw mut nest).cast(),
                std::ptr::null_mut(),
                &raw mut fault,
            );
            crate::turn_poll::publish_invocation(outer);
            assert_eq!(status == 0, fault.is_null());
            crate::fault::hew_fault_drop(fault);
            // Every hook gave back its references and subscriptions.
            assert_eq!(ancestry_load(token), before);
            let cancelled = hew_coro_state_is_cancelled(parent) != 0;
            hew_coro_state_free(parent);
            (nest, status, cancelled)
        }
    }

    fn observe(state: *mut HewCoroState, nest: &mut Nest) -> i32 {
        // SAFETY: the innermost hook's state is live.
        nest.cancelled = unsafe { hew_coro_state_is_cancelled(state) } != 0;
        if nest.cancelled {
            crate::fault::HEW_FAULT_CANCELLED
        } else {
            0
        }
    }

    #[test]
    fn a_hook_adds_one_token_and_one_subscription_at_any_depth() {
        // The parent invocation holds one of each.
        for depth in [0, 16, 64] {
            let (nest, _, _) = run_nest(depth, observe);
            assert_eq!(nest.load, (depth + 2, depth + 2));
        }
    }

    #[test]
    fn a_hook_in_a_deferred_region_leaves_polls_as_it_found_them() {
        crate::turn_poll::suppress(1);
        run_nest(3, observe);
        crate::turn_poll::suppress(-1);
        assert!(!crate::turn_poll::suppressed());
    }

    #[test]
    fn cancelling_the_parent_ends_every_hook_cancelled() {
        fn cancel_parent(state: *mut HewCoroState, nest: &mut Nest) -> i32 {
            // SAFETY: the parent's token is live under its hooks.
            unsafe {
                hew_cancel_token_cancel(nest.parent_token, crate::fault::HEW_FAULT_CANCELLED);
            }
            observe(state, nest)
        }
        let (nest, status, parent_cancelled) = run_nest(32, cancel_parent);
        assert!(nest.cancelled);
        assert_eq!(status, crate::fault::HEW_FAULT_CANCELLED);
        assert!(parent_cancelled);
    }

    #[test]
    fn a_fault_in_a_hook_fails_the_chain_and_leaves_its_parent_live() {
        fn fail(_: *mut HewCoroState, _: &mut Nest) -> i32 {
            7
        }
        let (_, status, parent_cancelled) = run_nest(32, fail);
        assert_eq!(status, 7);
        assert!(!parent_cancelled);
    }

    #[test]
    fn a_scope_cancelled_in_a_hook_leaves_its_parent_live() {
        fn cancel_own_scope(state: *mut HewCoroState, nest: &mut Nest) -> i32 {
            // SAFETY: the innermost hook exclusively runs its state; the scope
            // token is a child of its token and is left before it returns.
            unsafe {
                let scope = hew_cancel_token_new_child(hew_coro_state_token(state));
                hew_coro_state_enter_token(state, scope);
                hew_cancel_token_cancel(scope, crate::fault::HEW_FAULT_CANCELLED);
                assert_eq!(hew_coro_state_is_cancelled(state), 1);
                hew_coro_state_leave_token(state);
                crate::cancel_token::hew_cancel_token_release(scope);
            }
            observe(state, nest)
        }
        let (nest, status, parent_cancelled) = run_nest(32, cancel_own_scope);
        assert!(!nest.cancelled);
        assert_eq!(status, 0);
        assert!(!parent_cancelled);
    }

    #[test]
    fn root_execution_reenters_without_retaining_an_enclosing_host_context() {
        let previous = current_context();
        let mut first = HewExecutionContext::default();
        let mut second = HewExecutionContext::default();
        let (_, waker) = Readiness::new();
        // SAFETY: the wake owner remains live and this test creates no frames.
        let mut execution = unsafe { RootExecution::new(waker.descriptor()) };
        let _ = set_current_context(&raw mut first);
        let state = execution.enter(|state| {
            assert!(current_context_is_process_root());
            // SAFETY: enter installed the live, exclusively borrowed root context.
            let enclosing = unsafe { (*current_context()).prev_context };
            assert_eq!(enclosing, &raw mut first);
            state
        });
        assert_eq!(current_context(), &raw mut first);
        assert!(!current_context_is_process_root());
        assert!(execution.context.prev_context.is_null());
        let _ = set_current_context(&raw mut second);
        execution.enter(|next| {
            assert_eq!(state, next);
            // SAFETY: this entry borrows the second live enclosing host context.
            let enclosing = unsafe { (*current_context()).prev_context };
            assert_eq!(enclosing, &raw mut second);
        });
        assert_eq!(current_context(), &raw mut second);
        let _ = set_current_context(previous);
    }
}
