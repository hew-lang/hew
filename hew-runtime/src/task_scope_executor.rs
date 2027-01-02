//! Scheduler ownership of one checked task continuation.

use super::{
    checked, complete, release_discarded, release_task_ref, CheckedTaskInvocation, HewTask,
};
use crate::actor_native::wait_graph::{self, TaskWait};
use crate::cont::{hew_cont_destroy, hew_cont_done};
use crate::coro_state::{
    hew_coro_state_free, hew_coro_state_private_status, hew_coro_state_status, new_sharing_token,
    CoroStatus, HewCoroState,
};
use crate::execution_context::{current_context, set_current_context, HewExecutionContext};
use crate::fault::HewFault;
use crate::util::MutexExt;
use crate::wake::scheduled::{enqueue, ReadyState, ReadyWork};
use crate::wake::{HewWaker, OwnedWaker};
use std::cell::UnsafeCell;
use std::ffi::c_void;
use std::ptr;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::{Arc, Mutex};

static LIVE_TASKS: AtomicUsize = AtomicUsize::new(0);

/// Live tasks that are queued or run, as opposed to those only a wake can move.
static ACTIVE_TASKS: AtomicUsize = AtomicUsize::new(0);

/// Grows whenever a task starts or a wake makes one active again.
static TASKS_ACTIVATED: AtomicUsize = AtomicUsize::new(0);

/// Count `task` as active, or as one that only a wake can move. Whoever wakes
/// it calls this before it stops counting as a wake source itself, and the
/// task's own executor before the task can be woken: see
/// [`crate::shutdown::can_progress`].
pub(crate) fn count_active(task: &TaskWait, active: bool) {
    if !task.set_active(active) {
        return;
    }
    if active {
        ACTIVE_TASKS.fetch_add(1, Ordering::AcqRel);
        TASKS_ACTIVATED.fetch_add(1, Ordering::Release);
    } else {
        ACTIVE_TASKS.fetch_sub(1, Ordering::Release);
    }
}

/// Readiness owns this allocation independently of the generated frame.
pub(crate) struct TaskExecution {
    phase: ReadyState,
    driver: UnsafeCell<Driver>,
    transfer: Mutex<Option<Box<TransferGate>>>,
    /// What this task waits on as part of its actor's turn.
    wait: Arc<TaskWait>,
    identity: usize,
}

#[derive(Default)]
struct TransferGate {
    owner: Option<usize>,
    retained: Option<Arc<TaskExecution>>,
    waiters: Vec<(usize, OwnedWaker)>,
}

struct Driver {
    code: Option<crate::code_owner::CodeRoot>,
    task: *mut HewTask,
    state: *mut HewCoroState,
    frame: *mut c_void,
    fault: *mut HewFault,
    actor_turn: crate::lifetime::live_actors::ActorIncarnation,
    rc_owner: Option<Arc<crate::rc::RcAllocations>>,
    value_owner: Option<crate::owned_value_budget::ValueOwner>,
    request_deadline: crate::request_deadline::RequestDeadline,
    trace: crate::tracing::HewTraceContext,
}

// SAFETY: the phase transition grants exactly one worker access to the driver.
// Wakes access only phase and retained Arc ownership, never the frame or driver.
unsafe impl Send for TaskExecution {}
// SAFETY: the same exclusive RUNNING ownership serializes all driver accesses.
unsafe impl Sync for TaskExecution {}

impl TaskExecution {
    pub(crate) fn current_task() -> Option<usize> {
        let (context, task) = crate::turn_poll::current_polling_task();
        (task != 0 && context == current_context() as usize).then_some(task)
    }

    /// Whether a task is queued or runs. One that waits moves only when what it
    /// waits on does, which [`crate::shutdown::can_progress`] looks for itself.
    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) fn can_progress() -> bool {
        ACTIVE_TASKS.load(Ordering::Acquire) != 0
    }

    /// Grows whenever a task becomes active.
    pub(crate) fn activated() -> usize {
        TASKS_ACTIVATED.load(Ordering::Acquire)
    }

    /// The address of its task, which joins and observers know it by.
    pub(crate) fn identity(&self) -> usize {
        self.identity
    }

    pub(crate) fn live_count() -> usize {
        LIVE_TASKS.load(Ordering::SeqCst)
    }

    pub(crate) fn has_live_tasks() -> bool {
        Self::live_count() > crate::program_end::observing_tasks()
    }

    /// Caller transfers one execution reference, independent of scope/handle.
    pub(super) unsafe fn spawn(task: *mut HewTask) {
        LIVE_TASKS.fetch_add(1, Ordering::Release);
        // SAFETY: the scope retains the exact actor incarnation.
        let actor_turn = unsafe { (*(*task).scope).actor_turn };
        let execution = Arc::new(Self {
            phase: ReadyState::queued(),
            transfer: Mutex::new(None),
            wait: wait_graph::fork(actor_turn),
            identity: task as usize,
            driver: UnsafeCell::new(Driver {
                code: None,
                task,
                state: ptr::null_mut(),
                frame: ptr::null_mut(),
                fault: ptr::null_mut(),
                actor_turn,
                // SAFETY: the scope outlives every submitted child.
                rc_owner: unsafe { (*(*task).scope).rc_owner.allocations().cloned() },
                // SAFETY: the lexical drain retains the incarnation account.
                value_owner: unsafe { (*(*task).scope).value_owner.clone() },
                request_deadline: crate::request_deadline::RequestDeadline::current(),
                trace: crate::tracing::current_context(),
            }),
        });
        count_active(&execution.wait, true);
        execution
            .wait
            .delivery
            .set(crate::actor_caller::current_stage());
        let _ = execution.wait.root.set(Arc::downgrade(&execution));
        // SAFETY: the unpublished task owns its executor association.
        unsafe { checked(task) }.lock_or_recover().execution = Arc::downgrade(&execution);
        enqueue(execution);
    }

    pub(crate) fn notify(self: &Arc<Self>) {
        self.wait.wake();
        if self.phase.notify() {
            count_active(&self.wait, true);
            enqueue(self.clone());
        }
        // A nested provider may become quiescent while this task's frame is
        // frozen. Its ordinary notification must also retry the transfer walk.
        self.wake_frozen_owner();
    }

    pub(super) fn freeze(self: &Arc<Self>, identity: usize, wake: Option<OwnedWaker>) -> bool {
        let mut slot = self.transfer.lock_or_recover();
        let gate = slot.get_or_insert_with(Box::default);
        if !gate.waiters.iter().any(|(id, _)| *id == identity) {
            if let Some(wake) = wake {
                gate.waiters.push((identity, wake));
            }
        }
        if gate.owner.is_some_and(|owner| owner != identity) {
            return false;
        }
        gate.owner = Some(identity);
        gate.retained = Some(self.clone());
        self.phase.freeze()
    }

    pub(super) fn unfreeze(self: &Arc<Self>, identity: usize) {
        let (wakes, requeue) = {
            let mut slot = self.transfer.lock_or_recover();
            let Some(gate) = slot.as_mut() else {
                return;
            };
            gate.waiters.retain(|(id, _)| *id != identity);
            if gate.owner != Some(identity) {
                return;
            }
            let wakes = std::mem::take(&mut gate.waiters);
            *slot = None;
            let requeue = self.phase.unfreeze();
            (wakes, requeue)
        };
        if requeue {
            count_active(&self.wait, true);
            enqueue(self.clone());
        }
        for (_, wake) in wakes {
            wake.wake();
        }
    }

    pub(super) fn frozen_by(&self, identity: usize) -> bool {
        self.transfer
            .lock_or_recover()
            .as_ref()
            .is_some_and(|gate| gate.owner == Some(identity))
            && self.phase.frozen_quiescent()
    }

    pub(super) unsafe fn visit_frozen_frame(
        &self,
        visitor: *const hew_cabi::managed::HewManagedStorageVisitor,
    ) -> i32 {
        use hew_cabi::managed::{HewManagedWalkKind, UNDESCRIBED};
        if !self.phase.frozen_quiescent() {
            return UNDESCRIBED;
        }
        // SAFETY: the frozen scheduling gate excludes every mutable driver poll.
        unsafe {
            let driver = &mut *self.driver.get();
            let status = crate::owned_value_budget::frame::hew_managed_visit_invocation(
                driver.state,
                visitor,
            );
            if status != 0 {
                return status;
            }
            if (*visitor).kind == HewManagedWalkKind::CommitTransfer {
                driver.value_owner =
                    crate::owned_value_budget::transfer::destination_owner(visitor);
                if let Some(binding) =
                    crate::owned_value_budget::transfer::destination_binding(visitor)
                {
                    driver.actor_turn = binding.actor_turn;
                    driver.rc_owner = binding.rc_owner;
                    // A wait that began in another turn has not registered in
                    // this one. The poll after the transfer registers it.
                    self.wait.wake();
                    wait_graph::rehome(&self.wait, binding.actor_turn);
                    self.phase.notify();
                }
            }
        }
        0
    }

    fn wake_frozen_owner(&self) {
        if !self.phase.frozen_quiescent() {
            return;
        }
        let wake = {
            let slot = self.transfer.lock_or_recover();
            slot.as_ref().and_then(|gate| {
                gate.waiters
                    .iter()
                    .find(|(id, _)| Some(*id) == gate.owner)
                    .map(|(_, wake)| wake.clone())
            })
        };
        if let Some(wake) = wake {
            wake.wake();
        }
    }
}

impl ReadyWork for TaskExecution {
    fn poll(self: Arc<Self>) {
        // Direct callers outside a worker fiber (`finish_queued_work`, test
        // harness `poll_one_task`) may sit under arbitrary runtime or foreign
        // frames and must keep the full stack walk.
        self.poll_with_base(None);
    }

    fn poll_at_base(self: Arc<Self>, base: &crate::fiber::TurnBase) {
        // `scheduler::worker_loop` and `driver` enter `fiber::run_turn`,
        // switching onto a fresh pooled fiber stack with no generated or
        // foreign frames beneath `TaskExecution::poll_at_base`. Passing
        // `Some(base)` lets the task's `TurnCode` remember its base return
        // site across turns instead of unwinding on every task poll.
        self.poll_with_base(Some(base));
    }
}

impl TaskExecution {
    fn poll_with_base(self: Arc<Self>, base: Option<&crate::fiber::TurnBase>) {
        if !self.phase.try_begin() {
            return;
        }
        // SAFETY: taking the sole queue entry grants exclusive driver access.
        let driver = unsafe { &mut *self.driver.get() };
        let previous = current_context();
        let mut context = HewExecutionContext {
            actor_id: driver.actor_turn.actor_id(),
            // SAFETY: the execution reference retains task and its token/scope.
            cancel_token: unsafe { (*driver.task).cancel_token },
            // SAFETY: the scope outlives this child only until its handle
            // settles it or it reports completion; the context carries the
            // pointer, and nothing may dereference it after either.
            task_scope: unsafe { (*driver.task).scope },
            request_deadline: driver.request_deadline,
            trace: driver.trace,
            prev_context: previous,
            task_wait: Arc::as_ptr(&self.wait),
            ..HewExecutionContext::default()
        };
        let _ = set_current_context(&raw mut context);
        let previous_task = crate::turn_poll::replace_polling_task((
            (&raw mut context) as usize,
            driver.task as usize,
        ));
        let finished = crate::fault::with_owning_actor(driver.actor_turn, || {
            // SAFETY: this worker exclusively drives the retained continuation.
            unsafe { driver.poll(&self, base) }
        });
        let _ = crate::turn_poll::replace_polling_task(previous_task);
        let _ = set_current_context(previous);
        // Before a wake can find the task idle. This worker counts meanwhile.
        count_active(&self.wait, false);
        let requeue = self.phase.finish(finished);
        self.wake_frozen_owner();
        if finished {
            wait_graph::finish(&self.wait);
            LIVE_TASKS.fetch_sub(1, Ordering::SeqCst);
            // This task may have been all that could still end another's wait.
            wait_graph::join::report_closed_by_task();
        } else if requeue {
            count_active(&self.wait, true);
            enqueue(self.clone());
            return;
        }
        // No turn needs to follow: the one that started the task can be over.
        crate::program_end::turn_left(false);
    }
}

struct StartCallable {
    invoke: hew_cabi::callable::HewCallableInvoke,
    environment: *mut c_void,
    arguments: *const *mut c_void,
    result: *mut c_void,
}

impl Driver {
    /// Prepare the first poll in a separate stack frame so initialization
    /// temporaries (waker, mutex guard, invocation) do not stay live on a
    /// fiber stack that parks inside the task's callable.
    #[inline(never)]
    unsafe fn prepare_start(&mut self, execution: &Arc<TaskExecution>) -> StartCallable {
        // SAFETY: the phase protocol serializes access to state and task.
        unsafe {
            let waker = HewWaker {
                context: Arc::as_ptr(execution).cast_mut().cast(),
                wake,
                retain,
                release,
            };
            // Each checked task owns a dedicated child token from
            // `hew_task_scope_spawn`; share it instead of nesting another token.
            self.state = new_sharing_token(&raw const waker, (*self.task).cancel_token);
            (*self.state).execution_mut().actor_turn = self.actor_turn;
            (*self.state).execution_mut().trace = self.trace;
            (*self.state)
                .execution_mut()
                .rc_owner
                .clone_from(&self.rc_owner);
            (*self.state)
                .execution_mut()
                .value_owner
                .clone_from(&self.value_owner);
            let (invocation, result, carrier) = {
                let mut task = checked(self.task).lock_or_recover();
                (*self.state).execution().io_deadline.set(task.io_deadline);
                let invocation = task.invocation.take().expect("one task invocation");
                let carrier = invocation.carrier_storage();
                (invocation, task.result, carrier)
            };
            if let Some(owner) = &self.value_owner {
                // Captures move into the invocation. Retire the boxed
                // carrier's managed-storage identity while the box is still
                // live so no concurrent allocation can reuse its address first.
                owner.release(&[carrier]);
            }
            let CheckedTaskInvocation {
                code,
                value: callable,
                arguments,
                consuming,
                slot_bytes: _,
            } = *invocation;
            self.code = Some(code);
            let descriptor = &*callable.descriptor;
            let invoke = if consuming {
                descriptor.invoke_once
            } else {
                descriptor.invoke_borrow
            };
            StartCallable {
                invoke: invoke.unwrap_or_else(|| std::process::abort()),
                environment: callable.environment,
                arguments,
                result,
            }
        }
    }

    #[inline(never)]
    unsafe fn finish(&mut self) {
        // SAFETY: the phase protocol serializes access to frame and outputs.
        unsafe {
            if !self.frame.is_null() {
                if !hew_cont_done(self.frame) {
                    std::process::abort();
                }
                hew_cont_destroy(self.frame);
                self.frame = ptr::null_mut();
            }
            self.code = None;
            let status = hew_coro_state_private_status(self.state);
            let discarded = release_discarded(self.task, status, self.state);
            hew_coro_state_free(self.state);
            self.state = ptr::null_mut();
            complete(
                self.task,
                status,
                std::mem::replace(&mut self.fault, ptr::null_mut()),
                discarded,
            );
            release_task_ref(self.task);
            self.task = ptr::null_mut();
        }
    }

    unsafe fn poll(
        &mut self,
        execution: &Arc<TaskExecution>,
        base: Option<&crate::fiber::TurnBase>,
    ) -> bool {
        // SAFETY: the phase protocol serializes access to frame and outputs.
        unsafe {
            if self.state.is_null() {
                let start = self.prepare_start(execution);
                let _turn_code = crate::turn_poll::open_turn_code!(base);
                self.frame = (start.invoke)(
                    start.environment,
                    start.arguments,
                    start.result,
                    (&raw mut self.fault).cast(),
                    self.state.cast(),
                );
            } else {
                crate::cont::resume_with_base(self.frame, base);
            }
            let status = hew_coro_state_status(self.state);
            if status == CoroStatus::Pending as i32 {
                if self.frame.is_null() || hew_cont_done(self.frame) {
                    std::process::abort();
                }
                return false;
            }
            if status == CoroStatus::Yielded as i32 {
                std::process::abort();
            }
            self.finish();
            true
        }
    }
}

unsafe extern "C" fn wake(context: *mut c_void) {
    // SAFETY: the caller retains this Arc; borrow its reference without a drop.
    let execution =
        std::mem::ManuallyDrop::new(unsafe { Arc::from_raw(context.cast::<TaskExecution>()) });
    execution.notify();
}

unsafe extern "C" fn retain(context: *mut c_void) {
    // SAFETY: a live descriptor owner retains this allocation during the call.
    unsafe { Arc::increment_strong_count(context.cast::<TaskExecution>()) };
}

unsafe extern "C" fn release(context: *mut c_void) {
    // SAFETY: consume exactly one descriptor reference.
    unsafe { Arc::decrement_strong_count(context.cast::<TaskExecution>()) };
}
