//! Cooperative single-threaded `wasm32` executor backend.

use std::sync::{MutexGuard, OnceLock};

use crate::activation::SchedulerQueueEntry;
use crate::lifetime::local_handles::{LocalHandles, SupervisorTeardownLease};
use crate::lifetime::PoisonSafe;
use crate::metrics::MetricsState;
use crate::monitor::MonitorState;
use crate::runtime_id::RuntimeId;
use crate::supervisor::roots::SupervisorPtr;

static WASM_LOCAL_HANDLES: OnceLock<LocalHandles> = OnceLock::new();
static WASM_METRICS: MetricsState = MetricsState::new();
static WASM_MONITORS: OnceLock<MonitorState> = OnceLock::new();
static WASM_SUPERVISOR_ROOTS: PoisonSafe<Vec<SupervisorPtr>> = PoisonSafe::new(Vec::new());
static WASM_LIVE_ACTORS: crate::lifetime::live_actors::LiveActors =
    crate::lifetime::live_actors::LiveActors::new();

/// Zero-sized handle representing the single cooperative `wasm32` runtime.
#[derive(Clone, Copy, Debug)]
pub(crate) struct RuntimeHandle;

impl RuntimeHandle {
    #[cfg(any(test, feature = "composition-test"))]
    #[inline]
    pub(crate) const fn null() -> Self {
        Self
    }

    #[inline]
    pub(crate) fn current() -> Self {
        Self
    }

    /// No-op context entry on the single cooperative `wasm32` runtime.
    ///
    /// # Safety
    /// Satisfied trivially on single-runtime targets.
    #[inline]
    pub(crate) unsafe fn enter(self) -> RuntimeContextGuard {
        RuntimeContextGuard
    }
}

pub(crate) struct RuntimeContextGuard;

pub(crate) struct ExternalIngressPermit;

#[inline]
pub(crate) fn current_runtime_id_or_default() -> RuntimeId {
    RuntimeId::DEFAULT
}

#[inline]
pub(crate) fn current_runtime_id() -> Option<RuntimeId> {
    Some(RuntimeId::DEFAULT)
}

#[inline]
pub(crate) fn current_handles() -> Option<&'static LocalHandles> {
    Some(WASM_LOCAL_HANDLES.get_or_init(LocalHandles::new))
}

#[inline]
pub(crate) unsafe fn with_actor_runtime_handles<R>(
    _runtime: RuntimeHandle,
    f: impl FnOnce(Option<&LocalHandles>) -> R,
) -> R {
    f(current_handles())
}

#[inline]
pub(crate) fn current_monitors() -> &'static MonitorState {
    WASM_MONITORS.get_or_init(MonitorState::new)
}

#[inline]
pub(crate) fn current_monitors_opt() -> Option<&'static MonitorState> {
    Some(current_monitors())
}

#[inline]
pub(crate) fn current_metrics() -> &'static MetricsState {
    &WASM_METRICS
}

#[inline]
pub(crate) fn current_metrics_opt() -> Option<&'static MetricsState> {
    Some(&WASM_METRICS)
}

#[inline]
pub(crate) fn with_supervisor_roots<R>(f: impl FnOnce(&mut Vec<SupervisorPtr>) -> R) -> R {
    WASM_SUPERVISOR_ROOTS.access(f)
}

#[inline]
pub(crate) fn admit_external_work() -> Result<ExternalIngressPermit, ()> {
    if crate::program_end::is_requested() && !crate::execution_context::current_work_is_accepted() {
        return Err(());
    }
    Ok(ExternalIngressPermit)
}

#[inline]
pub(crate) fn publish_queue_entry(entry: SchedulerQueueEntry) {
    if crate::driver::active() {
        crate::driver::publish_queue_entry(entry);
    }
}

/// The cooperative driver's ready list is already FIFO.
#[inline]
pub(crate) fn publish_requeue_entry(entry: SchedulerQueueEntry) {
    publish_queue_entry(entry);
}

#[inline]
pub(crate) fn has_runnable_work() -> bool {
    crate::driver::would_preempt()
}

#[inline]
pub(crate) fn send_abandoned_by_shutdown() -> bool {
    false
}

#[inline]
pub(crate) fn shutdown_requested() -> bool {
    false
}

#[inline]
pub(crate) fn actor_progress_available() -> bool {
    true
}

#[inline]
pub(crate) fn spin_waiter(_ready: impl FnMut() -> bool) -> bool {
    false
}

#[inline]
pub(crate) fn publish_crash_cleanup_drain_to_signal_handler(_active: bool) {
    // wasm32 has no native signal module or hardware-fault boundary;
    // the thread-local drain-depth guard suffices for cooperative trap checks.
}

#[inline]
pub(crate) fn local_route_slot() -> u16 {
    0
}

#[inline]
pub(crate) fn defer_actor_free(actors: Vec<*mut crate::actor::HewActor>) {
    if !actors.is_empty() {
        crate::driver::publish_actor_free(actors);
    }
}

#[inline]
pub(crate) fn defer_single_actor_free(actor: *mut crate::actor::HewActor) -> std::ffi::c_int {
    crate::driver::publish_actor_free(vec![actor]);
    0
}

#[inline]
pub(crate) fn schedule_deferred_supervisor_stop(
    sup: *mut crate::supervisor::HewSupervisor,
    teardown: SupervisorTeardownLease,
    _work: impl FnOnce(*mut crate::supervisor::HewSupervisor, SupervisorTeardownLease) + Send + 'static,
) -> bool {
    crate::driver::publish_supervisor_stop(crate::supervisor::QueuedSupervisorStop {
        supervisor: sup,
        root_unregistered: false,
        teardown,
    });
    true
}

#[inline]
pub(crate) fn output_drainer_running(_drain_entry: fn()) -> bool {
    false
}

#[inline]
pub(crate) fn notify_output_drainer() {}

#[inline]
pub(crate) fn wait_output_work<T>(guard: MutexGuard<'_, T>) -> MutexGuard<'_, T> {
    guard
}

#[inline]
pub(crate) unsafe fn bounds_trap(code: std::ffi::c_int) -> ! {
    // SAFETY: the shared bridge reports and ends the run; it never returns
    // for a non-actor trap.
    unsafe { fault_trap_bridge(code, false) };
    std::process::abort();
}

#[inline]
pub(crate) unsafe fn fault_trap_bridge(code: std::ffi::c_int, reported: bool) {
    if !reported {
        crate::fault::report_trap_code(code);
    }
    crate::output::flush();
    crate::test_report::finish(1);
    // An unrecovered fault ends the run with status 1 (HEW-SPEC-2026 5.8);
    // the trap code in the reported line is the runtime's internal tag and
    // is never the process exit status.
    // JUSTIFIED: this raw trap ABI has no checked failure continuation.
    // Checked actor invocations return their fault before this boundary;
    // an unowned fallback ends the module and the host reclaims it.
    std::process::exit(1);
}

/// The process root returned: run the program until its work is done, then
/// stop every actor and verify that all routes and teardown leases drained.
/// The driver waits for timers, so a sleeping handler finishes.
pub(crate) fn drain_to_quiescence() -> i32 {
    crate::program_end::finish_root();
    crate::program_end::settle();
    if !stop_actors() {
        return 1;
    }
    crate::lifetime::local_handles::begin_current_shutdown();
    crate::lifetime::local_handles::close_current_supervisor_teardown_admission();
    // Every actor has stopped; a teardown still in flight is the driver's own
    // work, with no limit of its own.
    if !crate::lifetime::local_handles::wait_for_current_supervisor_teardowns(
        std::time::Duration::from_secs(u64::from(u32::MAX)),
    ) {
        return 1;
    }
    crate::lifetime::live_actors::assert_current_actor_routes_retired();
    crate::lifetime::local_handles::assert_current_supervisors_empty();
    publish_shutdown_phase(crate::program_end::Phase::Done);
    0
}

/// The stop order (HEW-SPEC-2026 §5.9.4): supervisor stops already under way
/// finish, `#[background]` actors end quietly, then unsupervised actors in
/// reverse spawn order, awaited together, then top-level supervisors latest
/// first. A stop hook may start any of these, so the order repeats until none
/// is left; then every stopped actor is freed. An actor that not even
/// termination could end is left behind while the rest stop, and the stop
/// fails.
fn stop_actors() -> bool {
    use crate::lifetime::live_actors::{ActorIncarnation, StopSelection};
    let mut left: Vec<ActorIncarnation> = Vec::new();
    let unfinished = |selection, left: &[ActorIncarnation]| {
        let mut actors = crate::lifetime::live_actors::unfinished_in_reverse_spawn_order(selection);
        actors.retain(|live| !left.contains(live));
        actors
    };
    loop {
        // Root teardown can enqueue detached incarnation frees. Drain them
        // before selecting what stops next. Only `#[background]` turns may
        // never be quiet, and the driver returns once they alone remain.
        crate::driver::run_to_quiescence();
        // A supervisor stop under way, such as one `main` or a stop hook
        // requested, finishes its own tree first, hooks included: they may
        // still call any actor the order ends next, a `#[background]` one
        // included. The driver recovers a stall in it before reporting one.
        let under_way = crate::lifetime::local_handles::current_supervisor_teardowns_in_flight;
        if under_way() {
            if crate::driver::advance_program(under_way) == crate::driver::Advance::Stuck {
                return false;
            }
            continue;
        }
        // `#[background]` actors go next, quietly, and so do any that a stop
        // hook starts (HEW-SPEC-2026 §5.9.1).
        let background = unfinished(StopSelection::Background, &left);
        if !background.is_empty() {
            left.extend(await_ends(&background, Request::Terminate));
            continue;
        }
        let actors = unfinished(StopSelection::Unsupervised, &left);
        if !actors.is_empty() {
            left.extend(await_ends(&actors, Request::Stop));
            continue;
        }
        if !crate::supervisor::roots::with_supervisor_roots(|roots| roots.is_empty()) {
            if !crate::supervisor::roots::stop_registered_supervisors() {
                return false;
            }
            continue;
        }
        let mut actors = crate::lifetime::live_actors::snapshot_live_incarnations();
        actors.retain(|live| !left.contains(live));
        if actors.is_empty() {
            return left.is_empty();
        }
        let stuck = await_ends(&actors, Request::Stop);
        if !stuck.is_empty() {
            left.extend(stuck);
            continue;
        }
        for target in actors {
            let actor = crate::lifetime::live_actors::with_live_incarnation(
                target,
                crate::lifetime::live_actors::ActorPin::as_ptr,
            );
            let Some(actor) = actor else { continue };
            // SAFETY: the single driver cannot retire this freshly resolved
            // actor before free takes over. Release the lookup pin first so
            // free can drain admitted pins; never retain another actor address
            // across the scheduler progress made by this call.
            if unsafe { crate::actor::hew_actor_free(actor) } != 0 {
                return false;
            }
        }
    }
}

/// How the stop sequence ends an actor.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Request {
    /// Its `#[on(stop)]` hooks run. One that nothing can wake is a stall.
    Stop,
    /// `terminate` semantics for a `#[background]` actor: no hook runs.
    Terminate,
}

/// End `actors` and run their hooks to the end. At a stall every parked
/// handler turn is cancelled, so a hook waiting on one goes on; when nothing
/// more can be cancelled the stuck ones are terminated. Returns those still
/// stuck after that: what their cleanup waits for cannot arrive.
fn await_ends(
    actors: &[crate::lifetime::live_actors::ActorIncarnation],
    request: Request,
) -> Vec<crate::lifetime::live_actors::ActorIncarnation> {
    let mut stopping: Vec<_> = actors
        .iter()
        .filter_map(|&target| {
            crate::lifetime::live_actors::with_live_incarnation(target, |actor| {
                // SAFETY: the exact incarnation pin protects this request.
                unsafe {
                    match request {
                        Request::Stop => crate::actor::hew_actor_stop(actor.as_ptr()),
                        Request::Terminate => crate::actor::hew_actor_terminate(actor.as_ptr()),
                    }
                }
                actor.actor().native_completion().cloned()
            })
            .flatten()
            .map(|completion| (target, completion))
        })
        .collect();
    let mut terminated = request == Request::Terminate;
    loop {
        stopping.retain(|(_, completion)| !completion.is_finished());
        if stopping.is_empty() {
            return Vec::new();
        }
        if crate::driver::advance_program(|| {
            stopping
                .iter()
                .any(|(_, completion)| !completion.is_finished())
        }) == crate::driver::Advance::Recheck
        {
            continue;
        }
        let Some(_escalation) = crate::program_end::report_stop_stall() else {
            continue;
        };
        if terminated {
            return stopping.into_iter().map(|(target, _)| target).collect();
        }
        terminated = true;
        for (target, _) in &stopping {
            crate::lifetime::live_actors::with_live_incarnation(*target, |actor| {
                // SAFETY: the exact incarnation pin protects this request.
                unsafe {
                    crate::actor::begin_end(actor.as_ptr(), crate::actor_native::EndCause::Stall);
                };
            });
        }
    }
}

/// wasm32 has no phase readers: no blocked native send, no signal.
#[inline]
pub(crate) fn publish_shutdown_phase(_phase: crate::program_end::Phase) {}

/// Close periodic ticks and undue one-shots. Guests have no listener reactor.
#[inline]
pub(crate) fn close_admission_for_shutdown() {
    crate::timer_periodic::close_timer_admission();
}

/// Ready participants, live tasks, actors in a turn, pending one-shots,
/// supervisor restarts still to take effect and supervisor stops under way,
/// whose hooks are turns still to run. Everything a `#[background]` actor does
/// is not work.
pub(crate) fn program_work_remains() -> bool {
    let stopping = crate::lifetime::local_handles::current_supervisor_teardowns_in_flight;
    let any = crate::driver::has_queued_work()
        || crate::task_scope::checked::TaskExecution::has_live_tasks()
        || crate::lifetime::live_actors::has_active_guest_actor()
        || crate::timer_periodic::has_pending_one_shots()
        || crate::supervisor::roots::has_pending_guest_work()
        || stopping();
    any && (!crate::actor_names::has_background()
        || stopping()
        || crate::supervisor::roots::has_pending_guest_transition()
        || crate::program_end::foreground_work_remains())
}

/// Only the driver runs on wasm32; it decides progress itself.
#[inline]
pub(crate) fn program_can_progress() -> bool {
    true
}

/// No turn runs while the guest's one thread reports.
#[inline]
pub(crate) fn running_turns() -> Vec<crate::program_end::RunningTurn> {
    Vec::new()
}

pub(crate) const STACK_SOFT_RESERVE: usize = 64 * 1024;
pub(crate) const STACK_HARD_RESERVE: usize = 16 * 1024;

#[inline]
pub(crate) fn current_thread_stack_floor() -> Option<usize> {
    extern "C" {
        static __stack_low: u8;
    }
    // Only the symbol's address is taken; wasm-ld defines it.
    Some(std::ptr::addr_of!(__stack_low) as usize)
}

#[inline]
pub(crate) fn init_root_crash_handling() {}

#[inline]
pub(crate) fn current_live_actors() -> &'static crate::lifetime::live_actors::LiveActors {
    &WASM_LIVE_ACTORS
}

#[inline]
pub(crate) fn current_live_actors_opt() -> Option<&'static crate::lifetime::live_actors::LiveActors>
{
    Some(&WASM_LIVE_ACTORS)
}

#[inline]
pub(crate) fn actor_runtime_matches(_actor_id: u64, _runtime_id: RuntimeId) -> bool {
    true
}
