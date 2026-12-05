//! Native program-end mechanics (HEW-SPEC-2026 §5.9): shutdown admission, the
//! phase native readers observe, and the stop sequence.
//!
//! [`crate::program_end`] decides when a program ends. This module carries out
//! the native side of that decision:
//!
//! - **Close**, on the first shutdown request: process roots and external
//!   producers lose admission (accepted actor turns keep their peer calls),
//!   periodic and one-shot timers are cancelled, listeners stop admitting,
//!   close observers wake and
//!   `os.shutdown_signal()` streams end.
//! - **Stop**, once the program's work has ended: unsupervised actors stop in
//!   reverse spawn order, then top-level supervisors in reverse spawn order,
//!   including what a stop hook starts, and the scheduler shuts down.
//!
//! A termination signal with no `shutdown_signal()` subscriber makes the same
//! request (see [`crate::shutdown_signal`]).

use std::ffi::c_int;
use std::sync::atomic::{fence, AtomicU64, AtomicUsize, Ordering};
use std::sync::{Mutex, MutexGuard};

use crate::lifetime::live_actors::StopSelection;
use crate::program_end::Phase;
use crate::reactor;
#[cfg(test)]
use crate::runtime::rt_current;
#[cfg(feature = "profiler")]
use crate::runtime::rt_current_opt;
use crate::runtime::rt_default;
use crate::scheduler;
use crate::util::MutexExt;

static INITIATION: Mutex<()> = Mutex::new(());

/// Order a signal handed to the driver against runtime cleanup discarding it.
pub(crate) fn initiation_guard() -> MutexGuard<'static, ()> {
    INITIATION.lock_or_recover()
}

/// A termination signal with no subscriber reached the dispatcher thread.
/// The driver owns its process thread, so it makes the request there.
pub(crate) fn request_from_signal() {
    if !crate::driver::active() {
        crate::shutdown_signal::request_now();
        return;
    }
    let _initiation = initiation_guard();
    if !crate::program_end::is_closed() {
        crate::driver::publish_program_event(crate::driver::ProgramEvent::Signal);
    }
}

/// Refuse later shutdown requests before runtime cleanup. Returns false while
/// a deadline cut owns the process: it ends the process itself.
pub(crate) fn finish_for_cleanup() -> bool {
    let _initiation = initiation_guard();
    crate::driver::discard_program_events();
    rt_default().is_none() || crate::program_end::close_for_cleanup()
}

// ---------------------------------------------------------------------------
// Shutdown phases
// ---------------------------------------------------------------------------

/// No shutdown request.
pub(crate) const PHASE_RUNNING: i32 = 0;
/// A request closed admission; accepted work is finishing.
const PHASE_REQUESTED: i32 = 1;
/// The program's work ended; actors are stopping.
pub(crate) const PHASE_STOPPING: i32 = 2;
/// Every actor stopped.
const PHASE_DONE: i32 = 3;
/// The name `actor_native`'s tests mark a stopping runtime with.
#[cfg(test)]
pub(crate) const PHASE_DRAIN: i32 = PHASE_STOPPING;

/// Publish `phase` on the installed runtime. Phases only move forward.
pub(crate) fn publish_phase(phase: Phase) {
    let value = match phase {
        Phase::Requested => PHASE_REQUESTED,
        Phase::Stopping => PHASE_STOPPING,
        Phase::Done => PHASE_DONE,
    };
    if let Some(runtime) = rt_default() {
        runtime.shutdown_phase.fetch_max(value, Ordering::AcqRel);
    }
}

const INGRESS_CLOSED: usize = 1 << (usize::BITS - 1);
const INGRESS_COUNT: usize = !INGRESS_CLOSED;

/// Publication by process roots and external producers. Closing admission and
/// counting already-admitted submissions share one atomic transition, so drain
/// cannot miss a producer between admission and its scheduler handoff.
#[derive(Default)]
pub(crate) struct ExternalIngress(AtomicUsize);

pub(crate) struct IngressPermit<'a>(Option<&'a ExternalIngress>);

impl Drop for IngressPermit<'_> {
    fn drop(&mut self) {
        if let Some(ingress) = self.0 {
            ingress.0.fetch_sub(1, Ordering::Release);
            crate::program_end::idle_edge_if_parked();
        }
    }
}

impl ExternalIngress {
    fn enter(&self) -> Result<IngressPermit<'_>, ()> {
        let mut state = self.0.load(Ordering::Acquire);
        loop {
            if state & INGRESS_CLOSED != 0 || state & INGRESS_COUNT == INGRESS_COUNT {
                return Err(());
            }
            match self.0.compare_exchange_weak(
                state,
                state + 1,
                Ordering::AcqRel,
                Ordering::Acquire,
            ) {
                Ok(_) => return Ok(IngressPermit(Some(self))),
                Err(observed) => state = observed,
            }
        }
    }

    fn close(&self) {
        self.0.fetch_or(INGRESS_CLOSED, Ordering::AcqRel);
    }

    pub(crate) fn is_idle(&self) -> bool {
        self.0.load(Ordering::Acquire) & INGRESS_COUNT == 0
    }
}

/// Accepted work keeps calling peers and starting actors after a shutdown
/// request. A process root or an external producer must acquire admission
/// through its complete publication.
pub(crate) fn admit_external_work() -> Result<IngressPermit<'static>, ()> {
    if crate::execution_context::current_work_is_accepted() {
        return Ok(IngressPermit(None));
    }
    crate::runtime::rt_current_opt().map_or(Ok(IngressPermit(None)), |runtime| {
        runtime.shutdown_ingress.enter()
    })
}

/// Whether a termination request has closed admission for new root work: a
/// connection, listener or process the process root would start. Waits on
/// handles the program already holds stay admitted, and accepted actor turns
/// keep starting the work they need to finish.
pub(crate) fn refuses_new_root_work() -> bool {
    admit_external_work().is_err()
}

/// The message naming a root operation that shutdown refused.
pub(crate) fn refusal_message(operation: &str) -> String {
    format!("{operation}: refused because the runtime is shutting down")
}

/// Begin closing as a shutdown request does, before any wait is ended.
#[cfg(test)]
pub(crate) fn close_root_admission_for_test() {
    rt_current().shutdown_ingress.close();
}

pub(crate) fn external_work_is_idle() -> bool {
    rt_default().is_none_or(|runtime| runtime.shutdown_ingress.is_idle())
}

/// Read the current shutdown phase off the installed runtime.
///
/// A runtime that was never installed (a program that declares an actor type
/// but never spawns one) has never entered any shutdown phase, so this reads
/// [`PHASE_RUNNING`] rather than trapping. This does NOT relax the fail-closed
/// `rt_current()` boundary for genuine authority use elsewhere.
#[inline]
fn shutdown_phase_load(ordering: Ordering) -> i32 {
    rt_default().map_or(PHASE_RUNNING, |rt| rt.shutdown_phase.load(ordering))
}

use crate::supervisor::roots::with_supervisor_roots;
pub use crate::supervisor::roots::{
    hew_shutdown_register_supervisor, hew_shutdown_unregister_supervisor,
};

// ---------------------------------------------------------------------------
// C ABI — Phase queries
// ---------------------------------------------------------------------------

/// Return the current shutdown phase.
///
/// - 0 = running
/// - 1 = requested: admission is closed and accepted work is finishing
/// - 2 = stopping
/// - 3 = done
#[no_mangle]
pub extern "C" fn hew_shutdown_phase() -> c_int {
    shutdown_phase_load(Ordering::Acquire)
}

/// Return 1 if the runtime is in any shutdown phase (not running), else 0.
#[no_mangle]
pub extern "C" fn hew_is_shutting_down() -> c_int {
    i32::from(shutdown_phase_load(Ordering::Acquire) != PHASE_RUNNING)
}

// ---------------------------------------------------------------------------
// C ABI — Supervisor registration
// ---------------------------------------------------------------------------

#[cfg(test)]
pub(crate) fn is_supervisor_registered_for_test(
    sup: *mut crate::supervisor::HewSupervisor,
) -> bool {
    with_supervisor_roots(|sups| sups.iter().any(|candidate| candidate.0 == sup))
}

#[cfg(test)]
pub(crate) fn registered_supervisor_count_for_test() -> usize {
    with_supervisor_roots(|sups| sups.len())
}

/// Free all registered top-level supervisors without waiting for actors.
///
/// Called by [`crate::scheduler::hew_runtime_cleanup`] **after** worker
/// threads have been joined.  At that point no actor processing can
/// happen, so we simply drop the supervisor structs to release child
/// spec resources (names, `init_state`).  Actors themselves are freed
/// separately by [`crate::actor::cleanup_all_actors`].
///
/// Returns `false` if a delayed-restart timer still borrows a supervisor. The
/// caller must leave the runtime and actors installed. There is no automatic
/// retry; an embedder may explicitly invoke cleanup again after the borrower
/// drains, while one-shot process teardown leaks the retained state fail-closed.
pub(crate) unsafe fn free_registered_supervisors() -> bool {
    let to_free = with_supervisor_roots(std::mem::take);
    let mut complete = true;
    for s in to_free {
        if !s.0.is_null() {
            // SAFETY: supervisor was registered and pointer is valid.
            complete &= unsafe { crate::supervisor::free_supervisor_resources(s.0) };
        }
    }
    complete
}

/// Pin current roots under their registry lock. An absent runtime has no tree.
#[cfg(feature = "profiler")]
pub(crate) fn registered_supervisors_snapshot() -> Vec<crate::lifetime::local_handles::SupervisorPin>
{
    rt_current_opt().map_or_else(Vec::new, |rt| {
        rt.supervisor_roots.access(|sups| {
            sups.iter()
                // SAFETY: roots cannot be removed while their registry lock is held.
                .filter_map(|sup| unsafe { crate::supervisor::pin_registered_supervisor(sup.0) })
                .collect()
        })
    })
}

// ---------------------------------------------------------------------------
// Program end
// ---------------------------------------------------------------------------

/// Close outside admission and cancel future timer deliveries.
pub(crate) fn close_admission() {
    if let Some(runtime) = rt_default() {
        runtime.shutdown_ingress.close();
    }
    // Cancel periodic ticks and undue one-shots, and wait out any periodic
    // callback already sending.
    crate::timer_periodic::close_timer_admission();
    // Close the accept gate before notifying pending listener operations.
    reactor::close_listener_admission();
    crate::shutdown_signal::end_subscriptions();
}

/// Whether the program still has work: a queued, running or suspended turn, a
/// live task, a producer between admission and its handoff, a pending one-shot
/// timer, an armed restart, or a supervisor stop under way, whose hooks are
/// turns still to run. Periodic timers, idle actors and everything a
/// `#[background]` actor does are not work.
pub(crate) fn work_remains() -> bool {
    let stopping = crate::lifetime::local_handles::current_supervisor_teardowns_in_flight;
    // Sample scheduler idleness on both sides of the reactor probe. A
    // readiness delivery can remove its registration and enqueue a resume
    // between observations; the second scheduler sample closes that window.
    let any =
        !(scheduler::drain_is_idle() && reactor::drain_is_idle() && scheduler::drain_is_idle())
            || crate::timer_periodic::has_pending_one_shots()
            || crate::exit_status::has_armed_restarts()
            || stopping();
    any && (!crate::actor_names::has_background()
        || stopping()
        || crate::program_end::foreground_work_remains())
}

/// Library threads that deliver to the program's actors.
static HOST_SOURCES: AtomicUsize = AtomicUsize::new(0);

/// A library thread that delivers to the program's actors, for as long as it
/// runs: it can still wake work that waits on them. Whatever it delivered last
/// is published before it is dropped, so the program never looks stalled in
/// between.
#[derive(Debug)]
pub struct HostSource(());

impl HostSource {
    /// Count the thread about to start.
    #[must_use]
    pub fn register() -> Self {
        HOST_SOURCES.fetch_add(1, Ordering::AcqRel);
        Self(())
    }
}

impl Drop for HostSource {
    fn drop(&mut self) {
        HOST_SOURCES.fetch_sub(1, Ordering::AcqRel);
        crate::program_end::idle_edge();
    }
}

thread_local! {
    /// Whether a [`HostSource`] counts this thread.
    static HOSTED: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

impl HostSource {
    /// Run `work` as the thread this source counts.
    pub(crate) fn run(self, work: impl FnOnce()) {
        HOSTED.set(true);
        work();
        HOSTED.set(false);
        drop(self);
    }
}

/// Counted host threads blocked on the program's own work, each with the test
/// of whether what it waits for has ended. An entry stands in for its thread's
/// count: both change together under this lock, so a scan finds one or the
/// other.
static BLOCKED_HOSTS: Mutex<Vec<(u64, BlockedOn)>> = Mutex::new(Vec::new());
type BlockedOn = Box<dyn Fn() -> bool + Send>;
static NEXT_BLOCKED_HOST: AtomicU64 = AtomicU64::new(0);

/// A counted host thread blocks on the program's own work, which it waits for
/// and cannot wake. Until the guard drops the thread counts only once what it
/// waits for has ended: it can then go on.
pub(crate) struct HostBlocked(Option<u64>);

impl HostBlocked {
    pub(crate) fn enter(ended: impl Fn() -> bool + Send + 'static) -> Self {
        if !HOSTED.get() {
            return Self(None);
        }
        let id = NEXT_BLOCKED_HOST.fetch_add(1, Ordering::Relaxed);
        {
            let mut blocked = BLOCKED_HOSTS.lock_or_recover();
            blocked.push((id, Box::new(ended)));
            HOST_SOURCES.fetch_sub(1, Ordering::AcqRel);
        }
        crate::program_end::idle_edge();
        Self(Some(id))
    }
}

impl Drop for HostBlocked {
    fn drop(&mut self) {
        if let Some(id) = self.0 {
            let mut blocked = BLOCKED_HOSTS.lock_or_recover();
            HOST_SOURCES.fetch_add(1, Ordering::AcqRel);
            blocked.retain(|(entry, _)| *entry != id);
        }
    }
}

/// Whether a host thread can still deliver: one runs, or one that blocked on
/// the program's own work can go on.
fn host_threads_can_wake() -> bool {
    let blocked = BLOCKED_HOSTS.lock_or_recover();
    HOST_SOURCES.load(Ordering::Acquire) != 0 || blocked.iter().any(|(_, ended)| ended())
}

/// Whether something outside the program's own turns and timers could still
/// wake its work: an I/O wait, a library or teardown thread that delivers to
/// actors or can go on, a blocking-pool job, a signal subscription, a child
/// process's exit or a distributed node, an admitted producer or an armed
/// supervisor restart.
pub(crate) fn host_can_wake() -> bool {
    reactor::has_waiters()
        || host_threads_can_wake()
        || crate::blocking_pool::runtime_has_jobs()
        || crate::shutdown_signal::has_subscribers()
        || crate::program_end::awaits_external_request()
        || !external_work_is_idle()
        || crate::exit_status::has_armed_restarts()
        || child_exit_awaited()
        || rt_default().is_some_and(|runtime| runtime.node.is_active())
}

/// Windows reports a child's exit from the system thread pool. Elsewhere it is
/// an I/O wait.
#[cfg(windows)]
fn child_exit_awaited() -> bool {
    crate::stream::child_exits_awaited() != 0
}

#[cfg(not(windows))]
fn child_exit_awaited() -> bool {
    false
}

/// Whether anything could still wake the program's remaining work on the
/// threaded runtime: runnable or running turns, a worker that has not parked,
/// live tasks, any armed timer (periodic ones included), an armed restart,
/// which waits on a thread of its own, a producer mid-publication, or the host.
///
/// The sources are read one at a time, while a turn moves between them: its
/// wake leaves one, and its run parks it on another. Every wake schedules an
/// actor before its source stops counting, and every run parks or finishes a
/// turn, so a scan that found nothing holds only if none of that happened
/// while it looked.
pub(crate) fn can_progress() -> bool {
    let opening = turns_moved();
    // The sources are read after the opening count.
    fence(Ordering::Acquire);
    has_wake_source()
        || crate::activation::ACTIVE_ACTIVATIONS.load(Ordering::Acquire) != 0
        || turns_moved() != opening
}

/// Grows whenever an actor is scheduled and whenever a turn parks or ends.
fn turns_moved() -> u64 {
    scheduler::TASKS_SPAWNED
        .load(Ordering::Relaxed)
        .wrapping_add(crate::activation::ACTIVATIONS_COMPLETED.load(Ordering::Relaxed))
        .wrapping_add(crate::observe::coroutine_snapshot().suspends_total)
}

fn has_wake_source() -> bool {
    crate::activation::ACTIVE_ACTIVATIONS.load(Ordering::Acquire) != 0
        || crate::task_scope::checked::TaskExecution::has_live_tasks()
        || host_can_wake()
        || timer_armed()
        || (scheduler::actor_progress_available()
            && (scheduler::worker_awake() || has_runnable_actor()))
}

/// Whether an actor is queued or running. It is a wake source only while a
/// worker can run it.
fn has_runnable_actor() -> bool {
    use crate::internal::types::HewActorState;

    scheduler::has_runnable_work()
        || crate::lifetime::live_actors::snapshot_live_incarnations()
            .into_iter()
            .any(|live| {
                crate::lifetime::live_actors::pin_incarnation(live).is_some_and(|pin| {
                    let state = pin.actor().actor_state.load(Ordering::Acquire);
                    state == HewActorState::Runnable as i32
                        || state == HewActorState::Running as i32
                })
            })
}

/// Whether a timer is pending, or due with its callback still to run.
fn timer_armed() -> bool {
    let wheel = crate::timer_periodic::process_wheel();
    // SAFETY: the process wheel lives for the process once created.
    !wheel.is_null()
        && (unsafe { crate::timer_wheel::timer_wheel_next_deadline(wheel) }.is_some()
            || reactor::fires_timers())
}

/// The process root finished: run the program to its end and stop it.
/// Returns false when the stop could not finish and the runtime stays
/// installed.
pub(crate) fn finish_program() -> bool {
    if rt_default().is_none() {
        crate::program_end::leave();
        return true;
    }
    crate::program_end::finish_root();
    crate::program_end::settle();
    stop_program()
}

/// Stop every actor in order and shut the scheduler down. Returns false when
/// the stop could not finish and the runtime stays installed.
pub(crate) fn stop_program() -> bool {
    if !stop_actors() {
        return false;
    }
    scheduler::hew_sched_shutdown();
    publish_phase(Phase::Done);
    true
}

/// Block until the program has ended: its root finished, its work is done (or
/// cut by a shutdown deadline, or stalled) and every actor stopped. An
/// embedder calls this where a compiled `main` returns.
///
/// Returns 0 when the program finished its work, -2 when it could not (a
/// stall, a deadline cut, or a stop that never completed), and -3 when an
/// actor fault went unrecovered.
#[no_mangle]
pub extern "C" fn hew_shutdown_wait() -> c_int {
    if !finish_program() || crate::exit_status::unfinished_work() {
        -2
    } else if crate::exit_status::unrecovered_actor_fault() {
        -3
    } else {
        0
    }
}

/// The stop order (HEW-SPEC-2026 §5.9.4). A supervisor stop already under way
/// finishes first, then `#[background]` actors end quietly. Unsupervised
/// actors stop next: admission closes for all of them, stop is requested in
/// reverse spawn order, then they are awaited together, so their stop hooks
/// can still call supervised services. Then each top-level supervisor stops,
/// latest first, and stops its children in reverse start order. A stop hook
/// may start any of these, so the order repeats until none is left.
///
/// A stop has no limit of its own: hooks run as long as they need. Work that
/// nothing can wake is a stall (§5.9.5), which is reported: every parked
/// handler turn is cancelled, so a hook waiting on one goes on; a stuck hook is
/// then terminated, and an actor whose cleanup still waits after that is left
/// behind while the rest of the program stops. False when one was left
/// behind; the runtime then stays installed.
pub(crate) fn stop_actors() -> bool {
    stop_in_order(StopSelection::Unsupervised)
}

/// Stop every actor still live, latest spawn first and awaited together: a
/// runtime torn down without the program's end, by an embedder's handle or a
/// test. Supervisor roots stay registered for runtime cleanup to sweep.
pub(crate) fn stop_remaining_actors() -> bool {
    stop_in_order(StopSelection::All)
}

fn stop_in_order(selection: StopSelection) -> bool {
    let Some(runtime) = rt_default() else {
        return true;
    };
    runtime.shutdown_ingress.close();
    crate::timer_periodic::quiesce_periodic_timers();
    reactor::close_listener_admission();
    // Actors that not even termination could end.
    let mut left: Vec<ActorIncarnation> = Vec::new();
    let unfinished = |selection, left: &[ActorIncarnation]| {
        let mut actors = crate::lifetime::live_actors::unfinished_in_reverse_spawn_order(selection);
        actors.retain(|live| !left.contains(live));
        actors
    };
    let mut confirmed = false;
    loop {
        // A supervisor stop under way, such as one `main` or a stop hook
        // requested, finishes first, hooks included: they may still call any
        // actor the order ends next, a `#[background]` one included. A runtime
        // torn down without the program's end stops supervised actors itself,
        // and its cleanup bounds the stops under way.
        if selection == StopSelection::Unsupervised && await_supervisor_stops() {
            confirmed = false;
            continue;
        }
        // `#[background]` actors go next, quietly, and so do any that a stop
        // hook starts (HEW-SPEC-2026 §5.9.1).
        let background = unfinished(StopSelection::Background, &left);
        if !background.is_empty() {
            if let Ended::Stuck(stuck) = end_together(&background, Request::Terminate) {
                left.extend(stuck);
            }
            confirmed = false;
            continue;
        }
        let actors = unfinished(selection, &left);
        if !actors.is_empty() {
            if let Ended::Stuck(stuck) = end_together(&actors, Request::Stop) {
                left.extend(stuck);
            }
            confirmed = false;
            continue;
        }
        let roots = if selection == StopSelection::Unsupervised {
            crate::supervisor::roots::take_supervisor_roots()
        } else {
            Vec::new()
        };
        // A tree handed back to runtime cleanup stays with it: taking it
        // again would find it handed back again.
        let mut stopped = false;
        for root in roots.into_iter().rev() {
            stopped |= root.stop();
        }
        if stopped {
            confirmed = false;
            continue;
        }
        if confirmed {
            return left.is_empty();
        }
        // Confirm the selection once the runtime is quiet: a spawn may still
        // be publishing. Work that is stuck now has no later phase to end it.
        if end_together(&[], Request::Stop) != Ended::Quiet {
            return false;
        }
        confirmed = true;
    }
}

/// Wait for the supervisor stops already under way: each finishes on its
/// owner's thread, which recovers a stall in it. Returns whether any was under
/// way.
fn await_supervisor_stops() -> bool {
    use crate::lifetime::local_handles::current_supervisor_teardowns_in_flight as under_way;
    if !under_way() {
        return false;
    }
    loop {
        let edge = crate::program_end::EdgeSample::take();
        if !under_way() {
            return true;
        }
        if crate::driver::active() {
            // A queued stop is a participant: running it finishes it. One that
            // nothing can finish is left to runtime cleanup, which fails closed.
            if crate::driver::advance_program(under_way) == crate::driver::Advance::Stuck {
                return false;
            }
        } else {
            edge.wait(None);
        }
    }
}

use crate::lifetime::live_actors::ActorIncarnation;

/// An actor whose end was requested: its completion, and whether it has been
/// terminated since.
type Stopping = (
    ActorIncarnation,
    std::sync::Arc<crate::actor_native::NativeActorCompletion>,
    bool,
);

/// How the stop sequence ends an actor.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Request {
    /// Its `#[on(stop)]` hooks run. One that nothing can wake is a stall.
    Stop,
    /// `terminate` semantics for a `#[background]` actor: no hook runs.
    Terminate,
}

/// Where a group the stop sequence ended came to rest.
#[derive(Clone, PartialEq, Eq, Debug)]
enum Ended {
    /// Every one finished and the runtime is quiet.
    Quiet,
    /// Every one finished, but work outside the group is stuck: work of an
    /// actor the order ends later, which that phase recovers.
    Elsewhere,
    /// These could not be ended, even by termination: what their cleanup
    /// waits for cannot arrive.
    Stuck(Vec<ActorIncarnation>),
}

/// Close admission for the whole group, request each actor's end in the given
/// order, then wait until every one has finished and the runtime is quiet.
/// Once nothing can wake anything, the stall cancels every parked handler
/// turn; when nothing more can be cancelled the group's stuck members are
/// terminated, and those still stuck after that are returned.
fn end_together(actors: &[ActorIncarnation], request: Request) -> Ended {
    let mut stopping = request_together(actors, request);
    let settled = |stopping: &[Stopping]| {
        stopping
            .iter()
            .all(|(_, completion, _)| completion.is_finished())
            && runtime_is_quiet()
    };
    // The driver steps once more after a quiet sample, so a wake published
    // between its probes is seen. A thread sees one as an idle edge.
    let mut quiet = false;
    loop {
        let edge = crate::program_end::EdgeSample::take();
        if settled(&stopping) {
            if quiet || (!crate::driver::active() && edge.is_current()) {
                return Ended::Quiet;
            }
            quiet = crate::driver::active();
            if !quiet {
                continue;
            }
        } else {
            quiet = false;
        }
        if crate::driver::active() {
            if crate::driver::advance_program(|| !settled(&stopping))
                == crate::driver::Advance::Recheck
                || quiet
            {
                continue;
            }
        } else if !crate::program_end::stop_stalled() {
            edge.wait(None);
            continue;
        }
        // Nothing can wake anything now; a stop that finished meanwhile is no
        // stall.
        if settled(&stopping) {
            continue;
        }
        let ours = stopping
            .iter()
            .any(|(_, completion, terminated)| !completion.is_finished() && !*terminated);
        if !ours
            && !crate::driver::active()
            && crate::lifetime::local_handles::current_supervisor_teardowns_in_flight()
        {
            // What is stuck belongs to a supervisor stop under way, whose
            // owner recovers it and raises an edge as it goes on. The driver
            // offers its parked stops the stall before it reports one.
            edge.wait(None);
            continue;
        }
        if stopping
            .iter()
            .all(|(_, completion, _)| completion.is_finished())
        {
            return Ended::Elsewhere;
        }
        // A hook that waits on a parked handler turn is answered once that
        // turn is cancelled.
        let Some(_escalation) = crate::program_end::report_stop_stall() else {
            continue;
        };
        if !ours {
            return Ended::Stuck(
                stopping
                    .iter()
                    .filter(|(_, completion, _)| !completion.is_finished())
                    .map(|(live, _, _)| *live)
                    .collect(),
            );
        }
        for (live, completion, terminated) in &mut stopping {
            if completion.is_finished() || *terminated {
                continue;
            }
            *terminated = true;
            if let Some(pin) = crate::lifetime::live_actors::pin_incarnation(*live) {
                // SAFETY: the identity pin retains this exact allocation for
                // the request.
                unsafe {
                    crate::actor::begin_end(pin.as_ptr(), crate::actor_native::EndCause::Stall);
                };
            }
        }
    }
}

/// Close admission for the whole group, then request each actor's end in the
/// given order.
fn request_together(actors: &[ActorIncarnation], request: Request) -> Vec<Stopping> {
    let pinned: Vec<_> = actors
        .iter()
        .filter_map(|&live| {
            let pin = crate::lifetime::live_actors::pin_incarnation(live)?;
            let completion = pin.actor().native_completion().cloned()?;
            Some((live, pin, completion))
        })
        .collect();
    if request == Request::Stop {
        for (_, pin, completion) in &pinned {
            if !completion.is_finished() {
                // SAFETY: the identity pin retains this exact allocation.
                unsafe { crate::actor::close_admission(pin.as_ptr()) };
            }
        }
    }
    pinned
        .into_iter()
        .map(|(live, pin, completion)| {
            if !completion.is_finished() {
                // SAFETY: the identity pin retains this exact allocation for
                // the request. Workers own its cleanup continuation.
                unsafe {
                    match request {
                        Request::Stop => crate::actor::hew_actor_stop(pin.as_ptr()),
                        Request::Terminate => crate::actor::hew_actor_terminate(pin.as_ptr()),
                    }
                }
            }
            (live, completion, request == Request::Terminate)
        })
        .collect()
}

/// Whether the scheduler and reactor are quiet. A `#[background]` actor that a
/// stop hook started is left for the stop sequence to terminate, so in a
/// program that declares one only foreground work counts.
fn runtime_is_quiet() -> bool {
    if crate::actor_names::has_background() {
        return !crate::program_end::foreground_work_remains();
    }
    scheduler::drain_is_idle() && reactor::drain_is_idle() && scheduler::drain_is_idle()
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Serialize a shutdown test AND install a default `RuntimeInner`.
    ///
    /// Under the explicit-install model the shutdown phase and supervisor-root
    /// list are runtime authorities, so every shutdown test must have a runtime
    /// installed before it touches them. `crate::runtime_test_guard()` installs
    /// a fresh worker-less default runtime (phase starts at `PHASE_RUNNING`,
    /// supervisor roots empty) and serializes on the shared scheduler-test lock;
    /// the install is reclaimed when the guard drops.
    fn shutdown_test_guard() -> crate::RuntimeTestGuard {
        crate::runtime_test_guard()
    }

    /// Reset the installed runtime's shutdown state back to a clean running
    /// baseline mid-test (e.g. after a prior phase transition). The guard
    /// already starts each test from this baseline; this is for tests that
    /// transition the phase and then want to re-assert from running.
    fn reset_shutdown_state() {
        rt_current()
            .shutdown_phase
            .store(PHASE_RUNNING, Ordering::Release);
        let ingress = &rt_current().shutdown_ingress;
        assert!(
            ingress.is_idle(),
            "test reset must not retire an active producer"
        );
        ingress.0.store(0, Ordering::Release);

        for root in crate::supervisor::roots::take_supervisor_roots() {
            root.stop();
        }
    }

    #[test]
    fn external_publication_keeps_shutdown_drain_active_until_handoff() {
        let _guard = shutdown_test_guard();
        let permit = admit_external_work().expect("running runtime accepts external work");
        rt_current().shutdown_ingress.close();
        assert!(
            admit_external_work().is_err(),
            "late producers must be rejected"
        );
        assert!(
            !scheduler::drain_is_idle(),
            "an admitted producer has not handed its message to the scheduler yet"
        );
        drop(permit);
        assert!(
            scheduler::drain_is_idle(),
            "the completed producer has drained"
        );
    }

    #[test]
    fn initial_phase_is_running() {
        assert_eq!(
            (PHASE_RUNNING, PHASE_REQUESTED, PHASE_STOPPING, PHASE_DONE),
            (0, 1, 2, 3),
            "shutdown phases keep their documented C ABI numbering"
        );
        let _guard = shutdown_test_guard();
        reset_shutdown_state();
        assert_eq!(shutdown_phase_load(Ordering::Acquire), PHASE_RUNNING);
    }

    #[test]
    fn is_shutting_down_returns_zero_when_running() {
        let _guard = shutdown_test_guard();
        reset_shutdown_state();
        assert_eq!(hew_is_shutting_down(), 0);
    }

    #[test]
    fn register_null_supervisor_is_noop() {
        let _guard = shutdown_test_guard();
        reset_shutdown_state();
        // SAFETY: null pointer is explicitly handled.
        unsafe { hew_shutdown_register_supervisor(std::ptr::null_mut()) };
        // No crash = success.
    }

    #[test]
    fn unregister_null_supervisor_is_noop() {
        let _guard = shutdown_test_guard();
        reset_shutdown_state();
        // SAFETY: null pointer is explicitly handled.
        unsafe { hew_shutdown_unregister_supervisor(std::ptr::null_mut()) };
    }

    #[test]
    fn hew_shutdown_phase_reflects_state() {
        let _guard = shutdown_test_guard();
        reset_shutdown_state();
        // Just test the accessor against the atomic.
        let prev = shutdown_phase_load(Ordering::Acquire);
        assert_eq!(hew_shutdown_phase(), prev);
    }

    /// Negative test: Unregistering a supervisor that was never registered is a no-op.
    #[test]
    fn unregister_nonexistent_supervisor_is_noop() {
        let _guard = shutdown_test_guard();
        reset_shutdown_state();

        // Create a mock supervisor that was never registered.
        // SAFETY: hew_supervisor_new is safe to call with valid parameters.
        let mock_supervisor = unsafe { crate::supervisor::hew_supervisor_new(1, 3, 60) };

        // This should not crash or deadlock.
        // SAFETY: mock_supervisor is a valid pointer, unregistering is safe.
        unsafe { hew_shutdown_unregister_supervisor(mock_supervisor) };

        // Clean up the mock supervisor.
        // SAFETY: mock_supervisor is a valid pointer that we own.
        unsafe { crate::supervisor::hew_supervisor_stop(mock_supervisor) };
    }

    // ---------------------------------------------------------------------------
    // Mutex poison-recovery tests
    // ---------------------------------------------------------------------------

    /// `hew_shutdown_register_supervisor` must proceed even when the runtime's
    /// `supervisor_roots` lock was previously poisoned.
    #[test]
    fn register_supervisor_recovers_from_poisoned_mutex() {
        let _guard = shutdown_test_guard();
        reset_shutdown_state();

        // Poison the mutex by panicking inside the closure.
        let _ = std::panic::catch_unwind(|| {
            with_supervisor_roots(|_| panic!("intentional poison"));
        });
        assert!(
            rt_current().supervisor_roots.is_poisoned_for_test(),
            "mutex must be poisoned"
        );

        // The mutex is now poisoned.  hew_shutdown_register_supervisor must
        // not silently skip — it must recover and register the supervisor.
        // SAFETY: hew_supervisor_new is safe to call with valid parameters.
        let sup = unsafe { crate::supervisor::hew_supervisor_new(1, 3, 60) };
        // SAFETY: sup is a valid pointer returned by hew_supervisor_new.
        unsafe { hew_shutdown_register_supervisor(sup) };

        assert!(
            is_supervisor_registered_for_test(sup),
            "register must succeed even after mutex poison"
        );

        // Must stop `sup` before reset_shutdown_state() to avoid re-entrant
        // lock deadlock: hew_supervisor_stop calls hew_shutdown_unregister_supervisor
        // which also acquires supervisor_roots; reset_shutdown_state holds
        // that lock while calling hew_supervisor_stop.
        // SAFETY: sup is a valid pointer we own.
        unsafe { crate::supervisor::hew_supervisor_stop(sup) };

        reset_shutdown_state();
    }

    /// `hew_shutdown_unregister_supervisor` must proceed even when the runtime's
    /// `supervisor_roots` lock was previously poisoned.
    #[test]
    fn unregister_supervisor_recovers_from_poisoned_mutex() {
        let _guard = shutdown_test_guard();
        reset_shutdown_state();

        // Register a supervisor first (mutex is clean at this point).
        // SAFETY: hew_supervisor_new is safe to call with valid parameters.
        let sup = unsafe { crate::supervisor::hew_supervisor_new(1, 3, 60) };
        // SAFETY: sup is a valid pointer.
        unsafe { hew_shutdown_register_supervisor(sup) };
        assert!(is_supervisor_registered_for_test(sup));

        // Poison the mutex by panicking inside the closure.
        let _ = std::panic::catch_unwind(|| {
            with_supervisor_roots(|_| panic!("intentional poison"));
        });
        assert!(
            rt_current().supervisor_roots.is_poisoned_for_test(),
            "mutex must be poisoned"
        );

        // Unregister must recover from the poison and actually remove the entry.
        // SAFETY: sup is a valid pointer previously registered.
        unsafe { hew_shutdown_unregister_supervisor(sup) };

        assert!(
            !is_supervisor_registered_for_test(sup),
            "unregister must succeed even after mutex poison"
        );

        // sup is no longer in the list; free its resources directly.
        // SAFETY: sup is a valid pointer we own.
        unsafe { crate::supervisor::hew_supervisor_stop(sup) };

        reset_shutdown_state();
    }

    /// `free_registered_supervisors` must drain all supervisors even when the
    /// runtime's `supervisor_roots` lock was previously poisoned.
    #[test]
    fn free_registered_supervisors_recovers_from_poisoned_mutex() {
        let _guard = shutdown_test_guard();
        reset_shutdown_state();

        // SAFETY: hew_supervisor_new is safe to call with valid parameters.
        let sup = unsafe { crate::supervisor::hew_supervisor_new(1, 3, 60) };
        // SAFETY: sup is a valid pointer.
        unsafe { hew_shutdown_register_supervisor(sup) };

        // Poison the mutex by panicking inside the closure.
        let _ = std::panic::catch_unwind(|| {
            with_supervisor_roots(|_| panic!("intentional poison"));
        });
        assert!(
            rt_current().supervisor_roots.is_poisoned_for_test(),
            "mutex must be poisoned"
        );

        // SAFETY: worker threads are not running in this unit-test context;
        // calling free_registered_supervisors mirrors the cleanup call site.
        unsafe { free_registered_supervisors() };

        // After the call the list must be empty (supervisor was freed).
        assert!(
            !is_supervisor_registered_for_test(sup),
            "free_registered_supervisors must drain even after mutex poison"
        );

        reset_shutdown_state();
    }

    /// The stop sequence takes the root list through `lock_or_recover`, so a
    /// poisoned registry still yields its supervisors to be stopped.
    #[test]
    fn stop_program_stops_roots_even_after_mutex_poison() {
        let _guard = shutdown_test_guard();
        reset_shutdown_state();

        // SAFETY: hew_supervisor_new is safe to call with valid parameters.
        let sup = unsafe { crate::supervisor::hew_supervisor_new(1, 3, 60) };
        // SAFETY: sup is a valid pointer.
        unsafe { hew_shutdown_register_supervisor(sup) };
        let _ = std::panic::catch_unwind(|| {
            with_supervisor_roots(|_| panic!("intentional poison"));
        });
        assert!(
            rt_current().supervisor_roots.is_poisoned_for_test(),
            "mutex must be poisoned"
        );

        assert!(stop_program(), "an idle program stops completely");
        assert_eq!(hew_shutdown_phase(), PHASE_DONE);
        assert!(
            !is_supervisor_registered_for_test(sup),
            "the stop sequence must stop every registered root"
        );
        reset_shutdown_state();
    }

    /// A program whose root finished with no work left is done at once, and
    /// the end runs Stopping then Done.
    #[test]
    fn an_idle_program_ends_as_soon_as_its_root_finishes() {
        let _guard = shutdown_test_guard();
        reset_shutdown_state();
        assert!(!work_remains(), "a fresh runtime holds no work");
        assert!(finish_program(), "an idle program stops completely");
        assert_eq!(hew_shutdown_phase(), PHASE_DONE);
        reset_shutdown_state();
    }

    /// Active work holds the program; finished work releases it, on every
    /// round rather than latching after the first answer.
    #[test]
    fn active_work_holds_the_program_until_it_finishes() {
        let _guard = shutdown_test_guard();
        reset_shutdown_state();
        for round in 0..8 {
            scheduler::ACTIVE_WORKERS.fetch_add(1, Ordering::Release);
            assert!(work_remains(), "round {round}: a running turn is work");
            assert!(can_progress(), "round {round}: a running turn can progress");
            scheduler::ACTIVE_WORKERS.fetch_sub(1, Ordering::Release);
            assert!(!work_remains(), "round {round}: finished work releases it");
        }
        reset_shutdown_state();
    }

    /// The first request closes root admission and publishes the requested
    /// phase; a repeat changes neither, and a request after cleanup began is
    /// refused.
    #[test]
    fn a_request_closes_root_admission_once() {
        let _guard = shutdown_test_guard();
        reset_shutdown_state();
        assert!(admit_external_work().is_ok());
        crate::program_end::hew_shutdown_request(-1, 0, false);
        assert_eq!(hew_shutdown_phase(), PHASE_REQUESTED);
        assert!(refuses_new_root_work(), "a request refuses new root work");
        assert!(
            reactor::listener_admission_closed(),
            "a request stops listeners admitting"
        );
        crate::program_end::hew_shutdown_request(-1, 0, false);
        assert_eq!(
            hew_shutdown_phase(),
            PHASE_REQUESTED,
            "repeats are idempotent"
        );
        assert!(finish_for_cleanup());
        assert!(crate::program_end::is_closed());
        reactor::reset_listener_admission();
        crate::timer_periodic::reset_periodic_admission();
        rt_current().shutdown_ingress.0.store(0, Ordering::Release);
        reset_shutdown_state();
    }

    /// Returning from `main` is not a request: admission stays open and the
    /// phase stays running until the program's work has ended.
    #[test]
    fn a_finished_root_requests_nothing() {
        let _guard = shutdown_test_guard();
        reset_shutdown_state();
        crate::program_end::finish_root();
        assert_eq!(hew_shutdown_phase(), PHASE_RUNNING);
        assert!(admit_external_work().is_ok(), "admission stays open");
        crate::program_end::settle();
        assert_eq!(hew_shutdown_phase(), PHASE_STOPPING);
        reset_shutdown_state();
    }
}
