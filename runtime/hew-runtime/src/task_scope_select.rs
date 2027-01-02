//! Borrowed readiness observation for source selection. A selection registers
//! its sources in arm order — a checked task, actor call or stream receive — and an
//! optional timer last. Observing readiness never consumes a source: the
//! winning branch performs the ordinary await or receive.

use super::{checked, retain, HewCheckedTaskWait, HewTask, COMPLETION_ORDER, PENDING, TAKEN};
use crate::actor_call_native::HewActorCall;
use crate::actor_native::wait_graph::{
    hew_actor_wait_edge_fault, hew_actor_wait_edge_free, hew_actor_wait_edge_pending,
    hew_actor_wait_edge_prepare, polled_in_turn, select_alternatives, Alternatives,
    HewActorWaitEdge,
};
use crate::async_io::{hew_async_io_free, request_status, AsyncIoStatus, HewAsyncIo};
use crate::coro_sleep::{hew_coro_sleep_free, hew_coro_sleep_new, timer_status, HewCoroSleep};
use crate::coro_state::{hew_coro_state_is_cancelled, CoroStatus};
use crate::lifetime::live_actors::ActorIncarnation;
use crate::stream::{HewStream, SelectReadiness};
use crate::util::MutexExt;
use crate::wake::{HewWaker, OwnedWaker};
use std::ptr;
use std::sync::atomic::Ordering;
use std::sync::Arc;

/// Poll result when no registered selection source or timer is ready yet.
pub const HEW_SELECT_POLL_PENDING: i64 = -1;
/// Poll result when a registered source is invalid or its timer failed.
pub const HEW_SELECT_POLL_ERROR: i64 = -2;
/// Poll result when polling diagnosed an actor wait cycle or refusal.
pub const HEW_SELECT_POLL_CYCLE: i64 = -3;

/// One registered source. Sources keep arm order, so the poll result is the
/// arm's own index and the timer's index is the source count.
#[derive(Debug)]
enum SelectSource {
    /// The surrounding SIR lifetime owns this ephemeral call, including every
    /// losing and fault edge; selection borrows only its readiness.
    ActorCall {
        operation: *mut HewActorCall,
        ready_order: Option<u64>,
    },
    /// An independently retained observation of a checked task handle.
    Task(HewCheckedTaskWait),
    /// A borrowed receive plus the completion order stamped when its readiness
    /// was first observed. The selection never consumes an element: a pipe
    /// reports its queue, a socket stream owns a readability watch, and a
    /// file stream's next read never waits.
    Read {
        /// A direct connection has only the reactor watch.
        stream: Option<ptr::NonNull<HewStream>>,
        ready_order: Option<u64>,
        waker: Arc<OwnedWaker>,
        readable: *const HewAsyncIo,
        /// Reactor handle watched by `readable`, for sharing across duplicate arms.
        watch_key: Option<i32>,
        /// True for the sole arm that owns and frees `readable`.
        owns_readable: bool,
        deadline: crate::channel_core::actor_result::WaitDeadline,
        cap: crate::request_deadline::RequestDeadline,
        /// The actors a pending generator waits on. `None` when a source
        /// outside the graph can make the stream ready.
        waits_on: Option<Vec<ActorIncarnation>>,
    },
}

/// Independently retained observations of the source handles and optional timer.
#[derive(Debug)]
pub struct HewCheckedTaskSelect {
    join: Option<crate::program_end::TaskJoin>,
    sources: Vec<SelectSource>,
    timer: *mut HewCoroSleep,
    waker: *const HewWaker,
    /// Borrowed invocation retained by the generated selection's lexical life.
    invocation: *mut crate::coro_state::HewCoroState,
    /// Its actor turn's wait on every alternative at once.
    wait: *mut HewActorWaitEdge,
    /// A source this selection cannot observe. The poll answers the cycle
    /// status so the selecting actor traps with this message on its own turn,
    /// instead of the process aborting under a program the checker admits.
    refusal: Option<String>,
}

impl Drop for HewCheckedTaskSelect {
    fn drop(&mut self) {
        for source in &self.sources {
            if let SelectSource::Read {
                stream,
                readable,
                owns_readable,
                ..
            } = source
            {
                if let Some(core) = stream
                    // SAFETY: selection cleanup still owns the exclusive observation.
                    .map(|ptr| unsafe { ptr.as_ref() })
                    .and_then(HewStream::pipe_core)
                {
                    core.end_actor_read(false);
                }
                if *owns_readable {
                    // SAFETY: the selection owns each watch, which reads nothing.
                    unsafe { hew_async_io_free(*readable) };
                }
            }
        }
        // SAFETY: the selection uniquely owns this timer and all observations.
        unsafe { hew_coro_sleep_free(self.timer) };
        // SAFETY: the selection owns this optional wait registration.
        unsafe { hew_actor_wait_edge_free(self.wait) };
    }
}

/// Open a selection over the caller's waker. Sources are registered in arm
/// order, and the timer is armed last so it starts after every observation.
///
/// # Safety
/// The retained waker descriptor obeys its contract and stays live for the
/// selection. Free the returned selection exactly once.
#[no_mangle]
pub unsafe extern "C" fn hew_checked_task_select_new(
    waker: *const HewWaker,
) -> *mut HewCheckedTaskSelect {
    Box::into_raw(Box::new(HewCheckedTaskSelect {
        join: None,
        sources: Vec::new(),
        timer: ptr::null_mut(),
        waker,
        invocation: ptr::null_mut(),
        wait: ptr::null_mut(),
        refusal: None,
    }))
}

/// Bind an enclosing strict actor turn before any source is registered.
///
/// # Safety
/// Selection and invocation state are live, selection has not been polled,
/// and the invocation remains retained until selection is freed.
#[no_mangle]
pub unsafe extern "C" fn hew_checked_task_select_set_context(
    selection: *mut HewCheckedTaskSelect,
    state: *const crate::coro_state::HewCoroState,
) {
    // SAFETY: the caller retains the invocation through the selection's lifetime.
    unsafe { (*selection).invocation = state.cast_mut() };
}

/// Register a borrowed ephemeral actor completion in source order.
///
/// # Safety
/// Both handles are live and the surrounding scope retains the operation until
/// the selection is freed. No other observer consumes its reply.
#[no_mangle]
pub unsafe extern "C" fn hew_checked_task_select_add_actor(
    selection: *mut HewCheckedTaskSelect,
    operation: *mut HewActorCall,
) {
    // SAFETY: the caller uniquely drives the live selection.
    unsafe {
        (*selection).sources.push(SelectSource::ActorCall {
            operation,
            ready_order: None,
        });
    };
}

/// Register one checked task observation without transferring its ownership.
///
/// # Safety
/// `selection` is the live handle from `hew_checked_task_select_new` and
/// `task` is a live checked handle that outlives this selection.
#[no_mangle]
pub unsafe extern "C" fn hew_checked_task_select_add_task(
    selection: *mut HewCheckedTaskSelect,
    task: *mut HewTask,
) {
    if selection.is_null() {
        return;
    }
    // SAFETY: the observation acquires its own task reference before passing
    // that reference to the wait constructor.
    unsafe {
        let selection = &mut *selection;
        retain(task);
        let wait = HewCheckedTaskWait::new(task, selection.waker, false);
        selection.sources.push(SelectSource::Task(wait));
    }
}

/// Register one borrowed stream receive. Readiness is observed, never taken:
/// a pipe reports its queue, a socket stream is watched for readability, and a
/// regular file or in-memory stream is ready at once because its next read
/// never waits. A checked generator drives its ordinary suspension path until
/// a complete item is published, retaining that item if another arm wins.
/// A file stream over a pipe, device or terminal can wait on its next read,
/// so it refuses: the selecting actor
/// traps on its own turn and its supervisor rules on the crash.
///
/// # Safety
/// `selection` is the live handle from `hew_checked_task_select_new` and
/// `stream` is a live stream that outlives this selection.
#[no_mangle]
pub unsafe extern "C" fn hew_checked_task_select_add_stream(
    selection: *mut HewCheckedTaskSelect,
    stream: *mut HewStream,
) {
    if selection.is_null() {
        return;
    }
    // SAFETY: the caller owns the selection for the duration of this call.
    let selection = unsafe { &mut *selection };
    // SAFETY: the stream is a live borrowed handle per the caller's contract.
    let (readable, watch_key, owns_readable) =
        match unsafe { stream.as_ref() }.filter(|stream| stream.pipe_core().is_none()) {
            Some(stream) => {
                let watch_key = stream.select_watch_handle();
                if let Some(existing) = watch_key.and_then(|key| selection.find_watch(key)) {
                    (existing, watch_key, false)
                } else {
                    // SAFETY: stream backing and borrowed waker remain live for readiness registration.
                    let arm_result = unsafe { stream.arm_select_readiness(selection.waker) };
                    match arm_result {
                        Ok(watch) => (watch, watch_key, true),
                        Err(reason) => {
                            selection.refusal.get_or_insert_with(|| reason.to_string());
                            (ptr::null(), None, false)
                        }
                    }
                }
            }
            None => (ptr::null(), None, false),
        };
    let Some(stream) = ptr::NonNull::new(stream) else {
        selection
            .refusal
            .get_or_insert_with(|| "invalid stream receive".into());
        return;
    };
    selection.add_read(
        Some(stream),
        readable,
        watch_key,
        owns_readable,
        crate::request_deadline::RequestDeadline::default(),
    );
}

/// Watch the borrowed TCP handle without starting a receive. The winning
/// branch invokes Connection.recv after the selection releases its watch.
///
/// # Safety
/// The selection, its waker and the connection remain live until detach.
#[cfg(not(target_arch = "wasm32"))]
#[no_mangle]
pub unsafe extern "C" fn hew_checked_task_select_add_connection(
    selection: *mut HewCheckedTaskSelect,
    connection: i32,
) {
    // SAFETY: the caller retains the connection and observation.
    unsafe { hew_checked_task_select_add_connection_until(selection, connection, -1) };
}

/// Share the non-consuming socket watch, keeping each arm's expiry independent.
///
/// # Safety
/// The selection, waker and connection remain live until detach.
#[cfg(not(target_arch = "wasm32"))]
#[no_mangle]
pub unsafe extern "C" fn hew_checked_task_select_add_connection_until(
    selection: *mut HewCheckedTaskSelect,
    connection: i32,
    expiry_ns: i64,
) {
    let cap = crate::request_deadline::RequestDeadline::from_raw(expiry_ns);
    // SAFETY: the caller retains the exclusive observation.
    let Some(selection) = (unsafe { selection.as_mut() }) else {
        return;
    };
    if let Some(existing) = selection.find_watch(connection) {
        selection.add_read(None, existing, Some(connection), false, cap);
        return;
    }
    // SAFETY: the connection and waker outlive this non-consuming watch.
    let readable = unsafe { crate::async_io::start_readiness_watch(connection, selection.waker) };
    selection.add_read(None, readable, Some(connection), true, cap);
}

impl HewCheckedTaskSelect {
    fn find_watch(&self, key: i32) -> Option<*const HewAsyncIo> {
        self.sources.iter().find_map(|source| match source {
            SelectSource::Read {
                readable,
                watch_key: Some(existing),
                ..
            } if *existing == key && !readable.is_null() => Some(*readable),
            _ => None,
        })
    }

    fn add_read(
        &mut self,
        stream: Option<ptr::NonNull<HewStream>>,
        readable: *const HewAsyncIo,
        watch_key: Option<i32>,
        owns_readable: bool,
        cap: crate::request_deadline::RequestDeadline,
    ) {
        self.sources.push(SelectSource::Read {
            stream,
            ready_order: None,
            // SAFETY: the caller's retained waker descriptor is live.
            waker: Arc::new(unsafe { OwnedWaker::retain(&*self.waker) }),
            readable,
            watch_key,
            owns_readable,
            deadline: crate::channel_core::actor_result::WaitDeadline::default(),
            cap,
            waits_on: None,
        });
    }
}

/// Arm the selection's timer after every source has been registered.
///
/// # Safety
/// `selection` is the live handle from `hew_checked_task_select_new` and has
/// no timer yet.
#[no_mangle]
pub unsafe extern "C" fn hew_checked_task_select_arm_timer(
    selection: *mut HewCheckedTaskSelect,
    duration_ns: i64,
) {
    if selection.is_null() {
        return;
    }
    // SAFETY: caller provides a retained-target descriptor with the selection.
    unsafe {
        let selection = &mut *selection;
        selection.timer = hew_coro_sleep_new(duration_ns, selection.waker);
    }
}

/// Return a ready source's arm index, or the source count when the timer wins.
/// Pending is -1; an invalid consumed source or failed timer is -2.
/// When several sources are ready, arm order breaks the tie.
///
/// # Safety
/// `selection` is a live observation owned by the caller. Its tasks have no
/// concurrent consuming observer; checked source ownership establishes this.
#[no_mangle]
pub unsafe extern "C" fn hew_checked_task_select_poll(selection: *mut HewCheckedTaskSelect) -> i64 {
    // A generator that an arm reads may park the turn through this poll.
    let through = crate::turn_poll::ParkThrough::open();
    // SAFETY: caller retains the observation throughout this poll.
    through.call(|| unsafe { poll_selection(selection, false) })
}

/// Select the earliest completion, even when several sources are already ready.
/// Arm order breaks an equal completion-order tie.
///
/// # Safety
/// The same retained observation contract as `hew_checked_task_select_poll`.
#[no_mangle]
pub unsafe extern "C" fn hew_checked_task_select_poll_first(
    selection: *mut HewCheckedTaskSelect,
) -> i64 {
    // A generator that an arm reads may park the turn through this poll.
    let through = crate::turn_poll::ParkThrough::open();
    // SAFETY: caller retains the observation throughout this poll.
    through.call(|| unsafe { poll_selection(selection, true) })
}

unsafe fn poll_selection(selection: *mut HewCheckedTaskSelect, first_completion: bool) -> i64 {
    // SAFETY: caller retains the observation throughout this poll.
    let selection = unsafe { &mut *selection };
    if selection.refusal.is_some() {
        return HEW_SELECT_POLL_CYCLE;
    }
    // A source can take an item as it is polled. Leave it to other receivers.
    if crate::program_end::main_ends_here() {
        return HEW_SELECT_POLL_PENDING;
    }
    let mut alternatives = selection.alternatives();
    loop {
        // SAFETY: the selection owns its wait; arming it precedes every
        // predicate.
        unsafe { selection.rearm(alternatives.as_deref()) };
        // SAFETY: the selection's invocation polls it.
        if let Some(index) = unsafe { selection.poll_sources(first_completion) } {
            if let Ok(arm) = usize::try_from(index) {
                if crate::program_end::main_ends_here() {
                    return HEW_SELECT_POLL_PENDING;
                }
                selection.notify_selected_winner(arm);
            }
            return index;
        }
        // A source can resolve its target, or a generator park, only as it is
        // polled: arm what they wait on before checking the sources again.
        let parked = selection.alternatives();
        if parked == alternatives {
            break;
        }
        alternatives = parked;
    }
    // A cancellation that fired before the wait was armed has its wake pending,
    // and the next poll leaves the selection.
    // SAFETY: a selection with a wait retains its invocation.
    if selection.wait.is_null() || unsafe { hew_coro_state_is_cancelled(selection.invocation) } != 0
    {
        return HEW_SELECT_POLL_PENDING;
    }
    if selection.join.is_none()
        && selection.timer.is_null()
        && selection
            .sources
            .iter()
            .all(|source| matches!(source, SelectSource::Task(_)))
    {
        selection.join =
            crate::program_end::TaskJoin::new(selection.sources.iter().filter_map(|source| {
                match source {
                    SelectSource::Task(wait) => Some(wait.task),
                    _ => None,
                }
            }));
    }
    // SAFETY: all alternatives are still pending after the matching prepare.
    match unsafe { hew_actor_wait_edge_pending(selection.wait) } {
        0 => HEW_SELECT_POLL_PENDING,
        _ => HEW_SELECT_POLL_CYCLE,
    }
}

impl HewCheckedTaskSelect {
    /// The actors this selection waits on, besides tasks of its own turn.
    /// `None` when a source outside the graph can resume it.
    fn alternatives(&self) -> Option<Vec<ActorIncarnation>> {
        // SAFETY: a bound selection retains its invocation.
        let in_turn = !self.invocation.is_null() && unsafe { polled_in_turn(self.invocation) };
        if !self.timer.is_null() || !in_turn {
            return None;
        }
        let mut targets = Vec::new();
        for source in &self.sources {
            match source {
                SelectSource::Task(_) => {}
                SelectSource::ActorCall { operation, .. } => {
                    // SAFETY: the surrounding SIR lifetime retains every call.
                    targets.push(unsafe { &**operation }.target?);
                }
                SelectSource::Read { waits_on, .. } => targets.extend(waits_on.as_ref()?),
            }
        }
        Some(targets)
    }

    /// Arm the wait on `alternatives`, or withdraw it when there is none.
    ///
    /// # Safety
    /// The selection's invocation polls it.
    unsafe fn rearm(&mut self, alternatives: Option<&[ActorIncarnation]>) {
        // SAFETY: the selection exclusively owns its wait.
        unsafe {
            let current = self.wait.as_ref();
            let replaced = match (current, alternatives) {
                (Some(wait), Some(targets)) => !wait.waits_on(targets),
                (wait, targets) => wait.is_some() || targets.is_some(),
            };
            if replaced {
                hew_actor_wait_edge_free(self.wait);
                self.wait = alternatives.map_or(ptr::null_mut(), |targets| {
                    select_alternatives(targets.to_vec())
                });
            }
            hew_actor_wait_edge_prepare(self.wait, self.invocation);
        }
    }

    /// Sweep every source once, returning the poll result of one that is ready.
    ///
    /// # Safety
    /// The selection retains every source, and its invocation polls it.
    unsafe fn poll_sources(&mut self, first_completion: bool) -> Option<i64> {
        let mut first = None;
        for (index, source) in self.sources.iter_mut().enumerate() {
            let order = match source {
                SelectSource::ActorCall {
                    operation,
                    ready_order,
                } => {
                    if let Some(order) = *ready_order {
                        order
                    } else {
                        // SAFETY: readiness borrows the owned operation without taking.
                        let status = unsafe { (**operation).poll() };
                        if status == -1 {
                            continue;
                        }
                        if status < 0 {
                            return Some(HEW_SELECT_POLL_ERROR);
                        }
                        let order = COMPLETION_ORDER.fetch_add(1, Ordering::Relaxed);
                        *ready_order = Some(order);
                        order
                    }
                }
                SelectSource::Task(wait) => {
                    // SAFETY: each wait independently retains the checked task storage.
                    let state = unsafe { checked(wait.task) }.lock_or_recover();
                    let status = state.outcome();
                    if status == TAKEN {
                        return Some(HEW_SELECT_POLL_ERROR);
                    }
                    if status == PENDING {
                        continue;
                    }
                    state.order
                }
                SelectSource::Read {
                    stream,
                    ready_order,
                    waker,
                    readable,
                    deadline,
                    cap,
                    waits_on,
                    ..
                } => {
                    if let Some(order) = *ready_order {
                        order
                    } else {
                        // SAFETY: the selection retains this source through the
                        // poll and visits one borrowed receiver at a time.
                        let stream = stream.as_mut().map(|ptr| unsafe { ptr.as_mut() });
                        let ready = match stream.as_deref().and_then(HewStream::pipe_core) {
                            Some(core) if deadline.expired(core, waker) => true,
                            Some(core) => {
                                *waits_on = core.start_actor_read(waker).map(|actor| vec![actor]);
                                core.poll_recv_ready(waker) != 0
                            }
                            None if stream.as_deref().is_none_or(HewStream::is_transport)
                                && deadline.observe_until(waker, *cap) =>
                            {
                                true
                            }
                            None if readable.is_null() => {
                                let Some(stream) = stream else {
                                    return Some(HEW_SELECT_POLL_ERROR);
                                };
                                if self.invocation.is_null()
                                    && stream.select_readiness() == SelectReadiness::Generator
                                {
                                    return Some(HEW_SELECT_POLL_ERROR);
                                }
                                // SAFETY: set_context retains the parent invocation,
                                // and the selection exclusively polls its borrowed Stream.
                                unsafe {
                                    let collecting = (!self.invocation.is_null())
                                        .then(|| Alternatives::begin(self.invocation))
                                        .flatten();
                                    let ready = stream.poll_select_generator(self.invocation);
                                    *waits_on = collecting.and_then(Alternatives::end);
                                    ready.unwrap_or(true)
                                }
                            }
                            None => {
                                // SAFETY: the selection owns this live watch.
                                let status = unsafe { request_status(*readable) };
                                status != AsyncIoStatus::Pending as i32
                            }
                        };
                        if !ready {
                            continue;
                        }
                        // A closed, faulted or failed stream is ready too: the
                        // winning arm's receive resolves it to `None` or its fault.
                        let order = COMPLETION_ORDER.fetch_add(1, Ordering::Relaxed);
                        *ready_order = Some(order);
                        order
                    }
                }
            };
            if !first_completion {
                return Some(i64::try_from(index).unwrap_or(HEW_SELECT_POLL_ERROR));
            }
            let candidate = (order, index);
            first = Some(first.map_or(candidate, |previous| std::cmp::min(previous, candidate)));
        }
        if let Some((_, index)) = first {
            return Some(i64::try_from(index).unwrap_or(HEW_SELECT_POLL_ERROR));
        }
        self.poll_timer()
    }

    fn notify_selected_winner(&self, index: usize) {
        if let Some(SelectSource::Read { readable, .. }) = self.sources.get(index) {
            if !readable.is_null() {
                // SAFETY: the selection retains every live watch until drop.
                unsafe { (**readable).mark_selected_read_timeout() };
            }
        }
    }

    fn poll_timer(&self) -> Option<i64> {
        if !self.timer.is_null() {
            // SAFETY: the selection owns its timer until detached.
            let status = unsafe { timer_status(self.timer) };
            if status == CoroStatus::Complete as i32 {
                return Some(i64::try_from(self.sources.len()).unwrap_or(HEW_SELECT_POLL_ERROR));
            }
            if status != CoroStatus::Pending as i32 {
                return Some(HEW_SELECT_POLL_ERROR);
            }
        }
        None
    }
}

/// Materialize the proven actor knot reported by a -3 poll result.
///
/// # Safety
/// The selection is live and its last poll diagnosed an actor wait cycle.
#[no_mangle]
pub unsafe extern "C" fn hew_checked_task_select_fault(
    selection: *mut HewCheckedTaskSelect,
) -> *mut crate::fault::HewFault {
    // SAFETY: the selection is live per the caller's contract.
    if let Some(reason) = unsafe { &(*selection).refusal } {
        return Box::into_raw(Box::new(crate::fault::HewFault::with_message(
            crate::internal::types::HEW_TRAP_USER_PANIC,
            reason.clone(),
        )));
    }
    // SAFETY: the selection retains its diagnosed edge until this copy returns.
    unsafe { hew_actor_wait_edge_fault((*selection).wait) }
}

/// Detach every observation without consuming or cancelling a source.
/// Late notifications retain their own readiness target, never frame storage.
///
/// # Safety
/// `selection` is null or the uniquely owned live handle, with no active poll.
#[no_mangle]
pub unsafe extern "C" fn hew_checked_task_select_free(selection: *mut HewCheckedTaskSelect) {
    if !selection.is_null() {
        // SAFETY: caller transfers the unique selection allocation.
        drop(unsafe { Box::from_raw(selection) });
    }
}
