//! One child's stop (spec 5.10.2): the value a supervisor's teardown and its
//! group restart hold while a child ends, and the only holder of a `stop:`
//! bound. A teardown that interrupts a group restart takes the group's stops
//! over and finishes them inside their own bounds.
#[allow(
    clippy::wildcard_imports,
    reason = "submodule split from a single large file; re-exports its parent scope"
)]
use super::*;

/// What a stop's bound does when it passes: it cuts the incarnation itself,
/// then wakes its holder.
#[derive(Debug)]
struct Bound {
    /// The incarnation the bound cuts.
    actor: crate::lifetime::live_actors::ActorIncarnation,
    /// The holder that looks again when the bound passes: a group restart's
    /// waker. A teardown looks again on the idle edge the bound raises.
    waker: Option<Arc<crate::wake::OwnedWaker>>,
}

/// A graceful stop's bound, armed on the process wheel: when it passes it ends
/// the incarnation with `Bound` if the stop has not finished. Dropping it
/// disarms it.
#[derive(Debug)]
pub(crate) struct StopBound {
    /// The wheel the bound is armed on, and its entry there.
    timer: Option<(
        *mut crate::timer_wheel::HewTimerWheel,
        crate::timer_wheel::HewTimerHandle,
    )>,
    at_ns: u64,
}

// SAFETY: the wheel and handle only name the entry for its removal, which the
// wheel's generation check makes safe from any thread.
unsafe impl Send for StopBound {}

impl StopBound {
    /// Arm a bound on `actor` at the runtime-clock instant `at_ns`. A wheel
    /// that cannot hold it cuts at once.
    pub(crate) fn arm(
        actor: crate::lifetime::live_actors::ActorIncarnation,
        at_ns: u64,
        waker: Option<Arc<crate::wake::OwnedWaker>>,
    ) -> Self {
        let bound = Arc::new(Bound { actor, waker });
        Self {
            timer: arm_stop_bound(bound, at_ns),
            at_ns,
        }
    }

    /// The runtime-clock instant the bound cuts at.
    pub(crate) fn at_ns(&self) -> u64 {
        self.at_ns
    }
}

impl Drop for StopBound {
    fn drop(&mut self) {
        let Some((wheel, timer)) = self.timer.take() else {
            return;
        };
        // SAFETY: the handle names this wheel's entry; a fired entry is not
        // found, and its callback released the reference.
        let data = unsafe {
            crate::timer_wheel::hew_timer_wheel_remove(wheel, timer.entry, timer.generation)
        };
        if !data.is_null() {
            // SAFETY: removal handed the unfired reference back.
            drop(unsafe { Arc::from_raw(data.cast::<Bound>()) });
        }
    }
}

/// Stop a child no slot holds, one never published or one removed, within
/// its declaration's `stop:` bound (`stop_ns`, negative for none). The
/// runtime frees it once the stop ends; the bound, once armed, cuts it by
/// itself.
///
/// # Safety
///
/// `child` is live and owned by the caller.
pub(super) unsafe fn stop_detached(child: *mut HewActor, stop_ns: i64) {
    if stop_ns == 0 {
        // SAFETY: forwarded from this function's contract.
        unsafe { actor::begin_end(child, crate::actor_native::EndCause::Bound) };
        return;
    }
    // SAFETY: as above.
    unsafe { actor::begin_end(child, crate::actor_native::EndCause::Stop) };
    if let Ok(stop_ns) = u64::try_from(stop_ns) {
        // SAFETY: as above.
        let a = unsafe { &*child };
        // Nothing holds this stop: the bound fires once and releases itself.
        std::mem::forget(StopBound::arm(
            crate::lifetime::live_actors::ActorIncarnation::from_parts(a.id, a.local_pid_id),
            crate::clock::runtime_now_ns().saturating_add(stop_ns),
            None,
        ));
    }
}

/// One child's stop: begun as the supervisor stops any child, and finished
/// when the child's cleanup, stop hooks included, has run. A graceful stop
/// that outlasts its bound is cut by the bound; one whose supervisor's stop
/// turns into termination is cut by its holder.
pub(super) struct ChildStop {
    /// The stopping actor; null for a nested supervisor, which its own
    /// teardown stops and frees.
    child: *mut HewActor,
    completion: Option<Arc<crate::actor_native::NativeActorCompletion>>,
    /// The stopping supervisor's control: the bound it inherits and whether
    /// its stop terminates.
    control: Option<Arc<crate::lifetime::local_handles::SupervisorControl>>,
    bound: Option<StopBound>,
    cut: bool,
}

// SAFETY: the holder owns the detached child until its stop ends; whichever
// one thread polls the holder holds the stop.
unsafe impl Send for ChildStop {}

impl ChildStop {
    /// Begin stopping `child`, detached from its slot: `stop: 0s` cuts it at
    /// once, as does a supervisor stop that already terminates; otherwise its
    /// running turn and queued requests finish first, within the child's own
    /// `stop:` bound and the bound its supervisor's stop inherits. `group`
    /// names the group restart the stop belongs to, `waker` is woken when the
    /// bound passes, and `taken_over` is the bound of a stop of the child
    /// already under way.
    ///
    /// # Safety
    ///
    /// The caller owns the live, detached `child` until the stop ends.
    pub(super) unsafe fn begin(
        child: *mut HewActor,
        stop_ns: i64,
        taken_over: Option<StopBound>,
        group: Option<Arc<GroupStop>>,
        control: Option<Arc<crate::lifetime::local_handles::SupervisorControl>>,
        waker: Option<Arc<crate::wake::OwnedWaker>>,
    ) -> Self {
        // SAFETY: the caller owns the live child.
        let completion = unsafe { (*child).native_completion().cloned() };
        let mut stop = Self {
            child,
            completion,
            control,
            bound: None,
            cut: false,
        };
        // SAFETY: as above.
        let groups = unsafe { record_stop_origin(child, group, stop.control.clone()) };
        if stop_ns == 0 {
            stop.cut = true;
            // SAFETY: as above.
            unsafe { actor::begin_end(child, crate::actor_native::EndCause::Bound) };
        } else if stop.terminating() {
            stop.cut = true;
            // SAFETY: as above.
            unsafe { actor::begin_end(child, crate::actor_native::EndCause::Terminate) };
        } else {
            // SAFETY: as above.
            unsafe { actor::begin_end(child, crate::actor_native::EndCause::Stop) };
            // A stop already under way keeps its own bound: the holder takes
            // it over, and arms another only for an earlier one it inherits.
            stop.bound = match (stop.bound_at(stop_ns), taken_over) {
                (Some(at_ns), Some(taken)) if taken.at_ns() <= at_ns => Some(taken),
                (None, taken) => taken,
                (Some(at_ns), _) => {
                    // SAFETY: as above.
                    let a = unsafe { &*child };
                    Some(StopBound::arm(
                        crate::lifetime::live_actors::ActorIncarnation::from_parts(
                            a.id,
                            a.local_pid_id,
                        ),
                        at_ns,
                        waker,
                    ))
                }
            };
        }
        for group in &groups {
            group.wake_waits();
        }
        stop
    }

    /// The stop of a nested supervisor a group restart detached: its own
    /// teardown bounds and finishes it, and this waits for its completion.
    pub(super) fn nested(completion: Arc<crate::actor_native::NativeActorCompletion>) -> Self {
        Self {
            child: ptr::null_mut(),
            completion: Some(completion),
            control: None,
            bound: None,
            cut: false,
        }
    }

    /// The runtime-clock instant at which the stop is cut: the earlier of the
    /// child's own bound and the one its supervisor's stop inherits, neither
    /// when there is none.
    fn bound_at(&self, stop_ns: i64) -> Option<u64> {
        let own = u64::try_from(stop_ns).ok();
        let inherited = self
            .control
            .as_ref()
            .and_then(|control| control.remaining_stop_ms())
            .map(|remaining| remaining.saturating_mul(1_000_000));
        let bound = match (own, inherited) {
            (Some(own), Some(inherited)) => Some(own.min(inherited)),
            (own, inherited) => own.or(inherited),
        }?;
        Some(crate::clock::runtime_now_ns().saturating_add(bound))
    }

    fn terminating(&self) -> bool {
        self.control
            .as_ref()
            .is_some_and(|control| control.terminating())
    }

    /// The stopping actor, null for a nested supervisor.
    pub(super) fn child(&self) -> *mut HewActor {
        self.child
    }

    /// The state of the completion that reports this stop's end, if any.
    #[cfg(feature = "stall-dump")]
    pub(super) fn describe_completion(&self) -> String {
        self.completion
            .as_ref()
            .map_or_else(|| String::from("none"), |completion| completion.describe())
    }

    /// Whether a completion wakes the holder when the stop ends. An actor
    /// built through the raw spawn API has none: its end shows only as the
    /// program's next idle edge.
    pub(super) fn reports_end(&self) -> bool {
        self.completion.is_some()
    }

    /// The child's cleanup, stop hooks included, has finished. A stop hook
    /// parked at a suspension point leaves the actor Suspended, which is not
    /// Running yet is not finished either.
    pub(super) fn finished(&self) -> bool {
        self.completion.as_ref().map_or_else(
            || {
                // SAFETY: the holder owns the detached child until its stop
                // ends.
                let child = unsafe { &*self.child };
                // No terminate callback is still running.
                let callback_done = !child.terminate_called.load(Ordering::Acquire)
                    || child.terminate_finished.load(Ordering::Acquire);
                // Its end, if it ended by itself, has reached this supervisor:
                // the publication reads the supervisor a finished stop frees.
                let published = child.ends_unpublished.load(Ordering::Acquire) == 0;
                callback_done && actor_is_supervisor_quiescent(self.child) && published
            },
            |completion| completion.is_finished(),
        )
    }

    /// Whether the holder is due to cut the stop: graceful still, and its
    /// supervisor's stop now terminates. A bound cuts by itself.
    fn due(&self) -> bool {
        !self.cut && !self.child.is_null() && self.terminating()
    }

    /// Whether a stall left the child behind: its cleanup can never finish,
    /// so the child is never freed.
    pub(super) fn left(&self) -> bool {
        self.completion
            .as_ref()
            .is_some_and(|completion| completion.is_left())
    }

    /// Whether a poll would find the stop further on.
    pub(super) fn can_advance(&self) -> bool {
        self.finished() || self.left() || self.due()
    }

    /// Take the stop as far as it goes: cut it when it is due, and report
    /// whether it has ended.
    pub(super) fn poll(&mut self) -> bool {
        if self.finished() {
            return true;
        }
        if self.due() {
            self.cut_for(crate::actor_native::EndCause::Terminate);
        }
        self.finished()
    }

    /// A worker-less runtime finishes a stop begun while workers ran at once:
    /// nothing else will run the actor's remaining turns, so it is cut.
    pub(super) fn finish_now(&mut self) {
        if self.child.is_null() || self.finished() {
            return;
        }
        self.cut_for(crate::actor_native::EndCause::Terminate);
    }

    fn cut_for(&mut self, cause: crate::actor_native::EndCause) {
        self.cut = true;
        self.bound = None;
        // SAFETY: the holder owns the detached child until its stop ends, and
        // an unfinished one has not been freed.
        unsafe { actor::begin_end(self.child, cause) };
    }
}

unsafe extern "C" fn stop_bound_elapsed(data: *mut c_void) {
    // SAFETY: the bound handed this timer one reference; firing releases it.
    let bound = unsafe { Arc::from_raw(data.cast::<Bound>()) };
    // A stop that has finished left no incarnation to pin.
    if let Some(pin) = crate::lifetime::live_actors::pin_incarnation(bound.actor) {
        // SAFETY: the pin keeps the incarnation live while its end is cut.
        unsafe { actor::begin_end(pin.as_ptr(), crate::actor_native::EndCause::Bound) };
    }
    if let Some(waker) = &bound.waker {
        waker.wake();
    }
    crate::program_end::idle_edge();
}

/// Arm a bound, a runtime-clock instant, on the process wheel. A wheel that
/// cannot hold it cuts at once.
fn arm_stop_bound(
    bound: Arc<Bound>,
    at_ns: u64,
) -> Option<(
    *mut crate::timer_wheel::HewTimerWheel,
    crate::timer_wheel::HewTimerHandle,
)> {
    let wheel = crate::timer_periodic::global_wheel();
    let data = Arc::into_raw(bound).cast_mut().cast::<c_void>();
    if wheel.is_null() {
        // SAFETY: the reference is ours; the callback consumes it.
        unsafe { stop_bound_elapsed(data) };
        return None;
    }
    // SAFETY: the process wheel lives for the process; the callback or the
    // removal in `StopBound::drop` releases the one reference it holds.
    let timer = unsafe {
        crate::timer_wheel::timer_wheel_schedule_precise_handle(
            wheel,
            crate::timer_deadline::Deadline::from_nanos(at_ns),
            stop_bound_elapsed,
            data,
        )
    };
    if timer.entry.is_null() {
        // SAFETY: the wheel refused the entry, so the reference is ours.
        unsafe { stop_bound_elapsed(data) };
        return None;
    }
    Some((wheel, timer))
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Where the crashed child's end stands: 1 once it is terminal and about
    /// to reach its supervisor, 2 once it may.
    static END: (Mutex<u8>, Condvar) = (Mutex::new(0), Condvar::new());

    thread_local! {
        /// Whether this thread carries the crash.
        static CARRIES_END: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
    }

    fn end_is_at(stage: u8) {
        *END.0.lock_or_recover() = stage;
        END.1.notify_all();
    }

    fn wait_for_end_at(stage: u8) {
        let (at, moved) = &END;
        let (_at, wait) = moved
            .wait_timeout_while(
                at.lock_or_recover(),
                std::time::Duration::from_secs(30),
                |at| *at != stage,
            )
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        assert!(!wait.timed_out(), "the end never reached stage {stage}");
    }

    fn hold_the_end(event: std::ffi::c_int) {
        if event == actor::HEW_ACTOR_CRASH_TEARDOWN_AFTER_EXIT_PROPAGATION && CARRIES_END.get() {
            end_is_at(1);
            wait_for_end_at(2);
        }
    }

    /// A child with no native completion crashes on another thread, which is
    /// held after the child is terminal and before it tells its supervisor.
    /// The child's stop is not finished until that publication has returned:
    /// it reads the supervisor, which a finished stop lets its owner free.
    #[test]
    fn a_stop_of_a_crashed_child_waits_for_its_end_to_reach_the_supervisor() {
        struct Child(*mut HewActor);
        // SAFETY: the test keeps the actor live until both threads are done.
        unsafe impl Send for Child {}

        let _runtime = crate::runtime_test_guard();
        let _scheduler = crate::scheduler::NoWorkerSchedulerForTest::install();
        end_is_at(0);
        // SAFETY: an empty actor owns no state.
        let child = unsafe { actor::hew_actor_spawn(ptr::null_mut(), 0, None) };
        actor::hew_actor_set_crash_teardown_order_hook(Some(hold_the_end));
        let carried = Child(child);
        let (held, stop) = std::thread::scope(|scope| {
            scope.spawn(move || {
                let carried = carried;
                CARRIES_END.set(true);
                // SAFETY: the test keeps the actor live through the trap.
                unsafe {
                    actor::hew_actor_trap(carried.0, crate::internal::types::HEW_TRAP_USER_PANIC);
                }
            });
            wait_for_end_at(1);
            // SAFETY: the test owns the live child, which no slot holds.
            let stop = unsafe { ChildStop::begin(child, 0, None, None, None, None) };
            let held = stop.finished();
            end_is_at(2);
            (held, stop)
        });
        actor::hew_actor_set_crash_teardown_order_hook(None);
        let published = stop.finished();
        drop(stop);
        // SAFETY: the crash has ended and nothing else holds the actor.
        unsafe { actor::hew_actor_free(child) };
        assert_eq!(
            (held, published),
            (false, true),
            "(finished while the end was held, finished once it was published)"
        );
    }
}
