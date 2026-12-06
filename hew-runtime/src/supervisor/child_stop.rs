//! One child's stop (spec 5.10.2): the value a supervisor's teardown and its
//! group restart hold while a child ends, and the only holder of a `stop:`
//! bound. A teardown that interrupts a group restart takes the group's stops
//! over and finishes them inside their own bounds.
#[allow(
    clippy::wildcard_imports,
    reason = "submodule split from a single large file; re-exports its parent scope"
)]
use super::*;

/// What a stop's bound sets when it passes.
struct Bound {
    elapsed: AtomicBool,
    /// The holder that looks again when the bound passes: a group restart's
    /// waker. A teardown looks again on the idle edge the bound raises.
    waker: Option<Arc<crate::wake::OwnedWaker>>,
}

/// One child's stop: begun as the supervisor stops any child, and finished
/// when the child's cleanup, stop hooks included, has run. A graceful stop
/// that outlasts its bound, or whose supervisor's stop turns into
/// termination, is cut.
pub(super) struct ChildStop {
    /// The stopping actor; null for a nested supervisor, which its own
    /// teardown stops and frees.
    child: *mut HewActor,
    completion: Option<Arc<crate::actor_native::NativeActorCompletion>>,
    /// The stopping supervisor's control: the bound it inherits and whether
    /// its stop terminates.
    control: Option<Arc<crate::lifetime::local_handles::SupervisorControl>>,
    bound: Arc<Bound>,
    timer: Option<crate::timer_wheel::HewTimerHandle>,
    cut: bool,
}

// SAFETY: the holder owns the detached child until its stop ends; whichever
// one thread polls the holder holds the stop.
unsafe impl Send for ChildStop {}

impl ChildStop {
    /// Begin stopping `child`, detached from its slot: `stop: 0s` cuts it at
    /// once, as does a supervisor stop that already terminates; otherwise its
    /// running turn and queued requests finish first, within the child's own
    /// `stop:` bound and the bound its supervisor's stop inherits. A
    /// worker-less runtime stops it synchronously, as no queued request could
    /// run there. `group` names the group restart the stop belongs to, and
    /// `waker` is woken when the bound passes.
    ///
    /// # Safety
    ///
    /// The caller owns the live, detached `child` until the stop ends.
    pub(super) unsafe fn begin(
        child: *mut HewActor,
        stop_ns: i64,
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
            bound: Arc::new(Bound {
                elapsed: AtomicBool::new(false),
                waker,
            }),
            timer: None,
            cut: false,
        };
        // SAFETY: as above.
        let groups = unsafe { record_stop_origin(child, group, stop.control.clone()) };
        if !crate::platform::executor::actor_progress_available() {
            // SAFETY: as above.
            unsafe { actor::hew_actor_stop(child) };
        } else if stop_ns == 0 {
            stop.cut = true;
            // SAFETY: as above.
            unsafe { actor::begin_end(child, crate::actor_native::EndCause::Bound) };
        } else if stop.terminating() {
            stop.cut = true;
            // SAFETY: as above.
            unsafe { actor::begin_end(child, crate::actor_native::EndCause::Terminate) };
        } else {
            let at_ns = stop.bound_at(stop_ns);
            // SAFETY: as above.
            unsafe { actor::begin_end(child, crate::actor_native::EndCause::Stop) };
            stop.timer = at_ns.and_then(|at_ns| arm_stop_bound(&stop.bound, at_ns));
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
            bound: Arc::new(Bound {
                elapsed: AtomicBool::new(false),
                waker: None,
            }),
            timer: None,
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

    /// The child's cleanup, stop hooks included, has finished. A stop hook
    /// parked at a suspension point leaves the actor Suspended, which is not
    /// Running yet is not finished either.
    pub(super) fn finished(&self) -> bool {
        self.completion.as_ref().map_or_else(
            || actor_is_supervisor_quiescent(self.child),
            |completion| completion.is_finished(),
        )
    }

    /// Whether the stop is due a cut: graceful still, and its bound has
    /// passed or its supervisor's stop now terminates.
    fn overran(&self) -> bool {
        !self.cut
            && !self.child.is_null()
            && (self.bound.elapsed.load(Ordering::Acquire) || self.terminating())
    }

    /// Whether a poll would find the stop further on.
    pub(super) fn can_advance(&self) -> bool {
        self.finished() || self.overran()
    }

    /// Take the stop as far as it goes: cut it when it is due, and report
    /// whether it has ended.
    pub(super) fn poll(&mut self) -> bool {
        if self.finished() {
            return true;
        }
        if self.overran() {
            let cause = if self.terminating() {
                crate::actor_native::EndCause::Terminate
            } else {
                crate::actor_native::EndCause::Bound
            };
            self.cut_for(cause);
        }
        self.finished()
    }

    /// Whether a stall could still cut this stop.
    pub(super) fn can_stall(&self) -> bool {
        !self.cut && !self.child.is_null() && !self.finished()
    }

    /// A stall: cut a graceful stop whose hook waits on work that cannot
    /// arrive. False when there is nothing left to cut.
    pub(super) fn stall(&mut self) -> bool {
        if !self.can_stall() {
            return false;
        }
        self.cut_for(crate::actor_native::EndCause::Stall);
        true
    }

    /// A worker-less runtime finishes a stop begun while workers ran at once:
    /// nothing else will run the actor's remaining turns.
    pub(super) fn finish_now(&mut self) {
        if self.child.is_null() || self.finished() {
            return;
        }
        self.cut = true;
        self.disarm();
        // SAFETY: the holder owns the detached, unfinished child.
        unsafe { actor::hew_actor_stop(self.child) };
    }

    fn cut_for(&mut self, cause: crate::actor_native::EndCause) {
        self.cut = true;
        self.disarm();
        // SAFETY: the holder owns the detached child until its stop ends, and
        // an unfinished one has not been freed.
        unsafe { actor::begin_end(self.child, cause) };
    }

    fn disarm(&mut self) {
        let Some(timer) = self.timer.take() else {
            return;
        };
        // SAFETY: the handle names this wheel's entry; a fired entry is not
        // found, and its callback released the reference.
        let data = unsafe {
            crate::timer_wheel::hew_timer_wheel_remove(
                crate::timer_periodic::global_wheel(),
                timer.entry,
                timer.generation,
            )
        };
        if !data.is_null() {
            // SAFETY: removal handed the unfired reference back.
            drop(unsafe { Arc::from_raw(data.cast::<Bound>()) });
        }
    }
}

impl Drop for ChildStop {
    fn drop(&mut self) {
        self.disarm();
    }
}

unsafe extern "C" fn stop_bound_elapsed(data: *mut c_void) {
    // SAFETY: the stop handed this timer one reference; firing releases it.
    let bound = unsafe { Arc::from_raw(data.cast::<Bound>()) };
    bound.elapsed.store(true, Ordering::Release);
    if let Some(waker) = &bound.waker {
        waker.wake();
    }
    crate::program_end::idle_edge();
}

/// Arm a stop's bound, a runtime-clock instant, on the process wheel. A
/// wheel that cannot hold it leaves the bound passed.
fn arm_stop_bound(bound: &Arc<Bound>, at_ns: u64) -> Option<crate::timer_wheel::HewTimerHandle> {
    let wheel = crate::timer_periodic::global_wheel();
    if wheel.is_null() {
        bound.elapsed.store(true, Ordering::Release);
        return None;
    }
    let data = Arc::into_raw(Arc::clone(bound)).cast_mut().cast::<c_void>();
    // SAFETY: the process wheel lives for the process; the callback or the
    // removal in `ChildStop::disarm` releases the one reference it holds.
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
        drop(unsafe { Arc::from_raw(data.cast::<Bound>()) });
        bound.elapsed.store(true, Ordering::Release);
        return None;
    }
    Some(timer)
}
