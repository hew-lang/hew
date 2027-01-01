//! One child's stop (spec 5.10.2) in its supervisor's teardown, and the bound
//! a graceful stop carries, which belongs to the stopping actor's own end.
#[allow(
    clippy::wildcard_imports,
    reason = "submodule split from a single large file; re-exports its parent scope"
)]
use super::*;

/// The incarnation a stop's bound cuts when it passes.
#[derive(Debug)]
struct Bound(crate::lifetime::live_actors::ActorIncarnation);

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
    pub(crate) fn arm(actor: crate::lifetime::live_actors::ActorIncarnation, at_ns: u64) -> Self {
        let bound = Arc::new(Bound(actor));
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

/// End a child no role holds, one its supervisor refused, as `request` asks. A
/// stop has its declaration's `stop:` bound (`stop_ns`, negative for none).
pub(super) fn end_detached(
    child: &crate::lifetime::live_actors::ActorPin,
    request: crate::supervision::Request,
    stop_ns: i64,
) {
    use crate::actor_native::EndCause;
    use crate::supervision::Request;
    let cause = match request {
        Request::Terminate => EndCause::Terminate,
        Request::Stop if stop_ns == 0 => EndCause::Bound,
        Request::Stop => EndCause::Stop,
    };
    // SAFETY: the pin keeps the child live.
    unsafe { actor::begin_end(child.as_ptr(), cause) };
    if let (Some(completion), Ok(stop_ns @ 1..)) =
        (child.actor().native_completion(), u64::try_from(stop_ns))
    {
        completion.bound_stop(
            incarnation(child.actor()),
            crate::clock::runtime_now_ns().saturating_add(stop_ns),
        );
    }
}

fn incarnation(actor: &HewActor) -> crate::lifetime::live_actors::ActorIncarnation {
    crate::lifetime::live_actors::ActorIncarnation::from_parts(actor.id, actor.local_pid_id)
}

/// One child's stop in its supervisor's teardown: begun as any graceful stop,
/// which its own `stop:` clause bounds, and finished when the child's cleanup,
/// stop hooks included, has run. The supervisor's own deadline can only bring
/// the bound forward, and a stop that turns into termination cuts it.
pub(super) struct ChildStop {
    child: crate::lifetime::live_actors::ActorIncarnation,
    completion: Arc<crate::actor_native::NativeActorCompletion>,
    control: Arc<crate::lifetime::local_handles::SupervisorControl>,
    cut: bool,
}

impl ChildStop {
    /// Begin stopping `child`, or `None` when it is gone already.
    pub(super) fn begin(
        child: crate::lifetime::live_actors::ActorIncarnation,
        control: &Arc<crate::lifetime::local_handles::SupervisorControl>,
    ) -> Option<Self> {
        use crate::supervision::Request;
        let pin = crate::lifetime::live_actors::pin_incarnation(child)?;
        let completion = Arc::clone(pin.actor().native_completion()?);
        let cut = control.terminating();
        let request = if cut {
            Request::Terminate
        } else {
            Request::Stop
        };
        // SAFETY: the pin keeps the child live.
        unsafe { actor::begin_end(pin.as_ptr(), executor::end_cause(&pin, request)) };
        if let Some(remaining) = control.remaining_stop_ms().filter(|_| !cut) {
            completion.bound_stop(
                child,
                crate::clock::runtime_now_ns().saturating_add(remaining.saturating_mul(1_000_000)),
            );
        }
        Some(Self {
            child,
            completion,
            control: Arc::clone(control),
            cut,
        })
    }

    #[cfg(feature = "stall-dump")]
    pub(super) fn describe(&self) -> String {
        format!("{:?} {}", self.child, self.completion.describe())
    }

    /// Whether the supervisor's stop turned into termination since.
    fn due(&self) -> bool {
        !self.cut && self.control.terminating()
    }

    /// Whether a stall left the child behind: its cleanup can never finish,
    /// so the child is never freed.
    pub(super) fn left(&self) -> bool {
        self.completion.is_left()
    }

    /// Whether a poll would find the stop further on.
    pub(super) fn can_advance(&self) -> bool {
        self.completion.is_settled() || self.due()
    }

    /// Cut the stop when it is due, and report whether it has ended.
    pub(super) fn poll(&mut self) -> bool {
        if !self.completion.is_finished() && self.due() {
            self.cut = true;
            if let Some(pin) = crate::lifetime::live_actors::pin_incarnation(self.child) {
                // SAFETY: the pin keeps the child live.
                unsafe {
                    actor::begin_end(pin.as_ptr(), crate::actor_native::EndCause::Terminate);
                }
            }
        }
        self.completion.is_finished()
    }
}

unsafe extern "C" fn stop_bound_elapsed(data: *mut c_void) {
    // SAFETY: the bound handed this timer one reference; firing releases it.
    let bound = unsafe { Arc::from_raw(data.cast::<Bound>()) };
    // A stop that has finished left no incarnation to pin.
    if let Some(pin) = crate::lifetime::live_actors::pin_incarnation(bound.0) {
        // SAFETY: the pin keeps the incarnation live while its end is cut.
        unsafe { actor::begin_end(pin.as_ptr(), crate::actor_native::EndCause::Bound) };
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
