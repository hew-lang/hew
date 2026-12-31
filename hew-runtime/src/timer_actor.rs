//! Actor-owned one-shot requests on the shared timer wheel.

use std::ffi::c_void;
use std::ptr::{self, NonNull};
use std::sync::{Arc, Mutex};

use crate::lifetime::live_actors::ActorIncarnation;
use crate::mailbox::HewMsgEnvelope;
use crate::timer_deadline::Deadline;
use crate::timer_wheel::{HewTimerHandle, HewTimerWheel};

mod admission;
pub(crate) use admission::Admission;
mod protocol;
use protocol::{Firing, Request as Protocol};

#[derive(Debug)]
struct Request {
    protocol: Protocol<NonNull<HewMsgEnvelope>>,
    pending: Option<HewTimerHandle>,
}

pub(crate) type Delivery = Box<TimerDelivery>;

pub(crate) enum TimerDelivery {
    OneShot(protocol::Delivery<Arc<OneShot>>),
    Periodic(crate::timer_periodic::QueuedTick),
}

// Keep the envelope's private timer seat one pointer wide on every target.
const _: () = assert!(size_of::<Option<Delivery>>() == size_of::<Option<Arc<OneShot>>>());

impl protocol::DeliveryOwner for Arc<OneShot> {
    fn start(&self) -> bool {
        self.started()
    }
    fn discarded(&self) {
        OneShot::discarded(self);
    }
}

/// One owner arbitrates firing, handler start, cancellation and overdue.
/// The registry owns the request independently of the source cancellation handle.
#[derive(Debug)]
pub struct OneShot {
    actor: ActorIncarnation,
    registry_key: usize,
    message: i32,
    wheel: *mut HewTimerWheel,
    pub(crate) due_at: Deadline,
    overdue_ns: Option<u64>,
    reject: bool,
    admission: Admission,
    request: Mutex<Request>,
}

// SAFETY: the request mutex owns its envelope and wheel handle. Actor access
// always acquires a live-incarnation pin; no callback retains an actor pointer.
unsafe impl Send for OneShot {}
// SAFETY: all mutable state is protected by the request mutex.
unsafe impl Sync for OneShot {}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Loss {
    Deadline,
    Admission,
    Mailbox,
}

impl OneShot {
    fn unregister(&self) {
        crate::timer_periodic::unregister_timer(
            self.registry_key as *mut crate::actor::HewActor,
            ptr::from_ref(self) as usize,
        );
    }

    fn remove_pending(&self, request: &mut Request) {
        if let Some(handle) = request.pending.take() {
            // SAFETY: the handle names this wheel's entry. Removal and firing
            // arbitrate ownership of the one raw Arc reference in the wheel.
            let data = unsafe {
                crate::timer_wheel::hew_timer_wheel_remove(
                    self.wheel,
                    handle.entry,
                    handle.generation,
                )
            };
            if !data.is_null() {
                // SAFETY: successful removal returned the wheel's owned Arc.
                drop(unsafe { Arc::from_raw(data.cast::<Self>()) });
            }
        }
    }

    fn arm(self: &Arc<Self>, request: &mut Request, deadline: Deadline) -> bool {
        let raw = Arc::into_raw(Arc::clone(self)).cast_mut().cast();
        // SAFETY: the wheel lives through timer quiescence; raw owns one Arc.
        let handle = unsafe {
            crate::timer_wheel::timer_wheel_schedule_precise_handle(
                self.wheel, deadline, fired, raw,
            )
        };
        if handle.entry.is_null() {
            // SAFETY: failed scheduling did not take the supplied reference.
            drop(unsafe { Arc::from_raw(raw.cast::<Self>()) });
            false
        } else {
            request.pending = Some(handle);
            true
        }
    }

    /// Withdraw the scheduled or held delivery. After mailbox publication,
    /// cancellation only disarms overdue.
    pub(crate) fn cancel(&self) {
        let envelope = {
            let mut request = self
                .request
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            let envelope = request.protocol.cancel();
            self.remove_pending(&mut request);
            envelope.map_or(ptr::null_mut(), NonNull::as_ptr)
        };
        self.admission.cancel();
        if !envelope.is_null() {
            // SAFETY: the timer owns this receiver-bound pending envelope.
            // Consuming user cleanup is queued for the actor, never run here.
            unsafe { crate::cow_envelope::release(envelope) };
        }
        self.unregister();
    }

    /// Called at the mailbox's handler-start claim, before invoking user code.
    fn started(&self) -> bool {
        let mut request = self
            .request
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let claim = request.protocol.start(crate::timer_wheel::now_for_wheel());
        self.remove_pending(&mut request);
        if claim.fault {
            // Keep the claim registered until cancellation can observe that
            // its winning fault has reached the actor's terminal-request latch.
            self.fault_owner();
        }
        drop(request);
        self.unregister();
        claim.allowed
    }

    /// Every envelope loss before handler start passes through this claim.
    fn discarded(&self) {
        self.lost(Loss::Mailbox);
    }

    fn lost(&self, loss: Loss) {
        let discarded = loss != Loss::Deadline;
        let fault = {
            let mut request = self
                .request
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            let Some(fault) = request.protocol.lost(self.overdue_ns.is_some(), discarded) else {
                return;
            };
            self.remove_pending(&mut request);
            // Cancellation uses this same mutex. It cannot finish terminal
            // cleanup before the winning fault has reached the actor owner.
            if fault {
                self.fault_owner();
            }
            fault
        };
        if !discarded {
            self.admission.cancel();
        }
        self.unregister();
        if loss == Loss::Mailbox && !fault {
            crate::tracing::record_substrate_event(
                self.actor.actor_id(),
                crate::tracing::SPAN_TIMER_DISCARDED,
                self.message,
            );
        }
    }

    fn fault_owner(&self) {
        crate::lifetime::live_actors::with_live_incarnation(self.actor, |pin| {
            // SAFETY: this exact incarnation remains pinned through the
            // cooperative fault handoff; no callback touches its frame.
            unsafe {
                crate::actor::trap_live_actor(
                    pin.as_ptr(),
                    crate::internal::types::HEW_TRAP_ACTOR_TIMER_OVERDUE,
                );
            }
        });
    }
}

unsafe extern "C" fn fired(data: *mut c_void) {
    // SAFETY: the wheel transfers the raw Arc for this fired entry exactly once.
    unsafe { fired_at(data, crate::timer_wheel::now_for_wheel()) };
}

unsafe fn fired_at(data: *mut c_void, now: Deadline) {
    // SAFETY: the wheel transfers the raw Arc for this fired entry exactly once.
    let timer = unsafe { Arc::from_raw(data.cast::<OneShot>()) };
    let envelope = {
        let mut request = timer
            .request
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        request.pending = None;
        match request.protocol.fire() {
            Firing::Deliver(envelope) => {
                let envelope = envelope.as_ptr();
                if let Some(overdue) = timer.overdue_ns {
                    let Some(deadline) = now.checked_add(std::time::Duration::from_nanos(overdue))
                    else {
                        drop(request);
                        timer.lost(Loss::Deadline);
                        // SAFETY: firing took the receiver-bound envelope.
                        unsafe { crate::cow_envelope::release(envelope) };
                        return;
                    };
                    request.protocol.arm_overdue(deadline);
                    if !timer.arm(&mut request, deadline) {
                        drop(request);
                        timer.lost(Loss::Deadline);
                        // SAFETY: firing took the receiver-bound envelope.
                        unsafe { crate::cow_envelope::release(envelope) };
                        return;
                    }
                }
                envelope
            }
            Firing::Deadline => {
                drop(request);
                timer.lost(Loss::Deadline);
                return;
            }
            Firing::Ignore => return,
        }
    };
    // A pending admission retains the timer until publication or cancellation.
    // Its final release observes loss unless dispatch already claimed it.
    // SAFETY: firing exclusively owns the envelope until mailbox publication.
    unsafe {
        (*envelope).timer = Some(Box::new(TimerDelivery::OneShot(protocol::Delivery::new(
            Arc::clone(&timer),
        ))));
    };
    // SAFETY: firing transfers the bound envelope to timer admission exactly once.
    unsafe {
        timer.admission.submit(
            timer.actor,
            timer.message,
            timer.reject,
            NonNull::new(envelope).expect("fired envelope"),
        );
    }
}

fn validate_deadlines(
    now: Deadline,
    after_ns: i64,
    overdue_ns: i64,
    has_overdue: bool,
) -> Option<(Deadline, Option<u64>)> {
    let deadline = now.checked_add(std::time::Duration::from_nanos(
        u64::try_from(after_ns).unwrap_or(0),
    ))?;
    let overdue = if has_overdue {
        let overdue = u64::try_from(overdue_ns).unwrap_or(0);
        deadline.checked_add(std::time::Duration::from_nanos(overdue))?;
        Some(overdue)
    } else {
        None
    };
    Some((deadline, overdue))
}

/// Schedule a checked one-shot request. A non-null result owns one handle Arc.
/// On failure the caller retains the typed payload fields; this function frees
/// only the unpublished shallow wrapper and envelope. A bounded actor's pending
/// payload is sealed into its account exactly as a checked send is, so cancel,
/// loss and delivery each settle that charge once. `out_status` receives
/// `HEAP_EXCEEDED` when the account refuses that seal, and zero otherwise.
/// # Safety
/// The wrapper and callbacks match the checked handler protocol. The target is
/// the current actor, and the caller retains all typed fields until success.
/// `metadata` is null or a lexical snapshot borrowed through this call.
/// `out_status` is a writable status slot.
#[no_mangle]
#[allow(
    clippy::too_many_arguments,
    reason = "complete compiler-private one-shot timer registration contract"
)]
pub unsafe extern "C" fn hew_actor_timer_new(
    token: crate::lifetime::local_handles::HewLocalPidId,
    message: i32,
    payload: *mut c_void,
    size: usize,
    drop_payload: crate::mailbox::HewMsgEnvelopeDropFn,
    payload_release: Option<hew_cabi::value::HewValueReleaseStart>,
    after_ns: i64,
    overdue_ns: i64,
    has_overdue: bool,
    reject: bool,
    invocation: *const crate::coro_state::HewCoroState,
    payload_layout: *const hew_cabi::value::HewValueLayout,
    metadata: *const crate::bytes::BytesTriple,
    out_status: *mut i32,
) -> *const OneShot {
    // SAFETY: the caller supplies one unpublished wrapper, its exact
    // destructor and descriptor, and a writable status slot.
    unsafe {
        out_status.write(0);
        let envelope = match crate::cow_envelope::seal_checked(
            payload,
            size,
            drop_payload,
            payload_release,
            payload_layout,
            ptr::null(),
        ) {
            Ok(envelope) => envelope,
            Err(status) => {
                // Typed fields remain with the source on failure.
                crate::mem::buf_free(payload);
                out_status.write(status);
                return ptr::null();
            }
        };
        timer_new_with_envelope(
            token,
            message,
            envelope,
            after_ns,
            overdue_ns,
            has_overdue,
            reject,
            invocation,
            metadata,
        )
    }
}

/// Inline-SBO variant of [`hew_actor_timer_new`] copying `size` bytes from a
/// caller stack wrapper directly into the envelope's inline buffer.
///
/// # Safety
/// `src` points to `size` initialized wrapper bytes live for this call.
/// `metadata` and `out_status` satisfy the contract of [`hew_actor_timer_new`].
#[no_mangle]
#[allow(
    clippy::too_many_arguments,
    reason = "complete compiler-private one-shot timer registration contract"
)]
pub unsafe extern "C" fn hew_actor_timer_new_inline(
    token: crate::lifetime::local_handles::HewLocalPidId,
    message: i32,
    src: *const c_void,
    size: usize,
    drop_payload: crate::mailbox::HewMsgEnvelopeDropFn,
    payload_release: Option<hew_cabi::value::HewValueReleaseStart>,
    after_ns: i64,
    overdue_ns: i64,
    has_overdue: bool,
    reject: bool,
    invocation: *const crate::coro_state::HewCoroState,
    payload_layout: *const hew_cabi::value::HewValueLayout,
    metadata: *const crate::bytes::BytesTriple,
    out_status: *mut i32,
) -> *const OneShot {
    // SAFETY: copies `size` bytes synchronously from `src` into the envelope.
    unsafe {
        out_status.write(0);
        let envelope = match crate::cow_envelope::seal_checked_inline(
            src,
            size,
            drop_payload,
            payload_release,
            payload_layout,
            ptr::null(),
        ) {
            Ok(envelope) => envelope,
            Err(status) => {
                out_status.write(status);
                return ptr::null();
            }
        };
        timer_new_with_envelope(
            token,
            message,
            envelope,
            after_ns,
            overdue_ns,
            has_overdue,
            reject,
            invocation,
            metadata,
        )
    }
}

#[expect(
    clippy::too_many_arguments,
    reason = "complete compiler-private one-shot timer registration contract"
)]
unsafe fn timer_new_with_envelope(
    token: crate::lifetime::local_handles::HewLocalPidId,
    message: i32,
    envelope: *mut HewMsgEnvelope,
    after_ns: i64,
    overdue_ns: i64,
    has_overdue: bool,
    reject: bool,
    invocation: *const crate::coro_state::HewCoroState,
    metadata: *const crate::bytes::BytesTriple,
) -> *const OneShot {
    // SAFETY: the unpublished sealed envelope belongs to this call.
    unsafe {
        (*envelope).delivery = crate::call_metadata::DeliveryContext::capture(metadata);
    };
    let schedule = |arm: bool| {
        let target = crate::lifetime::local_handles::resolve_current_actor(token)?;
        // SAFETY: generated code retains this checked invocation through scheduling.
        if unsafe { invocation.as_ref() }.is_none_or(|state| state.execution().actor_turn != target)
        {
            return None;
        }
        crate::lifetime::live_actors::with_live_incarnation(target, |pin| {
            let actor = pin.as_ptr();
            let target = pin.actor();
            // SAFETY: the pinned actor keeps its mailbox live.
            if !arm && unsafe { crate::mailbox::mailbox_is_closed(target.mailbox.cast()) } {
                return None;
            }
            let wheel = crate::timer_periodic::global_wheel();
            if wheel.is_null() {
                return None;
            }
            let (deadline, overdue_ns) = validate_deadlines(
                crate::timer_wheel::now_for_wheel(),
                after_ns,
                overdue_ns,
                has_overdue,
            )?;
            // SAFETY: the actor is pinned and this envelope is unpublished.
            if !unsafe { crate::cow_envelope::bind_receiver(envelope, target) } {
                return None;
            }
            let timer = Arc::new(OneShot {
                // SAFETY: the send guard retains this exact incarnation.
                actor: unsafe { ActorIncarnation::of(actor) },
                registry_key: actor as usize,
                message,
                wheel,
                due_at: deadline,
                reject,
                admission: Admission::default(),
                overdue_ns,
                request: Mutex::new(Request {
                    protocol: Protocol::new(NonNull::new(envelope)?),
                    pending: None,
                }),
            });
            if !arm {
                timer.cancel();
                return Some(Arc::into_raw(timer));
            }
            let mut request = timer
                .request
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);

            // SAFETY: target is pinned; publication is ordered against stop.
            let registered =
                unsafe { crate::timer_periodic::register_one_shot(actor, Arc::clone(&timer)) };
            if registered && timer.arm(&mut request, deadline) {
                drop(request);
                Some(Arc::into_raw(timer))
            } else {
                let _ = request.protocol.cancel();
                drop(request);
                timer.unregister();
                // SAFETY: no callback can have published this failed request.
                unsafe { crate::cow_envelope::unbind_receiver(envelope, target) };
                None
            }
        })
        .flatten()
    };
    // Timer admission closes with the program. Return a cancelled handle for
    // a new request on a live actor. A stopping actor refuses the request.
    let result =
        crate::timer_periodic::admit_timer(|| schedule(true)).unwrap_or_else(|| schedule(false));
    if let Some(timer) = result {
        timer
    } else {
        // SAFETY: failed registration returns the typed fields, and the
        // seal's slot charge, to the source.
        unsafe {
            crate::cow_envelope::return_fields(envelope);
        }
        ptr::null()
    }
}

/// Disarm a live cancellation handle without consuming it.
/// # Safety
/// `timer` is null or a borrowed handle returned by `hew_actor_timer_new`.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_timer_cancel(timer: *const OneShot) {
    // SAFETY: the caller retains the optional handle throughout cancellation.
    if let Some(timer) = unsafe { timer.as_ref() } {
        timer.cancel();
    }
}

/// Release the cancellation handle; the actor still owns its scheduled timer.
/// # Safety
/// `timer` is null or one owned handle returned by `hew_actor_timer_new`.
#[no_mangle]
pub unsafe extern "C" fn hew_actor_timer_release(timer: *const OneShot) {
    if !timer.is_null() {
        // SAFETY: the source transfers precisely its handle reference.
        drop(unsafe { Arc::from_raw(timer) });
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::internal::types::HewActorState;
    use crate::mailbox::{self, OverflowPolicy};
    use crate::test_actor::{stub_actor, TrackedTestActor};
    use std::sync::atomic::{AtomicUsize, Ordering};

    #[test]
    fn timer_close_wake_before_stop_cancellation_disarms_overdue_and_releases_once() {
        static RELEASED: AtomicUsize = AtomicUsize::new(0);
        unsafe extern "C" fn count_release(_: *mut c_void) {
            RELEASED.fetch_add(1, Ordering::SeqCst);
        }

        let _runtime = crate::runtime_test_guard();
        let scheduler = crate::scheduler::NoWorkerSchedulerForTest::install();
        // SAFETY: the fixture drives the private wheel and checked actor on a
        // single thread, and retires all registrations before freeing either.
        unsafe {
            let mailbox = mailbox::hew_mailbox_new_with_policy(1, OverflowPolicy::Block);
            let mut stub = stub_actor();
            stub.mailbox = mailbox.cast();
            let actor = TrackedTestActor::install(stub);
            assert_eq!(mailbox::hew_mailbox_send(mailbox, 1, ptr::null_mut(), 0), 0);
            let wheel = crate::timer_wheel::hew_timer_wheel_new();
            let payload = crate::actor_native::hew_actor_payload_alloc(1);
            let envelope = mailbox::hew_msg_envelope_new(payload, 1, Some(count_release));
            let timer = Arc::new(OneShot {
                actor: actor.incarnation(),
                registry_key: actor.ptr() as usize,
                message: 7,
                wheel,
                due_at: crate::timer_wheel::now_for_wheel(),
                overdue_ns: Some(1_000_000_000),
                reject: false,
                admission: Admission::default(),
                request: Mutex::new(Request {
                    protocol: Protocol::new(NonNull::new(envelope).unwrap()),
                    pending: None,
                }),
            });
            assert!(crate::timer_periodic::register_one_shot(
                actor.ptr(),
                Arc::clone(&timer)
            ));
            fired(Arc::into_raw(Arc::clone(&timer)).cast_mut().cast());
            assert!(timer.admission.held());
            assert_eq!(RELEASED.load(Ordering::SeqCst), 0);

            // Stop closes admission before it withdraws timers. Let the
            // capacity wake run in precisely that window.
            mailbox::mailbox_close(mailbox);
            assert!(scheduler.poll_one_task());
            assert_eq!(
                actor.actor_state.load(Ordering::Acquire),
                HewActorState::Runnable as i32
            );
            crate::timer_periodic::cancel_all_timers_for_actor(actor.ptr());
            timer.cancel();
            assert_eq!(Arc::strong_count(&timer), 1);
            assert_eq!(RELEASED.load(Ordering::SeqCst), 1);
            drop(timer);
            drop(actor);
            mailbox::hew_mailbox_free(mailbox);
            crate::timer_wheel::hew_timer_wheel_free(wheel);
        }
    }

    #[test]
    fn one_shot_timer_arm_and_cancel_visit_constant_entries() {
        use crate::coro_state::{hew_coro_state_free, hew_coro_state_new, rebind_value_owner};
        use crate::owned_value_budget::transfer::DestinationBinding;
        use crate::timer_periodic::{timer_count_for_actor, ProcessWheelGuard};
        use crate::timer_wheel::{BUCKET_VISITS, ENTRY_VISITS};
        use crate::wake::blocking::Readiness;

        unsafe extern "C" fn noop_drop(_: *mut c_void) {}

        fn measure(n: usize, delay_ms: i64) -> ([usize; 3], [usize; 3]) {
            let (_ready, waker) = Readiness::new();
            let duration_ns = delay_ms * 1_000_000;
            let payload: u64 = 0x1234;
            // SAFETY: this test owns the actor, mailbox, invocation state and
            // every timer handle, and cancels/releases all timers before teardown.
            unsafe {
                let mailbox = mailbox::hew_mailbox_new_with_policy(4, OverflowPolicy::Block);
                let mut stub = stub_actor();
                stub.mailbox = mailbox.cast();
                let actor = TrackedTestActor::install(stub);
                let state = hew_coro_state_new(waker.descriptor(), ptr::null_mut());
                rebind_value_owner(
                    state,
                    None,
                    Some(DestinationBinding {
                        actor_turn: actor.incarnation(),
                        rc_owner: None,
                    }),
                );
                let arm_timer = || {
                    let mut status = -1;
                    let handle = hew_actor_timer_new_inline(
                        actor.local_pid_id,
                        7,
                        (&raw const payload).cast(),
                        size_of::<u64>(),
                        noop_drop,
                        None,
                        duration_ns,
                        0,
                        false,
                        false,
                        state,
                        ptr::null(),
                        ptr::null(),
                        &raw mut status,
                    );
                    assert!(!handle.is_null(), "one-shot timer arm must succeed");
                    assert_eq!(status, 0);
                    handle
                };

                let tail_target = arm_timer();
                let mut background = Vec::with_capacity(n - 1);
                for _ in 1..n {
                    background.push(arm_timer());
                }
                assert_eq!(timer_count_for_actor(actor.ptr()), n);

                ENTRY_VISITS.set(0);
                BUCKET_VISITS.set(0);
                let head_target = arm_timer();
                let arm_idx = ENTRY_VISITS.replace(0);
                let arm_bucket = BUCKET_VISITS.replace(0);
                assert_eq!(timer_count_for_actor(actor.ptr()), n + 1);

                ENTRY_VISITS.set(0);
                BUCKET_VISITS.set(0);
                hew_actor_timer_cancel(tail_target);
                let cancel_tail_idx = ENTRY_VISITS.replace(0);
                let cancel_tail_bucket = BUCKET_VISITS.replace(0);
                assert_eq!(timer_count_for_actor(actor.ptr()), n);

                ENTRY_VISITS.set(0);
                BUCKET_VISITS.set(0);
                hew_actor_timer_cancel(head_target);
                let cancel_head_idx = ENTRY_VISITS.replace(0);
                let cancel_head_bucket = BUCKET_VISITS.replace(0);
                assert_eq!(timer_count_for_actor(actor.ptr()), n - 1);

                hew_actor_timer_release(tail_target);
                hew_actor_timer_release(head_target);
                for timer in background {
                    hew_actor_timer_cancel(timer);
                    hew_actor_timer_release(timer);
                }
                assert_eq!(timer_count_for_actor(actor.ptr()), 0);
                hew_coro_state_free(state);
                drop(actor);
                mailbox::hew_mailbox_free(mailbox);
                (
                    [arm_idx, cancel_tail_idx, cancel_head_idx],
                    [arm_bucket, cancel_tail_bucket, cancel_head_bucket],
                )
            }
        }

        let _guard = ProcessWheelGuard::new();
        for delay_ms in [
            ProcessWheelGuard::far_delay_ms(),
            ProcessWheelGuard::OVERFLOW_DELAY_MS,
        ] {
            let small = measure(256, delay_ms);
            let large = measure(1024, delay_ms);
            assert_eq!(
                small, large,
                "one-shot timer (delay_ms={delay_ms}) must be O(1) in pending timers"
            );
            assert_eq!(small, ([4, 4, 4], [1, 2, 2]));
        }
    }

    /// Arm one timer carrying `text`, through the inline or the boxed wrapper,
    /// as a bounded actor's turn charged to `owner` does.
    /// # Safety
    /// `token` names the actor bound to `state`, and `text` is a live string.
    unsafe fn arm_string_timer(
        token: crate::lifetime::local_handles::HewLocalPidId,
        state: *mut crate::coro_state::HewCoroState,
        owner: &crate::owned_value_budget::ValueOwner,
        text: *mut hew_cabi::string::HewString,
        inline: bool,
        duration_ns: i64,
    ) -> (*const OneShot, i32) {
        unsafe extern "C" fn noop_drop(_: *mut c_void) {}
        let layout = &crate::layout_intrinsics::hew_layout_val_string;
        let mut status = -1;
        let slot = text;
        // SAFETY: the caller's string stays live; each wrapper owns it until
        // the seal succeeds or returns it.
        unsafe {
            owner
                .acquire_value(layout, (&raw const slot).cast())
                .unwrap()
                .commit();
            let handle = crate::owned_value_budget::with_value_owner(&Some(owner.clone()), || {
                if inline {
                    hew_actor_timer_new_inline(
                        token,
                        7,
                        (&raw const slot).cast(),
                        layout.size,
                        noop_drop,
                        None,
                        duration_ns,
                        0,
                        false,
                        false,
                        state,
                        layout,
                        ptr::null(),
                        &raw mut status,
                    )
                } else {
                    let wrapper = crate::mem::buf_try_alloc(layout.size);
                    assert!(!wrapper.is_null());
                    wrapper
                        .cast::<*mut hew_cabi::string::HewString>()
                        .write(slot);
                    hew_actor_timer_new(
                        token,
                        7,
                        wrapper,
                        layout.size,
                        noop_drop,
                        None,
                        duration_ns,
                        0,
                        false,
                        false,
                        state,
                        layout,
                        ptr::null(),
                        &raw mut status,
                    )
                }
            });
            (handle, status)
        }
    }

    #[test]
    fn cancelled_timer_refunds_its_sealed_payload_to_the_arming_account() {
        use crate::coro_state::{hew_coro_state_free, hew_coro_state_new, rebind_value_owner};
        use crate::owned_value_budget::{
            transfer::DestinationBinding, with_value_owner, ValueOwner,
        };
        use crate::timer_periodic::{timer_count_for_actor, ProcessWheelGuard};
        use crate::wake::blocking::Readiness;
        use hew_cabi::string::{string_from_str, HewString};

        let _guard = ProcessWheelGuard::new();
        let layout = &crate::layout_intrinsics::hew_layout_val_string;
        let duration_ns = ProcessWheelGuard::far_delay_ms() * 1_000_000;
        let (_ready, waker) = Readiness::new();
        // SAFETY: this test owns the actor, mailbox, invocation state, every
        // timer handle and each string, and settles all of them before teardown.
        unsafe {
            let mailbox = mailbox::hew_mailbox_new_with_policy(4, OverflowPolicy::Block);
            let mut stub = stub_actor();
            stub.mailbox = mailbox.cast();
            let actor = TrackedTestActor::install(stub);
            let state = hew_coro_state_new(waker.descriptor(), ptr::null_mut());
            rebind_value_owner(
                state,
                None,
                Some(DestinationBinding {
                    actor_turn: actor.incarnation(),
                    rc_owner: None,
                }),
            );
            let arm = |owner: &ValueOwner, text: *mut HewString, inline: bool| {
                arm_string_timer(actor.local_pid_id, state, owner, text, inline, duration_ns)
            };

            // Alternating lengths reuse freed addresses with a new size; a
            // payload left in the account would refuse the next seal. Strings
            // of one ASCII character are shared and charge nothing.
            let owner = ValueOwner::new(Some(64));
            for round in 0..64 {
                let text = string_from_str(if round % 2 == 0 { "10" } else { "100" });
                let (handle, status) = arm(&owner, text, round % 4 < 2);
                assert_eq!(status, 0);
                assert!(!handle.is_null());
                assert_eq!(owner.live_bytes(), 8 + if round % 2 == 0 { 2 } else { 3 });
                with_value_owner(&Some(owner.clone()), || hew_actor_timer_cancel(handle));
                hew_actor_timer_release(handle);
                assert_eq!(owner.live_bytes(), 0, "cancel refunds the pending message");
            }

            // A refused seal reports the account and leaves the string with
            // its source, still charged once.
            for inline in [true, false] {
                let owner = ValueOwner::new(Some(13));
                let text = string_from_str("retain");
                let (handle, status) = arm(&owner, text, inline);
                assert!(handle.is_null());
                assert_eq!(status, hew_cabi::managed::HEAP_EXCEEDED);
                assert_eq!(owner.live_bytes(), 6);
                let slot: *mut HewString = text;
                owner
                    .release_value(layout, (&raw const slot).cast())
                    .unwrap();
                hew_cabi::string::string_release(text);
                assert_eq!(owner.live_bytes(), 0);
            }

            assert_eq!(timer_count_for_actor(actor.ptr()), 0);
            hew_coro_state_free(state);
            drop(actor);
            mailbox::hew_mailbox_free(mailbox);
        }
    }

    #[test]
    fn overdue_deadline_overflow_validates_and_fails_closed_without_panicking() {
        static RELEASED: AtomicUsize = AtomicUsize::new(0);
        unsafe extern "C" fn count_release(_: *mut c_void) {
            RELEASED.fetch_add(1, Ordering::SeqCst);
        }

        // Registration rejects `overdue_ns` that overflows `Deadline` from `due_at`.
        assert!(
            validate_deadlines(Deadline::from_millis(u64::MAX - 1), 0, 2_000_000, true).is_none()
        );
        assert!(
            validate_deadlines(Deadline::from_millis(u64::MAX - 1), 0, 2_000_000, false).is_some()
        );

        // Firing near `Deadline::from_millis(u64::MAX)` handles overdue overflow
        // cleanly by reporting `Loss::Deadline` and releasing the envelope once.
        let _runtime = crate::runtime_test_guard();
        // SAFETY: the test owns the wheel, mailbox, actor, and envelope, and
        // releases all of them before teardown.
        unsafe {
            let mailbox = mailbox::hew_mailbox_new_with_policy(1, OverflowPolicy::Block);
            let mut stub = stub_actor();
            stub.mailbox = mailbox.cast();
            let actor = TrackedTestActor::install(stub);
            let wheel = crate::timer_wheel::hew_timer_wheel_new();
            let payload = crate::actor_native::hew_actor_payload_alloc(1);
            let envelope = mailbox::hew_msg_envelope_new(payload, 1, Some(count_release));
            let timer = Arc::new(OneShot {
                actor: actor.incarnation(),
                registry_key: actor.ptr() as usize,
                message: 7,
                wheel,
                due_at: Deadline::from_millis(u64::MAX),
                overdue_ns: Some(1_000_000),
                reject: false,
                admission: Admission::default(),
                request: Mutex::new(Request {
                    protocol: Protocol::new(NonNull::new(envelope).unwrap()),
                    pending: None,
                }),
            });
            assert!(crate::timer_periodic::register_one_shot(
                actor.ptr(),
                Arc::clone(&timer)
            ));
            fired_at(
                Arc::into_raw(Arc::clone(&timer)).cast_mut().cast(),
                Deadline::from_millis(u64::MAX),
            );
            assert!(!timer.admission.held());
            assert_eq!(RELEASED.load(Ordering::SeqCst), 1);
            assert_eq!(Arc::strong_count(&timer), 1);
            drop(timer);
            drop(actor);
            mailbox::hew_mailbox_free(mailbox);
            crate::timer_wheel::hew_timer_wheel_free(wheel);
        }
    }
}
