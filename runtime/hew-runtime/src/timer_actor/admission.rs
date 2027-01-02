//! A due timer owns one unpublished envelope until admission or cancellation.
//! Capacity and provider wakes queue ordinary scheduler work. No actor turn
//! waits for a slot and a wake never runs user cleanup on the notifying thread.

use crate::lifetime::live_actors::{pin_incarnation, ActorIncarnation};
use crate::mailbox::{HewMailbox, HewMsgEnvelope, SendOutcome};
use crate::util::MutexExt;
use crate::wake::scheduled::{enqueue, ReadyState, ReadyWork};
use crate::wake::{HewWaker, OwnedWaker};
use std::ffi::c_void;
use std::ptr::NonNull;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex};

#[derive(Debug, Default)]
pub(crate) struct Admission(Mutex<Slot>);

#[derive(Debug, Default)]
struct Slot {
    cancelled: bool,
    attempt: Option<Arc<Attempt>>,
}

#[derive(Debug)]
struct Attempt {
    target: ActorIncarnation,
    message: i32,
    reject: bool,
    phase: ReadyState,
    held: AtomicBool,
    pending: Mutex<Option<Pending>>,
}

#[derive(Debug)]
struct Pending {
    envelope: NonNull<HewMsgEnvelope>,
    waker: Arc<OwnedWaker>,
}

// SAFETY: the pending mutex serializes publication and withdrawal of the
// unique receiver-bound envelope. Only the winner consumes its reference.
unsafe impl Send for Pending {}

impl Admission {
    /// The caller owns one timer envelope. Periodic registrations keep their
    /// outstanding tick claim across this wait, so successive ticks cannot
    /// replace an unpublished attempt.
    pub(crate) unsafe fn submit(
        &self,
        target: ActorIncarnation,
        message: i32,
        reject: bool,
        envelope: NonNull<HewMsgEnvelope>,
    ) {
        let mut slot = self.0.lock_or_recover();
        if slot.cancelled {
            drop(slot);
            // SAFETY: cancellation won before the timer handed off ownership.
            unsafe { crate::cow_envelope::release(envelope.as_ptr()) };
            return;
        }
        let work = Arc::new(Attempt {
            target,
            message,
            reject,
            phase: ReadyState::queued(),
            held: AtomicBool::new(true),
            pending: Mutex::new(None),
        });
        let descriptor = HewWaker {
            context: Arc::as_ptr(&work).cast_mut().cast(),
            wake,
            retain,
            release,
        };
        // SAFETY: work retains the wake target throughout registration.
        let waker = Arc::new(unsafe { OwnedWaker::retain(&descriptor) });
        // SAFETY: the timer still exclusively owns this unpublished envelope.
        unsafe { (*envelope.as_ptr()).transfer_waker = Some((*waker).clone()) };
        *work.pending.lock_or_recover() = Some(Pending { envelope, waker });
        slot.attempt = Some(Arc::clone(&work));
        drop(slot);
        // Apply the destination policy at firing. Only a pending retry goes
        // through the scheduler, on a real readiness notification.
        work.poll();
    }

    pub(crate) fn held(&self) -> bool {
        self.0
            .lock_or_recover()
            .attempt
            .as_ref()
            .is_some_and(|work| work.held.load(Ordering::Acquire))
    }

    pub(crate) fn cancel(&self) {
        let work = {
            let mut slot = self.0.lock_or_recover();
            slot.cancelled = true;
            slot.attempt.take()
        };
        if let Some(work) = work {
            let pending = work.pending.lock_or_recover().take();
            if let Some(pending) = pending {
                // SAFETY: withdrawal won ownership before mailbox publication.
                unsafe { crate::cow_envelope::release(pending.envelope.as_ptr()) };
            }
        }
    }
}

impl Attempt {
    fn admit(&self, pending: &Pending) -> SendOutcome {
        let Some(pin) = pin_incarnation(self.target) else {
            return SendOutcome::Closed;
        };
        // SAFETY: the incarnation pin retains this actor and mailbox.
        let mailbox = unsafe { &*pin.actor().mailbox.cast::<HewMailbox>() };
        // Register before testing capacity so a racing dequeue cannot be
        // missed. The mailbox holds only a weak registration.
        if mailbox.capacity() > 0 {
            mailbox.capacity_readiness().register(&pending.waker);
        }
        // SAFETY: the pin retains the target, and the attempt lock protects
        // the bound envelope until the mailbox accepts or discards it.
        let outcome = unsafe {
            crate::actor::submit_bound_native_envelope(
                pin.as_ptr(),
                self.message,
                pending.envelope.as_ptr(),
                crate::actor_caller::HewCallerStamp::timer(),
            )
        };
        match outcome {
            SendOutcome::Failed => mailbox.record_timer_loss(pin.actor().id, self.message, false),
            SendOutcome::WouldWait if self.reject => {
                mailbox.record_timer_loss(pin.actor().id, self.message, true);
            }
            _ => {}
        }
        outcome
    }
}

impl ReadyWork for Attempt {
    fn poll(self: Arc<Self>) {
        self.phase.begin();
        let mut slot = self.pending.lock_or_recover();
        let Some(pending) = slot.as_ref() else {
            self.phase.finish(true);
            return;
        };
        let outcome = self.admit(pending);
        if matches!(outcome, SendOutcome::TransferPending)
            || (!self.reject && matches!(outcome, SendOutcome::WouldWait))
        {
            drop(slot);
            if self.phase.finish(false) {
                enqueue(self);
            }
            return;
        }
        let envelope = pending.envelope;
        // Break the waker's reference back to this attempt on all terminal
        // paths, including cancellation. Stale notifications see COMPLETE.
        slot.take();
        self.held.store(false, Ordering::Release);
        self.phase.finish(true);
        drop(slot);
        if !matches!(
            outcome,
            SendOutcome::Enqueued
                | SendOutcome::Dropped
                | SendOutcome::Coalesced
                | SendOutcome::DroppedOld
        ) {
            // Refusal already has a timer event. Settle overdue before release
            // so the envelope's loss hook cannot also report a mailbox discard.
            // SAFETY: refusal left this unique envelope with the timer.
            unsafe {
                if let Some(super::TimerDelivery::OneShot(timer)) =
                    envelope.as_ref().timer.as_deref()
                {
                    if matches!(outcome, SendOutcome::Closed | SendOutcome::ShuttingDown) {
                        // Close wakes waiters before cancelling registrations.
                        // A retry can win that race but cannot turn stop into
                        // a missed-deadline fault.
                        timer.owner().cancel();
                    } else {
                        timer.owner().lost(super::Loss::Admission);
                    }
                }
                crate::cow_envelope::release(envelope.as_ptr());
            }
        }
    }
}

unsafe extern "C" fn wake(context: *mut c_void) {
    // SAFETY: the notifying descriptor retains the attempt during this call.
    let work = std::mem::ManuallyDrop::new(unsafe { Arc::from_raw(context.cast::<Attempt>()) });
    if work.phase.notify() {
        enqueue(Arc::clone(&work) as Arc<dyn ReadyWork>);
    }
}

unsafe extern "C" fn retain(context: *mut c_void) {
    // SAFETY: the borrowed descriptor holds a live reference.
    unsafe { Arc::increment_strong_count(context.cast::<Attempt>()) };
}

unsafe extern "C" fn release(context: *mut c_void) {
    // SAFETY: consume this descriptor's retained reference.
    unsafe { Arc::decrement_strong_count(context.cast::<Attempt>()) };
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::mailbox::{self, OverflowPolicy};
    use crate::test_actor::{stub_actor, TrackedTestActor};
    use crate::{observe, tracing};
    use std::ptr;

    #[test]
    fn timer_refusal_and_rejection_record_distinct_handler_events_and_counts() {
        let _runtime = crate::runtime_test_guard();
        let _scheduler = crate::scheduler::NoWorkerSchedulerForTest::install();
        let _tracing = tracing::tracing_test_guard();
        let hot = observe::observe_hot_tier_enabled();
        observe::set_hot_tier_enabled(true);
        for (policy, reject, event, losses) in [
            (
                OverflowPolicy::Block,
                true,
                tracing::SPAN_TIMER_REJECTED,
                [0, 1],
            ),
            (
                OverflowPolicy::Fail,
                false,
                tracing::SPAN_TIMER_REFUSED,
                [1, 0],
            ),
            (
                OverflowPolicy::Fail,
                true,
                tracing::SPAN_TIMER_REFUSED,
                [1, 0],
            ),
        ] {
            // SAFETY: this thread owns both the mailbox and the test actor,
            // and supplies one empty envelope per submission.
            unsafe {
                let mailbox = mailbox::hew_mailbox_new_with_policy(1, policy);
                let mut stub = stub_actor();
                stub.mailbox = mailbox.cast();
                let actor = TrackedTestActor::install(stub);
                assert_eq!(mailbox::hew_mailbox_send(mailbox, 1, ptr::null_mut(), 0), 0);
                tracing::hew_trace_reset();
                tracing::hew_trace_enable(1);
                let timer = Admission::default();
                let envelope = mailbox::hew_msg_envelope_new(ptr::null_mut(), 0, None);
                timer.submit(
                    actor.incarnation(),
                    17,
                    reject,
                    NonNull::new(envelope).unwrap(),
                );
                assert!(!timer.held());
                assert_eq!((*mailbox).loss_counts()[4..], losses);
                let trace = tracing::trace_snapshot(None, None, 8).unwrap();
                assert_eq!(trace.events.len(), 1);
                let recorded = trace.events[0].event;
                assert_eq!(
                    (recorded.actor_id, recorded.msg_type, recorded.event_type),
                    (actor.id, 17, event)
                );
                timer.cancel();
                drop(actor);
                mailbox::hew_mailbox_free(mailbox);
            }
        }
        tracing::hew_trace_reset();
        observe::set_hot_tier_enabled(hot);
    }
}
