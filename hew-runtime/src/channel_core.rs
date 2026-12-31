//! Suspending channel core for typed streams.
//!
//! The shared state behind an in-memory `(Sink<T>, Stream<T>)` pipe. A
//! consumer that `await stream.recv()` or a producer that `await sink.send(x)`
//! parks its coroutine continuation over the read-slot / `enqueue_resume`
//! substrate instead of blocking a scheduler worker.
//!
//! ## Value routing
//!
//! Unlike the reactor read-slot, the channel slot carries NO bytes — it is a
//! pure readiness signal. Item ownership stays in the `queue` (or, for a parked
//! producer that hit a full ring, inside its `Waiter`). The woken consumer pops
//! the item from the queue ON ITS OWN execution edge (`pop`), so an item is
//! delivered exactly once even if the wake races the consumer's teardown: a
//! dead/cancelled consumer simply never pops, and the item remains queued for
//! the next consumer (or is dropped when the pipe is torn down).
//!
//! ## Wake discipline
//!
//! A parked peer is recorded as a `Waiter { actor, slot }`; the core holds an
//! independent in-flight ref on the slot (`read_slot_retain`) for as long as the
//! registration lives, released on EVERY exit (normal wake, detach, close). The
//! wake itself goes through
//! [`crate::resume::enqueue_resume_by_incarnation`], which resolves the
//! recorded incarnation in the live-actor registry and drops the wake, with no
//! deref, when that incarnation is gone - whether the address was freed or now
//! belongs to a different actor. The deposit checks the
//! slot's cancelled flag, so an abandon edge that won the race makes a late wake
//! a no-op. Wakes are always performed AFTER the core lock is released to avoid
//! re-entrancy into the scheduler under the channel lock.
//!
//! The resume goes through [`crate::resume`], so the native work-stealing
//! scheduler and the single-threaded wasm32 driver park and wake a pipe peer
//! the same way; only where the runnable entry is published differs.

use crate::runtime_sync::{Condvar, Mutex, MutexGuard};
use std::collections::VecDeque;
use std::sync::Arc;
use std::time::Duration;

use hew_cabi::sink::TrySendResult;
#[cfg(test)]
use hew_cabi::vec::HewTypeOwnershipKind;
use hew_cabi::vec::HewValueLayout;
use smallvec::SmallVec;

use crate::actor::HewActor;
use crate::lifetime::live_actors::ActorIncarnation;
use crate::read_slot::{
    hew_read_slot_free, read_slot_deposit_status, read_slot_retain, HewReadSlot, ReadStatus,
};
use crate::wake::{HewWaker, OwnedWaker, WakeTarget};

#[cfg(not(hew_protocol_host))]
pub(crate) mod actor;
#[cfg(not(hew_protocol_host))]
pub use actor::{hew_actor_stream_poll_release, hew_actor_stream_request};
#[cfg(not(hew_protocol_host))]
pub use actor_result::hew_actor_stream_result;
#[cfg(not(hew_protocol_host))]
#[path = "channel_core/actor_result.rs"]
pub(crate) mod actor_result;
#[cfg(not(hew_protocol_host))]
#[path = "channel_core/close.rs"]
pub(crate) mod close;
#[path = "channel_core/item.rs"]
mod item;
#[cfg(not(hew_protocol_host))]
#[path = "channel_core/typed.rs"]
pub(crate) mod typed;
#[cfg(hew_protocol_host)]
#[path = "../../proofs/runtime_protocols/src/channel_typed_boundary.rs"]
pub(crate) mod typed;
use typed::QueueItem;

#[cfg(all(test, not(target_arch = "wasm32")))]
#[path = "../../proofs/runtime_protocols/src/channel_stateful.rs"]
mod failure_properties;

/// Whether a producer blocked on a full ring must abandon its send because the
/// runtime is shutting down.
///
/// Native shutdown publishes a phase rather than a wake edge, so a blocked
/// producer polls it. The wasm32 driver has no phase to publish: the thread
/// that would drain the ring is the one this producer hands the process back
/// to, and [`crate::driver::step`] fails closed on its own once nothing is
/// left that could run.
fn send_abandoned_by_shutdown() -> bool {
    crate::platform::executor::send_abandoned_by_shutdown()
}

/// Codegen ABI: the await entry parked the continuation; the runtime will wake
/// it via `enqueue_resume`. The caller MUST `coro.suspend`.
pub const STREAM_AWAIT_SUSPEND: i32 = 0;
/// Codegen ABI: the await entry is already satisfiable (an item is queued, the
/// peer closed, or the ring had space). The caller MUST NOT suspend; it binds
/// the result on the immediate edge.
pub const STREAM_AWAIT_READY: i32 = 1;

/// How often a thread blocked on a full ring re-reads the runtime's shutdown
/// phase. Matches the shutdown drain's own poll cadence, so a send abandoned at
/// the drain edge is observed within one drain tick.
const SHUTDOWN_PHASE_POLL_INTERVAL: Duration = Duration::from_millis(10);

/// One parked peer (a consumer awaiting an item, or a producer blocked on a full
/// ring). The core owns one in-flight ref on `slot`.
struct Waiter {
    /// The parked-continuation actor's incarnation, woken via
    /// `enqueue_resume_by_incarnation`. Recorded at park time, when the actor
    /// is live; if it dies before the wake the identity simply stops resolving.
    actor: ActorIncarnation,
    /// The readiness slot; the core holds one retained ref while registered.
    slot: *mut HewReadSlot,
    /// A parked producer's pending item, enqueued by the drainer when space
    /// frees. `None` for a consumer waiter.
    item: Option<Vec<u8>>,
}

/// Inline polls retain their notification; owned operations and selections
/// lend a weak registration. Dropping an observer releases its target without
/// clearing a later registration on the same queue.
enum NativeRegistration {
    Retained(Arc<OwnedWaker>),
    Observe(std::sync::Weak<dyn WakeTarget>),
}

impl NativeRegistration {
    fn is_live(&self) -> bool {
        match self {
            Self::Retained(_) => true,
            Self::Observe(waker) => waker.strong_count() != 0,
        }
    }

    fn into_waker(self) -> Option<Arc<dyn WakeTarget>> {
        match self {
            Self::Retained(waker) => Some(waker),
            Self::Observe(waker) => waker.upgrade(),
        }
    }
}

#[expect(
    clippy::struct_excessive_bools,
    reason = "producer closure, reader closure, fault and one-time binding are independent lifecycle facts"
)]
struct Inner {
    queue: VecDeque<QueueItem>,
    typed: Option<typed::State>,
    /// Foreign callers between their predicate check and return from a condvar
    /// wait. Registration and notification decisions share this predicate lock,
    /// so native-only transfers can skip kernel notifications without a gap.
    foreign_waiters: usize,
    capacity: usize,
    /// The producer signalled EOF: every sink handle finished or closed.
    sink_closed: bool,
    /// Live sink handles on this pipe. `clone_sink` adds one; `close_sink`
    /// retires one, and the last retirement publishes EOF.
    sink_handles: usize,
    /// The consumer cancelled (`stream.close()` / stream drop).
    stream_closed: bool,
    /// Terminal fault: a producer crashed while owning a sink. Orthogonal to
    /// `sink_closed` — published by sink cleanup through
    /// [`ChannelCore::fault_close_take`], never by a normal close edge. Once
    /// every already-queued item drains, every further consumer read must
    /// observe the fault rather than a silent EOF (`pop` / `blocking_recv`
    /// panic; `await_next` reports ready so the bind edge reaches that
    /// panic instead of parking forever).
    sink_fault: bool,
    /// The id of the actor whose sink cleanup published the first fault,
    /// retained for the panic message.
    fault_actor_id: Option<u64>,
    /// At most one parked consumer (a `Stream<T>` has a single owner).
    consumer: Option<Waiter>,
    /// Parked producers blocked on a full ring, woken FIFO as space frees.
    producers: VecDeque<Waiter>,
    /// Element layout witness stamped by the first layout-managed send
    /// (`*_send_layout` with `ownership_kind == LayoutManaged`). Drives the
    /// drop-per-envelope discipline on every discard exit: queue drop, a
    /// post-close send, and a parked producer woken by `close_stream`.
    /// `None` for Plain/String/Bytes elements — their envelopes own no heap
    /// beyond the `Vec<u8>` itself.
    elem_layout: Option<HewValueLayout>,
    elem_code: Option<crate::code_owner::CodeRoot>,
    /// The checked consumer parked by [`ChannelCore::poll_recv_envelope`].
    native_consumer: Option<NativeRegistration>,
    /// Checked producers parked on a full ring by [`ChannelCore::poll_send_envelope`].
    /// A single blocked producer stays inline when its wake batch moves out
    /// of the lock; concurrent producers spill without limiting registration.
    native_producers: SmallVec<[NativeRegistration; 1]>,
    /// The one checked actor invocation that owns this pipe's producer sink.
    /// Its registration retains only cancellation and a waker, never a frame.
    actor_stream_cancellation: Option<Arc<crate::coro_state::ActorStreamCancellation>>,
    /// A pipe has one actor-stream producer association for its entire lifetime.
    actor_stream_bound: bool,
    #[cfg(not(hew_protocol_host))]
    actor_result: Option<actor_result::ActorResult>,
    /// Why an interceptor refused this stream, until the turn publishes it.
    #[cfg(not(hew_protocol_host))]
    actor_refusal: Option<Arc<crate::failure_snapshot::FailureSnapshot>>,
}

/// Shared in-memory pipe state, held by `Arc` from BOTH the stream backing and
/// the sink backing.
pub struct ChannelCore {
    inner: Mutex<Inner>,
    /// Fixed at construction: true only for typed pipes built via
    /// `ChannelCore::new_typed`. Checked lock-free on the ready path.
    #[cfg(not(hew_protocol_host))]
    pub(super) typed: bool,
    /// How far a native library has come with this pipe's content, when one
    /// reads it.
    #[cfg(all(not(target_arch = "wasm32"), not(hew_protocol_host)))]
    delivery: Option<Arc<crate::stream::library::Delivery>>,
    /// Notifies blocking (non-suspending) `recv`/`send` callers — the default
    /// callers (`main`, free fns) that run on a foreign thread with no parkable
    /// continuation. Suspending callers never touch this; they use slots.
    cv: Condvar,
    /// One-shot test rendezvous immediately before a foreign waiter enters
    /// `cv.wait`. Taking the probe while `inner` is held makes the test edge
    /// deterministic: the closer cannot publish its terminal predicate until
    /// the waiter atomically releases `inner` and parks.
    #[cfg(test)]
    wait_probe: Mutex<Option<std::sync::Arc<std::sync::Barrier>>>,
}

// SAFETY: every field of `Inner` is accessed only under `inner`'s lock. A
// `Waiter` carries no actor pointer at all - `actor` is an `ActorIncarnation`,
// a pair of scalars resolved against the live-actor registry at wake time - and
// its raw `*mut HewReadSlot` is only ever touched through the atomic read-slot
// API. The contained `Vec<u8>` items are owned.
unsafe impl Send for ChannelCore {}
// SAFETY: as above — all shared mutation is serialized by the `Mutex`.
unsafe impl Sync for ChannelCore {}

impl std::fmt::Debug for ChannelCore {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        // Do not lock in Debug (avoids a deadlock if formatted while held).
        f.debug_struct("ChannelCore").finish_non_exhaustive()
    }
}

impl ChannelCore {
    /// Build a fresh pipe core with the given bounded capacity (clamped to >= 1).
    #[must_use]
    pub fn new(capacity: usize) -> Self {
        Self::new_inner(capacity, false)
    }

    #[cfg(not(hew_protocol_host))]
    pub(super) fn new_typed_shell(capacity: usize) -> Self {
        Self::new_inner(capacity, true)
    }

    fn new_inner(capacity: usize, typed: bool) -> Self {
        #[cfg(hew_protocol_host)]
        let _ = typed;
        Self {
            inner: Mutex::new(Inner {
                queue: VecDeque::new(),
                foreign_waiters: 0,
                typed: None,
                capacity: capacity.max(1),
                sink_closed: false,
                sink_handles: 1,
                stream_closed: false,
                sink_fault: false,
                fault_actor_id: None,
                consumer: None,
                producers: VecDeque::new(),
                elem_layout: None,
                elem_code: None,
                native_consumer: None,
                native_producers: SmallVec::new(),
                actor_stream_cancellation: None,
                actor_stream_bound: false,
                #[cfg(not(hew_protocol_host))]
                actor_result: None,
                #[cfg(not(hew_protocol_host))]
                actor_refusal: None,
            }),
            #[cfg(not(hew_protocol_host))]
            typed,
            #[cfg(all(not(target_arch = "wasm32"), not(hew_protocol_host)))]
            delivery: None,
            cv: Condvar::new(),
            #[cfg(test)]
            wait_probe: Mutex::new(None),
        }
    }

    /// Bind this pipe's unique actor-stream producer to its checked invocation.
    /// Reader closure can then cancel that invocation even while it awaits on
    /// an unrelated operation. Cancellation and waker callbacks always run
    /// after releasing `inner`.
    pub(crate) fn bind_actor_stream(
        &self,
        cancellation: Arc<crate::coro_state::ActorStreamCancellation>,
    ) -> bool {
        let mut inner = self.locked();
        if inner.actor_stream_bound {
            return false;
        }
        inner.actor_stream_bound = true;
        if inner.stream_closed {
            drop(inner);
            cancellation.close_reader();
        } else {
            inner.actor_stream_cancellation = Some(cancellation);
            // A try_recv or losing select can leave the reader waiting on a
            // later message before dispatch even binds this invocation.
            #[cfg(not(hew_protocol_host))]
            if let Some(state) = &mut inner.typed {
                if let Some(producer) = &mut state.producer {
                    let reader = state.binding.as_ref().map(|binding| binding.actor_turn);
                    let installed = producer.rebind(reader);
                    drop(inner);
                    if let Some(actor) = reader.filter(|_| installed) {
                        crate::actor_native::wait_graph::report_closed(actor);
                    } else {
                        crate::actor_native::wait_graph::join::report_cycle(false);
                    }
                }
            }
        }
        true
    }

    /// Remove this invocation's cancellation association. A close may already
    /// have taken it; in either case, dropping the registration occurs outside
    /// the channel lock.
    pub(crate) fn unbind_actor_stream(
        &self,
        cancellation: &Arc<crate::coro_state::ActorStreamCancellation>,
    ) {
        let removed = {
            let mut inner = self.locked();
            if inner
                .actor_stream_cancellation
                .as_ref()
                .is_some_and(|current| Arc::ptr_eq(current, cancellation))
            {
                inner.actor_stream_cancellation.take()
            } else {
                None
            }
        };
        #[cfg(not(hew_protocol_host))]
        self.retire_actor_stream();
        drop(removed);
    }

    #[cfg(test)]
    fn install_wait_probe(&self, probe: std::sync::Arc<std::sync::Barrier>) {
        *self
            .wait_probe
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner) = Some(probe);
    }

    #[cfg(test)]
    fn rendezvous_before_wait(&self) {
        let probe = self
            .wait_probe
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .take();
        if let Some(probe) = probe {
            probe.wait();
        }
    }

    /// Lock the inner state, recovering from poisoning rather than panicking
    /// (a poisoned channel lock must not take down an unrelated worker).
    fn locked(&self) -> MutexGuard<'_, Inner> {
        self.inner
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
    }

    fn wake_native(registrations: SmallVec<[NativeRegistration; 1]>) {
        for registration in registrations {
            if let Some(waker) = registration.into_waker() {
                waker.wake();
            }
        }
    }

    /// Stamp the element layout witness for a layout-managed element type.
    /// Called by every `*_send_layout` entry BEFORE the envelope is enqueued so
    /// any later discard exit (queue drop, post-close send, `close_stream`)
    /// can release the envelope's owned heap via `drop_fn`.
    ///
    /// Idempotent for one witness; a second, different witness on the same
    /// core aborts fail-closed — the ownership state of envelopes built under
    /// two witnesses is unknowable (one element type per pipe is a compiler
    /// invariant).
    pub fn stamp_elem_layout(&self, layout: &HewValueLayout) {
        let mut inner = self.locked();
        match &inner.elem_layout {
            None => {
                // SAFETY: the sending owner retains this exact descriptor while
                // stamping; the queue retains it through all envelope cleanup.
                inner.elem_code =
                    Some(unsafe { crate::code_owner::CodeRoot::acquire(layout.code_owner) });
                inner.elem_layout = Some(*layout);
            }
            Some(existing) => {
                if existing.size != layout.size || existing.ownership_kind != layout.ownership_kind
                {
                    crate::channel_common::abort_elem_witness(
                        "ChannelCore::stamp_elem_layout",
                        "conflicting element witnesses stamped on one queue",
                    );
                }
            }
        }
    }

    /// Release one discarded envelope. For a stamped layout-managed witness
    /// the envelope's owned heap is dropped via `drop_fn` exactly once; for
    /// every other element kind the `Vec<u8>` drop is sufficient. Runs OUTSIDE
    /// the core lock (the thunk may free arbitrary owned heap).
    fn drop_envelope(layout: Option<&HewValueLayout>, env: Vec<u8>) {
        crate::channel_common::drop_elem_envelope(layout, env, "ChannelCore::drop_envelope");
    }

    /// Deposit a Data readiness signal and wake the parked peer. Runs OUTSIDE
    /// the core lock. The deposit is a no-op + no wake if the peer cancelled.
    ///
    /// # Safety
    ///
    /// `w.slot` must be a slot the core holds an in-flight ref to (released
    /// here).
    #[allow(
        clippy::needless_pass_by_value,
        reason = "takes the Waiter by value to consume it: the wake releases the \
                  in-flight slot ref and drops any pending producer item exactly once"
    )]
    unsafe fn wake(w: Waiter) {
        // SAFETY: the core holds an in-flight ref on the slot; depositing a
        // terminal status is the documented reactor-deposit contract.
        let do_wake = unsafe { read_slot_deposit_status(w.slot, ReadStatus::Data) };
        if do_wake {
            crate::resume::enqueue_resume_by_incarnation(w.actor);
        }
        // Release the core's in-flight ref (the single authority for it).
        // SAFETY: the core owned this ref; nothing else releases it.
        unsafe { hew_read_slot_free(w.slot) };
    }

    // ── Checked native peers ─────────────────────────────────────────────────
    //
    // A checked coroutine polls with its retained waker instead of a read
    // slot: the element bytes move straight between the caller's storage and
    // the queue, and a parked peer is woken through the waker it left here.

    /// Take the next queue envelope for a checked coroutine consumer,
    /// retaining `waker` when nothing is available yet.
    ///
    /// Returns `(1, Some(envelope))` with an element, `(2, None)` at end of
    /// stream, `(3, None)` after a producer fault, and `(0, None)` after
    /// parking. The envelope is opaque here: its typed decode belongs to the
    /// caller's element witness, which is the only authority on whether the
    /// bytes are a slot image or content (`decode_elem_envelope`).
    ///
    /// # Safety
    /// `waker` obeys the [`HewWaker`] contract.
    pub unsafe fn poll_recv_envelope(&self, waker: &HewWaker) -> (i32, Option<Vec<u8>>) {
        // SAFETY: the caller lends a live descriptor for this retain.
        let registration =
            NativeRegistration::Retained(Arc::new(unsafe { OwnedWaker::retain(waker) }));
        self.poll_recv_registered(Some(registration))
    }

    pub(crate) fn poll_recv_observed<T: WakeTarget + 'static>(
        &self,
        waker: &Arc<T>,
    ) -> (i32, Option<Vec<u8>>) {
        self.poll_recv_registered(Some(NativeRegistration::Observe({
            let weak: std::sync::Weak<T> = Arc::downgrade(waker);
            weak
        })))
    }

    /// Run the ordinary receive transition without installing a pending waiter.
    pub(crate) fn try_recv_native(&self) -> (i32, Option<Vec<u8>>) {
        self.poll_recv_registered(None)
    }

    fn poll_recv_registered(
        &self,
        registration: Option<NativeRegistration>,
    ) -> (i32, Option<Vec<u8>>) {
        let notify_foreign;
        let item;
        let producer_wake;
        let native_producers;
        {
            let mut inner = self.locked();
            match inner.queue.pop_front().map(QueueItem::into_content) {
                Some(bytes) => {
                    item = bytes;
                    producer_wake = Self::drain_one_producer(&mut inner);
                    native_producers = std::mem::take(&mut inner.native_producers);
                }
                None if inner.sink_fault => return (3, None),
                None if inner.sink_closed => return (2, None),
                None => {
                    if let Some(registration) = registration {
                        let previous = inner.native_consumer.replace(registration);
                        drop(inner);
                        drop(previous);
                    }
                    return (0, None);
                }
            }
            notify_foreign = inner.foreign_waiters != 0;
        }
        if let Some(w) = producer_wake {
            // SAFETY: removed under the lock; we own its in-flight ref.
            unsafe { Self::wake(w) };
        }
        Self::wake_native(native_producers);
        if notify_foreign {
            self.cv.notify_all();
        }
        (1, Some(item))
    }

    /// Observe whether the next receive would complete, registering `waker` when
    /// it would not. Nothing is consumed: the selection's winning arm performs
    /// the ordinary receive.
    ///
    /// Returns 1 with an element queued, 2 at end of channel, 3 after a
    /// producer fault, and 0 after registering the waker.
    ///
    /// The caller owns the registration; the channel keeps only a weak reference.
    pub fn poll_recv_ready(&self, waker: &Arc<OwnedWaker>) -> i32 {
        let mut inner = self.locked();
        if !inner.queue.is_empty() {
            return 1;
        }
        #[cfg(not(hew_protocol_host))]
        if matches!(
            inner.actor_result,
            Some(actor_result::ActorResult::Ready(_))
        ) {
            return 1;
        }
        if inner.sink_fault {
            return 3;
        }
        if inner.sink_closed {
            return 2;
        }
        let previous = inner.native_consumer.replace(NativeRegistration::Observe({
            let weak: std::sync::Weak<OwnedWaker> = Arc::downgrade(waker);
            weak
        }));
        drop(inner);
        drop(previous);
        0
    }

    /// Deposit one already-encoded envelope for a checked coroutine producer,
    /// retaining `waker` when the ring is full.
    ///
    /// Returns 1 after the transfer, 2 when either half is closed or faulted,
    /// and 0 after parking. On 0 and 2 the envelope is returned so the caller
    /// keeps ownership of whatever it holds.
    ///
    /// # Safety
    /// `waker` obeys the [`HewWaker`] contract.
    pub unsafe fn poll_send_envelope(
        &self,
        waker: &HewWaker,
        envelope: Vec<u8>,
    ) -> (i32, Option<Vec<u8>>) {
        // SAFETY: the caller lends a live descriptor for this retain.
        let registration =
            NativeRegistration::Retained(Arc::new(unsafe { OwnedWaker::retain(waker) }));
        self.poll_send_registered(registration, envelope)
    }

    pub(crate) fn poll_send_observed<T: WakeTarget + 'static>(
        &self,
        waker: &Arc<T>,
        envelope: Vec<u8>,
    ) -> (i32, Option<Vec<u8>>) {
        self.poll_send_registered(
            NativeRegistration::Observe({
                let weak: std::sync::Weak<T> = Arc::downgrade(waker);
                weak
            }),
            envelope,
        )
    }

    pub(crate) fn withdraw_sender<T: WakeTarget + 'static>(&self, waker: &Arc<T>) {
        let weak: std::sync::Weak<T> = Arc::downgrade(waker);
        let target: std::sync::Weak<dyn WakeTarget> = weak;
        self.locked().native_producers.retain(|registration| {
            !matches!(registration, NativeRegistration::Observe(other) if other.ptr_eq(&target))
        });
    }

    fn poll_send_registered(
        &self,
        registration: NativeRegistration,
        envelope: Vec<u8>,
    ) -> (i32, Option<Vec<u8>>) {
        let notify_foreign;
        let consumer_wake;
        let native_consumer;
        {
            let mut inner = self.locked();
            if inner.stream_closed || inner.sink_closed || inner.sink_fault {
                return (2, Some(envelope));
            }
            if inner.queue.len() >= inner.capacity {
                inner
                    .native_producers
                    .retain(|registration| registration.is_live());
                inner.native_producers.push(registration);
                return (0, Some(envelope));
            }
            inner.queue.push_back(envelope.into());
            consumer_wake = inner.consumer.take();
            native_consumer = inner
                .native_consumer
                .take()
                .and_then(NativeRegistration::into_waker);
            notify_foreign = inner.foreign_waiters != 0;
        }
        if let Some(w) = consumer_wake {
            // SAFETY: removed under the lock; we own its in-flight ref.
            unsafe { Self::wake(w) };
        }
        if let Some(consumer) = native_consumer {
            consumer.wake();
        }
        if notify_foreign {
            self.cv.notify_all();
        }
        (1, None)
    }

    // ── Consumer side ────────────────────────────────────────────────────────

    /// Suspending consumer registration. Returns [`STREAM_AWAIT_READY`] when an
    /// item is queued or the producer has closed (bind via [`Self::pop`]), or
    /// [`STREAM_AWAIT_SUSPEND`] after parking the consumer on `slot`.
    ///
    /// # Safety
    ///
    /// `actor` is the awaiting actor (`hew_actor_self`); `slot` is a live read
    /// slot the caller created and holds the creator ref to.
    pub unsafe fn await_next(&self, actor: *mut HewActor, slot: *mut HewReadSlot) -> i32 {
        let mut inner = self.locked();
        if !inner.queue.is_empty() || inner.sink_closed || inner.sink_fault {
            // A faulted-and-empty pipe is READY, never a park — the
            // bind edge's `pop`/`blocking_recv` observes the fault there and
            // panics fail-closed instead of leaving the consumer parked
            // forever on a producer that will never resume.
            return STREAM_AWAIT_READY;
        }
        // Park: the core takes an in-flight ref so a producer deposit / close
        // cannot free the slot out from under the abandon edge.
        // SAFETY: caller holds the creator ref, so the slot is live to retain.
        unsafe { read_slot_retain(slot) };
        // Replace any prior (abandoned) consumer registration; a Stream<T> has a
        // single owner, so a live double-park cannot occur, but a stale slot from
        // a torn-down park must release its ref.
        // SAFETY: `actor` is the awaiting actor, live for this registration.
        let actor = unsafe { ActorIncarnation::of(actor) };
        if let Some(prev) = inner.consumer.replace(Waiter {
            actor,
            slot,
            item: None,
        }) {
            // SAFETY: `prev` was a registration the core owned an in-flight ref
            // to; release it (no wake — this is a replacement, not a delivery).
            unsafe { hew_read_slot_free(prev.slot) };
        }
        STREAM_AWAIT_SUSPEND
    }

    /// Pop one item (the consumer bind edge / a non-suspending blocking caller's
    /// fast path). Drains one parked producer into the freed ring slot and wakes
    /// it. Returns `None` on an empty-and-closed pipe (EOF) or an empty-and-open
    /// pipe (spurious — the caller maps both to "no item").
    #[must_use]
    pub fn pop(&self) -> Option<Vec<u8>> {
        let notify_foreign;
        let producer_wake;
        let native_producers;
        let item;
        let fault_actor_id;
        {
            let mut inner = self.locked();
            item = inner.queue.pop_front().map(QueueItem::into_content);
            fault_actor_id = if item.is_none() {
                inner.sink_fault.then_some(inner.fault_actor_id).flatten()
            } else {
                None
            };
            producer_wake = if item.is_some() {
                Self::drain_one_producer(&mut inner)
            } else {
                None
            };
            native_producers = if item.is_some() {
                std::mem::take(&mut inner.native_producers)
            } else {
                SmallVec::new()
            };
            notify_foreign = inner.foreign_waiters != 0;
        }
        if let Some(w) = producer_wake {
            // SAFETY: the waiter was removed from `producers` under the lock; we
            // own its in-flight ref.
            unsafe { Self::wake(w) };
        }
        Self::wake_native(native_producers);
        if item.is_some() && notify_foreign {
            self.cv.notify_all();
        }
        if let Some(actor_id) = fault_actor_id {
            Self::panic_faulted(actor_id);
        }
        item
    }

    /// Blocking consumer recv (default callers: `main`, free fns). Parks the
    /// FOREIGN thread on the condvar — never a scheduler worker's coroutine.
    #[must_use]
    pub fn blocking_recv(&self) -> Option<Vec<u8>> {
        let notify_foreign;
        let producer_wake;
        let native_producers;
        let item;
        let mut fault_actor_id: Option<u64> = None;
        {
            let mut inner = self.locked();
            loop {
                if let Some(v) = inner.queue.pop_front().map(QueueItem::into_content) {
                    item = Some(v);
                    break;
                }
                if inner.sink_fault {
                    fault_actor_id = inner.fault_actor_id;
                    item = None;
                    break;
                }
                if inner.sink_closed {
                    item = None;
                    break;
                }
                inner.foreign_waiters += 1;
                #[cfg(test)]
                self.rendezvous_before_wait();
                inner = self
                    .cv
                    .wait(inner)
                    .unwrap_or_else(std::sync::PoisonError::into_inner);
                inner.foreign_waiters -= 1;
            }
            producer_wake = if item.is_some() {
                Self::drain_one_producer(&mut inner)
            } else {
                None
            };
            native_producers = if item.is_some() {
                std::mem::take(&mut inner.native_producers)
            } else {
                SmallVec::new()
            };
            notify_foreign = inner.foreign_waiters != 0;
        }
        if let Some(w) = producer_wake {
            // SAFETY: removed under the lock; we own its in-flight ref.
            unsafe { Self::wake(w) };
        }
        Self::wake_native(native_producers);
        if item.is_some() && notify_foreign {
            self.cv.notify_all();
        }
        if let Some(actor_id) = fault_actor_id {
            Self::panic_faulted(actor_id);
        }
        item
    }

    /// Non-blocking consumer poll (`try_recv`). Drains a producer on success.
    #[must_use]
    pub fn try_recv(&self) -> Option<Vec<u8>> {
        // Identical to `pop`: pop returns the queued item if any, else None.
        self.pop()
    }

    /// Block until the channel is readable (an item is queued or the sink has
    /// closed/faulted) WITHOUT consuming, or until `cancelled` is observed.
    /// Returns `true` when readable, `false` when cancelled. Used by the `select{}`
    /// channel-recv arm's poll thread: the winner edge pops the item itself via
    /// the non-blocking `try_recv`, so this never consumes (a losing arm leaves
    /// its item queued for the next consumer). Foreign-thread blocking only —
    /// the select substrate itself is not worker-free (it mirrors the stream
    /// select arm's poll thread); the worker-free path is `await rx.recv()`.
    #[must_use]
    pub fn wait_ready(&self, cancelled: &std::sync::atomic::AtomicBool) -> bool {
        let mut inner = self.locked();
        loop {
            if cancelled.load(std::sync::atomic::Ordering::Acquire) {
                return false;
            }
            if !inner.queue.is_empty() || inner.sink_closed || inner.sink_fault {
                return true;
            }
            inner.foreign_waiters += 1;
            #[cfg(test)]
            self.rendezvous_before_wait();
            inner = self
                .cv
                .wait(inner)
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            inner.foreign_waiters -= 1;
        }
    }

    /// Cancel a pending [`Self::wait_ready`] without a lost-wakeup window: set
    /// the caller's `cancelled` predicate AND notify the condvar while holding
    /// the SAME `inner` mutex that `wait_ready` checks the predicate under.
    ///
    /// `wait_ready` evaluates `cancelled` and the readiness predicate while
    /// holding `inner`, then atomically releases `inner` and parks on `cv`.
    /// Because this store + `notify_all` run under `inner`, they cannot
    /// interleave between the waiter's predicate check and its park: either we
    /// win the lock first (the waiter then observes `cancelled` before parking),
    /// or the waiter parks first (releasing `inner`) and our subsequent
    /// `notify_all` reaches the already-parked waiter. The cancel wake can never
    /// be lost.
    pub fn cancel_wait(&self, cancelled: &std::sync::atomic::AtomicBool) {
        let inner = self.locked();
        cancelled.store(true, std::sync::atomic::Ordering::Release);
        if inner.foreign_waiters != 0 {
            self.cv.notify_all();
        }
    }

    /// Detach an abandoned consumer registration (the codegen abandon edge).
    /// Releases the core's in-flight ref if `slot` is still the registered
    /// consumer; idempotent if a deposit already consumed it.
    ///
    /// # Safety
    ///
    /// `slot` must be the consumer's read slot.
    pub unsafe fn detach_consumer(&self, slot: *mut HewReadSlot) {
        let removed = {
            let mut inner = self.locked();
            match &inner.consumer {
                Some(w) if w.slot == slot => inner.consumer.take(),
                _ => None,
            }
        };
        if let Some(w) = removed {
            // SAFETY: removed under the lock; release the core's in-flight ref.
            unsafe { hew_read_slot_free(w.slot) };
        }
    }

    // ── Producer side ────────────────────────────────────────────────────────

    /// Suspending producer send. Pushes `item` and returns [`STREAM_AWAIT_READY`]
    /// when the ring has space (or the consumer has gone / the producer already
    /// closed — the write is then a silent discard, never an enqueue past EOF);
    /// parks the producer on `slot` and returns [`STREAM_AWAIT_SUSPEND`] when the
    /// ring is full.
    ///
    /// # Safety
    ///
    /// `actor` is the sending actor; `slot` is a live read slot owned by the
    /// caller.
    pub unsafe fn await_send(
        &self,
        actor: *mut HewActor,
        slot: *mut HewReadSlot,
        item: Vec<u8>,
    ) -> i32 {
        let notify_foreign;
        let consumer_wake;
        let native_consumer;
        {
            let mut inner = self.locked();
            if inner.stream_closed || inner.sink_closed || inner.sink_fault {
                // Consumer gone (mpsc-disconnect), producer already signalled
                // EOF (`close_sink`), or the core faulted: fail closed — the
                // send is a no-op, never an enqueue past the terminal edge, and
                // never a park. A discarded owned envelope is released via the
                // stamped witness, outside the lock.
                let layout = inner.elem_layout;
                drop(inner);
                Self::drop_envelope(layout.as_ref(), item);
                return STREAM_AWAIT_READY;
            }
            if inner.queue.len() < inner.capacity {
                inner.queue.push_back(item.into());
                consumer_wake = inner.consumer.take();
                native_consumer = inner
                    .native_consumer
                    .take()
                    .and_then(NativeRegistration::into_waker);
            } else {
                // Full ring: park the producer; it owns `item` across the suspend.
                // SAFETY: caller holds the creator ref, so the slot is live.
                unsafe { read_slot_retain(slot) };
                // SAFETY: `actor` is the sending actor, live for this
                // registration.
                let actor = unsafe { ActorIncarnation::of(actor) };
                inner.producers.push_back(Waiter {
                    actor,
                    slot,
                    item: Some(item),
                });
                return STREAM_AWAIT_SUSPEND;
            }
            notify_foreign = inner.foreign_waiters != 0;
        }
        if let Some(w) = consumer_wake {
            // SAFETY: removed under the lock; we own its in-flight ref.
            unsafe { Self::wake(w) };
        }
        if let Some(consumer) = native_consumer {
            consumer.wake();
        }
        if notify_foreign {
            self.cv.notify_all();
        }
        STREAM_AWAIT_READY
    }

    /// Blocking producer send (default callers). Parks the calling thread on the
    /// condvar until the ring has space; silently discards after any terminal
    /// close or producer fault; fails closed once the program is stopping.
    ///
    /// A send that is still full when the runtime reaches
    /// [`crate::shutdown::PHASE_STOPPING`] can never complete on its own terms:
    /// the program's work has ended or been cut, and its actors are stopping.
    /// The send fails closed naming the channel's shape and the sending actor
    /// instead of parking a worker the stop sequence must join. Backpressure
    /// while the program runs, or finishes accepted work after a shutdown
    /// request, is untouched.
    pub fn blocking_send(&self, item: Vec<u8>) {
        let notify_foreign;
        let consumer_wake;
        let native_consumer;
        {
            let mut inner = self.locked();
            loop {
                if inner.stream_closed || inner.sink_closed || inner.sink_fault {
                    // The channel reached a terminal state: the silent discard
                    // releases an owned envelope via the stamped witness,
                    // outside the lock.
                    let layout = inner.elem_layout;
                    drop(inner);
                    Self::drop_envelope(layout.as_ref(), item);
                    return;
                }
                if inner.queue.len() < inner.capacity {
                    inner.queue.push_back(item.into());
                    consumer_wake = inner.consumer.take();
                    native_consumer = inner
                        .native_consumer
                        .take()
                        .and_then(NativeRegistration::into_waker);
                    break;
                }
                if send_abandoned_by_shutdown() {
                    let capacity = inner.capacity;
                    let queued = inner.queue.len();
                    let layout = inner.elem_layout;
                    drop(inner);
                    // Release the undeliverable envelope's owned heap before
                    // aborting so the abandoned send is not also a leak.
                    Self::drop_envelope(layout.as_ref(), item);
                    Self::abort_send_abandoned_at_shutdown(capacity, queued);
                }
                let foreign_waiter = usize::from(!crate::driver::active());
                inner.foreign_waiters += foreign_waiter;
                #[cfg(test)]
                self.rendezvous_before_wait();
                // Poll the shutdown phase: shutdown publishes a phase, not a
                // wake edge, and nothing outside this core can notify this
                // condvar. Lowering `channel.Sender.send` through `await_send`
                // (as `recv` lowers through `hew_channel_await_recv`) would
                // remove the need.
                inner = crate::wake::wait_for_peer(
                    &self.inner,
                    &self.cv,
                    inner,
                    SHUTDOWN_PHASE_POLL_INTERVAL,
                );
                inner.foreign_waiters -= foreign_waiter;
            }
            notify_foreign = inner.foreign_waiters != 0;
        }
        if let Some(w) = consumer_wake {
            // SAFETY: removed under the lock; we own its in-flight ref.
            unsafe { Self::wake(w) };
        }
        if let Some(consumer) = native_consumer {
            consumer.wake();
        }
        if notify_foreign {
            self.cv.notify_all();
        }
    }

    /// Non-blocking producer send (`try_send`).
    pub fn try_send(&self, item: Vec<u8>) -> TrySendResult {
        let (result, rejected) = self.try_send_owned(item);
        if let Some(item) = rejected {
            let layout = self.locked().elem_layout;
            Self::drop_envelope(layout.as_ref(), item);
        }
        result
    }

    /// Try admission without executing release callbacks. The caller owns any
    /// rejected envelope and must consume it using the stamped descriptor.
    pub(crate) fn try_send_owned(&self, item: Vec<u8>) -> (TrySendResult, Option<Vec<u8>>) {
        let notify_foreign;
        let consumer_wake;
        let native_consumer;
        {
            let mut inner = self.locked();
            if inner.stream_closed || inner.sink_closed || inner.sink_fault {
                return (TrySendResult::Closed, Some(item));
            }
            if inner.queue.len() >= inner.capacity {
                return (TrySendResult::Full, Some(item));
            }
            inner.queue.push_back(item.into());
            consumer_wake = inner.consumer.take();
            native_consumer = inner
                .native_consumer
                .take()
                .and_then(NativeRegistration::into_waker);
            notify_foreign = inner.foreign_waiters != 0;
        }
        if let Some(w) = consumer_wake {
            // SAFETY: removed under the lock; we own its in-flight ref.
            unsafe { Self::wake(w) };
        }
        if let Some(consumer) = native_consumer {
            consumer.wake();
        }
        if notify_foreign {
            self.cv.notify_all();
        }
        (TrySendResult::Accepted, None)
    }

    /// Detach an abandoned producer registration (the codegen abandon edge).
    /// Drops the parked item and releases the core's in-flight ref.
    ///
    /// # Safety
    ///
    /// `slot` must be the producer's read slot.
    pub unsafe fn detach_producer(&self, slot: *mut HewReadSlot) {
        let (layout, removed) = {
            let mut inner = self.locked();
            let removed = if let Some(pos) = inner.producers.iter().position(|w| w.slot == slot) {
                inner.producers.remove(pos)
            } else {
                None
            };
            (inner.elem_layout, removed)
        };
        if let Some(mut w) = removed {
            // SAFETY: removed under the lock; release the core's in-flight ref.
            unsafe { hew_read_slot_free(w.slot) };
            if let Some(item) = w.item.take() {
                Self::drop_envelope(layout.as_ref(), item);
            }
        }
    }

    // ── Close edges ──────────────────────────────────────────────────────────

    /// Register one more sink handle (`sink.clone()`): EOF is published only
    /// when the last handle finishes or closes.
    pub fn clone_sink(&self) {
        self.locked().sink_handles += 1;
    }

    /// One sink handle finished or closed. The last one publishes EOF and
    /// wakes a parked consumer so its `await_next` resume binds `None`.
    pub fn close_sink(&self) {
        let notify_foreign;
        let consumer_wake;
        let native_consumer;
        {
            let mut inner = self.locked();
            inner.sink_handles = inner.sink_handles.saturating_sub(1);
            if inner.sink_handles > 0 {
                return;
            }
            #[cfg(not(hew_protocol_host))]
            if let Some(actor_result::ActorResult::Pending(write, _)) = inner.actor_result {
                if inner.actor_stream_bound {
                    // The adapter publishes the outcome after cleanup.
                    return;
                }
                // A request released before dispatch never entered the body.
                inner.actor_result = Some(actor_result::ActorResult::Ready(
                    actor_result::Terminal::refused(
                        write,
                        crate::internal::types::AskError::ActorStopped,
                    ),
                ));
            }
            inner.sink_closed = true;
            consumer_wake = inner.consumer.take();
            native_consumer = inner
                .native_consumer
                .take()
                .and_then(NativeRegistration::into_waker);
            notify_foreign = inner.foreign_waiters != 0;
        }
        if let Some(w) = consumer_wake {
            // SAFETY: removed under the lock; we own its in-flight ref.
            unsafe { Self::wake(w) };
        }
        if let Some(consumer) = native_consumer {
            consumer.wake();
        }
        if notify_foreign {
            self.cv.notify_all();
        }
    }

    /// The consumer closed (local cancel/discard). Wakes every parked producer
    /// so their `await_send` resumes (the writes become no-ops) and drops their
    /// pending items — owned envelopes are released via the stamped witness.
    pub fn close_stream(&self) {
        if self.is_typed() {
            self.close_typed_sync();
            return;
        }
        let (layout, discarded) = self.close_stream_take();
        for value in discarded {
            Self::drop_envelope(layout.as_ref(), value);
        }
    }

    /// Close reader admission and transfer every discarded value to its
    /// consuming cleanup owner, without invoking authored code under the lock.
    pub(crate) fn close_stream_take(&self) -> (Option<HewValueLayout>, Vec<Vec<u8>>) {
        let notify_foreign;
        let mut wakes: Vec<Waiter> = Vec::new();
        let mut discarded: Vec<Vec<u8>> = Vec::new();
        let layout;
        let native_producers;
        let actor_stream_cancellation;
        {
            let mut inner = self.locked();
            inner.stream_closed = true;
            layout = inner.elem_layout;
            discarded.extend(inner.queue.drain(..).map(QueueItem::into_content));
            native_producers = std::mem::take(&mut inner.native_producers);
            actor_stream_cancellation = inner.actor_stream_cancellation.take();
            while let Some(mut w) = inner.producers.pop_front() {
                if let Some(item) = w.item.take() {
                    discarded.push(item);
                }
                wakes.push(w);
            }
            notify_foreign = inner.foreign_waiters != 0;
        }
        if let Some(cancellation) = actor_stream_cancellation {
            cancellation.close_reader();
        }
        Self::wake_native(native_producers);
        for w in wakes {
            // SAFETY: removed under the lock; we own each in-flight ref. The
            // pending item was taken above so the witness drop below runs on
            // it exactly once.
            unsafe { Self::wake(w) };
        }
        if notify_foreign {
            self.cv.notify_all();
        }
        (layout, discarded)
    }

    /// Mark this pipe permanently faulted after a producer crashes while
    /// owning a sink. Distinct from [`Self::close_sink`], which publishes clean
    /// EOF after the last sink closes.
    /// Wakes a parked consumer so it observes the fault immediately rather
    /// than hanging until some other event arrives. The fault is terminal for
    /// the whole core: every parked producer envelope is dropped without
    /// delivery and every producer waiter is resolved, including senders on
    /// other sink handles. Repeated calls preserve the first `actor_id`.
    ///
    /// Does not touch `sink_closed`/`stream_closed` or the queue — items already
    /// queued before the fault still drain normally. Only producer-held items
    /// that had not entered the queue are discarded; the fault applies once
    /// the pre-fault queue empties (see `pop`/`blocking_recv`).
    pub fn fault_close(&self, actor_id: u64) {
        let (layout, discarded) = self.fault_close_take(actor_id);
        for value in discarded {
            Self::drop_envelope(layout.as_ref(), value);
        }
    }

    /// Publish a producer fault while transferring unaccepted values for
    /// cleanup. Already accepted items remain readable before the fault.
    pub(crate) fn fault_close_take(&self, actor_id: u64) -> (Option<HewValueLayout>, Vec<Vec<u8>>) {
        let notify_foreign;
        let consumer_wake;
        let mut producer_wakes = Vec::new();
        let mut discarded = Vec::new();
        let layout;
        let native_wakes;
        {
            let mut inner = self.locked();
            #[cfg(not(hew_protocol_host))]
            if inner.actor_result.is_some() {
                // This sink has one owner. The adapter publishes its crash
                // after the body releases that owner and all other locals.
                drop(inner);
                self.close_sink();
                return (None, Vec::new());
            }
            if !inner.sink_fault {
                inner.sink_fault = true;
                inner.fault_actor_id = Some(actor_id);
            }
            consumer_wake = inner.consumer.take();
            layout = inner.elem_layout;
            while let Some(mut producer) = inner.producers.pop_front() {
                if let Some(item) = producer.item.take() {
                    discarded.push(item);
                }
                producer_wakes.push(producer);
            }
            native_wakes = inner
                .native_consumer
                .take()
                .and_then(NativeRegistration::into_waker)
                .into_iter()
                .chain(
                    std::mem::take(&mut inner.native_producers)
                        .into_iter()
                        .filter_map(NativeRegistration::into_waker),
                )
                .collect::<Vec<_>>();
            notify_foreign = inner.foreign_waiters != 0;
        }
        for peer in native_wakes {
            peer.wake();
        }
        // `sink_fault` is now a stable terminal predicate. Notify foreign
        // condvar waiters before scheduler callbacks or recursive element-drop
        // thunks: either may be slow or re-enter unrelated runtime machinery,
        // but cannot strand a waiter behind an already-published terminal
        // state.
        if notify_foreign {
            self.cv.notify_all();
        }
        if let Some(w) = consumer_wake {
            // SAFETY: removed under the lock; we own its in-flight ref.
            unsafe { Self::wake(w) };
        }
        for producer in producer_wakes {
            // SAFETY: removed under the lock; the core owns the producer slot's
            // in-flight ref. A producer whose incarnation is gone has its wake
            // dropped at resolution; any producer still live reaches its unit
            // send continuation instead of remaining parked forever.
            unsafe { Self::wake(producer) };
        }
        (layout, discarded)
    }

    /// Fail closed on a send that the drain will never let complete: never a
    /// silent park into the drain deadline. Named so the message identifies
    /// the channel's shape and the sending actor.
    ///
    /// Aborts rather than panicking: the only callers reach this through the
    /// `extern "C"` send entries, which are `nounwind`, so a panic here becomes
    /// a double-panic abort with the real message buried. This is the same
    /// fail-closed shape the sibling boundary uses
    /// ([`crate::channel_common::abort_elem_witness`]).
    fn abort_send_abandoned_at_shutdown(capacity: usize, queued: usize) -> ! {
        let actor = crate::actor::hew_actor_current_id_silent();
        let sender = u64::try_from(actor).map_or_else(
            |_| "outside any actor handler".to_string(),
            |actor| format!("in actor {}", crate::pid::hew_pid_serial(actor)),
        );
        eprintln!(
            "PANIC: channel send abandoned during shutdown: channel is full \
             (capacity {capacity}, {queued} queued) and the program is \
             stopping, so this send {sender} can never complete"
        );
        std::process::abort();
    }

    /// Fail closed on an empty-and-faulted read: never a silent EOF.
    /// Named so the panic message identifies the faulted producer actor.
    fn panic_faulted(actor_id: u64) -> ! {
        panic!("{}", Self::faulted_message(Some(actor_id)));
    }

    fn faulted_message(actor_id: Option<u64>) -> String {
        let producer = actor_id.map_or_else(
            || "producer".to_string(),
            |id| format!("producer actor {}", crate::pid::hew_pid_serial(id)),
        );
        format!("pipe faulted: {producer} crashed while holding a sink; no more items will arrive")
    }

    /// The diagnostic a checked receive reports once it observes the fault.
    pub(crate) fn fault_message(&self) -> String {
        Self::faulted_message(self.locked().fault_actor_id)
    }

    /// Pop one parked producer (if any) and re-enqueue its item, returning the
    /// waiter to wake. Caller holds the lock.
    fn drain_one_producer(inner: &mut Inner) -> Option<Waiter> {
        if inner.sink_fault || inner.queue.len() >= inner.capacity {
            return None;
        }
        let mut w = inner.producers.pop_front()?;
        if let Some(item) = w.item.take() {
            inner.queue.push_back(item.into());
        }
        Some(w)
    }
}

impl Drop for ChannelCore {
    /// Tear down the pipe: every unconsumed envelope (queued, or still owned
    /// by a parked producer that never delivered) is released via the stamped
    /// witness exactly once, and any registration the core still holds an
    /// in-flight slot ref for is released (no read-slot leak on teardown).
    fn drop(&mut self) {
        if self.is_typed() {
            self.close_typed_sync();
        }
        let inner = self
            .inner
            .get_mut()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let layout = inner.elem_layout;
        for env in inner.queue.drain(..) {
            Self::drop_envelope(layout.as_ref(), env.into_content());
        }
        if let Some(w) = inner.consumer.take() {
            // SAFETY: the core owned this in-flight ref; nothing else can
            // release it once the core is gone.
            unsafe { hew_read_slot_free(w.slot) };
        }
        while let Some(mut w) = inner.producers.pop_front() {
            if let Some(item) = w.item.take() {
                Self::drop_envelope(layout.as_ref(), item);
            }
            // SAFETY: as above — the core owned this in-flight ref.
            unsafe { hew_read_slot_free(w.slot) };
        }
    }
}

#[cfg(test)]
#[allow(
    clippy::undocumented_unsafe_blocks,
    reason = "test-only: each unsafe call exercises the slot/await lifecycle the \
              test body describes; every pointer is a fresh local slot"
)]
mod tests {
    use super::*;
    use crate::read_slot::{
        hew_read_slot_new, hew_read_slot_status, install_read_slot_free_probe_for_test,
        new_read_slot_free_probe_for_test, read_slot_free_probe_count, read_slot_refs_for_test,
    };

    #[test]
    fn actor_stream_close_before_registration_cancels_before_body_start() {
        let core = Arc::new(ChannelCore::new(1));
        core.close_stream();
        let (ready, waker) = crate::wake::blocking::Readiness::new();
        // SAFETY: the invocation retains the live descriptor during creation.
        let state = unsafe {
            crate::coro_state::hew_coro_state_new(waker.descriptor(), std::ptr::null_mut())
        };
        assert!(!state.is_null());
        // SAFETY: the fixture exclusively owns the new state and binds it before
        // any generated body can start.
        assert!(unsafe { (&mut *state).bind_actor_stream(Arc::clone(&core)) });
        assert_eq!(
            unsafe { crate::coro_state::hew_coro_state_is_cancelled(state) },
            1
        );
        assert!(ready.take_ready());
        assert!(!unsafe { (&mut *state).bind_actor_stream(core) });
        // SAFETY: no generated frame was started for this test invocation.
        unsafe { crate::coro_state::hew_coro_state_free(state) };
    }

    #[test]
    fn actor_stream_close_can_finish_waking_after_invocation_teardown() {
        use std::ffi::c_void;
        use std::sync::mpsc;

        // Pause the first wake after close has taken the registration. The
        // executor can now destroy the invocation while close owns the registration.
        struct PauseWake(Mutex<Option<(mpsc::Sender<()>, mpsc::Receiver<()>)>>);
        unsafe extern "C" fn retain(context: *mut c_void) {
            unsafe { Arc::increment_strong_count(context.cast::<PauseWake>()) };
        }
        unsafe extern "C" fn release(context: *mut c_void) {
            unsafe { Arc::decrement_strong_count(context.cast::<PauseWake>()) };
        }
        unsafe extern "C" fn wake(context: *mut c_void) {
            let target = unsafe { &*context.cast::<PauseWake>() };
            let pause = target.0.lock().unwrap().take();
            if let Some((entered, resume)) = pause {
                let _ = entered.send(());
                let _ = resume.recv_timeout(Duration::from_secs(5));
            }
        }

        let (enter, entered) = mpsc::channel();
        let (resume, paused) = mpsc::channel();
        let target = Arc::new(PauseWake(Mutex::new(Some((enter, paused)))));
        let descriptor = HewWaker {
            context: Arc::as_ptr(&target).cast_mut().cast(),
            wake,
            retain,
            release,
        };
        let core = Arc::new(ChannelCore::new(1));
        let state = unsafe {
            crate::coro_state::hew_coro_state_new(&raw const descriptor, std::ptr::null_mut())
        };
        assert!(!state.is_null());
        assert!(unsafe { (&mut *state).bind_actor_stream(core.clone()) });

        let close = std::thread::spawn(move || core.close_stream());
        entered
            .recv_timeout(Duration::from_secs(5))
            .expect("reader close must wake the invocation");
        // SAFETY: this thread owns the invocation. The in-flight close only
        // holds the cancellation registration and its retained wake target.
        unsafe { crate::coro_state::hew_coro_state_free(state) };
        resume
            .send(())
            .expect("teardown must finish during the wake");
        close.join().unwrap();
        assert_eq!(Arc::strong_count(&target), 1);
    }

    #[test]
    fn completed_actor_stream_unbinds_before_a_later_reader_close() {
        let core = Arc::new(ChannelCore::new(1));
        let (ready, waker) = crate::wake::blocking::Readiness::new();
        // SAFETY: the invocation retains the live descriptor during creation.
        let state = unsafe {
            crate::coro_state::hew_coro_state_new(waker.descriptor(), std::ptr::null_mut())
        };
        assert!(!state.is_null());
        // SAFETY: the test owns this invocation and its channel association.
        assert!(unsafe { (&mut *state).bind_actor_stream(Arc::clone(&core)) });
        // SAFETY: no generated frame was started for this direct runtime probe.
        unsafe { crate::coro_state::hew_coro_state_free(state) };
        core.close_stream();
        assert!(!ready.take_ready());
        let inner = core.locked();
        assert!(inner.actor_stream_cancellation.is_none());
    }

    #[test]
    fn select_observation_detaches_without_consuming_or_disarming_a_successor() {
        use crate::wake::blocking::Readiness;

        let core = ChannelCore::new(1);
        let (old_target, old_waker) = Readiness::new();
        let old = Arc::new(old_waker);
        assert_eq!(core.poll_recv_ready(&old), 0);
        drop(old);
        assert_eq!(Arc::strong_count(&old_target), 1);

        let (target, waker) = Readiness::new();
        let observation = Arc::new(waker);
        assert_eq!(core.poll_recv_ready(&observation), 0);
        // SAFETY: the retained descriptor outlives the synchronous send.
        let sent = unsafe { core.poll_send_envelope(observation.descriptor(), b"value".to_vec()) };
        assert_eq!(sent, (1, None));
        assert!(target.take_ready());
        assert!(!old_target.take_ready());
        assert_eq!(core.poll_recv_ready(&observation), 1);
        assert_eq!(core.pop(), Some(b"value".to_vec()));
        assert_eq!(core.poll_recv_ready(&observation), 0);
        drop(observation);
        core.close_sink();
        assert!(!target.take_ready());
        assert_eq!(Arc::strong_count(&target), 1);
    }

    #[test]
    fn producer_wake_can_register_a_successor_outside_the_channel_lock() {
        use std::sync::atomic::{AtomicBool, Ordering};

        struct WakeTarget {
            core: Arc<ChannelCore>,
            successor: Arc<OwnedWaker>,
            registered: AtomicBool,
        }
        unsafe extern "C" fn retain(context: *mut std::ffi::c_void) {
            unsafe { Arc::increment_strong_count(context.cast::<WakeTarget>()) };
        }
        unsafe extern "C" fn release(context: *mut std::ffi::c_void) {
            unsafe { Arc::decrement_strong_count(context.cast::<WakeTarget>()) };
        }
        unsafe extern "C" fn wake(context: *mut std::ffi::c_void) {
            let target = unsafe { &*context.cast::<WakeTarget>() };
            // Do not block the test if notification accidentally holds the lock.
            if target.core.inner.try_lock().is_err() {
                return;
            }
            let accepted = target.core.poll_send_observed(&target.successor, vec![2]);
            let pending = target.core.poll_send_observed(&target.successor, vec![3]);
            target.registered.store(
                accepted == (1, None) && pending == (0, Some(vec![3])),
                Ordering::Relaxed,
            );
        }
        let core = Arc::new(ChannelCore::new(1));
        assert_eq!(core.try_send(vec![1]), TrySendResult::Accepted);
        let (ready, successor) = crate::wake::blocking::Readiness::new();
        let target = Arc::new(WakeTarget {
            core: Arc::clone(&core),
            successor: Arc::new(successor),
            registered: AtomicBool::new(false),
        });
        let descriptor = HewWaker {
            context: Arc::as_ptr(&target).cast_mut().cast(),
            wake,
            retain,
            release,
        };
        // SAFETY: target retains the descriptor context throughout registration.
        let observer = Arc::new(unsafe { OwnedWaker::retain(&descriptor) });
        assert_eq!(
            core.poll_send_observed(&observer, vec![4]),
            (0, Some(vec![4]))
        );
        assert_eq!(core.pop(), Some(vec![1]));
        assert!(target.registered.load(Ordering::Relaxed));
        assert!(!ready.take_ready());
        assert_eq!(core.pop(), Some(vec![2]));
        assert!(ready.take_ready());
        assert!(core.pop().is_none());
    }

    #[test]
    fn producer_wake_batch_keeps_all_live_observers_after_cancellation() {
        let core = ChannelCore::new(1);
        assert_eq!(core.try_send(vec![1]), TrySendResult::Accepted);
        let (first_ready, first) = crate::wake::blocking::Readiness::new();
        let first = Arc::new(first);
        let (cancelled_ready, cancelled) = crate::wake::blocking::Readiness::new();
        let cancelled = Arc::new(cancelled);
        let (last_ready, last) = crate::wake::blocking::Readiness::new();
        let last = Arc::new(last);
        for observer in [&first, &cancelled, &last] {
            assert_eq!(
                core.poll_send_observed(observer, vec![2]),
                (0, Some(vec![2]))
            );
        }
        drop(cancelled);
        assert_eq!(Arc::strong_count(&cancelled_ready), 1);
        assert_eq!(core.pop(), Some(vec![1]));
        assert!(first_ready.take_ready());
        assert!(last_ready.take_ready());
        assert!(!cancelled_ready.take_ready());
        assert!(core.pop().is_none());
    }

    #[test]
    fn native_transfers_wake_foreign_receivers_and_producers() {
        let core = Arc::new(ChannelCore::new(1));
        let probe = Arc::new(std::sync::Barrier::new(2));
        core.install_wait_probe(Arc::clone(&probe));
        let (done, completed) = std::sync::mpsc::channel();
        let receiving = Arc::clone(&core);
        let receiver = std::thread::spawn(move || {
            done.send(receiving.blocking_recv()).unwrap();
        });
        probe.wait();
        assert_eq!(core.locked().foreign_waiters, 1);
        let (_ready, waker) = crate::wake::blocking::Readiness::new();
        let waker = Arc::new(waker);
        assert_eq!(core.poll_send_observed(&waker, vec![1]), (1, None));
        let delivery = completed.recv_timeout(Duration::from_secs(2));
        if delivery.is_err() {
            // Unblock a regressing notification path before asserting.
            core.close_sink();
            core.cv.notify_all();
        }
        receiver.join().unwrap();
        assert_eq!(delivery.unwrap(), Some(vec![1]));
        assert_eq!(core.locked().foreign_waiters, 0);

        assert_eq!(core.try_send(vec![2]), TrySendResult::Accepted);
        let probe = Arc::new(std::sync::Barrier::new(2));
        core.install_wait_probe(Arc::clone(&probe));
        let (done, completed) = std::sync::mpsc::channel();
        let sending = Arc::clone(&core);
        let producer = std::thread::spawn(move || {
            sending.blocking_send(vec![3]);
            done.send(()).unwrap();
        });
        probe.wait();
        assert_eq!(core.locked().foreign_waiters, 1);
        assert_eq!(core.try_recv_native(), (1, Some(vec![2])));
        let sent = completed.recv_timeout(Duration::from_secs(2));
        if sent.is_err() {
            core.close_stream();
            core.cv.notify_all();
        }
        producer.join().unwrap();
        sent.unwrap();
        assert_eq!(core.try_recv_native(), (1, Some(vec![3])));
        assert_eq!(core.locked().foreign_waiters, 0);
    }

    #[test]
    fn foreign_readiness_cancellation_unregisters_before_a_later_native_transfer() {
        let core = Arc::new(ChannelCore::new(1));
        let cancelled = Arc::new(std::sync::atomic::AtomicBool::new(false));
        let probe = Arc::new(std::sync::Barrier::new(2));
        core.install_wait_probe(Arc::clone(&probe));
        let (done, completed) = std::sync::mpsc::channel();
        let waiting = Arc::clone(&core);
        let cancellation = Arc::clone(&cancelled);
        let waiter = std::thread::spawn(move || {
            done.send(waiting.wait_ready(&cancellation)).unwrap();
        });
        // The probe runs with the predicate lock held, before cv.wait releases
        // it. Cancellation must therefore observe the registered waiter.
        probe.wait();
        core.cancel_wait(&cancelled);
        let ready = completed.recv_timeout(Duration::from_secs(2));
        if ready.is_err() {
            core.cv.notify_all();
        }
        waiter.join().unwrap();
        assert!(!ready.unwrap());
        assert_eq!(core.locked().foreign_waiters, 0);
        let (_ready, waker) = crate::wake::blocking::Readiness::new();
        let waker = Arc::new(waker);
        assert_eq!(core.poll_send_observed(&waker, vec![7]), (1, None));
        assert_eq!(core.try_recv_native(), (1, Some(vec![7])));
    }

    #[test]
    fn fifo_push_pop_without_parking() {
        let core = ChannelCore::new(4);
        assert_eq!(core.try_send(b"a".to_vec()), TrySendResult::Accepted);
        assert_eq!(core.try_send(b"b".to_vec()), TrySendResult::Accepted);
        assert_eq!(core.pop(), Some(b"a".to_vec()));
        assert_eq!(core.pop(), Some(b"b".to_vec()));
        assert_eq!(core.pop(), None);
    }

    #[test]
    fn full_ring_rejects_try_send() {
        let core = ChannelCore::new(1);
        assert_eq!(core.try_send(b"x".to_vec()), TrySendResult::Accepted);
        assert_eq!(
            core.try_send(b"y".to_vec()),
            TrySendResult::Full,
            "ring is full"
        );
        assert_eq!(core.pop(), Some(b"x".to_vec()));
        assert_eq!(
            core.try_send(b"y".to_vec()),
            TrySendResult::Accepted,
            "space freed by pop"
        );
    }

    #[test]
    fn closed_stream_rejects_try_send() {
        let core = ChannelCore::new(1);
        core.close_stream();
        assert_eq!(core.try_send(b"discarded".to_vec()), TrySendResult::Closed);
        assert_eq!(core.pop(), None);
    }

    #[test]
    fn await_next_ready_when_item_queued() {
        let core = ChannelCore::new(2);
        assert_eq!(core.try_send(b"hi".to_vec()), TrySendResult::Accepted);
        let slot = hew_read_slot_new();
        let rc = unsafe { core.await_next(std::ptr::null_mut(), slot) };
        assert_eq!(rc, STREAM_AWAIT_READY);
        // Not parked: detach is a no-op, free the creator ref.
        unsafe { core.detach_consumer(slot) };
        unsafe { hew_read_slot_free(slot) };
        assert_eq!(core.pop(), Some(b"hi".to_vec()));
    }

    #[test]
    fn await_next_parks_then_send_deposits_and_drops_ref() {
        let core = ChannelCore::new(2);
        let slot = hew_read_slot_new();
        // Park: empty + open.
        let rc = unsafe { core.await_next(std::ptr::null_mut(), slot) };
        assert_eq!(rc, STREAM_AWAIT_SUSPEND);
        // A producer write deposits a Data signal + (null-actor) wake is dropped,
        // and releases the core's in-flight ref.
        assert_eq!(core.try_send(b"z".to_vec()), TrySendResult::Accepted);
        assert_eq!(
            unsafe { hew_read_slot_status(slot) },
            ReadStatus::Data as i32
        );
        // The consumer bind pops the actual item exactly once.
        assert_eq!(core.pop(), Some(b"z".to_vec()));
        // Release the creator ref (last ref → slot freed).
        unsafe { hew_read_slot_free(slot) };
    }

    #[test]
    fn close_sink_wakes_parked_consumer_for_eof() {
        let core = ChannelCore::new(2);
        let slot = hew_read_slot_new();
        let rc = unsafe { core.await_next(std::ptr::null_mut(), slot) };
        assert_eq!(rc, STREAM_AWAIT_SUSPEND);
        core.close_sink();
        // Woken; bind pops None (EOF).
        assert_eq!(core.pop(), None);
        unsafe { hew_read_slot_free(slot) };
    }

    #[test]
    fn abandon_detach_releases_ref_and_suppresses_late_wake() {
        let core = ChannelCore::new(2);
        let slot = hew_read_slot_new();
        let rc = unsafe { core.await_next(std::ptr::null_mut(), slot) };
        assert_eq!(rc, STREAM_AWAIT_SUSPEND);
        // Abandon edge: cancel the slot, then detach (releases core ref), then
        // free the creator ref. A racing producer deposit is dropped.
        unsafe { crate::read_slot::hew_read_slot_cancel(slot) };
        unsafe { core.detach_consumer(slot) };
        unsafe { hew_read_slot_free(slot) };
        // The item the producer writes after abandon stays queued (exactly-once:
        // never lost), available to the next consumer.
        assert_eq!(core.try_send(b"late".to_vec()), TrySendResult::Accepted);
        assert_eq!(core.pop(), Some(b"late".to_vec()));
    }

    #[test]
    fn parked_producer_drained_on_pop() {
        let core = ChannelCore::new(1);
        assert_eq!(core.try_send(b"first".to_vec()), TrySendResult::Accepted);
        let slot = hew_read_slot_new();
        // Ring full → producer parks, owning its item.
        let rc = unsafe { core.await_send(std::ptr::null_mut(), slot, b"second".to_vec()) };
        assert_eq!(rc, STREAM_AWAIT_SUSPEND);
        // Consumer pops "first"; the drainer re-enqueues "second" + wakes producer.
        assert_eq!(core.pop(), Some(b"first".to_vec()));
        assert_eq!(
            unsafe { hew_read_slot_status(slot) },
            ReadStatus::Data as i32
        );
        // "second" now available exactly once.
        assert_eq!(core.pop(), Some(b"second".to_vec()));
        unsafe { hew_read_slot_free(slot) };
    }

    #[test]
    fn abandoned_producer_detach_drops_item_and_releases_ref() {
        let core = ChannelCore::new(1);
        assert_eq!(core.try_send(b"first".to_vec()), TrySendResult::Accepted);
        let slot = hew_read_slot_new();
        // Ring full → producer parks, owning "second".
        let rc = unsafe { core.await_send(std::ptr::null_mut(), slot, b"second".to_vec()) };
        assert_eq!(rc, STREAM_AWAIT_SUSPEND);
        // Producer abandoned (continuation destroyed): cancel + detach + free.
        // The pending item is dropped (not delivered), and the core's in-flight
        // ref is released so the slot frees with the creator ref.
        unsafe { crate::read_slot::hew_read_slot_cancel(slot) };
        unsafe { core.detach_producer(slot) };
        unsafe { hew_read_slot_free(slot) };
        // Consumer pops "first"; no parked producer remains, so no second item
        // and no wake-after-free.
        assert_eq!(core.pop(), Some(b"first".to_vec()));
        assert_eq!(core.pop(), None);
    }

    #[test]
    fn close_sink_then_await_send_fails_closed_no_post_eof_enqueue() {
        let core = ChannelCore::new(2);
        // Producer signals EOF.
        core.close_sink();
        let slot = hew_read_slot_new();
        // A suspending send AFTER close must fail closed: it must not park (no
        // dangling registration) and must not enqueue past EOF.
        let rc = unsafe { core.await_send(std::ptr::null_mut(), slot, b"post-eof".to_vec()) };
        assert_eq!(rc, STREAM_AWAIT_READY, "post-close send must not park");
        // The item must NOT have been enqueued past EOF: the consumer sees EOF.
        assert_eq!(core.pop(), None, "no post-EOF enqueue after close_sink");
        unsafe { hew_read_slot_free(slot) };
    }

    #[test]
    fn fault_close_resolves_paused_parked_producer_before_queue_drain() {
        use std::panic::AssertUnwindSafe;
        use std::sync::{Arc, Barrier};

        let core = Arc::new(ChannelCore::new(1));
        assert_eq!(core.try_send(b"queued".to_vec()), TrySendResult::Accepted);

        let slot = hew_read_slot_new();
        let probe = new_read_slot_free_probe_for_test();
        unsafe { install_read_slot_free_probe_for_test(slot, &probe) };

        let producer_parked = Arc::new(Barrier::new(2));
        let release_producer = Arc::new(Barrier::new(2));
        let producer_core = Arc::clone(&core);
        let producer_parked_peer = Arc::clone(&producer_parked);
        let release_producer_peer = Arc::clone(&release_producer);
        // `AtomicPtr` is a provenance-preserving `Send` carrier; raw pointers
        // themselves deliberately do not implement `Send`.
        let slot_for_producer = std::sync::atomic::AtomicPtr::new(slot);
        let producer = std::thread::spawn(move || {
            let slot = slot_for_producer.load(std::sync::atomic::Ordering::Relaxed);
            let rc =
                unsafe { producer_core.await_send(std::ptr::null_mut(), slot, b"parked".to_vec()) };
            producer_parked_peer.wait();
            release_producer_peer.wait();
            rc
        });

        // Force the fault to land after the producer published its parked
        // envelope but before that producer is allowed to make progress.
        producer_parked.wait();
        core.fault_close(41);

        let queued = core.pop();
        let terminal = std::panic::catch_unwind(AssertUnwindSafe(|| core.pop()));
        let slot_status = unsafe { hew_read_slot_status(slot) };
        let slot_refs = unsafe { read_slot_refs_for_test(slot) };

        release_producer.wait();
        assert_eq!(
            producer.join().expect("producer thread"),
            STREAM_AWAIT_SUSPEND
        );
        assert_eq!(queued, Some(b"queued".to_vec()));
        assert!(terminal.is_err(), "parked item must not drain after fault");
        assert_eq!(slot_status, ReadStatus::Data as i32);
        assert_eq!(slot_refs, 1, "fault close must release the core slot ref");

        unsafe { hew_read_slot_free(slot) };
        assert_eq!(read_slot_free_probe_count(&probe), 1);
    }

    #[test]
    fn fault_close_parked_producer_invariant_repeats() {
        for actor_id in 1..=512 {
            let core = ChannelCore::new(1);
            assert_eq!(core.try_send(b"queued".to_vec()), TrySendResult::Accepted);
            let slot = hew_read_slot_new();
            let rc = unsafe { core.await_send(std::ptr::null_mut(), slot, b"parked".to_vec()) };
            assert_eq!(rc, STREAM_AWAIT_SUSPEND);

            core.fault_close(actor_id);
            assert_eq!(core.pop(), Some(b"queued".to_vec()));
            assert_eq!(
                unsafe { hew_read_slot_status(slot) },
                ReadStatus::Data as i32
            );
            assert_eq!(unsafe { read_slot_refs_for_test(slot) }, 1);
            {
                let inner = core.locked();
                assert!(inner.sink_fault);
                assert!(inner.queue.is_empty());
                assert!(inner.producers.is_empty());
            }
            unsafe { hew_read_slot_free(slot) };
        }
    }

    #[test]
    fn fault_close_resolves_every_mixed_producer_waiter_without_delivery() {
        let core = ChannelCore::new(1);
        assert_eq!(core.try_send(b"queued".to_vec()), TrySendResult::Accepted);
        let first_slot = hew_read_slot_new();
        let second_slot = hew_read_slot_new();
        assert_eq!(
            unsafe { core.await_send(std::ptr::null_mut(), first_slot, b"first-parked".to_vec()) },
            STREAM_AWAIT_SUSPEND
        );
        assert_eq!(
            unsafe {
                core.await_send(std::ptr::null_mut(), second_slot, b"second-parked".to_vec())
            },
            STREAM_AWAIT_SUSPEND
        );

        // A core-wide producer fault must resolve every published waiter,
        // including parked senders on other sink handles.
        core.fault_close(44);
        for slot in [first_slot, second_slot] {
            assert_eq!(
                unsafe { hew_read_slot_status(slot) },
                ReadStatus::Data as i32
            );
            assert_eq!(unsafe { read_slot_refs_for_test(slot) }, 1);
        }
        assert_eq!(core.pop(), Some(b"queued".to_vec()));
        assert!(
            std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| core.pop())).is_err(),
            "neither cancelled producer envelope may enter the queue"
        );

        unsafe { hew_read_slot_free(first_slot) };
        unsafe { hew_read_slot_free(second_slot) };
    }

    // ── Element-witness drop discipline (generic element width) ─────────────

    use std::sync::atomic::{AtomicUsize, Ordering};
    use std::sync::Mutex as StdMutex;

    /// Serializes the owned-element tests so the global thunk counters stay
    /// attributable to one test at a time.
    static OWNED_TEST_LOCK: StdMutex<()> = StdMutex::new(());
    static OWNED_CLONES: AtomicUsize = AtomicUsize::new(0);
    static OWNED_DROPS: AtomicUsize = AtomicUsize::new(0);

    struct BlockingDropGate {
        entered: bool,
        release: bool,
    }

    static BLOCKING_DROP_GATE: (StdMutex<BlockingDropGate>, std::sync::Condvar) = (
        StdMutex::new(BlockingDropGate {
            entered: false,
            release: false,
        }),
        std::sync::Condvar::new(),
    );
    static BLOCKING_DROP_QUEUED: AtomicUsize = AtomicUsize::new(0);
    static BLOCKING_DROP_PARKED: AtomicUsize = AtomicUsize::new(0);
    static BLOCKING_DROP_FOREIGN: AtomicUsize = AtomicUsize::new(0);

    fn reset_blocking_drop_probe() {
        let (lock, _) = &BLOCKING_DROP_GATE;
        let mut gate = lock
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        gate.entered = false;
        gate.release = false;
        BLOCKING_DROP_QUEUED.store(0, Ordering::SeqCst);
        BLOCKING_DROP_PARKED.store(0, Ordering::SeqCst);
        BLOCKING_DROP_FOREIGN.store(0, Ordering::SeqCst);
    }

    fn wait_for_blocking_drop_entry() -> bool {
        let (lock, cv) = &BLOCKING_DROP_GATE;
        let gate = lock
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let (gate, _) = cv
            .wait_timeout_while(gate, std::time::Duration::from_secs(2), |gate| {
                !gate.entered
            })
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        gate.entered
    }

    fn release_blocking_drop() {
        let (lock, cv) = &BLOCKING_DROP_GATE;
        let mut gate = lock
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        gate.release = true;
        cv.notify_all();
    }

    unsafe extern "C-unwind" fn blocking_elem_drop(slot: *mut core::ffi::c_void) {
        let tag = unsafe { std::ptr::read_unaligned(slot.cast::<u64>()) };
        match tag {
            1 => &BLOCKING_DROP_QUEUED,
            2 => {
                let (lock, cv) = &BLOCKING_DROP_GATE;
                let mut gate = lock
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner);
                gate.entered = true;
                cv.notify_all();
                while !gate.release {
                    gate = cv
                        .wait(gate)
                        .unwrap_or_else(std::sync::PoisonError::into_inner);
                }
                &BLOCKING_DROP_PARKED
            }
            3 => &BLOCKING_DROP_FOREIGN,
            _ => panic!("unexpected blocking-drop tag {tag}"),
        }
        .fetch_add(1, Ordering::SeqCst);
    }

    fn blocking_elem_layout() -> HewValueLayout {
        HewValueLayout {
            code_owner: core::ptr::null(),
            managed: core::ptr::null(),
            release_start: None,
            size: size_of::<u64>(),
            align: align_of::<u64>(),
            ownership_kind: HewTypeOwnershipKind::LayoutManaged,
            release_flags: 0,
            clone_fn: None,
            drop_fn: Some(blocking_elem_drop),
        }
    }

    fn blocking_envelope(tag: u64) -> Vec<u8> {
        tag.to_ne_bytes().to_vec()
    }

    #[test]
    fn fault_close_notifies_blocking_sender_before_parked_drop_completes() {
        let _g = OWNED_TEST_LOCK
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        reset_blocking_drop_probe();

        let core = std::sync::Arc::new(ChannelCore::new(1));
        core.stamp_elem_layout(&blocking_elem_layout());
        assert_eq!(core.try_send(blocking_envelope(1)), TrySendResult::Accepted);
        let slot = hew_read_slot_new();
        assert_eq!(
            unsafe { core.await_send(std::ptr::null_mut(), slot, blocking_envelope(2),) },
            STREAM_AWAIT_SUSPEND
        );

        let wait_probe = std::sync::Arc::new(std::sync::Barrier::new(2));
        core.install_wait_probe(std::sync::Arc::clone(&wait_probe));
        let (sender_done_tx, sender_done_rx) = std::sync::mpsc::channel();
        let sender_core = std::sync::Arc::clone(&core);
        let sender = std::thread::spawn(move || {
            sender_core.blocking_send(blocking_envelope(3));
            sender_done_tx.send(()).expect("sender completion receiver");
        });
        wait_probe.wait();

        let fault_core = std::sync::Arc::clone(&core);
        let fault = std::thread::spawn(move || fault_core.fault_close(45));
        let drop_entered = wait_for_blocking_drop_entry();
        // Without the early wake this receive never returns, since the drop thunk
        // is released only below.
        let sender_before_release = sender_done_rx.recv();

        // Always release the thunk before asserting so a regressing ordering
        // fails cleanly instead of leaving the fault thread stranded.
        release_blocking_drop();
        fault.join().expect("fault close thread");
        sender.join().expect("blocking sender thread");

        assert!(drop_entered, "parked envelope drop thunk must run");
        assert!(
            sender_before_release.is_ok(),
            "terminal blocking sender must wake before parked drop completes"
        );
        assert_eq!(BLOCKING_DROP_PARKED.load(Ordering::SeqCst), 1);
        assert_eq!(BLOCKING_DROP_FOREIGN.load(Ordering::SeqCst), 1);
        assert_eq!(BLOCKING_DROP_QUEUED.load(Ordering::SeqCst), 0);

        let mut queued = core.pop().expect("pre-fault queued envelope");
        assert_eq!(
            u64::from_ne_bytes(queued.as_slice().try_into().expect("u64 envelope")),
            1,
            "pre-fault queue order must remain intact"
        );
        unsafe { blocking_elem_drop(queued.as_mut_ptr().cast()) };
        assert_eq!(BLOCKING_DROP_QUEUED.load(Ordering::SeqCst), 1);
        assert!(
            std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| core.pop())).is_err(),
            "empty faulted channel must remain terminal"
        );
        assert_eq!(unsafe { read_slot_refs_for_test(slot) }, 1);
        unsafe { hew_read_slot_free(slot) };
        drop(core);
        assert_eq!(BLOCKING_DROP_QUEUED.load(Ordering::SeqCst), 1);
        assert_eq!(BLOCKING_DROP_PARKED.load(Ordering::SeqCst), 1);
        assert_eq!(BLOCKING_DROP_FOREIGN.load(Ordering::SeqCst), 1);
    }

    #[test]
    fn fault_close_notifies_blocking_receiver_of_terminal_state() {
        let core = std::sync::Arc::new(ChannelCore::new(1));
        let wait_probe = std::sync::Arc::new(std::sync::Barrier::new(2));
        core.install_wait_probe(std::sync::Arc::clone(&wait_probe));
        let (done_tx, done_rx) = std::sync::mpsc::channel();
        let receiver_core = std::sync::Arc::clone(&core);
        let receiver = std::thread::spawn(move || {
            let terminal = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                receiver_core.blocking_recv()
            }))
            .is_err();
            done_tx
                .send(terminal)
                .expect("receiver completion receiver");
        });
        wait_probe.wait();

        core.fault_close(46);
        assert!(
            done_rx.recv().expect("blocking receiver completion"),
            "blocking receiver must observe the terminal fault"
        );
        receiver.join().expect("blocking receiver thread");
    }

    #[test]
    fn fault_close_notifies_wait_ready_of_terminal_state() {
        let core = std::sync::Arc::new(ChannelCore::new(1));
        let cancelled = std::sync::Arc::new(std::sync::atomic::AtomicBool::new(false));
        let wait_probe = std::sync::Arc::new(std::sync::Barrier::new(2));
        core.install_wait_probe(std::sync::Arc::clone(&wait_probe));
        let (done_tx, done_rx) = std::sync::mpsc::channel();
        let ready_core = std::sync::Arc::clone(&core);
        let ready_cancelled = std::sync::Arc::clone(&cancelled);
        let ready = std::thread::spawn(move || {
            done_tx
                .send(ready_core.wait_ready(&ready_cancelled))
                .expect("wait-ready completion receiver");
        });
        wait_probe.wait();

        core.fault_close(47);
        assert!(
            done_rx.recv().expect("wait-ready completion"),
            "wait-ready must report a terminal channel as readable"
        );
        ready.join().expect("wait-ready thread");
    }

    /// Mock heap-owning element: a tag plus one sized-block-allocated 8-byte buffer. The
    /// clone thunk duplicates the buffer; the drop thunk frees it. Leaks and
    /// double-frees surface under the sanitizer lanes; counts are asserted
    /// through the statics above.
    #[repr(C)]
    struct OwnedElem {
        tag: u64,
        heap: *mut u8,
    }

    unsafe extern "C" fn owned_elem_clone(
        src: *const core::ffi::c_void,
        dst: *mut core::ffi::c_void,
    ) -> i32 {
        // SAFETY: test layout descriptor passes valid `OwnedElem` slots.
        unsafe {
            let s = &*src.cast::<OwnedElem>();
            let d = &mut *dst.cast::<OwnedElem>();
            let dup = crate::mem::buf_try_alloc(8).cast::<u8>();
            if !s.heap.is_null() {
                std::ptr::copy_nonoverlapping(s.heap, dup, 8);
            }
            d.heap = dup;
        }
        OWNED_CLONES.fetch_add(1, Ordering::SeqCst);
        0
    }

    unsafe extern "C-unwind" fn owned_elem_drop(slot: *mut core::ffi::c_void) {
        // SAFETY: test layout descriptor passes valid `OwnedElem` slot.
        unsafe {
            let e = &mut *slot.cast::<OwnedElem>();
            if !e.heap.is_null() {
                crate::mem::buf_free(e.heap.cast());
                e.heap = std::ptr::null_mut();
            }
        }
        OWNED_DROPS.fetch_add(1, Ordering::SeqCst);
    }

    fn owned_elem_layout() -> HewValueLayout {
        HewValueLayout {
            code_owner: core::ptr::null(),
            managed: core::ptr::null(),
            release_start: None,
            size: size_of::<OwnedElem>(),
            align: align_of::<OwnedElem>(),
            ownership_kind: HewTypeOwnershipKind::LayoutManaged,
            release_flags: 0,
            clone_fn: Some(owned_elem_clone),
            drop_fn: Some(owned_elem_drop),
        }
    }

    /// Build an owned envelope exactly the way the send edge does: memcpy the
    /// element bytes, run the clone thunk, and release the source's own heap
    /// (the caller keeps its value; the envelope owns an independent copy).
    fn owned_envelope(tag: u64) -> Vec<u8> {
        unsafe {
            let heap = crate::mem::buf_try_alloc(8).cast::<u8>();
            std::ptr::write_bytes(heap, 0xA5, 8);
            let src = OwnedElem { tag, heap };
            let mut env = vec![0u8; size_of::<OwnedElem>()];
            std::ptr::copy_nonoverlapping(
                (&raw const src).cast::<u8>(),
                env.as_mut_ptr(),
                size_of::<OwnedElem>(),
            );
            assert_eq!(
                owned_elem_clone((&raw const src).cast(), env.as_mut_ptr().cast()),
                0
            );
            crate::mem::buf_free(heap.cast());
            env
        }
    }

    #[test]
    fn refused_try_send_releases_owned_envelopes_once() {
        let _g = OWNED_TEST_LOCK
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let before = OWNED_DROPS.load(Ordering::SeqCst);
        let core = ChannelCore::new(1);
        core.stamp_elem_layout(&owned_elem_layout());
        assert_eq!(core.try_send(owned_envelope(1)), TrySendResult::Accepted);
        assert_eq!(core.try_send(owned_envelope(2)), TrySendResult::Full);
        assert_eq!(OWNED_DROPS.load(Ordering::SeqCst) - before, 1);
        let (result, rejected) = core.try_send_owned(owned_envelope(3));
        assert_eq!(result, TrySendResult::Full);
        assert_eq!(OWNED_DROPS.load(Ordering::SeqCst) - before, 1);
        ChannelCore::drop_envelope(Some(&owned_elem_layout()), rejected.unwrap());
        core.close_stream();
        assert_eq!(core.try_send(owned_envelope(4)), TrySendResult::Closed);
        drop(core);
        assert_eq!(OWNED_DROPS.load(Ordering::SeqCst) - before, 4);
    }

    #[test]
    fn core_drop_releases_unconsumed_owned_envelopes_exactly_once() {
        let _g = OWNED_TEST_LOCK
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let drops_before = OWNED_DROPS.load(Ordering::SeqCst);
        let core = ChannelCore::new(4);
        core.stamp_elem_layout(&owned_elem_layout());
        assert_eq!(core.try_send(owned_envelope(1)), TrySendResult::Accepted);
        assert_eq!(core.try_send(owned_envelope(2)), TrySendResult::Accepted);
        assert_eq!(core.try_send(owned_envelope(3)), TrySendResult::Accepted);
        drop(core);
        assert_eq!(
            OWNED_DROPS.load(Ordering::SeqCst) - drops_before,
            3,
            "queue drop must release each unconsumed owned envelope exactly once"
        );
    }

    #[test]
    fn close_stream_releases_queued_and_parked_owned_envelopes() {
        let _g = OWNED_TEST_LOCK
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let drops_before = OWNED_DROPS.load(Ordering::SeqCst);
        let core = ChannelCore::new(1);
        core.stamp_elem_layout(&owned_elem_layout());
        assert_eq!(core.try_send(owned_envelope(1)), TrySendResult::Accepted);
        let slot = hew_read_slot_new();
        // Ring full → producer parks, owning its envelope.
        let rc = unsafe { core.await_send(std::ptr::null_mut(), slot, owned_envelope(2)) };
        assert_eq!(rc, STREAM_AWAIT_SUSPEND);
        // Consumer cancellation releases every unread owner before returning.
        core.close_stream();
        assert_eq!(
            OWNED_DROPS.load(Ordering::SeqCst) - drops_before,
            2,
            "close_stream must release both queued and parked owned envelopes"
        );
        unsafe { hew_read_slot_free(slot) };
        // Repeated close and raw core reclamation must not release either again.
        core.close_stream();
        drop(core);
        assert_eq!(OWNED_DROPS.load(Ordering::SeqCst) - drops_before, 2);
    }

    #[test]
    fn fault_close_drops_only_parked_owned_envelopes() {
        let _g = OWNED_TEST_LOCK
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let drops_before = OWNED_DROPS.load(Ordering::SeqCst);
        let core = ChannelCore::new(1);
        core.stamp_elem_layout(&owned_elem_layout());
        assert_eq!(core.try_send(owned_envelope(1)), TrySendResult::Accepted);
        let slot = hew_read_slot_new();
        let rc = unsafe { core.await_send(std::ptr::null_mut(), slot, owned_envelope(2)) };
        assert_eq!(rc, STREAM_AWAIT_SUSPEND);

        core.fault_close(42);
        assert_eq!(
            OWNED_DROPS.load(Ordering::SeqCst) - drops_before,
            1,
            "fault close must drop the parked envelope exactly once"
        );

        let mut queued = core.pop().expect("pre-fault queued envelope");
        assert_eq!(
            OWNED_DROPS.load(Ordering::SeqCst) - drops_before,
            1,
            "queued envelope remains owned by the consumer"
        );
        unsafe { owned_elem_drop(queued.as_mut_ptr().cast()) };
        assert_eq!(OWNED_DROPS.load(Ordering::SeqCst) - drops_before, 2);
        assert!(
            std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| core.pop())).is_err(),
            "the empty faulted channel must remain terminal"
        );

        unsafe { hew_read_slot_free(slot) };
        drop(core);
        assert_eq!(
            OWNED_DROPS.load(Ordering::SeqCst) - drops_before,
            2,
            "faulted parked and consumed queued envelopes each drop once"
        );
    }

    #[test]
    fn sends_after_fault_are_terminal_and_drop_owned_envelopes() {
        let _g = OWNED_TEST_LOCK
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let drops_before = OWNED_DROPS.load(Ordering::SeqCst);
        let core = ChannelCore::new(2);
        core.stamp_elem_layout(&owned_elem_layout());
        core.fault_close(43);

        assert_eq!(
            core.try_send(owned_envelope(1)),
            TrySendResult::Closed,
            "try_send must reject a faulted producer"
        );
        core.blocking_send(owned_envelope(2));
        let slot = hew_read_slot_new();
        let rc = unsafe { core.await_send(std::ptr::null_mut(), slot, owned_envelope(3)) };
        assert_eq!(
            rc, STREAM_AWAIT_READY,
            "await_send must not park after fault"
        );
        assert_eq!(
            unsafe { hew_read_slot_status(slot) },
            ReadStatus::Pending as i32,
            "a rejected send never registers its slot"
        );
        assert_eq!(
            OWNED_DROPS.load(Ordering::SeqCst) - drops_before,
            3,
            "every post-fault envelope must drop exactly once"
        );
        assert!(
            std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| core.pop())).is_err(),
            "post-fault sends must not repopulate the queue"
        );

        unsafe { hew_read_slot_free(slot) };
        drop(core);
        assert_eq!(OWNED_DROPS.load(Ordering::SeqCst) - drops_before, 3);
    }

    #[test]
    fn send_after_consumer_close_releases_discarded_owned_envelope() {
        let _g = OWNED_TEST_LOCK
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let drops_before = OWNED_DROPS.load(Ordering::SeqCst);
        let core = ChannelCore::new(2);
        core.stamp_elem_layout(&owned_elem_layout());
        core.close_stream();
        // Discards (consumer gone) must still release the owned envelope.
        assert_eq!(
            core.try_send(owned_envelope(7)),
            TrySendResult::Closed,
            "consumer closure must be reported"
        );
        core.blocking_send(owned_envelope(8));
        assert_eq!(
            OWNED_DROPS.load(Ordering::SeqCst) - drops_before,
            2,
            "post-close sends must release their discarded envelopes"
        );
        drop(core);
        assert_eq!(
            OWNED_DROPS.load(Ordering::SeqCst) - drops_before,
            2,
            "nothing was queued, so core drop releases nothing further"
        );
    }

    #[test]
    fn pop_moves_owned_envelope_out_without_dropping() {
        let _g = OWNED_TEST_LOCK
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let drops_before = OWNED_DROPS.load(Ordering::SeqCst);
        let core = ChannelCore::new(2);
        core.stamp_elem_layout(&owned_elem_layout());
        assert_eq!(core.try_send(owned_envelope(9)), TrySendResult::Accepted);
        let mut env = core.pop().expect("queued envelope");
        assert_eq!(
            OWNED_DROPS.load(Ordering::SeqCst) - drops_before,
            0,
            "pop transfers ownership — the queue must not drop"
        );
        // The consumer owns the element now; release it exactly once.
        unsafe { owned_elem_drop(env.as_mut_ptr().cast()) };
        drop(core);
        assert_eq!(OWNED_DROPS.load(Ordering::SeqCst) - drops_before, 1);
    }

    #[test]
    fn close_stream_wakes_parked_producers_and_drops_items() {
        let core = ChannelCore::new(1);
        assert_eq!(core.try_send(b"x".to_vec()), TrySendResult::Accepted);
        let slot = hew_read_slot_new();
        let rc = unsafe { core.await_send(std::ptr::null_mut(), slot, b"y".to_vec()) };
        assert_eq!(rc, STREAM_AWAIT_SUSPEND);
        // Consumer cancels: the parked producer is woken (its send becomes a
        // no-op) and its item dropped; the core in-flight ref is released.
        core.close_stream();
        assert_eq!(
            unsafe { hew_read_slot_status(slot) },
            ReadStatus::Data as i32
        );
        // Subsequent sends are silent discards (consumer gone).
        let rc2 = unsafe { core.await_send(std::ptr::null_mut(), slot, b"z".to_vec()) };
        assert_eq!(rc2, STREAM_AWAIT_READY);
        unsafe { hew_read_slot_free(slot) };
    }
}
