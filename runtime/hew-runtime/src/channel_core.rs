//! The shared state behind an in-memory `(Sink<T>, Stream<T>)` pipe.
//!
//! A message belongs to the queue or to the sender that still offers it: a
//! sender that finds the queue full keeps its message and polls again once
//! woken. A woken receiver takes the message itself, so one delivered to a
//! receiver that has since gone stays queued for the next, or is released when
//! the pipe is torn down.
//!
//! Checked coroutines leave a waker here; foreign threads wait on a condition
//! variable. Wakes, and releases of messages, happen after the core's lock is
//! released, because either may re-enter the channel.

use crate::runtime_sync::{Condvar, Mutex, MutexGuard};
use std::collections::VecDeque;
use std::sync::Arc;
use std::time::Duration;

use hew_cabi::sink::TrySendResult;
#[cfg(test)]
use hew_cabi::vec::HewTypeOwnershipKind;
use hew_cabi::vec::HewValueLayout;
use smallvec::SmallVec;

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
#[path = "../../../proofs/runtime_protocols/src/channel_typed_boundary.rs"]
pub(crate) mod typed;
use typed::QueueItem;

#[cfg(all(test, not(target_arch = "wasm32")))]
#[path = "../../../proofs/runtime_protocols/src/channel_stateful.rs"]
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

/// How often a thread blocked on a full ring re-reads the runtime's shutdown
/// phase. Matches the shutdown drain's own poll cadence, so a send abandoned at
/// the drain edge is observed within one drain tick.
const SHUTDOWN_PHASE_POLL_INTERVAL: Duration = Duration::from_millis(10);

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
    /// [`ChannelCore::fault_close`], never by a normal close edge. Once
    /// every already-queued item drains, every further consumer read must
    /// observe the fault rather than a silent EOF (`pop` / `blocking_recv`
    /// panic).
    sink_fault: bool,
    /// The id of the actor whose sink cleanup published the first fault,
    /// retained for the panic message.
    fault_actor_id: Option<u64>,
    /// Element layout witness stamped by the first layout-managed send
    /// (`*_send_layout` with `ownership_kind == LayoutManaged`). Drives the
    /// drop-per-envelope discipline on every discard exit: queue drop
    /// and a post-close send.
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
    /// continuation.
    cv: Condvar,
    /// One-shot test rendezvous immediately before a foreign waiter enters
    /// `cv.wait`. Taking the probe while `inner` is held makes the test edge
    /// deterministic: the closer cannot publish its terminal predicate until
    /// the waiter atomically releases `inner` and parks.
    #[cfg(test)]
    wait_probe: Mutex<Option<std::sync::Arc<std::sync::Barrier>>>,
}

// SAFETY: every field of `Inner` is accessed only under `inner`'s lock, and the
// contained items are owned.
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

    // ── Checked native peers ─────────────────────────────────────────────────
    //
    // A checked coroutine polls with its retained waker: the element bytes move straight between the caller's storage and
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
        let native_producers;
        {
            let mut inner = self.locked();
            match inner.queue.pop_front().map(QueueItem::into_content) {
                Some(bytes) => {
                    item = bytes;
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
            native_consumer = inner
                .native_consumer
                .take()
                .and_then(NativeRegistration::into_waker);
            notify_foreign = inner.foreign_waiters != 0;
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

    /// Pop one item (the consumer bind edge / a non-suspending blocking caller's
    /// fast path). Wakes the producers waiting for room. Returns `None` on an empty-and-closed pipe (EOF) or an empty-and-open
    /// pipe (spurious — the caller maps both to "no item").
    #[must_use]
    pub fn pop(&self) -> Option<Vec<u8>> {
        let notify_foreign;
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
            native_producers = if item.is_some() {
                std::mem::take(&mut inner.native_producers)
            } else {
                SmallVec::new()
            };
            notify_foreign = inner.foreign_waiters != 0;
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
            native_producers = if item.is_some() {
                std::mem::take(&mut inner.native_producers)
            } else {
                SmallVec::new()
            };
            notify_foreign = inner.foreign_waiters != 0;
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

    // ── Producer side ────────────────────────────────────────────────────────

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
                // condvar.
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
            native_consumer = inner
                .native_consumer
                .take()
                .and_then(NativeRegistration::into_waker);
            notify_foreign = inner.foreign_waiters != 0;
        }
        if let Some(consumer) = native_consumer {
            consumer.wake();
        }
        if notify_foreign {
            self.cv.notify_all();
        }
        (TrySendResult::Accepted, None)
    }

    // ── Close edges ──────────────────────────────────────────────────────────

    /// Register one more sink handle (`sink.clone()`): EOF is published only
    /// when the last handle finishes or closes.
    pub fn clone_sink(&self) {
        self.locked().sink_handles += 1;
    }

    /// One sink handle finished or closed. The last one publishes EOF and
    /// wakes the waiting consumer.
    pub fn close_sink(&self) {
        let notify_foreign;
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
            native_consumer = inner
                .native_consumer
                .take()
                .and_then(NativeRegistration::into_waker);
            notify_foreign = inner.foreign_waiters != 0;
        }
        if let Some(consumer) = native_consumer {
            consumer.wake();
        }
        if notify_foreign {
            self.cv.notify_all();
        }
    }

    /// The consumer closed (local cancel/discard). Wakes every waiting producer
    /// and releases the unread envelopes via the stamped witness.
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
            notify_foreign = inner.foreign_waiters != 0;
        }
        if let Some(cancellation) = actor_stream_cancellation {
            cancellation.close_reader();
        }
        Self::wake_native(native_producers);
        if notify_foreign {
            self.cv.notify_all();
        }
        (layout, discarded)
    }

    /// Mark this pipe permanently faulted after a producer crashes while
    /// owning a sink. Distinct from [`Self::close_sink`], which publishes clean
    /// EOF after the last sink closes.
    /// Wakes every waiter, so a consumer observes the fault and a producer on
    /// any sink handle has its message refused. Repeated calls preserve the
    /// first `actor_id`.
    ///
    /// Items queued before the fault still drain; the fault applies once the
    /// queue empties (see `pop`/`blocking_recv`).
    pub fn fault_close(&self, actor_id: u64) {
        let notify_foreign;
        let native_wakes;
        {
            let mut inner = self.locked();
            #[cfg(not(hew_protocol_host))]
            if inner.actor_result.is_some() {
                // This sink has one owner. The adapter publishes its crash
                // after the body releases that owner and all other locals.
                drop(inner);
                self.close_sink();
                return;
            }
            if !inner.sink_fault {
                inner.sink_fault = true;
                inner.fault_actor_id = Some(actor_id);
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
        if notify_foreign {
            self.cv.notify_all();
        }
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
}

impl Drop for ChannelCore {
    /// Release every unread envelope once, through the stamped witness.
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
    }
}

#[cfg(test)]
#[allow(
    clippy::undocumented_unsafe_blocks,
    reason = "test-only: every pointer names a local the test owns"
)]
mod tests {
    use super::*;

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

    // ── Element-witness drop discipline (generic element width) ─────────────

    use std::sync::atomic::{AtomicUsize, Ordering};
    use std::sync::Mutex as StdMutex;

    /// Serializes the owned-element tests so the global thunk counters stay
    /// attributable to one test at a time.
    static OWNED_TEST_LOCK: StdMutex<()> = StdMutex::new(());
    static OWNED_CLONES: AtomicUsize = AtomicUsize::new(0);
    static OWNED_DROPS: AtomicUsize = AtomicUsize::new(0);

    #[test]
    fn fault_close_releases_a_blocked_sender_and_keeps_the_queue() {
        let core = std::sync::Arc::new(ChannelCore::new(1));
        assert_eq!(core.try_send(b"queued".to_vec()), TrySendResult::Accepted);
        let wait_probe = std::sync::Arc::new(std::sync::Barrier::new(2));
        core.install_wait_probe(std::sync::Arc::clone(&wait_probe));
        let sender_core = std::sync::Arc::clone(&core);
        let sender = std::thread::spawn(move || sender_core.blocking_send(b"late".to_vec()));
        wait_probe.wait();
        core.fault_close(45);
        sender.join().expect("blocking sender thread");
        assert_eq!(core.pop(), Some(b"queued".to_vec()));
        assert!(
            std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| core.pop())).is_err(),
            "a refused message must not follow the fault"
        );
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
        assert_eq!(
            OWNED_DROPS.load(Ordering::SeqCst) - drops_before,
            2,
            "every post-fault envelope must drop exactly once"
        );
        assert!(
            std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| core.pop())).is_err(),
            "post-fault sends must not repopulate the queue"
        );

        drop(core);
        assert_eq!(OWNED_DROPS.load(Ordering::SeqCst) - drops_before, 2);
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
}
