//! Lock-free MPSC queue: the user and system queues of every mailbox.
//!
//! An intrusive Vyukov queue. Producers push with one atomic exchange, and a
//! single consumer pops. `proofs/runtime_protocols` checks this source under
//! every interleaving of a small model.

use std::cell::UnsafeCell;
use std::ptr;
use std::sync::atomic::Ordering;

use crate::runtime_sync::{spin_loop, AtomicPtr};

/// A node that a [`MpscQueue`] links through.
///
/// # Safety
///
/// The type starts with an `AtomicPtr<Self>`, its link to the next node.
pub(crate) unsafe trait Linked: Sized {
    /// Runs between a producer's exchange and its link, where a consumer finds
    /// the queue inconsistent.
    #[cfg(test)]
    fn swapped<const GAP: usize>(_queue: &MpscQueue<Self, GAP>, _node: *mut Self) {}
}

/// The link at the start of `node`, which may be a queue's stub.
fn link<T: Linked>(node: *mut T) -> *const AtomicPtr<T> {
    node.cast_const().cast()
}

/// Lock-free MPSC queue using a stable-stub Vyukov-style algorithm.
///
/// Multiple producers enqueue via an atomic swap on `head`. A single
/// consumer dequeues from `tail`. The stub is part of the queue, so it stays
/// live for as long as any producer or consumer can reach the queue.
///
/// `GAP` bytes separate the end producers write from the end the consumer
/// writes. The type has no cache line alignment of its own, which would round
/// up the size of every mailbox.
#[repr(C)]
pub(crate) struct MpscQueue<T, const GAP: usize> {
    head: AtomicPtr<T>,
    /// The link of a node that is never a message. A producer writes it right
    /// after `head`, so the two share a cache line.
    stub: AtomicPtr<T>,
    _gap: [u8; GAP],
    tail: UnsafeCell<*mut T>,
}

impl<T: Linked, const GAP: usize> std::fmt::Debug for MpscQueue<T, GAP> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        // SAFETY: Debug output only snapshots the consumer tail pointer; the
        // queue itself remains responsible for single-consumer access.
        let tail = unsafe { *self.tail.get() };
        f.debug_struct("MpscQueue")
            .field("head", &self.head.load(Ordering::Relaxed))
            .field("tail", &tail)
            .field("stub", &self.stub_ptr())
            .finish_non_exhaustive()
    }
}

// SAFETY: Producers only touch the atomic `head` plus their own node's `next`.
// The single consumer owns `tail` through the queue's API contract.
unsafe impl<T: Linked, const GAP: usize> Sync for MpscQueue<T, GAP> {}
// SAFETY: The queue may move between threads; ownership invariants are the same
// as for `Sync`.
unsafe impl<T: Linked, const GAP: usize> Send for MpscQueue<T, GAP> {}

#[derive(Debug)]
pub(crate) enum TryDequeueResult<T> {
    Node(*mut T),
    Empty,
    Inconsistent,
}

impl<T: Linked, const GAP: usize> MpscQueue<T, GAP> {
    /// A queue that has no address yet. [`Self::bind`] must run at its final
    /// address before any other use.
    pub(crate) fn unbound() -> Self {
        Self {
            head: AtomicPtr::new(ptr::null_mut()),
            stub: AtomicPtr::new(ptr::null_mut()),
            _gap: [0; GAP],
            tail: UnsafeCell::new(ptr::null_mut()),
        }
    }

    /// Make the queue empty: both ends name its own stub.
    ///
    /// # Safety
    ///
    /// No other thread may use the queue yet, and it must not move afterwards.
    pub(crate) unsafe fn bind(&self) {
        let stub = self.stub_ptr();
        self.head.store(stub, Ordering::Relaxed);
        // SAFETY: the caller has exclusive access.
        unsafe { *self.tail.get() = stub };
    }

    /// The stub as a node pointer. Only its `next` exists: the queue links
    /// through it and never hands it to a consumer.
    #[inline]
    pub(crate) fn stub_ptr(&self) -> *mut T {
        (&raw const self.stub).cast_mut().cast()
    }

    /// Build the [`TryDequeueResult::Node`] handed back to the single consumer.
    ///
    /// Every success return routes through here so the stub-escape invariant
    /// has exactly one statement instead of one per exit. The consumer
    /// re-injects the stable stub on each drain-to-empty and must always step
    /// over it: the caller frees what it receives, while producers hold a live
    /// pointer to the stub for the queue's whole lifetime, so handing it out
    /// would leave them linking through freed memory.
    ///
    /// `debug_assert!` rather than a release check — this is the per-message
    /// dequeue hot path, and the algorithm already keeps the invariant by
    /// construction (a stub tail is stepped over before any pop, and the single
    /// consumer is the only party that re-enqueues it). The assertion exists to
    /// catch a future edit to that algorithm, not a condition reachable today.
    #[inline]
    fn consumer_success(&self, node: *mut T) -> TryDequeueResult<T> {
        debug_assert!(
            node != self.stub_ptr(),
            "MPSC stable stub escaped to the consumer; freeing it would leave producers linking through freed memory"
        );
        TryDequeueResult::Node(node)
    }

    /// Enqueue a node. Safe for concurrent producers.
    ///
    /// # Safety
    ///
    /// `node` must be valid, exclusively owned and in no queue.
    pub(crate) unsafe fn enqueue(&self, node: *mut T) {
        // SAFETY: `node` is valid and exclusively owned.
        unsafe { (*link(node)).store(ptr::null_mut(), Ordering::Relaxed) };

        let prev = self.head.swap(node, Ordering::AcqRel);
        #[cfg(test)]
        T::swapped(self, node);
        // SAFETY: `prev` is either the stable stub or a previously-enqueued
        // live node. Linking with Release publishes `node` to the consumer.
        unsafe {
            (*link(prev)).store(node, Ordering::Release);
        }
    }

    /// Single-consumer dequeue step. Returns [`TryDequeueResult::Inconsistent`]
    /// when a producer has exchanged `head` but not yet linked `prev.next`.
    pub(crate) unsafe fn try_dequeue_once(&self) -> TryDequeueResult<T> {
        // SAFETY: Single-consumer invariant grants exclusive access to `tail`.
        let mut tail = unsafe { *self.tail.get() };
        // SAFETY: `tail` is always the stub or a live queued node.
        let mut next = unsafe { (*link(tail)).load(Ordering::Acquire) };
        let stub = self.stub_ptr();

        if tail == stub {
            if next.is_null() {
                if self.head.load(Ordering::Acquire) != stub {
                    return TryDequeueResult::Inconsistent;
                }
                return TryDequeueResult::Empty;
            }
            // SAFETY: `next` is the first real node after the stable stub.
            unsafe { *self.tail.get() = next };
            tail = next;
            // SAFETY: as above, the new tail is a live queued node.
            next = unsafe { (*link(tail)).load(Ordering::Acquire) };
        }

        if !next.is_null() {
            // SAFETY: advance consumer tail to the successor before returning
            // the current tail node to the caller for freeing.
            unsafe { *self.tail.get() = next };
            return self.consumer_success(tail);
        }

        let head = self.head.load(Ordering::Acquire);
        if tail != head {
            return TryDequeueResult::Inconsistent;
        }

        // Queue holds a single real node. Re-inject the stable stub so the
        // consumer can pop the last node without ever freeing the stub
        // seen by producers.
        // SAFETY: the stable stub stays live for the queue lifetime and may be
        // re-enqueued by the single consumer.
        unsafe { self.enqueue(stub) };
        // SAFETY: `tail` is still live here; either stub linking completed or
        // we observe an in-flight producer and retry.
        let next = unsafe { (*link(tail)).load(Ordering::Acquire) };
        if !next.is_null() {
            // SAFETY: `next` is the successor just observed from the current
            // consumer tail, so updating the tail preserves the invariant.
            unsafe { *self.tail.get() = next };
            return self.consumer_success(tail);
        }

        TryDequeueResult::Inconsistent
    }

    /// Whether the node that the next dequeue returns is linked. False may
    /// also mean that its producer is still linking it.
    ///
    /// # Safety
    ///
    /// Only one thread may call this at a time (single-consumer invariant).
    pub(crate) unsafe fn has_front(&self) -> bool {
        // SAFETY: the single consumer has exclusive access to `tail`, which is
        // the stub or a live queued node.
        unsafe {
            let tail = *self.tail.get();
            tail != self.stub_ptr() || !(*link(tail)).load(Ordering::Acquire).is_null()
        }
    }

    /// Try to dequeue a node. **Single-consumer only.**
    ///
    /// Spins briefly when a producer is mid-enqueue between `head.swap` and
    /// `prev.next.store`, and returns [`TryDequeueResult::Inconsistent`]
    /// instead of collapsing it to empty so draining callers can yield and
    /// retry until the queue is genuinely [`TryDequeueResult::Empty`].
    ///
    /// # Safety
    ///
    /// Only one thread may call this at a time (single-consumer invariant).
    pub(crate) unsafe fn try_dequeue(&self) -> TryDequeueResult<T> {
        const SPIN_LIMIT: usize = 64;
        for _ in 0..SPIN_LIMIT {
            // SAFETY: try_dequeue owns the single-consumer contract for the
            // duration of this call and delegates one dequeue step.
            match unsafe { self.try_dequeue_once() } {
                TryDequeueResult::Node(node) => return TryDequeueResult::Node(node),
                TryDequeueResult::Empty => return TryDequeueResult::Empty,
                TryDequeueResult::Inconsistent => spin_loop(),
            }
        }
        TryDequeueResult::Inconsistent
    }

    /// Dequeue one node for a terminal or teardown drain, yielding and
    /// retrying whenever a producer is preempted between `head.swap` and
    /// `prev.next.store`.
    ///
    /// # Safety
    ///
    /// Only one thread may call this at a time (single-consumer invariant).
    pub(crate) unsafe fn dequeue_draining(&self) -> *mut T {
        loop {
            // SAFETY: caller upholds the single-consumer invariant.
            match unsafe { self.try_dequeue() } {
                TryDequeueResult::Node(node) => return node,
                TryDequeueResult::Empty => return ptr::null_mut(),
                TryDequeueResult::Inconsistent => std::thread::yield_now(),
            }
        }
    }
}
