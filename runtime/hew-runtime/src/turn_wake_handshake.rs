//! The targeted wake handshake between a worker's turn inbox (`WorkerInbox`)
//! and its `Parker`. The verification host runs this module unchanged.
//!
//! Both sides fence with `SeqCst` between their store and their load, so in
//! this store-buffering pair one side always sees the other: delivery sees
//! `parked == true` and notifies the parker, or `park_worker` sees
//! `pending == true` in its final probe and skips sleeping. Using
//! `fence(SeqCst)` matches `scheduler_wake.rs` and lets pinned `loom 0.7.2`
//! check the production code directly, since Loom models `SeqCst` accesses as
//! `AcqRel` and only models `SeqCst` fences completely.

use crate::runtime_sync::{fence, AtomicBool, Mutex};
use std::sync::atomic::Ordering;

/// Publish a newly queued turn ticket before checking whether the worker is
/// parked. Called while holding the inbox lock after pushing the ticket.
#[inline]
pub(crate) fn publish_and_notify(pending: &AtomicBool, notify: impl FnOnce()) {
    pending.store(true, Ordering::Release);
    fence(Ordering::SeqCst);
    notify();
}

/// Fast-path check of `parked` after [`publish_and_notify`].
#[inline]
pub(crate) fn should_notify_parker(parked: &AtomicBool) -> bool {
    parked.load(Ordering::Acquire)
}

/// Mark the worker parked under its parker lock before probing the inbox.
#[inline]
pub(crate) fn mark_parked(parked: &AtomicBool) {
    parked.store(true, Ordering::Release);
    fence(Ordering::SeqCst);
}

/// Probe whether woken turn tickets wait to be drained.
#[inline]
pub(crate) fn has_pending(pending: &AtomicBool) -> bool {
    pending.load(Ordering::Acquire)
}

/// Drain queued tickets when `pending` is set, clearing `pending` while
/// holding `woken` so a concurrent [`publish_and_notify`] cannot be lost.
#[inline]
pub(crate) fn drain_pending_under_lock<T>(
    woken: &Mutex<T>,
    pending: &AtomicBool,
    take: impl FnOnce(&mut T),
) {
    if !has_pending(pending) {
        return;
    }
    let mut guard = woken
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    pending.store(false, Ordering::Release);
    take(&mut guard);
}
