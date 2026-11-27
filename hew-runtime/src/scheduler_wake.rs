//! The handshake between a thread that publishes work and a worker that stops
//! looking for it. The verification host runs this module unchanged.
//!
//! A worker stops looking by parking or by leaving the spinning set, and then
//! probes the queues once more. A publisher reads both counts after its
//! publication. Each side fences with `SeqCst` between its write and its read,
//! so in this store-buffering pattern one side sees the other: the publisher
//! sees the worker and wakes it (or leaves the work to a spinner), or the
//! worker's probe sees the work. The publication may be a plain release store,
//! such as a deque push, and the probe a plain acquire load.

use crate::runtime_sync::{fence, AtomicU64};
use std::sync::atomic::Ordering;

/// Whether work just published needs a parked worker woken. Called after the
/// publication.
pub(crate) fn needs_wake(spinning: &AtomicU64, parked: &AtomicU64) -> bool {
    fence(Ordering::SeqCst);
    // A spinner takes the work, or stops spinning before its next probe and
    // sees it there.
    spinning.load(Ordering::SeqCst) == 0 && parked.load(Ordering::SeqCst) != 0
}

/// Count a worker that is about to park. Its final probe follows.
pub(crate) fn enter_parked(parked: &AtomicU64) {
    parked.fetch_add(1, Ordering::SeqCst);
    fence(Ordering::SeqCst);
}

/// Stop counting a worker that woke, or that found work in its final probe.
pub(crate) fn leave_parked(parked: &AtomicU64) {
    parked.fetch_sub(1, Ordering::SeqCst);
}

/// Join the spinning set unless `limit` workers already spin.
pub(crate) fn enter_spinning(spinning: &AtomicU64, limit: u64) -> bool {
    if spinning.fetch_add(1, Ordering::SeqCst) < limit {
        return true;
    }
    spinning.fetch_sub(1, Ordering::SeqCst);
    false
}

/// Leave the spinning set. The search or final probe that follows sees work
/// whose publisher skipped its wake for this spinner.
pub(crate) fn leave_spinning(spinning: &AtomicU64) {
    spinning.fetch_sub(1, Ordering::SeqCst);
    fence(Ordering::SeqCst);
}
