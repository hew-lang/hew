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
//!
//! A woken worker counts as spinning from the moment a publisher picks it, so
//! a burst of publications wakes one worker at a time. That worker leaves the
//! set when it finds work, and wakes a peer if more remains.

use crate::runtime_sync::{fence, AtomicU64};
use std::sync::atomic::Ordering;

/// Whether something just published needs a parked worker woken. Called after
/// the publication.
pub(crate) fn needs_wake(spinning: &AtomicU64, parked: &AtomicU64) -> bool {
    fence(Ordering::SeqCst);
    // A spinner takes the work, or stops spinning before its next probe and
    // sees it there.
    spinning.load(Ordering::SeqCst) == 0 && parked.load(Ordering::SeqCst) != 0
}

/// As [`needs_wake`], for work that any worker can take. `true` puts the
/// worker that the caller now wakes in the spinning set; a caller that finds
/// none to wake calls [`abandon_wake`].
pub(crate) fn claim_wake(spinning: &AtomicU64, parked: &AtomicU64) -> bool {
    needs_wake(spinning, parked)
        && spinning
            .compare_exchange(0, 1, Ordering::SeqCst, Ordering::SeqCst)
            .is_ok()
}

/// Give up a claimed wake that found no worker asleep. Whether to try again:
/// another publisher may have skipped its wake for this claim, and a worker
/// may have gone to sleep since without seeing that work.
pub(crate) fn abandon_wake(
    spinning: &AtomicU64,
    work_visible: impl FnOnce() -> bool,
    any_asleep: impl FnOnce() -> bool,
) -> bool {
    leave_spinning(spinning);
    if !work_visible() {
        return false;
    }
    // A worker not asleep yet sees the work in its final probe.
    fence(Ordering::SeqCst);
    any_asleep()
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
