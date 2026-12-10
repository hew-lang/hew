//! Admission arithmetic for every managed allocation and growth reservation.

pub use crate::failure_kinds::CLEANUP_RESERVE_BYTES;

/// The cap in force: the limit, raised by the reserve while the cleanup
/// window is open. A cap, not a refill: every fault in the window shares it.
pub(super) fn window_limit(limit: Option<u64>, cleanup_open: bool) -> Option<u64> {
    limit.map(|limit| {
        if cleanup_open {
            limit.saturating_add(CLEANUP_RESERVE_BYTES)
        } else {
            limit
        }
    })
}

pub(super) fn admits(live: u64, reserved: u64, bytes: u64, limit: Option<u64>) -> bool {
    live.checked_add(reserved)
        .and_then(|n| n.checked_add(bytes))
        .is_some_and(|n| limit.is_none_or(|limit| n <= limit))
}
