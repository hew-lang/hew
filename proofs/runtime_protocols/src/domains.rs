//! The closed state domains the symbolic harnesses quantify over, read from
//! the production enums. Each classifying match names every variant with no
//! wildcard, so a new state stops this host compiling until a harness covers
//! it; `make lint-rust` checks these modules on every change.

#[cfg(feature = "cancellation")]
pub(crate) mod cancellation {
    use crate::cancel_state::HewCancellationState::{self, *};

    /// Every token phase a cancellation request can meet.
    pub(crate) const STATES: [i32; 5] = [
        Active as i32,
        CancelRequested as i32,
        Observed as i32,
        Trapped as i32,
        Completed as i32,
    ];

    const fn _every_state_is_listed(state: HewCancellationState) {
        match state {
            Active | CancelRequested | Observed | Trapped | Completed => {}
        }
    }
}

#[cfg(feature = "await")]
pub(crate) mod settlement {
    use crate::await_state::AwaitCancelStatus::{self, *};

    /// Every phase a settling await can meet.
    pub(crate) const STATES: [i32; 4] = [
        Pending as i32,
        Completed as i32,
        Cancelled as i32,
        TimedOut as i32,
    ];

    const fn _every_state_is_listed(state: AwaitCancelStatus) {
        match state {
            Pending | Completed | Cancelled | TimedOut => {}
        }
    }
}

#[cfg(feature = "read_slot")]
pub(crate) mod read {
    use crate::read_slot::ReadStatus::{self, *};

    /// Every outcome a readiness producer can deposit.
    pub(crate) const DEPOSITS: [ReadStatus; 3] = [Data, Eof, Error];

    /// Whether `status` is a deposit, a cancellation outcome or neither.
    const fn _every_status_is_classified(status: ReadStatus) -> Option<bool> {
        match status {
            Pending => None,
            Data | Eof | Error => Some(true),
            Cancelled | TimedOut => Some(false),
        }
    }
}
