//! Shared `#[repr(i32)]` poll-status codes across the runtime and codegen C ABI.

/// Status returned by `hew_actor_call_poll`.
///
/// Non-negative values (`>= 0`) are ready outcomes (`0` for normal completion,
/// or a positive `AskError` code). Negative values describe non-ready states.
#[repr(i32)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum HewActorCallPollStatus {
    /// The call is still waiting for admission or a reply.
    Pending = -1,
    /// The call has already been taken or entered an invalid poll state.
    Invalid = -2,
}

/// Status returned by `hew_coro_safepoint`.
#[repr(i32)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum HewCoroSafepointStatus {
    /// Refilled the budget; no cancellation or runnable peer requires a yield.
    Continue = 0,
    /// Other work is runnable; the coroutine should suspend and yield.
    Yield = 1,
    /// Cancellation was observed; the coroutine should unwind.
    Cancelled = 2,
}

/// Status returned by `hew_release_poll`.
#[repr(i32)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum HewReleasePollStatus {
    /// Work remains and the quantum or async step yielded; poll again on wake.
    Pending = 0,
    /// A payload slot is ready for the caller to release.
    Payload = 1,
    /// The cursor has been completely drained.
    Complete = 2,
}
