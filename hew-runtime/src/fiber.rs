//! Pooled stacks for running Hew code off the worker thread's own stack.
//!
//! [`run_turn`] switches the calling thread onto a stack taken from a
//! per-thread pool and runs a scheduler turn there. A poll or a wait inside
//! the turn may [`park`] it: the thread switches back to the scheduler with
//! every frame of the turn kept on its stack, and the scheduler later resumes
//! the [`ParkedTurn`] on the same thread. [`run_waiting_turn`] runs a turn
//! that has its thread to itself: it parks only to wait, never to yield.
//!
//! The thread's stack-overflow bookkeeping follows each switch: the shared
//! stack-limit slot that generated entry checks read, the runtime's soft and
//! hard limits, and the bounds the fault handlers use to classify a
//! guard-page fault. When the thread switches back, every one of them is
//! restored, so code outside the run sees no change.
//!
//! Each stack is an anonymous mapping of `STACK_BYTES` plus one guard page
//! below it. Pages are committed by the kernel as the stack grows into them,
//! so a stack costs only the memory its deepest call touched. Targets without
//! a switch routine run the closure on the current stack, and their turns
//! never park.

#[cfg(all(unix, not(miri), any(target_arch = "x86_64", target_arch = "aarch64")))]
mod imp;

#[cfg(all(unix, not(miri), any(target_arch = "x86_64", target_arch = "aarch64")))]
pub(crate) use imp::{can_park, can_yield, park, run_turn, run_waiting_turn, ParkedTurn, Turn};

#[cfg(not(all(unix, not(miri), any(target_arch = "x86_64", target_arch = "aarch64"))))]
mod imp {
    /// A parked turn; none exists where turns cannot park.
    pub(crate) enum ParkedTurn<'a> {
        #[allow(dead_code, reason = "uninhabited on targets without a switch routine")]
        Never(
            std::convert::Infallible,
            std::marker::PhantomData<&'a mut ()>,
        ),
    }

    impl<'a> ParkedTurn<'a> {
        pub(crate) fn resume(self) -> Turn<'a> {
            match self {
                Self::Never(never, _) => match never {},
            }
        }
    }

    /// The outcome of running a turn.
    pub(crate) enum Turn<'a> {
        Finished,
        #[allow(dead_code, reason = "turns never park without a switch routine")]
        Parked(ParkedTurn<'a>),
    }

    /// Run a turn on the current stack.
    pub(crate) fn run_turn<'a, F: FnOnce() + 'a>(body: F) -> Turn<'a> {
        body();
        Turn::Finished
    }

    /// Run a turn on the current stack.
    pub(crate) fn run_waiting_turn<'a, F: FnOnce() + 'a>(body: F) -> Turn<'a> {
        body();
        Turn::Finished
    }

    pub(crate) fn can_park() -> bool {
        false
    }

    pub(crate) fn can_yield() -> bool {
        false
    }

    pub(crate) fn park() -> bool {
        false
    }
}

#[cfg(not(all(unix, not(miri), any(target_arch = "x86_64", target_arch = "aarch64"))))]
pub(crate) use imp::{can_park, can_yield, park, run_turn, run_waiting_turn, ParkedTurn, Turn};
