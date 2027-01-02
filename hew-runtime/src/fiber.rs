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

#[cfg(hew_stack_switch)]
mod imp;

#[cfg(hew_stack_switch)]
pub(crate) use imp::{
    can_park, can_yield, current_run, is_stack_base, park, parked_stack, trim_pool, ParkedTurn,
    Turn,
};

/// Passed to the body of a turn, which runs at the base of its stack with only
/// the runtime's own frames beneath it. A function that takes one was called
/// from there without any generated code between: hand it only to functions
/// called directly, never to a callback.
pub(crate) struct TurnBase(());

/// Run a scheduler turn on a pooled stack. A poll inside it may [`park`]
/// the turn, which returns it here to be resumed later on this thread.
///
/// A panic in `body` unwinds out of whichever call drove the run last.
pub(crate) fn run_turn<'a, F: FnOnce(&TurnBase) + 'a>(body: F) -> Turn<'a> {
    imp::run_turn(move || body(&TurnBase(())))
}

/// Run a turn that has its thread to itself on a pooled stack. It parks only
/// to wait, never to yield at a poll. Like [`run_turn`], the body starts at
/// the base of its pooled stack with no generated or foreign frames beneath it.
pub(crate) fn run_waiting_turn<'a, F: FnOnce(&TurnBase) + 'a>(body: F) -> Turn<'a> {
    imp::run_waiting_turn(move || body(&TurnBase(())))
}

#[cfg(not(hew_stack_switch))]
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

        pub(crate) fn trim_stack(&self) {
            match *self {
                Self::Never(never, _) => match never {},
            }
        }

        #[cfg_attr(
            target_arch = "wasm32",
            allow(dead_code, reason = "only the native scheduler defers stack trimming")
        )]
        pub(crate) fn exceeded_shallow_limit(&self) -> bool {
            match *self {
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
    pub(super) fn run_turn<'a, F: FnOnce() + 'a>(body: F) -> Turn<'a> {
        body();
        Turn::Finished
    }

    /// Run a turn on the current stack.
    pub(super) fn run_waiting_turn<'a, F: FnOnce() + 'a>(body: F) -> Turn<'a> {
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

    /// Only a Unix turn walks its stack.
    #[cfg(unix)]
    pub(crate) fn is_stack_base(_pc: usize) -> bool {
        false
    }

    pub(crate) fn current_run() -> *mut () {
        std::ptr::null_mut()
    }

    pub(crate) unsafe fn parked_stack(_run: *mut ()) -> *const u8 {
        std::ptr::null()
    }
}

#[cfg(all(unix, not(hew_stack_switch)))]
pub(crate) use imp::is_stack_base;
#[cfg(not(hew_stack_switch))]
pub(crate) use imp::{can_park, can_yield, current_run, park, parked_stack, ParkedTurn, Turn};
