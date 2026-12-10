//! Pooled stacks for running Hew code off the worker thread's own stack.
//!
//! [`on_pooled_stack`] switches the calling thread onto a stack taken from a
//! per-thread pool, runs a closure there and switches back. The thread's
//! stack-overflow bookkeeping follows it: the shared stack-limit slot that
//! generated entry checks read, the runtime's soft and hard limits, and the
//! bounds the fault handlers use to classify a guard-page fault. On return
//! every one of them is restored, so code outside the closure sees no change.
//!
//! This is the substrate for stackful turns: once a turn runs on a stack of
//! its own, a poll can park the turn by switching away instead of returning
//! through every caller. Until then a pooled stack is held only for the
//! duration of the closure.
//!
//! Each stack is an anonymous mapping of [`STACK_BYTES`] plus one guard page
//! below it. Pages are committed by the kernel as the stack grows into them,
//! so a stack costs only the memory its deepest call touched. Targets without
//! a switch routine run the closure on the current stack.

#[cfg(all(unix, not(miri), any(target_arch = "x86_64", target_arch = "aarch64")))]
mod imp;

#[cfg(all(unix, not(miri), any(target_arch = "x86_64", target_arch = "aarch64")))]
pub(crate) use imp::on_pooled_stack;

/// Run `body` on the current stack where no switch routine exists.
#[cfg(not(all(unix, not(miri), any(target_arch = "x86_64", target_arch = "aarch64"))))]
pub(crate) fn on_pooled_stack<R>(body: impl FnOnce() -> R) -> R {
    body()
}
