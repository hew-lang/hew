//! Independent function passes shared by SIR and physical MIR.

use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::{Mutex, PoisonError};
use std::thread;

/// Stack budget for native threads running the recursive compiler pipeline.
pub const COMPILER_STACK_SIZE: usize = 64 * 1024 * 1024;

/// Compiles in progress in this process, and the helpers they started.
static BUSY: AtomicUsize = AtomicUsize::new(0);

/// Marks the calling thread as compiling a program until it is dropped, so
/// compiles beside it start helpers only on the cores that are left.
#[derive(Debug)]
#[must_use]
pub struct Compiling(());

pub fn compiling() -> Compiling {
    BUSY.fetch_add(1, Ordering::Relaxed);
    Compiling(())
}

impl Drop for Compiling {
    fn drop(&mut self) {
        BUSY.fetch_sub(1, Ordering::Relaxed);
    }
}

/// Helper threads one compile may start, returned when dropped.
#[derive(Debug)]
#[must_use]
pub struct Helpers {
    count: usize,
}

impl Helpers {
    /// Claim up to `wanted` helpers from the cores that no compile uses. The
    /// number changes only how long the work takes, never its result.
    pub fn claim(wanted: usize) -> Self {
        let cores = if cfg!(target_family = "wasm") {
            1
        } else {
            thread::available_parallelism().map_or(1, usize::from)
        };
        let mut count = 0;
        // An update that never refuses cannot fail.
        let _ = BUSY.fetch_update(Ordering::Relaxed, Ordering::Relaxed, |busy| {
            // A caller that did not mark itself still occupies a core.
            count = wanted.min(cores.saturating_sub(busy.max(1)));
            Some(busy + count)
        });
        Self { count }
    }

    #[must_use]
    pub fn count(&self) -> usize {
        self.count
    }
}

impl Drop for Helpers {
    fn drop(&mut self) {
        BUSY.fetch_sub(self.count, Ordering::Relaxed);
    }
}

/// Apply a pass to disjoint bodies, yielding its results in module order.
///
/// Each worker claims one body and its output slot together. Large bodies
/// can take much longer than their neighbours, so let idle workers take
/// the next body instead of partitioning the module into equal slices.
///
/// # Panics
/// Propagates a panic in the pass to the calling thread.
pub fn map_functions<I, R>(
    mut functions: I,
    pass: impl Fn(I::Item) -> R + Sync,
) -> impl Iterator<Item = R>
where
    I: ExactSizeIterator + Send,
    R: Send,
{
    // Amortize thread startup over several bodies per participant.
    const BODIES_PER_WORKER: usize = 16;
    let limit = functions.len() / BODIES_PER_WORKER;
    let helpers = Helpers::claim(limit.saturating_sub(1));
    let mut results = Vec::new();
    if helpers.count() > 0 {
        results.resize_with(functions.len(), || None);
        let pending = Mutex::new(functions.by_ref().zip(&mut results));
        let next = || {
            pending
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .next()
        };
        let work = || {
            while let Some((function, slot)) = next() {
                *slot = Some(pass(function));
            }
        };
        thread::scope(|scope| {
            let mut handles = Vec::new();
            for _ in 0..helpers.count() {
                // The caller can finish the queue if a thread cannot start.
                let Ok(handle) = thread::Builder::new()
                    .stack_size(COMPILER_STACK_SIZE)
                    .spawn_scoped(scope, work)
                else {
                    break;
                };
                handles.push(handle);
            }
            work();
            for handle in handles {
                if let Err(payload) = handle.join() {
                    std::panic::resume_unwind(payload);
                }
            }
        });
    }
    drop(helpers);
    // The parallel path exhausted the iterator. Serial passes stay lazy,
    // including stopping at the first error, and need no output buffer.
    results
        .into_iter()
        .map(|slot| slot.expect("each claimed body has a result"))
        .chain(functions.map(pass))
}
