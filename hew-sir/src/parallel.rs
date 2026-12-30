//! Independent function passes shared by SIR and physical MIR.

use std::sync::{Mutex, PoisonError};
use std::thread;

/// Stack budget for native threads running the recursive compiler pipeline.
pub const COMPILER_STACK_SIZE: usize = 64 * 1024 * 1024;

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
    let workers = if cfg!(target_family = "wasm") || limit < 2 {
        1
    } else {
        thread::available_parallelism()
            .map_or(1, usize::from)
            .min(limit)
    };
    let mut results = Vec::new();
    if workers > 1 {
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
            for _ in 1..workers {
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
    // The parallel path exhausted the iterator. Serial passes stay lazy,
    // including stopping at the first error, and need no output buffer.
    results
        .into_iter()
        .map(|slot| slot.expect("each claimed body has a result"))
        .chain(functions.map(pass))
}
