//! One limit on compiler work for the whole machine.
//!
//! Test runs choose their own concurrency from the number of cores, so two
//! checkouts testing at once would double it. Every case or test that starts
//! the compiler holds a slot instead, from a pool of one for each core that
//! all runs on the machine share. A run alone never waits.
//!
//! A slot is a lock on a file, which the system releases however its holder
//! ends.

use std::fs::{self, File, TryLockError};
use std::io;
use std::path::{Path, PathBuf};
use std::sync::OnceLock;
use std::time::Duration;

/// Overrides the number of slots. `0` turns the limit off.
pub const SLOTS_ENV: &str = "HEW_TEST_SLOTS";

/// How long the run that is next in line waits before it looks again.
const RETRY: Duration = Duration::from_millis(10);

/// The right to one core's worth of compiler work, until dropped.
#[derive(Debug)]
pub struct Slot {
    _lock: Option<File>,
}

/// Wait for a slot. A program that holds one must not wait for another, nor
/// for a program that needs its own.
///
/// A pool that cannot be used, such as on a read-only disk, limits nothing:
/// the caller's own concurrency still does.
#[must_use]
pub fn acquire() -> Slot {
    let slots = slot_count();
    if slots == 0 {
        return Slot { _lock: None };
    }
    let lock = acquire_in(&pool_directory(), slots);
    if let Err(error) = &lock {
        eprintln!("hew-testutil: no machine-wide limit on compiler work: {error}");
    }
    Slot { _lock: lock.ok() }
}

/// Hold one slot until this process ends, however often it is called. For a
/// test that owns its process, as under nextest.
pub fn hold_for_process() {
    static SLOT: OnceLock<Slot> = OnceLock::new();
    SLOT.get_or_init(acquire);
}

fn slot_count() -> usize {
    std::env::var(SLOTS_ENV)
        .ok()
        .and_then(|count| count.parse().ok())
        .unwrap_or_else(|| std::thread::available_parallelism().map_or(1, usize::from))
}

/// The same directory for every checkout and shell of one user, whatever their
/// `TMPDIR`.
fn pool_directory() -> PathBuf {
    #[cfg(unix)]
    {
        // SAFETY: getuid has no preconditions and cannot fail.
        let user = unsafe { libc::getuid() };
        PathBuf::from(format!("/tmp/hew-test-slots-{user}"))
    }
    #[cfg(not(unix))]
    std::env::temp_dir().join("hew-test-slots")
}

fn acquire_in(pool: &Path, slots: usize) -> io::Result<File> {
    fs::create_dir_all(pool)?;
    // Waiting for any one of several locks means looking again and again. Only
    // the first in line does that; the others sleep on its lock.
    let line = open(&pool.join("line"))?;
    line.lock()?;
    loop {
        for index in 0..slots {
            let slot = open(&pool.join(index.to_string()))?;
            match slot.try_lock() {
                Ok(()) => return Ok(slot),
                Err(TryLockError::WouldBlock) => {}
                Err(TryLockError::Error(error)) => return Err(error),
            }
        }
        std::thread::sleep(RETRY);
    }
}

fn open(path: &Path) -> io::Result<File> {
    File::options()
        .create(true)
        .truncate(false)
        .write(true)
        .open(path)
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::atomic::{AtomicUsize, Ordering};
    use std::sync::mpsc;

    #[test]
    fn holders_never_outnumber_the_slots() {
        let pool = tempfile::tempdir().unwrap();
        let (held, most) = (AtomicUsize::new(0), AtomicUsize::new(0));
        std::thread::scope(|scope| {
            for _ in 0..12 {
                scope.spawn(|| {
                    let slot = acquire_in(pool.path(), 3).unwrap();
                    most.fetch_max(held.fetch_add(1, Ordering::SeqCst) + 1, Ordering::SeqCst);
                    std::thread::yield_now();
                    held.fetch_sub(1, Ordering::SeqCst);
                    drop(slot);
                });
            }
        });
        assert!(most.load(Ordering::SeqCst) <= 3);
    }

    #[test]
    fn a_released_slot_goes_to_a_waiter() {
        let pool = tempfile::tempdir().unwrap();
        let first = acquire_in(pool.path(), 1).unwrap();
        let (sender, receiver) = mpsc::channel();
        std::thread::scope(|scope| {
            scope.spawn(|| {
                let second = acquire_in(pool.path(), 1).unwrap();
                sender.send(()).unwrap();
                drop(second);
            });
            // The waiter is first in line once its lock on the line is taken.
            let line = open(&pool.path().join("line")).unwrap();
            while line.try_lock().is_ok() {
                line.unlock().unwrap();
                std::thread::yield_now();
            }
            assert!(receiver.try_recv().is_err());
            drop(first);
            receiver.recv().unwrap();
        });
    }
}
