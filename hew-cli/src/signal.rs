//! Scoped termination requests for interactive child runs, plus the CLI's
//! default SIGPIPE disposition.

use std::sync::atomic::{AtomicI32, AtomicUsize, Ordering};
use std::sync::{Mutex, PoisonError};

/// Requests the runner outlives so it can clean up after its program. SIGQUIT
/// is included: a terminal's Ctrl-\\ must not kill the runner and orphan its
/// program and temporary directory.
const RUN_SIGNALS: [libc::c_int; 4] = [libc::SIGTERM, libc::SIGINT, libc::SIGHUP, libc::SIGQUIT];
/// The termination requests a run passes on. Each is counted separately so
/// the run can pass on exactly what arrived: two quick Ctrl-Cs are two
/// requests, and a terminal's Ctrl-C is never mistaken for a SIGTERM.
const TERMINATION_SIGNALS: [libc::c_int; 3] = [libc::SIGTERM, libc::SIGINT, libc::SIGHUP];
/// Termination requests not yet taken, by [`TERMINATION_SIGNALS`] position,
/// and the latest one's signal.
static TERMINATIONS: [AtomicUsize; 3] = [
    AtomicUsize::new(0),
    AtomicUsize::new(0),
    AtomicUsize::new(0),
];
static LAST_TERMINATION: AtomicI32 = AtomicI32::new(0);
/// Report requests (SIGQUIT) not yet taken. They never end a run.
static QUITS: AtomicUsize = AtomicUsize::new(0);
/// Installed guards. A request recorded under an outer guard (a temporary
/// build in progress) must survive an inner guard's installation (the run of
/// the program it built), so only the outermost guard starts and ends clean.
static GUARDS: AtomicUsize = AtomicUsize::new(0);
/// How many guards handle each of [`RUN_SIGNALS`], and the disposition from
/// before the first. Builds on several threads hold guards that end in any
/// order, so only the last one to end may restore it.
static HANDLED: Mutex<[(usize, Option<libc::sigaction>); RUN_SIGNALS.len()]> =
    Mutex::new([(0, None); RUN_SIGNALS.len()]);

/// Record a request for the wait loop to take. Child ownership and forwarding
/// belong to the wait loop, which can safely report errors and reap the child.
/// The handler never retains a PID that could be reused.
extern "C" fn request_termination(signal: libc::c_int) {
    if let Some(slot) = TERMINATION_SIGNALS
        .iter()
        .position(|&known| known == signal)
    {
        LAST_TERMINATION.store(signal, Ordering::SeqCst);
        TERMINATIONS[slot].fetch_add(1, Ordering::SeqCst);
    } else {
        QUITS.fetch_add(1, Ordering::SeqCst);
    }
}

/// Requests taken from the handler since the previous take.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(crate) struct Requests {
    /// How many of each termination request arrived, by
    /// [`TERMINATION_SIGNALS`] position.
    pub(crate) terminations: [usize; 3],
    /// How many report requests (SIGQUIT) arrived.
    pub(crate) quits: usize,
}

impl Requests {
    /// The latest termination request's signal, when there was one.
    pub(crate) fn termination(&self) -> Option<libc::c_int> {
        // The handler stores the signal before counting it, so a counted
        // request always has its signal here.
        (self.terminations.iter().any(|&count| count > 0))
            .then(|| LAST_TERMINATION.load(Ordering::SeqCst))
    }

    /// Each termination signal that arrived, with how many times.
    pub(crate) fn each_termination(&self) -> impl Iterator<Item = (libc::c_int, usize)> + '_ {
        TERMINATION_SIGNALS
            .into_iter()
            .zip(self.terminations)
            .filter(|&(_, count)| count > 0)
    }
}

fn take_terminations() -> [usize; 3] {
    std::array::from_fn(|slot| TERMINATIONS[slot].swap(0, Ordering::SeqCst))
}

fn clear() {
    take_terminations();
    LAST_TERMINATION.store(0, Ordering::SeqCst);
    QUITS.store(0, Ordering::SeqCst);
}

/// Install before spawning so a termination request cannot orphan a child in
/// the gap between spawn and handler installation. The previous dispositions
/// return when the last guard ends, including after failed spawns.
pub(crate) struct RunSignals {
    /// Positions in [`RUN_SIGNALS`].
    handled: Vec<usize>,
}

impl RunSignals {
    pub(crate) fn install() -> Result<Self, String> {
        Self::install_for(&RUN_SIGNALS, false)
    }

    /// Leave alone the requests that this process was started to ignore, as
    /// `nohup` starts one.
    pub(crate) fn install_unless_ignored() -> Result<Self, String> {
        Self::install_for(&RUN_SIGNALS, true)
    }

    /// Outlive Ctrl-C alone, which a prompt answers by dropping the line.
    pub(crate) fn install_interrupt() -> Result<Self, String> {
        Self::install_for(&[libc::SIGINT], false)
    }

    fn install_for(signals: &[libc::c_int], keep_ignored: bool) -> Result<Self, String> {
        // Declared before the lock, so that a failure releases the lock
        // before the guard's drop takes it again.
        let mut guard = Self {
            handled: Vec::new(),
        };
        let mut handled = HANDLED.lock().unwrap_or_else(PoisonError::into_inner);
        if GUARDS.fetch_add(1, Ordering::SeqCst) == 0 {
            clear();
        }
        for (position, &signal) in RUN_SIGNALS.iter().enumerate() {
            if !signals.contains(&signal) {
                continue;
            }
            let (count, previous) = &mut handled[position];
            if *count == 0 {
                // SAFETY: both actions are valid C structs; the handler performs
                // only lock-free atomic operations and retains no process handles.
                unsafe {
                    let mut action: libc::sigaction = std::mem::zeroed();
                    let mut saved: libc::sigaction = std::mem::zeroed();
                    if keep_ignored
                        && libc::sigaction(signal, std::ptr::null(), &raw mut saved) == 0
                        && saved.sa_sigaction == libc::SIG_IGN
                    {
                        continue;
                    }
                    action.sa_sigaction = request_termination as *const () as libc::sighandler_t;
                    libc::sigemptyset(&raw mut action.sa_mask);
                    action.sa_flags = libc::SA_RESTART;
                    if libc::sigaction(signal, &raw const action, &raw mut saved) != 0 {
                        return Err(format!(
                            "cannot install run signal handler: {}",
                            std::io::Error::last_os_error()
                        ));
                    }
                    *previous = Some(saved);
                }
            }
            *count += 1;
            guard.handled.push(position);
        }
        Ok(guard)
    }

    /// Take every request recorded since the previous take.
    #[expect(
        clippy::unused_self,
        reason = "request reads require an installed signal guard"
    )]
    pub(crate) fn take(&self) -> Requests {
        take_requests()
    }
}

/// Take every pending request, from any thread.
pub(crate) fn take_requests() -> Requests {
    Requests {
        terminations: take_terminations(),
        quits: QUITS.swap(0, Ordering::SeqCst),
    }
}

/// How many termination requests nothing has taken yet, and the latest one.
pub(crate) fn pending_terminations() -> Option<(usize, libc::c_int)> {
    let count = TERMINATIONS
        .iter()
        .map(|count| count.load(Ordering::SeqCst))
        .sum();
    (count > 0).then(|| (count, LAST_TERMINATION.load(Ordering::SeqCst)))
}

/// The build watcher and the compiling thread must both see the request.
pub(crate) fn pending() -> Option<libc::c_int> {
    pending_terminations()
        .map(|(_, signal)| signal)
        .or_else(|| (QUITS.load(Ordering::SeqCst) > 0).then_some(libc::SIGQUIT))
}

/// Take any pending request, from any thread, as the signal that should end a
/// runner that is still building: the latest termination, else SIGQUIT.
pub(crate) fn take_pending() -> Option<libc::c_int> {
    let requests = take_requests();
    requests
        .termination()
        .or((requests.quits > 0).then_some(libc::SIGQUIT))
}

impl Drop for RunSignals {
    fn drop(&mut self) {
        let mut handled = HANDLED.lock().unwrap_or_else(PoisonError::into_inner);
        for &position in &self.handled {
            let (count, previous) = &mut handled[position];
            *count -= 1;
            if *count > 0 {
                continue;
            }
            if let Some(previous) = previous.take() {
                // SAFETY: restore the exact disposition saved during installation.
                unsafe {
                    libc::sigaction(
                        RUN_SIGNALS[position],
                        &raw const previous,
                        std::ptr::null_mut(),
                    )
                };
            }
        }
        if GUARDS.fetch_sub(1, Ordering::SeqCst) == 1 {
            clear();
        }
    }
}

/// Restore SIGPIPE's DEFAULT disposition for the CLI process so a closed output
/// pipe (`hew check foo.hew 2>&1 | head -3`) terminates this process cleanly
/// instead of surfacing as a Rust I/O panic. Returns `false` if the reset
/// failed.
///
/// Rust installs `SIG_IGN` for SIGPIPE before `main`, so a write to a closed
/// pipe returns `EPIPE` and `println!`/`eprintln!` panic on it. With
/// `panic = "abort"` that is a SIGABRT (exit 134, core dump) for every
/// subcommand, so the reset runs at process start, not only on the child-spawn
/// path.
///
/// This is deliberately the OPPOSITE of the compiled-program runtime, which
/// IGNORES SIGPIPE (`hew-runtime`'s `ignore_sigpipe`, installed in
/// `hew_sched_init`) so a broken-pipe network send fails closed to a typed
/// error instead of killing the program. The CLI and the emitted program are
/// separate binaries/processes and the CLI never calls `hew_sched_init`, so the
/// two dispositions never collide.
pub fn reset_sigpipe_to_default() -> bool {
    // SAFETY: `signal(2)` with SIG_DFL for SIGPIPE is async-signal-safe and the
    // canonical "restore default disposition" call.
    let prev = unsafe { libc::signal(libc::SIGPIPE, libc::SIG_DFL) };
    prev != libc::SIG_ERR
}

#[cfg(test)]
mod tests {
    use super::*;
    /// The CLI must RESET SIGPIPE to its default disposition (unlike the
    /// compiled-program runtime, which IGNORES it) so `hew run foo | head`
    /// terminates cleanly. Simulate an inherited `SIG_IGN` and verify the reset
    /// flips it back to `SIG_DFL`. This touches ONLY SIGPIPE — not the
    /// process-global SIGTERM/SIGINT handlers the other test avoids.
    #[test]
    fn reset_sigpipe_restores_default_disposition() {
        // SAFETY: installing SIG_IGN for SIGPIPE is async-signal-safe and valid.
        unsafe {
            assert_ne!(
                libc::signal(libc::SIGPIPE, libc::SIG_IGN),
                libc::SIG_ERR,
                "test setup: could not install SIG_IGN"
            );
        }

        assert!(
            reset_sigpipe_to_default(),
            "reset_sigpipe_to_default must succeed"
        );

        // SAFETY: an all-zero `libc::sigaction` is a valid initialized value (a
        // plain C struct); it is immediately overwritten by the query below.
        let mut cur: libc::sigaction = unsafe { std::mem::zeroed() };
        // SAFETY: a null `act` makes `sigaction` a pure query into the valid
        // `cur` out-param; the signal number is valid.
        let rc = unsafe { libc::sigaction(libc::SIGPIPE, std::ptr::null(), &raw mut cur) };
        assert_eq!(rc, 0, "sigaction(SIGPIPE) query failed");
        assert_eq!(
            cur.sa_sigaction,
            libc::SIG_DFL,
            "the CLI must leave SIGPIPE at SIG_DFL so `hew run | head` terminates cleanly"
        );
    }
}
