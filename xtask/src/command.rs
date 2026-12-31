//! One bounded command in a process group of its own.
//!
//! A timeout ends the whole group, so nothing a case started outlives it. A
//! terminal reaches only its foreground group, so the requests that end this
//! runner are passed on to every running command.

use std::fs;
use std::path::Path;
use std::process::{Child, Command, ExitStatus, Stdio};
use std::thread;
use std::time::{Duration, Instant, SystemTime};

type Result<T> = std::result::Result<T, String>;

/// How long a command may run on once a request ended the run.
#[cfg(unix)]
const END_GRACE: Duration = Duration::from_secs(2);

/// How often a running command is looked at.
const POLL: Duration = Duration::from_millis(10);

#[derive(Debug)]
pub(crate) enum CommandResult {
    Completed {
        status: ExitStatus,
        /// How the command ended: its exit code, or the signal that killed it.
        ended: String,
        stdout: String,
        stderr: String,
    },
    TimedOut {
        stdout: String,
        stderr: String,
    },
}

/// Run `command` to its end, or end its process group at `timeout`.
pub(crate) fn run_command(command: &mut Command, timeout: Duration) -> Result<CommandResult> {
    let started = Instant::now();
    run_until(command, |_| started.elapsed() >= timeout)
}

/// Run `command`, send it `signal` once `after` has passed, and again `again`
/// later when that is set. End its process group `grace` after the last one.
#[cfg(unix)]
pub(crate) fn run_signalled(
    command: &mut Command,
    signal: i32,
    after: Duration,
    again: Option<Duration>,
    grace: Duration,
) -> Result<CommandResult> {
    let started = Instant::now();
    let mut moments = [Some(after), again.map(|again| after + again)]
        .into_iter()
        .flatten()
        .peekable();
    let limit = after + again.unwrap_or_default() + grace;
    run_until(command, |child| {
        if let Some(moment) = moments.next_if(|moment| *moment < started.elapsed() + POLL) {
            thread::sleep(moment.saturating_sub(started.elapsed()));
            let id = i32::try_from(child.id()).expect("a process ID fits an i32");
            // SAFETY: the unreaped child reserves its identity.
            unsafe { libc::kill(id, signal) };
        }
        started.elapsed() >= limit
    })
}

/// Run `command` like [`run_command`], but as if on a machine with no time for
/// it: for the time `held_back` it gets less than a millisecond at a time, and
/// then waits up to 150 ms. `random` picks both.
#[cfg(unix)]
pub(crate) fn run_starved(
    command: &mut Command,
    mut random: impl FnMut() -> f64,
    held_back: Duration,
    timeout: Duration,
) -> Result<CommandResult> {
    const TURN: Duration = Duration::from_micros(600);
    const WAIT: std::ops::Range<f64> = 0.020..0.150;
    let started = Instant::now();
    run_until(command, |child| {
        let group = -i32::try_from(child.id()).expect("a process ID fits an i32");
        // SAFETY: the unreaped child reserves its group's identity.
        let send = |signal| unsafe { libc::kill(group, signal) };
        send(libc::SIGCONT);
        if started.elapsed() < held_back {
            thread::sleep(TURN.mul_f64(random()));
            send(libc::SIGSTOP);
            let wait = WAIT.start + (WAIT.end - WAIT.start) * random();
            // The caller's own pause is part of the wait.
            thread::sleep(Duration::from_secs_f64(wait).saturating_sub(POLL));
        }
        started.elapsed() >= held_back + timeout
    })
}

fn run_until(command: &mut Command, expired: impl FnMut(&Child) -> bool) -> Result<CommandResult> {
    let output_dir =
        tempfile::tempdir().map_err(|err| format!("create command output directory: {err}"))?;
    let stdout_path = output_dir.path().join("stdout");
    let stderr_path = output_dir.path().join("stderr");
    let stdout_file = fs::File::create(&stdout_path)
        .map_err(|err| format!("create command stdout capture: {err}"))?;
    let stderr_file = fs::File::create(&stderr_path)
        .map_err(|err| format!("create command stderr capture: {err}"))?;
    command.stdout(Stdio::from(stdout_file));
    command.stderr(Stdio::from(stderr_file));
    let started = SystemTime::now();
    let status = supervise(command, expired)?;
    let stdout = read_capture(&stdout_path, "stdout")?;
    let stderr = read_capture(&stderr_path, "stderr")?;
    Ok(match status {
        Some(status) => CommandResult::Completed {
            status,
            ended: hew_testutil::exit::describe(status, command.get_program(), started),
            stdout,
            stderr,
        },
        None => CommandResult::TimedOut { stdout, stderr },
    })
}

/// Run `command` with its output going where this process's does. `None` says a
/// request ended it.
pub(crate) fn run_attached(command: &mut Command) -> Result<Option<ExitStatus>> {
    supervise(command, |_| false)
}

/// Run `command` in a process group of its own and answer how it ended, or
/// `None` once its group was ended.
fn supervise(
    command: &mut Command,
    mut expired: impl FnMut(&Child) -> bool,
) -> Result<Option<ExitStatus>> {
    command.stdin(Stdio::null());
    hew_testutil::own_process_group(command);
    let mut relay = requests::Relay::new();
    if requests::latest().is_some() {
        return Err("the run was interrupted".to_string());
    }
    let mut child = command
        .spawn()
        .map_err(|err| format!("start command: {err}"))?;
    loop {
        if let Some(status) = child
            .try_wait()
            .map_err(|err| format!("wait for command: {err}"))?
        {
            return Ok(Some(status));
        }
        // The unreaped child reserves its group's identity.
        if relay.pass_on(&child) || expired(&child) {
            hew_testutil::terminate_process_group(&mut child, "core-acceptance command")?;
            return Ok(None);
        }
        thread::sleep(POLL);
    }
}

fn read_capture(path: &Path, stream: &str) -> Result<String> {
    let bytes = fs::read(path)
        .map_err(|err| format!("read command {stream} capture {}: {err}", path.display()))?;
    String::from_utf8(bytes).map_err(|err| {
        format!(
            "read command {stream} capture {}: {err}; captured bytes: {}",
            path.display(),
            err.as_bytes().escape_ascii()
        )
    })
}

/// The requests that end a run. Windows delivers Ctrl-C to every process on
/// the console, so nothing is passed on there.
#[cfg(not(unix))]
pub(crate) mod requests {
    use std::process::Child;

    #[expect(
        clippy::unnecessary_wraps,
        reason = "shares the signature of the unix install, which can fail"
    )]
    pub(crate) fn install() -> super::Result<()> {
        Ok(())
    }

    pub(crate) fn latest() -> Option<i32> {
        None
    }

    pub(crate) fn end_by(_signal: i32) -> ! {
        unreachable!("no request is recorded on this platform")
    }

    pub(super) struct Relay;

    impl Relay {
        pub(super) fn new() -> Self {
            Self
        }

        #[expect(
            clippy::unused_self,
            reason = "shares the signature of the unix relay, which records what it passed on"
        )]
        pub(super) fn pass_on(&mut self, _child: &Child) -> bool {
            false
        }
    }
}

/// The requests that end a run, as signals.
#[cfg(unix)]
pub(crate) mod requests {
    use std::process::Child;
    use std::sync::atomic::{AtomicI32, AtomicUsize, Ordering};
    use std::time::Instant;

    const SIGNALS: [libc::c_int; 4] = [libc::SIGINT, libc::SIGTERM, libc::SIGHUP, libc::SIGQUIT];
    static ARRIVED: [AtomicUsize; 4] = [const { AtomicUsize::new(0) }; 4];
    static LATEST: AtomicI32 = AtomicI32::new(0);

    extern "C" fn record(signal: libc::c_int) {
        if let Some(slot) = SIGNALS.iter().position(|&known| known == signal) {
            LATEST.store(signal, Ordering::SeqCst);
            ARRIVED[slot].fetch_add(1, Ordering::SeqCst);
        }
    }

    fn arrived() -> [usize; 4] {
        std::array::from_fn(|slot| ARRIVED[slot].load(Ordering::SeqCst))
    }

    /// Record the requests from here on. One this process was started
    /// ignoring stays ignored.
    pub(crate) fn install() -> super::Result<()> {
        for signal in SIGNALS {
            // SAFETY: both actions are valid C structs, and the handler does
            // only lock-free atomic operations.
            let installed = unsafe {
                let mut action: libc::sigaction = std::mem::zeroed();
                libc::sigaction(signal, std::ptr::null(), &raw mut action) == 0
                    && (action.sa_sigaction == libc::SIG_IGN || {
                        action.sa_sigaction = record as *const () as libc::sighandler_t;
                        action.sa_flags = libc::SA_RESTART;
                        libc::sigaction(signal, &raw const action, std::ptr::null_mut()) == 0
                    })
            };
            if !installed {
                return Err(format!(
                    "install request handler: {}",
                    std::io::Error::last_os_error()
                ));
            }
        }
        Ok(())
    }

    /// The latest request, if one ended the run.
    pub(crate) fn latest() -> Option<i32> {
        match LATEST.load(Ordering::SeqCst) {
            0 => None,
            signal => Some(signal),
        }
    }

    /// End this process the way `signal` ends one, so its shell or `make`
    /// stops too.
    pub(crate) fn end_by(signal: i32) -> ! {
        // SAFETY: both calls act on this process's own disposition, and the
        // signal was one this process received.
        unsafe {
            libc::signal(signal, libc::SIG_DFL);
            libc::raise(signal);
        }
        std::process::exit(128 + signal)
    }

    /// What one command has been passed, and when it must be over.
    pub(super) struct Relay {
        passed: [usize; 4],
        end: Option<Instant>,
    }

    impl Relay {
        pub(super) fn new() -> Self {
            Self {
                passed: arrived(),
                end: None,
            }
        }

        /// Pass new requests on to the group `child` leads. Returns whether
        /// the group has had its time to act on the first one.
        pub(super) fn pass_on(&mut self, child: &Child) -> bool {
            let arrived = arrived();
            for (slot, signal) in SIGNALS.into_iter().enumerate() {
                for _ in self.passed[slot]..arrived[slot] {
                    // SAFETY: the unreaped child reserves the group's
                    // identity; a group that is already gone is no error.
                    unsafe { libc::killpg(child.id().cast_signed(), signal) };
                    self.end.get_or_insert(Instant::now() + super::END_GRACE);
                }
            }
            self.passed = arrived;
            self.end.is_some_and(|end| Instant::now() >= end)
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn unreadable_captures_are_environment_failures() {
        let directory = tempfile::tempdir().unwrap();
        let _ = read_capture(&directory.path().join("missing"), "stdout")
            .expect_err("a missing capture must not read as empty output");
    }

    #[cfg(unix)]
    #[test]
    fn a_starved_command_finishes_or_runs_out_of_time() {
        let held_back = Duration::from_millis(300);
        let run = |script, seconds| {
            let mut command = Command::new("sh");
            command.args(["-c", script]);
            run_starved(
                &mut command,
                || 0.5,
                held_back,
                Duration::from_secs(seconds),
            )
            .unwrap()
        };
        let started = Instant::now();
        let CommandResult::Completed { stdout, .. } = run("sleep 0.01; echo done", 60) else {
            panic!("the command must finish");
        };
        assert_eq!(stdout, "done\n");
        assert!(started.elapsed() > Duration::from_millis(85), "never held");
        assert!(matches!(
            run("exec sleep 600", 0),
            CommandResult::TimedOut { .. }
        ));
    }

    /// The descendant holds the FIFO's only write end, so its reader sees the
    /// end of file when the descendant is gone and not before.
    #[cfg(unix)]
    #[test]
    fn a_timeout_ends_what_the_command_started() {
        use std::io::Read as _;

        let directory = tempfile::tempdir().unwrap();
        let fifo = directory.path().join("held");
        let path = std::ffi::CString::new(fifo.to_str().unwrap()).unwrap();
        // SAFETY: the path is a valid NUL-terminated string.
        assert_eq!(unsafe { libc::mkfifo(path.as_ptr(), 0o600) }, 0);
        let (held, descendant) = std::sync::mpsc::channel();
        let reader = thread::spawn({
            let fifo = fifo.clone();
            move || {
                let mut fifo = fs::File::open(fifo).unwrap();
                fifo.read_exact(&mut [0]).unwrap();
                held.send(()).unwrap();
                fifo.read_to_end(&mut Vec::new()).unwrap()
            }
        });
        let mut command = Command::new("sh");
        command
            .args(["-c", "(printf x; exec sleep 600) >\"$0\" & wait"])
            .arg(&fifo);
        let result = run_until(&mut command, |_| descendant.try_recv().is_ok()).unwrap();
        assert!(matches!(result, CommandResult::TimedOut { .. }));
        assert_eq!(reader.join().unwrap(), 0);
    }
}
