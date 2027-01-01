//! Bounded child-process execution helpers for native Hew binaries.

use std::io::{ErrorKind, Read};
use std::path::{Path, PathBuf};
use std::process::{Child, ChildStderr, ChildStdout, Command, ExitStatus, Stdio};
use std::thread::JoinHandle;
use std::time::{Duration, Instant};

/// Per-stream capture cap for bounded child output.
///
/// Four MiB preserves useful diagnostics while preventing an infinite-output
/// child from growing the CLI or test process without bound before timeout.
const MAX_CAPTURED_OUTPUT_BYTES: usize = 4 * 1024 * 1024;
/// Bytes kept from the end of output past the cap: a timed-out child's last
/// words are its report of what held it open.
const CAPTURED_OUTPUT_TAIL_BYTES: usize = 64 * 1024;
const OUTPUT_READ_CHUNK_BYTES: usize = 8 * 1024;
const SPAWN_RETRY_TIMEOUT: Duration = Duration::from_secs(2);
const SPAWN_RETRY_INTERVAL: Duration = Duration::from_millis(10);

/// How long a timed-out Hew program has to answer the report request (SIGQUIT,
/// or Ctrl-Break on Windows) with what holds it open before its tree is
/// killed. The deadline has already expired, so this bounds only noticing and
/// writing the report, never program work; a program that exits on its own
/// ends the wait at once.
const REPORT_GRACE: Duration = Duration::from_secs(1);

/// How long to wait for end of output from a killed child when a process
/// outside the run may still hold its pipes: its own writes are already in
/// the pipe, so this only lets the reader take them.
const OUTPUT_SETTLE: Duration = Duration::from_millis(100);

/// The pause between two looks at a running child. Many programs end within a
/// few milliseconds, so the first pauses are short.
struct Pause(Duration);

impl Default for Pause {
    fn default() -> Self {
        Self(Duration::from_millis(1))
    }
}

impl Pause {
    const LONGEST: Duration = Duration::from_millis(10);

    fn sleep(&mut self) {
        std::thread::sleep(self.0);
        self.0 = (self.0 * 2).min(Self::LONGEST);
    }
}

/// Retry only the kernel spawn operation when temporary process-table pressure
/// reports `EAGAIN`/`WouldBlock`, or when the executable is still busy: a
/// process that another thread is starting holds this one's open files, and so
/// a program just written here, until it runs its own. The child command is never re-run after a
/// successful spawn, so program failures remain program failures.
fn spawn_with_retry(mut spawn: impl FnMut() -> std::io::Result<Child>) -> std::io::Result<Child> {
    let deadline = Instant::now() + SPAWN_RETRY_TIMEOUT;
    loop {
        match spawn() {
            Err(error)
                if matches!(
                    error.kind(),
                    ErrorKind::WouldBlock | ErrorKind::ExecutableFileBusy
                ) && Instant::now() < deadline =>
            {
                std::thread::sleep(SPAWN_RETRY_INTERVAL);
            }
            result => return result,
        }
    }
}

pub(crate) use hew_test_runner::runner::{format_timeout, BinaryRunOutcome};

/// Result of waiting for a child process under a timeout.
#[derive(Debug)]
pub(crate) enum ChildWaitOutcome {
    /// The run ended with the status the runner adopts: the program's own,
    /// or, when a termination request ended the run while a timed-out
    /// program was being asked for its report (or, on Windows, before the
    /// program started), a death by that request's signal (on Windows, the
    /// console interrupt status).
    Exited(ExitStatus),
    /// The child exceeded the timeout and was terminated.
    Timeout,
}

/// How a timed-out child should be terminated.
#[cfg(unix)]
#[derive(Clone, Copy, Debug)]
pub(crate) enum TimeoutKillTarget {
    /// Kill only the direct child process.
    Child,
    /// Kill the child's process group.
    ProcessGroup,
}

/// Child process wrapper that bundles platform-specific cleanup resources
/// required for reliable timeout termination.
///
/// On Unix the cleanup mechanism is `killpg(SIGKILL)` on the process group
/// created by `setpgid(0, 0)` in the child.  On Windows the child is spawned
/// suspended, assigned to a Job Object before any user code runs, then
/// resumed; `TerminateJobObject` therefore covers the entire process tree.
///
/// Use [`BoundedChild::spawn`] to create, then either:
/// - [`BoundedChild::wait_with_timeout`] for interactive runs (stdout/stderr
///   flow to the terminal; no pipe draining needed), or
/// - the [`run_command_captured`] helper for captured output.
pub(crate) struct BoundedChild {
    child: Child,
    /// A test hosted in an outer sandbox may inherit that sandbox's group.
    #[cfg(unix)]
    isolated_group: bool,
    /// Windows-only: Job Object that owns the child and all its descendants.
    /// `None` if job creation or assignment failed at spawn time.
    #[cfg(windows)]
    job: Option<windows_job::WindowsJob>,
    /// Windows-only: the child leads its own console process group, so a
    /// report request (Ctrl-Break) can be addressed to it alone. Such a child
    /// does not receive Ctrl-C, so only captured runs ask for it.
    #[cfg(windows)]
    console_group: bool,
}

impl BoundedChild {
    /// Spawn a process with the appropriate process-isolation setup for this
    /// platform and return it together with any cleanup resources.
    #[cfg(all(unix, test))]
    pub(crate) fn spawn(command: &mut Command) -> Result<Self, String> {
        Self::spawn_with_group(command, true, false)
    }

    #[cfg(unix)]
    fn spawn_with_group(
        command: &mut Command,
        isolated_group: bool,
        block_sigquit_across_exec: bool,
    ) -> Result<Self, String> {
        use std::os::unix::process::CommandExt;

        // The child dies with this process where the platform can arrange it,
        // so a runner killed outright (SIGKILL) leaves no program behind.
        #[cfg(any(target_os = "linux", target_os = "freebsd"))]
        {
            // SAFETY: getpid has no preconditions.
            let parent = unsafe { libc::getpid() };
            // SAFETY: `pre_exec` runs in the child between `fork` and `exec`
            // and calls only async-signal-safe functions.
            unsafe {
                command.pre_exec(move || die_with_parent(parent));
            }
        }

        if isolated_group {
            // SAFETY: `pre_exec` runs in the child process after `fork` and
            // before `exec`; it changes only that child's process group.
            unsafe {
                command.pre_exec(|| {
                    if libc::setpgid(0, 0) == 0 {
                        Ok(())
                    } else {
                        Err(std::io::Error::last_os_error())
                    }
                });
            }
        }

        if block_sigquit_across_exec {
            // SAFETY: `pre_exec` runs in the forked child before `exec` and
            // calls only async-signal-safe functions. Blocking `SIGQUIT` across
            // `exec` keeps a short-timeout report request pending until
            // `hew-runtime` installs its handler and unblocks it, rather than
            // terminating the child with `SIG_DFL` during startup.
            unsafe {
                command.pre_exec(|| {
                    let mut set: libc::sigset_t = std::mem::zeroed();
                    libc::sigemptyset(&raw mut set);
                    libc::sigaddset(&raw mut set, libc::SIGQUIT);
                    libc::sigprocmask(libc::SIG_BLOCK, &raw const set, std::ptr::null_mut());
                    Ok(())
                });
            }
        }

        let child = spawn_with_retry(|| command.spawn())
            .map_err(|e| format!("cannot spawn child process: {e}"))?;
        Ok(Self {
            child,
            isolated_group,
        })
    }

    /// Spawn the child suspended, assign it to a Job Object, then resume it.
    ///
    /// The child is created with `CREATE_SUSPENDED` so no user code runs — and
    /// therefore no grandchildren can be spawned — before `AssignProcessToJobObject`
    /// completes.  Once the child is in the job every process it subsequently
    /// creates is auto-enrolled, guaranteeing `TerminateJobObject` covers the
    /// whole tree even if the root exits before the timeout fires.
    ///
    /// Failure modes and fallbacks:
    /// - Job creation fails → spawn normally (no suspend), `job = None`,
    ///   timeout falls back to `taskkill /T /F`.
    /// - Spawn suspended fails → propagate error.
    /// - Assignment fails → resume (mandatory), `job = None`, taskkill fallback.
    /// - Resume fails → kill the orphaned suspended process, propagate error.
    #[cfg(windows)]
    fn spawn_with_console_group(
        command: &mut Command,
        console_group: bool,
    ) -> Result<Self, String> {
        use std::os::windows::process::CommandExt;

        const CREATE_SUSPENDED: u32 = 0x0000_0004;
        const CREATE_NEW_PROCESS_GROUP: u32 = 0x0000_0200;
        let group_flag = if console_group {
            CREATE_NEW_PROCESS_GROUP
        } else {
            0
        };

        match windows_job::WindowsJob::new() {
            Err(_) => {
                // Job creation failed: spawn normally and rely on taskkill fallback.
                command.creation_flags(group_flag);
                let child = spawn_with_retry(|| command.spawn())
                    .map_err(|e| format!("cannot spawn child process: {e}"))?;
                Ok(Self {
                    child,
                    job: None,
                    console_group,
                })
            }
            Ok(job) => {
                // Spawn suspended: the child holds no locks and has spawned no
                // descendants, so the assignment window is truly race-free.
                command.creation_flags(CREATE_SUSPENDED | group_flag);
                let mut child = spawn_with_retry(|| command.spawn())
                    .map_err(|e| format!("cannot spawn child process: {e}"))?;

                // Assign while suspended — this is the race-free moment.
                let job = match job.assign(&child) {
                    Ok(()) => Some(job),
                    Err(_) => None, // assignment failed; taskkill fallback
                };

                // Resume. If this fails the process is permanently stuck.
                if let Err(e) = windows_job::resume_child_process(&child) {
                    let _ = child.kill();
                    let _ = child.wait();
                    return Err(format!("cannot resume suspended child process: {e}"));
                }

                Ok(Self {
                    child,
                    job,
                    console_group,
                })
            }
        }
    }

    #[cfg(not(any(unix, windows)))]
    pub(crate) fn spawn(command: &mut Command) -> Result<Self, String> {
        let child = spawn_with_retry(|| command.spawn())
            .map_err(|e| format!("cannot spawn child process: {e}"))?;
        Ok(Self { child })
    }

    /// Kill the entire process tree and reap the root child.
    ///
    /// Returns `true` iff every process that could hold a pipe write-end has
    /// been provably terminated so that drain threads can be safely joined.
    #[cfg(unix)]
    fn terminate_process_group(&mut self) -> Result<bool, String> {
        let target = if self.isolated_group {
            TimeoutKillTarget::ProcessGroup
        } else {
            TimeoutKillTarget::Child
        };
        let tree_killed = kill_timed_out_child(&mut self.child, target)?;
        self.child
            .wait()
            .map_err(|e| format!("cannot reap timed-out child process: {e}"))?;
        Ok(tree_killed)
    }

    /// Kill via Job Object (primary) or `taskkill /T /F` (fallback).
    ///
    /// The Job Object path terminates the entire tree by ownership, not by
    /// PID lookup, so it is race-free with respect to the root child exiting.
    /// After `TerminateJobObject` returns the kernel has already closed the
    /// process handle tables for every process in the job, guaranteeing that
    /// all pipe write-end handles are released before we join drain threads.
    #[cfg(windows)]
    fn terminate_process_group(&mut self) -> Result<bool, String> {
        if let Some(job) = self.job.as_ref() {
            job.terminate()?;
            // Reap the root child. It may have already exited on its own
            // (that is the scenario where the Job Object path is essential
            // — the root is gone but descendants may still be alive).
            self.child
                .wait()
                .map_err(|e| format!("cannot reap timed-out child process: {e}"))?;
            Ok(true)
        } else {
            // Job assignment failed at spawn time; fall back to taskkill.
            // Only exit 0 counts as proof of tree termination.
            let tree_killed = windows_kill_taskkill(&mut self.child)?;
            self.child
                .wait()
                .map_err(|e| format!("cannot reap timed-out child process: {e}"))?;
            Ok(tree_killed)
        }
    }

    #[cfg(not(any(unix, windows)))]
    fn terminate_process_group(&mut self) -> Result<bool, String> {
        kill_child_only(&mut self.child)?;
        self.child
            .wait()
            .map_err(|e| format!("cannot reap timed-out child process: {e}"))?;
        Ok(false)
    }

    /// Ask the program what holds it open: SIGQUIT to the program itself (not
    /// its group, whose other members may not handle it), or Ctrl-Break to
    /// its own console group on Windows. Returns whether the request was
    /// delivered.
    #[cfg(unix)]
    fn request_report(&self) -> bool {
        // SAFETY: the unreaped child reserves this identity.
        unsafe { libc::kill(self.child.id().cast_signed(), libc::SIGQUIT) == 0 }
    }

    #[cfg(windows)]
    fn request_report(&self) -> bool {
        use windows_sys::Win32::System::Console::{GenerateConsoleCtrlEvent, CTRL_BREAK_EVENT};
        // SAFETY: addresses only the console group this child leads.
        self.console_group
            && unsafe { GenerateConsoleCtrlEvent(CTRL_BREAK_EVENT, self.child.id()) != 0 }
    }

    #[cfg(not(any(unix, windows)))]
    fn request_report(&self) -> bool {
        false
    }

    /// Whether the child has exited, without reaping it on Unix: the group
    /// identity stays reserved until descendant cleanup is complete.
    #[cfg(unix)]
    #[allow(
        clippy::useless_conversion,
        reason = "FreeBSD uses i64 for id_t; other Unix targets use u32"
    )]
    fn has_exited(&self) -> Result<bool, String> {
        loop {
            // SAFETY: the zeroed siginfo is an output buffer, and this Child
            // owns the PID being inspected. WNOHANG never blocks, and WNOWAIT
            // retains the wait status for the eventual reap.
            let mut info: libc::siginfo_t = unsafe { std::mem::zeroed() };
            // SAFETY: inspect only the owned child, retaining its wait status.
            let result = unsafe {
                libc::waitid(
                    libc::P_PID,
                    self.child.id().into(),
                    &raw mut info,
                    libc::WEXITED | libc::WNOHANG | libc::WNOWAIT,
                )
            };
            if result == 0 {
                return Ok(info.si_signo != 0);
            }
            let error = std::io::Error::last_os_error();
            if error.kind() != ErrorKind::Interrupted {
                return Err(format!("cannot poll child process: {error}"));
            }
        }
    }

    #[cfg(not(unix))]
    fn has_exited(&mut self) -> Result<bool, String> {
        self.child
            .try_wait()
            .map(|status| status.is_some())
            .map_err(|e| format!("cannot poll child process: {e}"))
    }

    /// Ask the program what holds it open and give it `grace` to answer (it
    /// may exit instead). `interrupted` is polled meanwhile; a termination
    /// request it returns ends the wait at once and is returned.
    fn await_report(
        &mut self,
        grace: Duration,
        mut interrupted: impl FnMut() -> Result<Option<i32>, String>,
    ) -> Result<Option<i32>, String> {
        if !self.request_report() {
            return Ok(None);
        }
        let asked = Instant::now();
        while !self.has_exited()? && asked.elapsed() < grace {
            if let Some(signal) = interrupted()? {
                return Ok(Some(signal));
            }
            std::thread::sleep(Duration::from_millis(10));
        }
        Ok(None)
    }

    /// End a child whose deadline has passed. With a `report` grace, first ask
    /// it what holds it open ([`Self::await_report`]); then terminate the
    /// tree and reap the child. Whatever the child did after the request, the
    /// run timed out.
    ///
    /// Returns `true` iff every process that could hold an output pipe has
    /// been terminated, as [`Self::terminate_process_group`] does.
    fn expire(&mut self, report: Option<Duration>) -> Result<bool, String> {
        if let Some(grace) = report {
            self.await_report(grace, || Ok(None))?;
        }
        self.terminate_process_group()
    }

    /// Wait up to `timeout` for the child to exit, ending it as
    /// [`Self::expire`] does with `report` if the deadline is reached.
    ///
    /// Unlike [`run_command_captured`], this method does not capture
    /// stdout/stderr — they flow to the terminal as-is, the report included.
    pub(crate) fn wait_with_timeout(
        &mut self,
        timeout: Duration,
        report: Option<Duration>,
    ) -> Result<ChildWaitOutcome, String> {
        let start = Instant::now();
        let _wait = BoundedWait::begin();
        let mut pause = Pause::default();
        loop {
            match self.child.try_wait() {
                Ok(Some(status)) => return Ok(ChildWaitOutcome::Exited(status)),
                Ok(None) => {
                    BoundedWait::end_if_interrupted(self);
                    if start.elapsed() > timeout {
                        self.expire(report)?;
                        return Ok(ChildWaitOutcome::Timeout);
                    }
                    pause.sleep();
                }
                Err(e) => return Err(format!("cannot poll child process: {e}")),
            }
        }
    }

    /// Watch replacement must also stop a program that handles or ignores
    /// termination signals. Keep the runner alive to remove its own build.
    #[cfg(any(unix, windows))]
    fn watch_replacement(
        &mut self,
        marker: Option<&Path>,
    ) -> Result<Option<ChildWaitOutcome>, String> {
        if marker.is_some_and(|path| !path.exists()) {
            self.terminate_process_group()?;
            // Child caches the status after the group cleanup reaps it.
            let status = self.child.wait().map_err(|error| error.to_string())?;
            return Ok(Some(ChildWaitOutcome::Exited(status)));
        }
        Ok(None)
    }

    /// Wait for an interactive run as the program itself would end, however
    /// long its shutdown takes. Every request is passed on and the program
    /// decides what it means, as it would without a runner: a Hew program
    /// stops on the first termination request and ends at once on the
    /// second, while one that subscribes to them keeps running. Report
    /// requests (SIGQUIT) never end a run.
    ///
    /// Past the deadline the program is asked for its report; a termination
    /// request that arrives then ends the run now, by that signal.
    #[cfg(unix)]
    fn wait_for_run(
        &mut self,
        timeout: Option<Duration>,
        report: Option<Duration>,
        signals: &crate::signal::RunSignals,
    ) -> Result<ChildWaitOutcome, String> {
        use std::os::unix::process::ExitStatusExt;

        let started = Instant::now();
        let pid = self.child.id().cast_signed();
        let isolated = self.isolated_group;
        let mut stopping = false;
        let marker = std::env::var_os(crate::watch::RUN_MARKER).map(std::path::PathBuf::from);
        let mut pause = Pause::default();
        loop {
            if let Some(end) = self.watch_replacement(marker.as_deref())? {
                return Ok(end);
            }
            let requests = signals.take();
            pass_on(requests, pid, isolated)?;
            stopping |= requests.termination().is_some();
            if self.has_exited()? {
                // A stopped run also cleans descendants that outlive the
                // leader's own shutdown.
                if stopping {
                    self.terminate_process_group()?;
                }
                return self
                    .child
                    .wait()
                    .map(ChildWaitOutcome::Exited)
                    .map_err(|e| format!("cannot reap child process: {e}"));
            }
            if timeout.is_some_and(|limit| started.elapsed() >= limit) {
                let interrupted = match report {
                    Some(grace) => self.await_report(grace, || {
                        let requests = signals.take();
                        if requests.termination().is_none() {
                            pass_on(requests, pid, isolated)?;
                        }
                        Ok(requests.termination())
                    })?,
                    None => None,
                };
                // Clean the group before reaping its leader so the group ID
                // still belongs to this run.
                self.terminate_process_group()?;
                return Ok(match interrupted.or_else(|| signals.take().termination()) {
                    Some(signal) => ChildWaitOutcome::Exited(ExitStatus::from_raw(signal)),
                    None => ChildWaitOutcome::Timeout,
                });
            }
            pause.sleep();
        }
    }

    /// Windows counterpart of the Unix run wait. The console delivers Ctrl-C
    /// and Ctrl-Break to the program as well as to this runner, so each is
    /// the program's to act on, and the runner waits for it to end.
    #[cfg(windows)]
    fn wait_for_console_run(
        &mut self,
        timeout: Option<Duration>,
    ) -> Result<ChildWaitOutcome, String> {
        let started = Instant::now();
        let marker = std::env::var_os(crate::watch::RUN_MARKER).map(std::path::PathBuf::from);
        let mut pause = Pause::default();
        loop {
            if let Some(end) = self.watch_replacement(marker.as_deref())? {
                return Ok(end);
            }
            // The program has these events too; they are not pending for the
            // runner.
            CONSOLE_INTERRUPTS.store(0, std::sync::atomic::Ordering::SeqCst);
            CONSOLE_BREAKS.store(0, std::sync::atomic::Ordering::SeqCst);
            if let Some(status) = self
                .child
                .try_wait()
                .map_err(|e| format!("cannot poll child process: {e}"))?
            {
                return Ok(ChildWaitOutcome::Exited(status));
            }
            if timeout.is_some_and(|limit| started.elapsed() >= limit) {
                // The program shares this console group, which Ctrl-Break
                // cannot address alone, so there is no report to ask for.
                self.expire(None)?;
                return Ok(ChildWaitOutcome::Timeout);
            }
            pause.sleep();
        }
    }
}

/// Pass a run's requests on to its program. An isolated group hears nothing
/// from the terminal, so every request goes to the whole group. A program
/// sharing this process's group (a terminal session) already received the
/// terminal's SIGINT, SIGQUIT and SIGHUP itself; passing them on would deliver
/// each twice. Only SIGTERM, which is addressed to this process alone, is
/// passed on.
#[cfg(unix)]
fn pass_on(requests: crate::signal::Requests, pid: i32, isolated: bool) -> Result<(), String> {
    if isolated {
        for _ in 0..requests.quits {
            forward_signal(-pid, libc::SIGQUIT)?;
        }
    }
    for (signal, count) in requests.each_termination() {
        if isolated || signal == libc::SIGTERM {
            let target = if isolated { -pid } else { pid };
            for _ in 0..count {
                forward_signal(target, signal)?;
            }
        }
    }
    Ok(())
}

/// Another `hew` that a watch runs. It answers requests as it would without
/// the watch, which passes on those that reach the watch alone.
pub(crate) struct WatchedRunner {
    child: BoundedChild,
}

impl WatchedRunner {
    pub(crate) fn spawn(command: &mut Command) -> Result<Self, String> {
        // Only a terminal's foreground group hears the terminal itself.
        spawn_test_child(command, in_terminal_foreground(), false).map(|child| Self { child })
    }

    pub(crate) fn try_wait(&mut self) -> std::io::Result<Option<ExitStatus>> {
        self.child.child.try_wait()
    }

    pub(crate) fn wait(&mut self) -> std::io::Result<ExitStatus> {
        self.child.child.wait()
    }

    /// Pass on the requests that arrived since the last call. Returns whether
    /// one asks the program to end. A request for a report is the program's
    /// alone.
    #[cfg_attr(
        not(unix),
        expect(
            clippy::unused_self,
            clippy::unnecessary_wraps,
            reason = "only Unix passes requests on to the child, which can fail"
        )
    )]
    pub(crate) fn relay_requests(&self) -> Result<bool, String> {
        #[cfg(unix)]
        {
            let requests = crate::signal::take_requests();
            pass_on(
                requests,
                self.child.child.id().cast_signed(),
                self.child.isolated_group,
            )?;
            Ok(requests.termination().is_some())
        }
        #[cfg(windows)]
        {
            use std::sync::atomic::Ordering;
            // The console delivers each event to the runner as well.
            CONSOLE_BREAKS.store(0, Ordering::SeqCst);
            Ok(CONSOLE_INTERRUPTS.swap(0, Ordering::SeqCst) > 0)
        }
        #[cfg(not(any(unix, windows)))]
        {
            Ok(false)
        }
    }

    /// Whether a runner that ended this way was ended by a request for a
    /// report: it had no program to pass it on to yet.
    pub(crate) fn ended_by_report_request(status: ExitStatus) -> bool {
        #[cfg(unix)]
        {
            terminating_signal(status) == Some(libc::SIGQUIT)
        }
        #[cfg(windows)]
        {
            status.code() == Some(STATUS_CONTROL_C_EXIT.cast_signed())
        }
        #[cfg(not(any(unix, windows)))]
        {
            let _ = status;
            false
        }
    }
}

/// Send `signal` to `target` (a PID, or a negated group ID) owned by a run.
/// A target that is already gone has nothing left to tell.
#[cfg(unix)]
fn forward_signal(target: i32, signal: i32) -> Result<(), String> {
    // SAFETY: the unreaped child reserves this identity. A negative target
    // selects only its isolated group; an inherited group is never signalled
    // as a whole.
    if unsafe { libc::kill(target, signal) } == 0 {
        return Ok(());
    }
    let error = std::io::Error::last_os_error();
    if error.raw_os_error() == Some(libc::ESRCH) {
        Ok(())
    } else {
        Err(format!("cannot forward signal to child process: {error}"))
    }
}

/// While installed, console Ctrl-C and Ctrl-Break leave this process running:
/// the console delivers them to the program too, which decides what they
/// mean, and the runner then waits for it and cleans up. Removed on drop, and
/// a handler, unlike an ignored disposition, is not inherited by children.
#[cfg(windows)]
pub(crate) struct ConsoleInterrupts;

#[cfg(windows)]
impl ConsoleInterrupts {
    pub(crate) fn install() -> Self {
        // SAFETY: registers a handler with the signature the console expects.
        unsafe {
            windows_sys::Win32::System::Console::SetConsoleCtrlHandler(
                Some(outlive_console_interrupt),
                1,
            );
        }
        Self
    }

    /// Whether a Ctrl-C arrived since this was last asked.
    #[expect(clippy::unused_self, reason = "counting them requires the handler")]
    pub(crate) fn take(&self) -> bool {
        CONSOLE_INTERRUPTS.swap(0, std::sync::atomic::Ordering::SeqCst) > 0
    }
}

#[cfg(windows)]
impl Drop for ConsoleInterrupts {
    fn drop(&mut self) {
        // SAFETY: removes the handler `install` registered.
        unsafe {
            windows_sys::Win32::System::Console::SetConsoleCtrlHandler(
                Some(outlive_console_interrupt),
                0,
            );
        }
    }
}

/// Whether this process is in the foreground process group of the terminal
/// on any of its standard streams: what a program it runs must share to use
/// that terminal. Always false where there are no process groups.
pub(crate) fn in_terminal_foreground() -> bool {
    #[cfg(unix)]
    {
        // SAFETY: getpgrp only queries this process.
        let group = unsafe { libc::getpgrp() };
        (0..3).any(|fd| {
            // SAFETY: tcgetpgrp only queries the descriptor; one that is not
            // a terminal reports -1.
            unsafe { libc::tcgetpgrp(fd) == group }
        })
    }
    #[cfg(not(unix))]
    {
        false
    }
}

/// Console Ctrl-C and Ctrl-Break events not yet taken, counted by the
/// console handler. A run counts Ctrl-C; Ctrl-Break asks the program for its
/// report and never ends a run. A temporary build's watcher takes either.
#[cfg(windows)]
static CONSOLE_INTERRUPTS: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);
#[cfg(windows)]
static CONSOLE_BREAKS: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);

/// How a console interrupt ends a process on Windows.
#[cfg(windows)]
const STATUS_CONTROL_C_EXIT: u32 = 0xC000_013A;

#[cfg(windows)]
unsafe extern "system" fn outlive_console_interrupt(kind: u32) -> i32 {
    use std::sync::atomic::Ordering;
    use windows_sys::Win32::System::Console::{CTRL_BREAK_EVENT, CTRL_C_EVENT};
    if kind == CTRL_C_EVENT {
        CONSOLE_INTERRUPTS.fetch_add(1, Ordering::SeqCst);
    } else if kind == CTRL_BREAK_EVENT {
        CONSOLE_BREAKS.fetch_add(1, Ordering::SeqCst);
    }
    i32::from(kind == CTRL_C_EVENT || kind == CTRL_BREAK_EVENT)
}

/// How a runner a pending interrupt or termination request stops must end, if
/// one arrived: by that signal on Unix, and with `STATUS_CONTROL_C_EXIT`, as
/// a console interrupt ends a process, on Windows.
pub(crate) fn take_pending_interrupt() -> Option<ProgramEnd> {
    #[cfg(unix)]
    {
        crate::signal::take_pending().map(ProgramEnd::Signalled)
    }
    #[cfg(windows)]
    {
        use std::sync::atomic::Ordering;
        let interrupts = CONSOLE_INTERRUPTS.swap(0, Ordering::SeqCst);
        let breaks = CONSOLE_BREAKS.swap(0, Ordering::SeqCst);
        (interrupts + breaks > 0).then_some(ProgramEnd::Exited(STATUS_CONTROL_C_EXIT.cast_signed()))
    }
    #[cfg(not(any(unix, windows)))]
    {
        None
    }
}

/// End this process at once as `end` describes, without running exit
/// handlers: a compile may be in progress on another thread.
pub(crate) fn end_immediately(end: ProgramEnd) -> ! {
    use std::io::Write as _;
    let _ = std::io::stderr().flush();
    await_interrupted_children();
    crate::owned_temp::remove_for_exit();
    match end {
        #[cfg(unix)]
        ProgramEnd::Signalled(signal) => die_by_signal(signal),
        #[cfg(unix)]
        ProgramEnd::Exited(code) => {
            // SAFETY: `_exit` ends the process without touching shared state.
            unsafe { libc::_exit(code) }
        }
        #[cfg(windows)]
        ProgramEnd::Exited(code) | ProgramEnd::Signalled(code) => {
            // SAFETY: terminating the current process with an exit code.
            unsafe {
                use windows_sys::Win32::System::Threading::{GetCurrentProcess, TerminateProcess};
                TerminateProcess(GetCurrentProcess(), code.cast_unsigned());
            }
            std::process::abort()
        }
        #[cfg(not(any(unix, windows)))]
        ProgramEnd::Exited(code) | ProgramEnd::Signalled(code) => std::process::exit(code),
    }
}

/// Children in the bounded waits, which end them when an interrupt ends this
/// process: no other platform than Linux and `FreeBSD` does that itself.
static BOUNDED_WAITS: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);

/// Counts one bounded wait while its child runs.
struct BoundedWait;

impl BoundedWait {
    fn begin() -> Self {
        BOUNDED_WAITS.fetch_add(1, std::sync::atomic::Ordering::SeqCst);
        Self
    }

    /// End `child` and then this process when an interrupt arrived during a
    /// command that works in [`crate::owned_temp`] directories. Any other
    /// ends through the watcher that removes its one directory.
    fn end_if_interrupted(child: &mut BoundedChild) {
        if !crate::owned_temp::in_use() {
            return;
        }
        let Some(end) = pending_build_interrupt() else {
            return;
        };
        let _ = child.terminate_process_group();
        BOUNDED_WAITS.fetch_sub(1, std::sync::atomic::Ordering::SeqCst);
        end_immediately(end);
    }
}

impl Drop for BoundedWait {
    fn drop(&mut self) {
        BOUNDED_WAITS.fetch_sub(1, std::sync::atomic::Ordering::SeqCst);
    }
}

/// Give the bounded waits time to end their children. One that is already
/// asking a timed-out child for its report can take longer than this allows.
fn await_interrupted_children() {
    let deadline = Instant::now() + Duration::from_secs(2);
    while BOUNDED_WAITS.load(std::sync::atomic::Ordering::SeqCst) > 0 && Instant::now() < deadline {
        std::thread::sleep(Duration::from_millis(5));
    }
}

/// The directories of the builds in progress, which an interrupt removes
/// before it ends the process.
static WATCHED_BUILDS: std::sync::Mutex<Vec<PathBuf>> = std::sync::Mutex::new(Vec::new());

fn watched_builds() -> std::sync::MutexGuard<'static, Vec<PathBuf>> {
    WATCHED_BUILDS
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner)
}

/// Whether an interrupt removes a directory that some build writes into.
pub(crate) fn build_interrupts_watched() -> bool {
    !watched_builds().is_empty() || crate::owned_temp::in_use()
}

/// Whether an interrupt already removes `directory`, because it lies in the
/// directory of a build in progress, as the compile of `hew run` does, or in
/// one of [`crate::owned_temp`]'s.
pub(crate) fn interrupt_removes(directory: &Path) -> bool {
    if !build_interrupts_watched() {
        return false;
    }
    let Ok(directory) = directory.canonicalize() else {
        return false;
    };
    crate::owned_temp::contains(&directory)
        || watched_builds()
            .iter()
            .any(|build| directory.starts_with(build))
}

/// Create the directory a build writes its output into, if it is missing. An
/// interrupt keeps these locks from its removal of the builds until the
/// process ends, so a compile that is still running can't bring one back.
pub(crate) fn create_build_parent(directory: &Path) -> std::io::Result<()> {
    let _builds = watched_builds();
    let _owned = crate::owned_temp::owned();
    std::fs::create_dir_all(directory)
}

/// End the process for an interrupt, removing every build in progress. The
/// lock is never released, so no other build can begin or end meanwhile.
fn end_builds(end: ProgramEnd) -> ! {
    let builds = watched_builds();
    for build in &*builds {
        // Another thread may still be writing into it.
        for _ in 0..5 {
            if std::fs::remove_dir_all(build).is_ok() || !build.exists() {
                break;
            }
        }
    }
    end_immediately(end)
}

/// Leave the request visible until the build directory has been removed.
/// Either the watcher or the compiling thread may notice it first.
pub(crate) fn pending_build_interrupt() -> Option<ProgramEnd> {
    #[cfg(unix)]
    {
        crate::signal::pending().map(ProgramEnd::Signalled)
    }
    #[cfg(windows)]
    {
        use std::sync::atomic::Ordering;
        (CONSOLE_INTERRUPTS.load(Ordering::SeqCst) > 0 || CONSOLE_BREAKS.load(Ordering::SeqCst) > 0)
            .then_some(ProgramEnd::Exited(STATUS_CONTROL_C_EXIT.cast_signed()))
    }
    #[cfg(not(any(unix, windows)))]
    {
        None
    }
}

/// Armed signal/console handlers for a temporary build whose directory has not
/// been created yet.
///
/// Call [`BuildInterrupts::arm`] before creating the temporary directory and
/// [`Self::watch`] immediately afterwards so an interrupt arriving during
/// directory creation cannot hit the default disposition and leak the
/// directory.
pub(crate) struct ArmedBuildInterrupts {
    #[cfg(unix)]
    signals: Option<crate::signal::RunSignals>,
    #[cfg(windows)]
    console: ConsoleInterrupts,
}

impl ArmedBuildInterrupts {
    /// Begin watching `directory` for interrupts during the compile.
    ///
    /// Checks for any interrupt that arrived after [`BuildInterrupts::arm`]
    /// (including while the directory was being created) immediately so the
    /// directory is removed and the runner ends at once instead of waiting for
    /// the watcher thread to start.
    pub(crate) fn watch(self, directory: &Path) -> BuildInterrupts {
        self.watch_until_end(Some(directory.to_path_buf()))
    }

    /// Begin watching for interrupts while threads of this command build and
    /// run in [`crate::owned_temp`] directories.
    pub(crate) fn watch_owned(self) -> BuildInterrupts {
        self.watch_until_end(None)
    }

    fn watch_until_end(self, directory: Option<PathBuf>) -> BuildInterrupts {
        if let Some(end) = take_pending_interrupt() {
            if let Some(directory) = &directory {
                let _ = std::fs::remove_dir_all(directory);
            }
            end_immediately(end);
        }
        let directory = directory.map(|directory| directory.canonicalize().unwrap_or(directory));
        watched_builds().extend(directory.clone());
        let stop = std::sync::Arc::new(std::sync::atomic::AtomicBool::new(false));
        let watcher = {
            let stop = std::sync::Arc::clone(&stop);
            std::thread::Builder::new()
                .name("hew-build-interrupts".into())
                .spawn(move || {
                    #[cfg(all(test, unix))]
                    if tests::interrupt_before_first_poll() {
                        return;
                    }
                    while !stop.load(std::sync::atomic::Ordering::SeqCst) {
                        if let Some(end) = pending_build_interrupt() {
                            end_builds(end);
                        }
                        std::thread::sleep(Duration::from_millis(20));
                    }
                })
                .ok()
        };
        BuildInterrupts {
            directory,
            stop,
            watcher,
            #[cfg(unix)]
            _signals: self.signals,
            #[cfg(windows)]
            _console: self.console,
        }
    }
}

/// Interrupts and termination requests while a runner owns a temporary build.
///
/// While the build compiles, a request removes the build directory and ends
/// the runner at once, by the same signal, rather than leaving the directory
/// behind (the default disposition) or making Ctrl-C wait for a slow compile. Once the build is
/// done ([`BuildInterrupts::finish`]) the dispositions stay installed and
/// requests stay pending, so nothing reverts to the default before the run
/// of the program, whose own wait loop takes them, begins.
pub(crate) struct BuildInterrupts {
    /// Absent for a run in [`crate::owned_temp`] directories.
    directory: Option<PathBuf>,
    stop: std::sync::Arc<std::sync::atomic::AtomicBool>,
    watcher: Option<JoinHandle<()>>,
    #[cfg(unix)]
    _signals: Option<crate::signal::RunSignals>,
    #[cfg(windows)]
    _console: ConsoleInterrupts,
}

impl BuildInterrupts {
    /// Install the runner's interrupt handlers before the temporary build
    /// directory is created.
    pub(crate) fn arm() -> ArmedBuildInterrupts {
        #[cfg(unix)]
        let signals = crate::signal::RunSignals::install().ok();
        Self::arm_with(
            #[cfg(unix)]
            signals,
        )
    }

    /// As [`Self::arm`], for a run of tests: one started with a request
    /// ignored, as `nohup` starts it, goes on ignoring it.
    pub(crate) fn arm_for_tests() -> ArmedBuildInterrupts {
        #[cfg(unix)]
        let signals = crate::signal::RunSignals::install_unless_ignored().ok();
        Self::arm_with(
            #[cfg(unix)]
            signals,
        )
    }

    fn arm_with(#[cfg(unix)] signals: Option<crate::signal::RunSignals>) -> ArmedBuildInterrupts {
        #[cfg(windows)]
        let console = ConsoleInterrupts::install();
        ArmedBuildInterrupts {
            #[cfg(unix)]
            signals,
            #[cfg(windows)]
            console,
        }
    }

    /// The build is complete: stop watching, keeping the dispositions.
    pub(crate) fn finish(&mut self) {
        if self.stop.swap(true, std::sync::atomic::Ordering::SeqCst) {
            return;
        }
        if let Some(watcher) = self.watcher.take() {
            let _ = watcher.join();
        }
        let mut builds = watched_builds();
        if let Some(index) = builds
            .iter()
            .position(|build| Some(build) == self.directory.as_ref())
        {
            builds.swap_remove(index);
        }
    }
}

impl Drop for BuildInterrupts {
    fn drop(&mut self) {
        // An explicit finish hands pending requests to the program's runner.
        // Otherwise the owner has just removed the build directory. Check
        // once more after joining, before the handlers go away.
        if self.stop.load(std::sync::atomic::Ordering::SeqCst) {
            return;
        }
        self.finish();
        if let Some(end) = take_pending_interrupt() {
            end_builds(end);
        }
    }
}

/// A helper process that takes requests on its standard input and answers on
/// its standard output. Dropping it kills its process tree.
pub(crate) struct ServingChild(BoundedChild);

impl ServingChild {
    pub(crate) fn spawn(
        command: &mut Command,
    ) -> Result<(Self, std::process::ChildStdin, ChildStdout), String> {
        command.stdin(Stdio::piped()).stdout(Stdio::piped());
        let mut child = spawn_test_child(command, false, false)?;
        let pipes = child.child.stdin.take().zip(child.child.stdout.take());
        let (input, output) = pipes.ok_or("the child's pipes are missing")?;
        Ok((Self(child), input, output))
    }

    /// How the child ended, or was made to once `grace` was over.
    pub(crate) fn end(mut self, grace: Duration) -> String {
        match self.0.wait_with_timeout(grace, None) {
            Ok(ChildWaitOutcome::Exited(status)) => status.to_string(),
            Ok(ChildWaitOutcome::Timeout) => "stopped".to_string(),
            Err(error) => error,
        }
    }
}

/// Everything a finished command wrote, and its status unless it was still
/// running at the deadline and was killed.
pub(crate) struct Finished {
    pub(crate) status: Option<ExitStatus>,
    pub(crate) stdout: Vec<u8>,
    pub(crate) stderr: Vec<u8>,
}

/// Run `command` without input, keeping all of its output.
pub(crate) fn run_to_end(
    command: &mut Command,
    timeout: Option<Duration>,
) -> Result<Finished, String> {
    fn read_all(mut stream: impl Read + Send + 'static) -> JoinHandle<Vec<u8>> {
        std::thread::spawn(move || {
            let mut bytes = Vec::new();
            // A pipe that breaks has no more to give.
            let _ = stream.read_to_end(&mut bytes);
            bytes
        })
    }
    command
        .stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped());
    let mut bounded = spawn_test_child(command, false, false)?;
    let pipes = bounded.child.stdout.take().zip(bounded.child.stderr.take());
    let (stdout, stderr) = pipes.ok_or("the child's pipes are missing")?;
    let (stdout, stderr) = (read_all(stdout), read_all(stderr));
    let status = match timeout {
        None => Some(bounded.child.wait().map_err(|error| error.to_string())?),
        Some(timeout) => match bounded.wait_with_timeout(timeout, None)? {
            ChildWaitOutcome::Exited(status) => Some(status),
            ChildWaitOutcome::Timeout => None,
        },
    };
    Ok(Finished {
        status,
        stdout: stdout.join().unwrap_or_default(),
        stderr: stderr.join().unwrap_or_default(),
    })
}

/// A program that `hew observe` starts and follows. Dropping it kills its
/// process tree.
pub(crate) struct ObservedChild(BoundedChild);

impl ObservedChild {
    /// Start `command` in its own process group, off the terminal that the
    /// observer draws on.
    pub(crate) fn spawn(command: &mut Command) -> Result<Self, String> {
        command
            .stdin(Stdio::null())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped());
        spawn_test_child(command, false, false).map(Self)
    }

    pub(crate) fn id(&self) -> u32 {
        self.0.child.id()
    }

    pub(crate) fn take_output(&mut self) -> Option<(ChildStdout, ChildStderr)> {
        self.0.child.stdout.take().zip(self.0.child.stderr.take())
    }

    pub(crate) fn try_wait(&mut self) -> std::io::Result<Option<ExitStatus>> {
        self.0.child.try_wait()
    }
}

/// A program that `hew live` starts, watches and may replace. It writes to the
/// terminal but does not read from it. Dropping it kills its process tree.
#[cfg(unix)]
pub(crate) struct LiveChild {
    child: BoundedChild,
    /// How it ended, once that is known.
    status: Option<ExitStatus>,
}

#[cfg(unix)]
impl LiveChild {
    pub(crate) fn spawn(command: &mut Command) -> Result<Self, String> {
        command.stdin(Stdio::null());
        spawn_test_child(command, false, false).map(|child| Self {
            child,
            status: None,
        })
    }

    pub(crate) fn id(&self) -> u32 {
        self.child.child.id()
    }

    /// How the program ended, once it has. What it started ends with it.
    pub(crate) fn try_wait(&mut self) -> Result<Option<ExitStatus>, String> {
        if self.status.is_none() && self.child.has_exited()? {
            self.child.terminate_process_group()?;
            let status = self.child.child.wait();
            self.status = Some(status.map_err(|error| error.to_string())?);
        }
        Ok(self.status)
    }

    /// Pass a termination request on, so that the program shuts down its own
    /// way.
    pub(crate) fn signal(&self, signal: i32) {
        if self.status.is_none() {
            // SAFETY: the child has not been reaped, so its identifier still
            // names its process group.
            unsafe { libc::killpg(self.id().cast_signed(), signal) };
        }
    }
}

#[cfg(unix)]
impl Drop for LiveChild {
    fn drop(&mut self) {
        // The program may have ended unnoticed, and left others behind.
        if self.status.is_none() {
            let _ = self.child.terminate_process_group();
        }
    }
}

/// Ask the kernel to kill this (forked, not yet exec'd) child when `parent`
/// exits. A parent that already died before the request took effect leaves
/// the child reparented, so that case fails the spawn instead of running an
/// unowned program.
#[cfg(any(target_os = "linux", target_os = "freebsd"))]
fn die_with_parent(parent: libc::pid_t) -> std::io::Result<()> {
    #[cfg(target_os = "linux")]
    // SAFETY: PR_SET_PDEATHSIG takes a signal number and changes only this
    // process's own attribute.
    let set = unsafe { libc::prctl(libc::PR_SET_PDEATHSIG, libc::SIGKILL) };
    #[cfg(target_os = "freebsd")]
    // SAFETY: PROC_PDEATHSIG_CTL reads one int naming the signal, for this
    // process (P_PID 0).
    let set = unsafe {
        let mut signal: libc::c_int = libc::SIGKILL;
        libc::procctl(
            libc::P_PID,
            0,
            libc::PROC_PDEATHSIG_CTL,
            (&raw mut signal).cast(),
        )
    };
    if set != 0 {
        return Err(std::io::Error::last_os_error());
    }
    // SAFETY: getppid has no preconditions.
    if unsafe { libc::getppid() } != parent {
        return Err(std::io::Error::other(
            "the runner exited before its program started",
        ));
    }
    Ok(())
}

/// Own the complete interactive child lifetime, including errors. Callers may
/// exit the CLI immediately after this returns: no child cleanup relies on
/// destructors running after `process::exit`. With `inherit_group`, a run in
/// the foreground of a terminal shares this process group so the program can
/// use the terminal (WASI reads its input), and only the direct child is
/// owned; elsewhere the program gets its own group, as without it.
pub(crate) fn run_command_interactive(
    command: &mut Command,
    timeout: Option<Duration>,
    inherit_group: bool,
) -> Result<ChildWaitOutcome, String> {
    run_interactive(command, timeout, inherit_group, None)
}

/// [`run_command_interactive`] for a native Hew program: on a timeout it is
/// first asked what holds it open, and writes that report to its own stderr
/// before its tree is killed.
pub(crate) fn run_program_interactive(
    command: &mut Command,
    timeout: Option<Duration>,
    inherit_group: bool,
) -> Result<ChildWaitOutcome, String> {
    run_interactive(command, timeout, inherit_group, Some(REPORT_GRACE))
}

fn run_interactive(
    command: &mut Command,
    timeout: Option<Duration>,
    inherit_group: bool,
    report: Option<Duration>,
) -> Result<ChildWaitOutcome, String> {
    command.env_remove(crate::watch::RUN_MARKER);
    #[cfg(unix)]
    {
        // Only a terminal's foreground group hears the terminal itself; any
        // other group would hear no request this runner does not pass on.
        let inherit_group = inherit_group && in_terminal_foreground();
        let signals = crate::signal::RunSignals::install()?;
        let mut child = spawn_test_child(command, inherit_group, report.is_some())?;
        child.wait_for_run(timeout, report, &signals)
    }
    #[cfg(windows)]
    {
        use std::os::windows::process::ExitStatusExt;
        use std::sync::atomic::Ordering;
        let _ = report;
        // The console delivers Ctrl-C to every process attached to it; the
        // program handles its own, and this runner outlives it to clean up.
        let _console = ConsoleInterrupts::install();
        // A Ctrl-C since the build finished never reached the program, which
        // has not started: the run ends as that interrupt ends it. A
        // Ctrl-Break asks a program for its report and has none to give.
        CONSOLE_BREAKS.store(0, Ordering::SeqCst);
        if CONSOLE_INTERRUPTS.swap(0, Ordering::SeqCst) > 0 {
            return Ok(ChildWaitOutcome::Exited(ExitStatus::from_raw(
                STATUS_CONTROL_C_EXIT,
            )));
        }
        let mut child = spawn_test_child(command, inherit_group, false)?;
        child.wait_for_console_run(timeout)
    }
    #[cfg(not(any(unix, windows)))]
    {
        let mut child = spawn_test_child(command, inherit_group, false)?;
        match timeout {
            Some(timeout) => child.wait_with_timeout(timeout, report),
            None => child
                .child
                .wait()
                .map(ChildWaitOutcome::Exited)
                .map_err(|e| format!("cannot wait for child process: {e}")),
        }
    }
}

impl Drop for BoundedChild {
    fn drop(&mut self) {
        // A failed wait or an early return must not detach a running child.
        // Successful waits have already reaped it; avoid signalling a stale ID.
        if !matches!(self.child.try_wait(), Ok(Some(_))) {
            let _ = self.terminate_process_group();
        }
    }
}

/// Extract the terminating signal number from a child exit status.
///
/// On Unix a child killed by a signal (e.g. divide-by-zero raising `SIGFPE`)
/// reports `None` from [`ExitStatus::code`]; the signal is the only record of
/// *why* it died. Capturing it lets the eval boundary synthesize a meaningful
/// message instead of failing silently. Returns `None` on non-Unix platforms.
#[cfg(unix)]
pub(crate) fn terminating_signal(status: ExitStatus) -> Option<i32> {
    use std::os::unix::process::ExitStatusExt;
    status.signal()
}

/// Whether Ctrl-C ended a process, which reports it as its platform does.
pub(crate) fn interrupted(status: ExitStatus) -> bool {
    #[cfg(unix)]
    {
        terminating_signal(status) == Some(libc::SIGINT)
    }
    #[cfg(not(unix))]
    {
        status.code() == Some(STATUS_CONTROL_C_EXIT.cast_signed())
    }
}

/// How a program a runner started ended, as the runner must end in turn.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum ProgramEnd {
    /// It exited with this status (on Windows, also how exceptions and
    /// console interrupts end a process).
    Exited(i32),
    /// It was killed by this signal.
    Signalled(i32),
}

impl ProgramEnd {
    pub(crate) fn of(status: ExitStatus) -> Self {
        match (status.code(), terminating_signal(status)) {
            (Some(code), _) => Self::Exited(code),
            (None, Some(signal)) => Self::Signalled(signal),
            // Neither is possible on supported platforms; fail, quietly.
            (None, None) => Self::Exited(1),
        }
    }
}

/// End this runner the way its program ended, adding nothing, as `go run`
/// relays a program's end. A program that exited ends the runner with the same
/// status. A program killed by a signal (Ctrl-C's SIGINT, SIGTERM, SIGPIPE
/// from a closed pipe, a fault the runtime has already reported) ends the
/// runner by the same signal, so a shell or script sees exactly what it would
/// had it run the program itself: no message from the runner, the shell's own
/// report if it makes one, and a loop over `hew run` stops on Ctrl-C.
///
/// Call this only once the runner's own cleanup is done.
pub(crate) fn exit_as_program(end: ProgramEnd) -> ! {
    use std::io::Write as _;
    let _ = std::io::stdout().flush();
    let _ = std::io::stderr().flush();
    match end {
        ProgramEnd::Exited(code) => std::process::exit(code),
        #[cfg(unix)]
        ProgramEnd::Signalled(signal) => die_by_signal(signal),
        #[cfg(not(unix))]
        ProgramEnd::Signalled(signal) => std::process::exit(128 + signal),
    }
}

/// Die by `signal` with its default action, without a core file of the
/// runner: the program's own core, if any, is the one that matters.
#[cfg(unix)]
pub(crate) fn die_by_signal(signal: i32) -> ! {
    // SAFETY: plain process-attribute calls on this process. The default
    // disposition is restored and the signal unblocked before it is raised,
    // so it takes effect; `_exit` covers a signal whose default is to
    // continue.
    unsafe {
        let no_core = libc::rlimit {
            rlim_cur: 0,
            rlim_max: 0,
        };
        libc::setrlimit(libc::RLIMIT_CORE, &raw const no_core);
        libc::signal(signal, libc::SIG_DFL);
        let mut set: libc::sigset_t = std::mem::zeroed();
        libc::sigemptyset(&raw mut set);
        libc::sigaddset(&raw mut set, signal);
        libc::sigprocmask(libc::SIG_UNBLOCK, &raw const set, std::ptr::null_mut());
        libc::raise(signal);
        libc::_exit(128 + signal)
    }
}

#[cfg(not(unix))]
pub(crate) fn terminating_signal(_status: ExitStatus) -> Option<i32> {
    None
}

/// Execute a native binary with bounded wall-clock time under an explicit
/// driver configuration: `Some` sets `HEW_DETERMINISTIC`, `None` removes it so
/// the program runs on the threaded scheduler.
#[allow(
    clippy::too_many_arguments,
    reason = "one selected test supplies its driver, report, trace, scratch, and capture policy"
)]
pub(crate) fn run_binary_with_driver(
    binary: &Path,
    timeout: Duration,
    deterministic: Option<&str>,
    selected_test: Option<u32>,
    test_report: &Path,
    trace_path: Option<&Path>,
    scratch_dir: &Path,
    capture: bool,
    merge_output: bool,
) -> Result<BinaryRunOutcome, String> {
    let mut command = Command::new(binary);
    command
        .env("HEW_TEST_REPORT", test_report)
        .env("TMPDIR", scratch_dir)
        .env("TMP", scratch_dir)
        .env("TEMP", scratch_dir);
    match deterministic {
        Some(config) => command.env("HEW_DETERMINISTIC", config),
        None => command.env_remove("HEW_DETERMINISTIC"),
    };
    match selected_test {
        Some(ordinal) => command.env("HEW_TEST", ordinal.to_string()),
        None => command.env_remove("HEW_TEST"),
    };
    match trace_path {
        Some(path) => command.env("HEW_TEST_TRACE_PATH", path),
        None => command.env_remove("HEW_TEST_TRACE_PATH"),
    };
    // The playground's trusted outer sandbox owns the inherited process
    // group. Never create or signal a nested group in that mode.
    let inherit_group =
        std::env::var("HEW_TEST_INHERIT_PROCESS_GROUP").is_ok_and(|value| value == "1");
    // A test that times out is asked what holds it open; the report is part
    // of the timeout failure.
    let report = Some(REPORT_GRACE);
    if capture {
        capture_command(&mut command, timeout, inherit_group, merge_output, report)
    } else {
        run_command_uncaptured(&mut command, timeout, inherit_group, report)
    }
}

fn run_command_uncaptured(
    command: &mut Command,
    timeout: Duration,
    inherit_group: bool,
    report: Option<Duration>,
) -> Result<BinaryRunOutcome, String> {
    command.stdout(Stdio::inherit()).stderr(Stdio::inherit());
    let mut bounded = spawn_test_child(command, inherit_group, report.is_some())?;
    match bounded.wait_with_timeout(timeout, report)? {
        // The output, the report included, went to this process's own.
        ChildWaitOutcome::Timeout => Ok(BinaryRunOutcome::Timeout {
            stdout: String::new(),
            stderr: String::new(),
        }),
        ChildWaitOutcome::Exited(status) if status.success() => Ok(BinaryRunOutcome::Success {
            stdout: String::new(),
        }),
        ChildWaitOutcome::Exited(status) => Ok(BinaryRunOutcome::Failed {
            stdout: String::new(),
            stderr: String::new(),
            exit_code: status.code().unwrap_or(1),
            signal: terminating_signal(status),
        }),
    }
}

/// Execute a command with bounded wall-clock time, capturing output.
///
/// Both stdout and stderr are drained concurrently in background threads to
/// prevent pipe-buffer deadlocks when a process produces large output on
/// either stream before exiting.
pub(crate) fn run_command_captured(
    command: &mut Command,
    timeout: Duration,
) -> Result<BinaryRunOutcome, String> {
    capture_command(command, timeout, false, false, None)
}

/// Run `command` with captured output under `timeout`. With a `report` grace
/// a child that times out is first asked what holds it open
/// ([`BoundedChild::expire`]); everything it wrote is part of the timeout.
fn capture_command(
    command: &mut Command,
    timeout: Duration,
    inherit_group: bool,
    merged: bool,
    report: Option<Duration>,
) -> Result<BinaryRunOutcome, String> {
    let merged_reader = if merged {
        let (reader, writer) =
            std::io::pipe().map_err(|error| format!("cannot create child output pipe: {error}"))?;
        command
            .stdout(Stdio::from(writer.try_clone().map_err(|error| {
                format!("cannot clone child output pipe: {error}")
            })?))
            .stderr(Stdio::from(writer));
        Some(reader)
    } else {
        command.stdout(Stdio::piped()).stderr(Stdio::piped());
        None
    };

    let mut bounded = spawn_test_child(command, inherit_group, report.is_some())?;
    if merged {
        // `Command` retains its configured Stdio handles after spawning. Drop
        // the parent's pipe writers so the reader observes EOF on child exit.
        command.stdout(Stdio::null()).stderr(Stdio::null());
    }
    let drain = if let Some(reader) = merged_reader {
        OutputCapture::Merged(ChildPipeReader::spawn(reader, "output"))
    } else {
        OutputCapture::Separate(ConcurrentChildOutput::spawn(&mut bounded.child)?)
    };
    let start = Instant::now();
    let wait = BoundedWait::begin();

    let mut pause = Pause::default();
    loop {
        match bounded.child.try_wait() {
            Ok(Some(status)) => {
                drop(wait);
                // A descendant may retain a pipe after the direct child
                // exits. Keep the wall deadline in force while awaiting EOF.
                let (stdout, stderr, complete) = drain.finish_until(start + timeout)?;
                if !complete {
                    #[cfg(unix)]
                    let owns_tree = !inherit_group;
                    #[cfg(not(unix))]
                    let owns_tree = true;
                    if owns_tree {
                        bounded.terminate_process_group()?;
                    }
                    return Ok(BinaryRunOutcome::Timeout { stdout, stderr });
                }
                if status.success() {
                    return Ok(BinaryRunOutcome::Success { stdout });
                }
                return Ok(BinaryRunOutcome::Failed {
                    stdout,
                    stderr,
                    exit_code: status.code().unwrap_or(1),
                    signal: terminating_signal(status),
                });
            }
            Ok(None) => {
                BoundedWait::end_if_interrupted(&mut bounded);
                if start.elapsed() > timeout {
                    let report_deadline = report.map(|grace| Instant::now() + grace);
                    let tree_killed = bounded.expire(report)?;
                    let (stdout, stderr) = drain.collect(tree_killed, report_deadline)?;
                    return Ok(BinaryRunOutcome::Timeout { stdout, stderr });
                }
                pause.sleep();
            }
            Err(e) => return Err(format!("cannot poll child process: {e}")),
        }
    }
}

enum OutputCapture {
    Separate(ConcurrentChildOutput),
    Merged(ChildPipeReader),
}

impl OutputCapture {
    /// What the child wrote, waiting for end of output only until
    /// `deadline`, and whether it was all of it.
    fn finish_until(self, deadline: Instant) -> Result<(String, String, bool), String> {
        match self {
            Self::Separate(readers) => readers.finish_until(deadline),
            Self::Merged(reader) => reader
                .finish_until(deadline)
                .map(|(text, complete)| (text, String::new(), complete)),
        }
    }

    /// What a timed-out child wrote. Readers are joined when the whole tree
    /// is dead (`tree_killed`). Otherwise a surviving process outside the run
    /// may hold a pipe open. If the child exited after writing its report,
    /// the reader can still be waiting to run. Give it the remainder of the
    /// report grace or [`OUTPUT_SETTLE`], whichever lasts longer.
    fn collect(
        self,
        tree_killed: bool,
        report_deadline: Option<Instant>,
    ) -> Result<(String, String), String> {
        if tree_killed {
            return match self {
                Self::Separate(readers) => readers.finish(),
                Self::Merged(reader) => reader.finish().map(|text| (text, String::new())),
            };
        }
        let settle = Instant::now() + OUTPUT_SETTLE;
        self.finish_until(report_deadline.map_or(settle, |deadline| deadline.max(settle)))
            .map(|(stdout, stderr, _)| (stdout, stderr))
    }
}

/// Spawn a bounded child. `reportable` asks for one that can be addressed
/// alone with a report request: on Windows its own console process group,
/// which also stops it receiving Ctrl-C, so interactive runs never ask.
fn spawn_test_child(
    command: &mut Command,
    inherit_group: bool,
    reportable: bool,
) -> Result<BoundedChild, String> {
    #[cfg(unix)]
    {
        BoundedChild::spawn_with_group(command, !inherit_group, reportable)
    }
    #[cfg(windows)]
    {
        let _ = inherit_group;
        BoundedChild::spawn_with_console_group(command, reportable)
    }
    #[cfg(not(any(unix, windows)))]
    {
        let _ = (inherit_group, reportable);
        BoundedChild::spawn(command)
    }
}

/// Drains stdout and stderr from a child process concurrently.
///
/// Each pipe is read on its own background thread so that a child filling one
/// pipe buffer cannot prevent the other from being drained, avoiding the
/// classic deadlock where `try_wait` never returns because the child is blocked
/// on a full pipe.
pub(crate) struct ConcurrentChildOutput {
    stdout: ChildPipeReader,
    stderr: ChildPipeReader,
}

impl ConcurrentChildOutput {
    /// Spawn background drain threads for both pipes.
    ///
    /// Takes ownership of the child's stdout and stderr handles, so they must
    /// not have been taken previously.
    pub(crate) fn spawn(child: &mut Child) -> Result<Self, String> {
        let stdout = child
            .stdout
            .take()
            .ok_or_else(|| "child stdout pipe missing".to_string())?;
        let stderr = child
            .stderr
            .take()
            .ok_or_else(|| "child stderr pipe missing".to_string())?;

        Ok(Self {
            stdout: ChildPipeReader::spawn(stdout, "stdout"),
            stderr: ChildPipeReader::spawn(stderr, "stderr"),
        })
    }

    /// Join both drain threads and return `(stdout, stderr)`.
    pub(crate) fn finish(self) -> Result<(String, String), String> {
        Ok((self.stdout.finish()?, self.stderr.finish()?))
    }

    /// Await both pipe readers only until the test's wall deadline, and say
    /// whether both reached end of output. Readers still blocked (an outer
    /// sandbox still owns a writer) are detached; what they read is kept.
    fn finish_until(self, deadline: Instant) -> Result<(String, String, bool), String> {
        let (stdout, stdout_complete) = self.stdout.finish_until(deadline)?;
        let (stderr, stderr_complete) = self.stderr.finish_until(deadline)?;
        Ok((stdout, stderr, stdout_complete && stderr_complete))
    }
}

/// A pipe drained on its own thread into a [`Captured`] that can be read
/// before the pipe ends.
struct ChildPipeReader {
    name: &'static str,
    captured: std::sync::Arc<std::sync::Mutex<Captured>>,
    handle: JoinHandle<Result<(), String>>,
}

impl ChildPipeReader {
    fn spawn<T>(stream: T, name: &'static str) -> Self
    where
        T: Read + Send + 'static,
    {
        let captured = std::sync::Arc::default();
        let sink = std::sync::Arc::clone(&captured);
        Self {
            name,
            captured,
            handle: std::thread::spawn(move || drain_pipe(stream, name, &sink)),
        }
    }

    fn finish(self) -> Result<String, String> {
        let Self {
            name,
            captured,
            handle,
        } = self;
        handle
            .join()
            .map_err(|_| format!("child {name} reader panicked"))??;
        let text = captured
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .text();
        Ok(text)
    }

    /// What was read by `deadline`, and whether that was all of it.
    fn finish_until(self, deadline: Instant) -> Result<(String, bool), String> {
        while !self.handle.is_finished() {
            if Instant::now() >= deadline {
                return Ok((self.text(), false));
            }
            std::thread::sleep(Duration::from_millis(10));
        }
        self.finish().map(|text| (text, true))
    }

    fn text(&self) -> String {
        self.captured
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .text()
    }
}

/// A stream's first [`MAX_CAPTURED_OUTPUT_BYTES`] and last
/// [`CAPTURED_OUTPUT_TAIL_BYTES`], with a count of what lies between.
#[derive(Default)]
struct Captured {
    head: Vec<u8>,
    tail: std::collections::VecDeque<u8>,
    omitted: usize,
}

impl Captured {
    fn push(&mut self, bytes: &[u8]) {
        let keep = MAX_CAPTURED_OUTPUT_BYTES
            .saturating_sub(self.head.len())
            .min(bytes.len());
        self.head.extend_from_slice(&bytes[..keep]);
        self.tail.extend(&bytes[keep..]);
        let excess = self.tail.len().saturating_sub(CAPTURED_OUTPUT_TAIL_BYTES);
        self.tail.drain(..excess);
        self.omitted += excess;
    }

    fn text(&self) -> String {
        let mut bytes = self.head.clone();
        if self.omitted > 0 {
            bytes.extend_from_slice(omission_marker(self.omitted).as_bytes());
        }
        bytes.extend(&self.tail);
        String::from_utf8_lossy(&bytes).into_owned()
    }
}

/// Read `stream` to EOF into `captured`.
fn drain_pipe<T: Read>(
    mut stream: T,
    name: &str,
    captured: &std::sync::Mutex<Captured>,
) -> Result<(), String> {
    let mut chunk = [0; OUTPUT_READ_CHUNK_BYTES];
    loop {
        let read = stream
            .read(&mut chunk)
            .map_err(|e| format!("cannot read child {name}: {e}"))?;
        if read == 0 {
            return Ok(());
        }
        captured
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .push(&chunk[..read]);
    }
}

fn omission_marker(omitted: usize) -> String {
    format!("\n[{omitted} bytes of output omitted]\n")
}

fn kill_child_only(child: &mut Child) -> Result<(), String> {
    match child.kill() {
        Ok(()) => Ok(()),
        Err(kill_error) => match child.try_wait() {
            Ok(Some(_)) => Ok(()),
            Ok(None) => Err(format!("cannot kill timed-out child process: {kill_error}")),
            Err(wait_error) => Err(format!(
                "cannot kill timed-out child process: {kill_error}; \
                 failed to confirm child state: {wait_error}"
            )),
        },
    }
}

#[cfg(unix)]
#[allow(
    clippy::cast_possible_wrap,
    reason = "PIDs fit in i32 on all supported Unix platforms"
)]
fn kill_timed_out_child(child: &mut Child, kill_target: TimeoutKillTarget) -> Result<bool, String> {
    match kill_target {
        TimeoutKillTarget::Child => {
            kill_child_only(child)?;
            Ok(false)
        }
        TimeoutKillTarget::ProcessGroup => {
            let process_group = child.id() as i32;
            // SAFETY: `killpg` targets the child-created process group. If the
            // group is already gone, `ESRCH` is treated as success and `wait()`
            // reaps the child.
            let result = unsafe { libc::killpg(process_group, libc::SIGKILL) };
            if result == 0 {
                return Ok(true);
            }

            let group_error = std::io::Error::last_os_error();
            if group_error.raw_os_error() == Some(libc::ESRCH) {
                // Group already gone — all processes (and their pipe handles)
                // are already dead.
                return Ok(true);
            }

            kill_child_only(child).map_err(|kill_error| {
                format!(
                    "cannot kill timed-out child process group: {group_error}; \
                     fallback child kill failed: {kill_error}"
                )
            })?;
            Ok(false)
        }
    }
}

/// Kill the process tree rooted at `child` on Windows using `taskkill /T /F`.
///
/// Used as a fallback when `BoundedChild` could not assign a Job Object at
/// spawn time (e.g. Windows 7 nested-job limit).  Returns `true` only when
/// `taskkill` exits 0 (positively identified and terminated every process in
/// the tree).  All other outcomes return `false` so drain threads are detached
/// rather than joined.
///
/// Note: exit 128 ("PID not found") means the root exited on its own before
/// `taskkill` ran.  Descendants may still be alive so we return `false`.
#[cfg(windows)]
fn windows_kill_taskkill(child: &mut Child) -> Result<bool, String> {
    let pid = child.id();
    match Command::new("taskkill")
        .args(["/T", "/F", "/PID", &pid.to_string()])
        .status()
    {
        Ok(s) if s.success() => Ok(true),
        Ok(s) => {
            kill_child_only(child).map_err(|kill_error| {
                format!(
                    "taskkill exited with {s}; \
                     fallback child kill also failed: {kill_error}"
                )
            })?;
            Ok(false)
        }
        Err(spawn_error) => {
            kill_child_only(child).map_err(|kill_error| {
                format!(
                    "cannot spawn taskkill: {spawn_error}; \
                     fallback child kill also failed: {kill_error}"
                )
            })?;
            Ok(false)
        }
    }
}

/// Windows Job Object RAII wrapper.
///
/// Creates a Job Object at spawn time and assigns the child to it so that
/// `TerminateJobObject` can kill the entire process tree — including
/// descendants and even when the root has already exited — without any
/// PID-lookup race.
#[cfg(windows)]
mod windows_job {
    use std::os::windows::io::AsRawHandle;
    use std::process::Child;

    type Handle = *mut core::ffi::c_void;
    type Bool = i32;
    type Dword = u32;

    const FALSE: Bool = 0;

    extern "system" {
        fn CreateJobObjectW(
            lp_job_attributes: *mut core::ffi::c_void,
            lp_name: *const u16,
        ) -> Handle;
        fn AssignProcessToJobObject(h_job: Handle, h_process: Handle) -> Bool;
        fn TerminateJobObject(h_job: Handle, u_exit_code: u32) -> Bool;
        fn CloseHandle(h_object: Handle) -> Bool;
        fn GetLastError() -> Dword;
    }

    // NtResumeProcess is not in the Win32 SDK headers but is a stable
    // ntdll.dll export present on all Windows versions since NT 4.0.
    // It resumes all threads in a process atomically, which is exactly
    // what we need after a CREATE_SUSPENDED spawn.  We use it instead of
    // ResumeThread because std::process::Child does not expose the primary-
    // thread handle that CreateProcess returns.
    #[link(name = "ntdll")]
    extern "system" {
        fn NtResumeProcess(process_handle: Handle) -> i32; // NTSTATUS
    }

    /// Resume all threads in a child process that was created suspended.
    ///
    /// Calls `NtResumeProcess`, which decrements the suspend count on every
    /// thread.  For a freshly `CREATE_SUSPENDED` process this unblocks the
    /// primary thread and lets the process start executing.
    pub(super) fn resume_child_process(child: &Child) -> Result<(), String> {
        let handle = child.as_raw_handle() as Handle;
        // SAFETY: handle is valid for the lifetime of child.
        // NTSTATUS: values < 0 are errors; >= 0 are success codes.
        let status = unsafe { NtResumeProcess(handle) };
        if status < 0 {
            // SAFETY: GetLastError is always safe to call.
            let code = unsafe { GetLastError() };
            Err(format!(
                "NtResumeProcess failed: NTSTATUS {status:#010x} (last error {code})"
            ))
        } else {
            Ok(())
        }
    }

    /// Kill every process in the job when its last handle closes, which is
    /// when this process exits, however it exits. A runner killed outright
    /// then leaves no program behind. Best effort: without the limit the job
    /// still terminates the tree on timeout.
    fn kill_on_close(job: Handle) {
        use windows_sys::Win32::System::JobObjects::{
            JobObjectExtendedLimitInformation, SetInformationJobObject,
            JOBOBJECT_EXTENDED_LIMIT_INFORMATION, JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE,
        };
        // SAFETY: an all-zero limit structure is a valid "no limits" value.
        let mut limits: JOBOBJECT_EXTENDED_LIMIT_INFORMATION = unsafe { core::mem::zeroed() };
        limits.BasicLimitInformation.LimitFlags = JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE;
        let size = u32::try_from(core::mem::size_of_val(&limits)).expect("limit size fits u32");
        // SAFETY: `job` is a live job handle and `limits` is the structure
        // this information class reads, of exactly `size` bytes.
        unsafe {
            SetInformationJobObject(
                job,
                JobObjectExtendedLimitInformation,
                (&raw const limits).cast(),
                size,
            );
        }
    }

    pub(super) struct WindowsJob(Handle);

    // SAFETY: The handle is valid until `CloseHandle` is called in `Drop`.
    // We never share the handle across threads without synchronization.
    unsafe impl Send for WindowsJob {}
    // SAFETY: every operation on the handle is a thread-safe kernel call.
    unsafe impl Sync for WindowsJob {}

    impl WindowsJob {
        /// Create an anonymous Job Object.
        pub(super) fn new() -> Result<Self, String> {
            // SAFETY: null attributes and null name are documented valid args.
            let handle = unsafe { CreateJobObjectW(core::ptr::null_mut(), core::ptr::null()) };
            if handle.is_null() {
                // SAFETY: GetLastError is always safe to call.
                let code = unsafe { GetLastError() };
                Err(format!("CreateJobObjectW failed: error {code}"))
            } else {
                kill_on_close(handle);
                Ok(Self(handle))
            }
        }

        /// Assign the child process to this Job Object.
        ///
        /// Must be called immediately after spawn, before the child can itself
        /// spawn grandchildren (which would otherwise not be in the job).
        pub(super) fn assign(&self, child: &Child) -> Result<(), String> {
            let process_handle = child.as_raw_handle() as Handle;
            // SAFETY: both handles are valid at this point.
            let ok = unsafe { AssignProcessToJobObject(self.0, process_handle) };
            if ok == FALSE {
                // SAFETY: always safe.
                let code = unsafe { GetLastError() };
                Err(format!("AssignProcessToJobObject failed: error {code}"))
            } else {
                Ok(())
            }
        }

        /// Terminate every process currently assigned to this Job Object.
        ///
        /// This is race-free with respect to the root process exiting: the Job
        /// Object owns the tree by handle, not by PID.  Any process that was in
        /// the job when it exited is still counted; its descendants remain in the
        /// job and will be terminated here.
        pub(super) fn terminate(&self) -> Result<(), String> {
            // SAFETY: the handle is valid until Drop.
            let ok = unsafe { TerminateJobObject(self.0, 1) };
            if ok == FALSE {
                // SAFETY: always safe.
                let code = unsafe { GetLastError() };
                Err(format!("TerminateJobObject failed: error {code}"))
            } else {
                Ok(())
            }
        }
    }

    impl Drop for WindowsJob {
        fn drop(&mut self) {
            // SAFETY: self.0 is a valid handle obtained from CreateJobObjectW,
            // and Drop is called at most once.
            unsafe { CloseHandle(self.0) };
        }
    }
}

/// Tests for [`BoundedChild`] process-group lifecycle.
///
/// These are unit tests (no Hew compilation required) that directly exercise
/// the spawn + timeout + kill path to prove grandchildren are reaped.
#[cfg(test)]
#[cfg(unix)]
mod tests {
    use super::*;
    use std::cell::Cell;
    use std::io::{BufRead, BufReader};
    use std::os::unix::fs::PermissionsExt;

    #[test]
    fn dropping_a_live_child_that_ended_unnoticed_ends_what_it_started() {
        let mut command = Command::new("sh");
        command.args(["-c", "sleep 300 &"]).stdout(Stdio::piped());
        let mut program = LiveChild::spawn(&mut command).expect("start program");
        let mut output = program.child.child.stdout.take().expect("piped stdout");
        while !program.child.has_exited().expect("poll program") {
            std::thread::sleep(Duration::from_millis(1));
        }
        let started = Instant::now();
        drop(program);
        // The output ends when nothing holds it any more.
        output.read_to_end(&mut Vec::new()).expect("read output");
        assert!(started.elapsed() < Duration::from_mins(1));
    }

    #[test]
    fn dropping_bounded_child_terminates_and_reaps_it() {
        let mut command = Command::new("sleep");
        command.arg("60");
        let child = BoundedChild::spawn(&mut command).expect("spawn owned child");
        let pid = child.child.id().cast_signed();
        drop(child);
        // SAFETY: signal zero queries the exact PID of the child just dropped.
        let child_liveness = unsafe { libc::kill(pid, 0) };
        assert_eq!(child_liveness, -1, "owned child survived drop");
        assert_eq!(
            std::io::Error::last_os_error().raw_os_error(),
            Some(libc::ESRCH)
        );
    }

    #[test]
    fn a_live_program_keeps_saying_how_it_ended() {
        let mut command = Command::new("sh");
        command.args(["-c", "exit 3"]);
        let mut child = LiveChild::spawn(&mut command).expect("spawn a program");
        let status = loop {
            if let Some(status) = child.try_wait().expect("ask for its status") {
                break status;
            }
            std::thread::sleep(Duration::from_millis(1));
        };
        assert_eq!(status.code(), Some(3));
        assert_eq!(child.try_wait(), Ok(Some(status)));
    }

    #[test]
    fn interactive_termination_cleans_descendants_and_preserves_exit() {
        const TEST: &str =
            "process::tests::interactive_termination_cleans_descendants_and_preserves_exit";
        const FIXTURE: &str = "HEW_INTERACTIVE_PROCESS_FIXTURE";
        if let Some(directory) = std::env::var_os(FIXTURE) {
            let mut command = logging_program("trap 'exit 37' TERM;");
            command.current_dir(directory);
            let outcome =
                run_command_interactive(&mut command, None, false).expect("interactive shell");
            assert!(
                matches!(outcome, ChildWaitOutcome::Exited(status) if status.code() == Some(37))
            );
            return;
        }

        let mut wrapper = Wrapper::start(TEST, FIXTURE);
        wrapper.await_log("ready");
        wrapper.signal(libc::SIGTERM);
        assert!(wrapper.finish().success());
    }

    /// A run of this test binary that executes one fixture test with `env`
    /// set, so the fixture owns process-global signal handlers alone.
    struct Wrapper {
        process: Child,
        directory: tempfile::TempDir,
        stdout_eof: std::sync::mpsc::Receiver<std::io::Result<u64>>,
        cleaned: bool,
    }

    impl Wrapper {
        fn start(test: &str, fixture: &str) -> Self {
            use std::os::unix::process::CommandExt;
            let directory = tempfile::tempdir().unwrap();
            // Its own group is never a terminal's foreground, wherever the
            // tests run.
            let mut process = Command::new(std::env::current_exe().unwrap())
                .args(["--exact", test, "--nocapture"])
                .env(fixture, directory.path())
                .stdout(Stdio::piped())
                .process_group(0)
                .spawn()
                .expect("spawn signal-owning fixture");
            let mut stdout = process.stdout.take().unwrap();
            let (sender, stdout_eof) = std::sync::mpsc::channel();
            std::thread::spawn(move || {
                let _ = sender.send(std::io::copy(&mut stdout, &mut std::io::sink()));
            });
            Self {
                process,
                directory,
                stdout_eof,
                cleaned: false,
            }
        }

        fn path(&self, name: &str) -> std::path::PathBuf {
            self.directory.path().join(name)
        }

        /// Wait for the fixture's program to publish `line` in its log.
        fn await_log(&mut self, line: &str) {
            let deadline = Instant::now() + Duration::from_secs(30);
            loop {
                let log = std::fs::read_to_string(self.path("log")).unwrap_or_default();
                if log.lines().any(|entry| entry == line) {
                    return;
                }
                assert!(Instant::now() < deadline, "fixture never logged {line:?}");
                assert!(
                    self.process.try_wait().unwrap().is_none(),
                    "fixture exited before logging {line:?}"
                );
                std::thread::sleep(Duration::from_millis(10));
            }
        }

        fn signal(&self, signal: i32) {
            // SAFETY: the wrapper is an unreaped process owned by this test.
            let result = unsafe { libc::kill(self.process.id().cast_signed(), signal) };
            assert_eq!(result, 0);
        }

        fn finish(&mut self) -> ExitStatus {
            let deadline = Instant::now() + Duration::from_secs(30);
            loop {
                if let Some(status) = self.process.try_wait().unwrap() {
                    // Each fixture process inherits this pipe. A live sleeper
                    // holds it open; a zombie has already released its files
                    // but can still make killpg(group, 0) succeed.
                    self.stdout_eof
                        .recv_timeout(Duration::from_secs(3))
                        .expect("a descendant retained stdout after the wrapper exited")
                        .expect("read fixture stdout through EOF");
                    self.cleaned = true;
                    return status;
                }
                assert!(Instant::now() < deadline, "fixture did not exit");
                std::thread::sleep(Duration::from_millis(10));
            }
        }
    }

    impl Drop for Wrapper {
        fn drop(&mut self) {
            if self.cleaned {
                return;
            }
            if let Ok(pid) = std::fs::read_to_string(self.path("leader")) {
                if let Ok(pid) = pid.trim().parse::<i32>() {
                    // SAFETY: the shell published its own isolated group ID.
                    unsafe { libc::killpg(pid, libc::SIGKILL) };
                }
            }
            let _ = self.process.kill();
            let _ = self.process.wait();
        }
    }

    /// A shell program that logs each request it traps, runs a descendant
    /// that the run must also clean, and otherwise keeps running.
    fn logging_program(traps: &str) -> Command {
        let mut command = Command::new("sh");
        command.args([
            "-c",
            &format!(
                "{traps} echo $$ > leader; \
                 (trap '' INT TERM QUIT; echo ready >> log; exec sleep 60) & sleeper=$!; \
                 while kill -0 $sleeper 2>/dev/null; do wait $sleeper; done"
            ),
        ]);
        command
    }

    #[test]
    fn every_termination_request_is_the_programs_to_answer() {
        const FIXTURE: &str = "HEW_EVERY_TERMINATION_FIXTURE";
        if let Some(directory) = std::env::var_os(FIXTURE) {
            // The program, like one subscribed to its shutdown requests,
            // carries on after the first and stops after the second.
            let mut command = logging_program(
                "n=0; trap 'n=$((n+1)); echo term$n >> log; \
                 if [ $n -eq 2 ]; then exit 37; fi' TERM;",
            );
            command.current_dir(directory);
            let outcome = run_command_interactive(&mut command, None, false).expect("run");
            assert!(
                matches!(outcome, ChildWaitOutcome::Exited(status) if status.code() == Some(37)),
                "{outcome:?}"
            );
            return;
        }
        let mut wrapper = Wrapper::start(
            "process::tests::every_termination_request_is_the_programs_to_answer",
            FIXTURE,
        );
        wrapper.await_log("ready");
        wrapper.signal(libc::SIGTERM);
        wrapper.await_log("term1");
        // The runner never ends the run itself: the second request is also
        // the program's.
        wrapper.signal(libc::SIGTERM);
        let status = wrapper.finish();
        assert!(status.success(), "fixture failed: {status}");
        let log = std::fs::read_to_string(wrapper.path("log")).unwrap();
        assert_eq!(log, "ready\nterm1\nterm2\n");
    }

    #[test]
    fn a_shared_group_off_the_terminal_still_hears_every_request() {
        const FIXTURE: &str = "HEW_SHARED_OFF_TERMINAL_FIXTURE";
        if let Some(directory) = std::env::var_os(FIXTURE) {
            // Asked to share this process's group, as WASI runs are, but
            // with no terminal to deliver Ctrl-C to the program.
            let mut command = logging_program(
                "n=0; trap 'n=$((n+1)); echo int$n >> log; \
                 if [ $n -eq 2 ]; then exit 37; fi' INT;",
            );
            command.current_dir(directory);
            let outcome = run_command_interactive(&mut command, None, true).expect("run");
            assert!(
                matches!(outcome, ChildWaitOutcome::Exited(status) if status.code() == Some(37)),
                "{outcome:?}"
            );
            return;
        }
        let mut wrapper = Wrapper::start(
            "process::tests::a_shared_group_off_the_terminal_still_hears_every_request",
            FIXTURE,
        );
        wrapper.await_log("ready");
        wrapper.signal(libc::SIGINT);
        wrapper.await_log("int1");
        wrapper.signal(libc::SIGINT);
        let status = wrapper.finish();
        assert!(status.success(), "fixture failed: {status}");
    }

    #[test]
    fn report_requests_are_passed_on_and_never_end_a_run() {
        const FIXTURE: &str = "HEW_REPORT_REQUEST_FIXTURE";
        if let Some(directory) = std::env::var_os(FIXTURE) {
            let mut command = logging_program("trap 'echo quit >> log' QUIT; trap 'exit 37' TERM;");
            command.current_dir(directory);
            let outcome = run_command_interactive(&mut command, None, false).expect("run");
            assert!(
                matches!(outcome, ChildWaitOutcome::Exited(status) if status.code() == Some(37)),
                "{outcome:?}"
            );
            return;
        }
        let mut wrapper = Wrapper::start(
            "process::tests::report_requests_are_passed_on_and_never_end_a_run",
            FIXTURE,
        );
        wrapper.await_log("ready");
        wrapper.signal(libc::SIGQUIT);
        wrapper.await_log("quit");
        wrapper.signal(libc::SIGQUIT);
        // Still the first termination request: the program's to answer.
        wrapper.signal(libc::SIGTERM);
        let status = wrapper.finish();
        assert!(status.success(), "fixture failed: {status}");
    }

    /// SIGQUIT is blocked before exec. Wait for it synchronously so a request
    /// pending before libtest starts this thread also gets an answer.
    fn report_fixture() -> ! {
        use std::io::Write;

        let exits = std::env::var_os("HEW_REPORT_FIXTURE_EXIT").is_some();
        let mut log = std::env::var_os("HEW_REPORT_FIXTURE_DIR").map(|directory| {
            let directory = std::path::PathBuf::from(directory);
            std::fs::write(directory.join("leader"), std::process::id().to_string()).unwrap();
            std::fs::OpenOptions::new()
                .create(true)
                .append(true)
                .open(directory.join("log"))
                .unwrap()
        });
        // SAFETY: sigemptyset initializes the set; SIGQUIT is a valid signal.
        let set = unsafe {
            let mut set: libc::sigset_t = std::mem::zeroed();
            libc::sigemptyset(&raw mut set);
            libc::sigaddset(&raw mut set, libc::SIGQUIT);
            set
        };
        loop {
            let mut received = 0;
            // SAFETY: the set contains the blocked signal and received is writable.
            let error = unsafe { libc::sigwait(&raw const set, &raw mut received) };
            assert_eq!(
                error,
                0,
                "sigwait: {}",
                std::io::Error::from_raw_os_error(error)
            );
            assert_eq!(received, libc::SIGQUIT);
            eprintln!("hew: held open by 1 actor");
            if let Some(log) = &mut log {
                writeln!(log, "quit").unwrap();
            }
            if exits {
                std::process::exit(0);
            }
        }
    }

    /// The report fixture run as this test binary's `test`, with SIGQUIT
    /// blocked until it is ready to answer.
    fn report_fixture_command(test: &str, exits: bool) -> Command {
        use std::os::unix::process::CommandExt;
        let mut command = Command::new(std::env::current_exe().unwrap());
        command
            .args(["--exact", test, "--nocapture"])
            .env("HEW_REPORT_FIXTURE", "1");
        if exits {
            command.env("HEW_REPORT_FIXTURE_EXIT", "1");
        }
        // SAFETY: `pre_exec` runs in the forked child; sigprocmask is
        // async-signal-safe. A blocked signal stays pending across exec.
        unsafe {
            command.pre_exec(|| {
                let mut set: libc::sigset_t = std::mem::zeroed();
                libc::sigemptyset(&raw mut set);
                libc::sigaddset(&raw mut set, libc::SIGQUIT);
                libc::sigprocmask(libc::SIG_BLOCK, &raw const set, std::ptr::null_mut());
                Ok(())
            });
        }
        command
    }

    fn timed_out_report_run(test: &str, exits: bool, grace: Duration) -> BinaryRunOutcome {
        let mut command = report_fixture_command(test, exits);
        capture_command(&mut command, Duration::ZERO, false, false, Some(grace))
            .expect("captured run")
    }

    #[test]
    fn an_inherited_group_keeps_the_report_of_a_timed_out_program() {
        const TEST: &str =
            "process::tests::an_inherited_group_keeps_the_report_of_a_timed_out_program";
        if std::env::var_os("HEW_REPORT_FIXTURE").is_some() {
            report_fixture();
        }
        // Only the program itself is killed in an inherited group, so its
        // output is not proven closed; the report must still be kept.
        let mut command = report_fixture_command(TEST, true);
        let outcome = capture_command(
            &mut command,
            Duration::ZERO,
            true,
            false,
            Some(Duration::from_mins(1)),
        )
        .expect("captured run");
        let BinaryRunOutcome::Timeout { stderr, .. } = outcome else {
            panic!("an exit after the report request is still a timeout: {outcome:?}");
        };
        assert!(
            stderr.contains("hew: held open by 1 actor\n"),
            "report missing from {stderr:?}"
        );
    }

    #[test]
    fn a_reportable_spawn_blocks_sigquit_across_exec_until_the_child_answers() {
        const TEST: &str = "process::tests::\
            a_reportable_spawn_blocks_sigquit_across_exec_until_the_child_answers";
        if std::env::var_os("HEW_REPORT_FIXTURE").is_some() {
            report_fixture();
        }
        // Unlike `report_fixture_command`, do not mask SIGQUIT in the test
        // command itself; `capture_command` with a report grace must mask it
        // across `exec` so an immediate timeout stays pending for `report_fixture`.
        let mut command = Command::new(std::env::current_exe().unwrap());
        command
            .args(["--exact", TEST, "--nocapture"])
            .env("HEW_REPORT_FIXTURE", "1")
            .env("HEW_REPORT_FIXTURE_EXIT", "1");
        let outcome = capture_command(
            &mut command,
            Duration::ZERO,
            false,
            false,
            Some(Duration::from_mins(1)),
        )
        .expect("captured run");
        let BinaryRunOutcome::Timeout { stderr, .. } = outcome else {
            panic!("expected timeout carrying report: {outcome:?}");
        };
        assert!(
            stderr.contains("hew: held open by 1 actor\n"),
            "report missing from {stderr:?}"
        );
    }

    #[test]
    fn a_termination_request_while_a_report_is_awaited_ends_the_run_by_its_signal() {
        const TEST: &str = "process::tests::\
            a_termination_request_while_a_report_is_awaited_ends_the_run_by_its_signal";
        const FIXTURE: &str = "HEW_REPORT_INTERRUPT_FIXTURE";
        if std::env::var_os("HEW_REPORT_FIXTURE").is_some() {
            report_fixture();
        }
        if let Some(directory) = std::env::var_os(FIXTURE) {
            // Already past its deadline; it answers and keeps running, and
            // the grace would outlast the test.
            let mut command = report_fixture_command(TEST, false);
            command.env("HEW_REPORT_FIXTURE_DIR", directory);
            let outcome = run_interactive(
                &mut command,
                Some(Duration::ZERO),
                false,
                Some(Duration::from_hours(1)),
            )
            .expect("run");
            let ChildWaitOutcome::Exited(status) = outcome else {
                panic!("an interrupted report wait ends by its signal: {outcome:?}");
            };
            assert_eq!(ProgramEnd::of(status), ProgramEnd::Signalled(libc::SIGINT));
            return;
        }
        let mut wrapper = Wrapper::start(TEST, FIXTURE);
        wrapper.await_log("quit");
        wrapper.signal(libc::SIGINT);
        let status = wrapper.finish();
        assert!(status.success(), "fixture failed: {status}");
    }

    #[test]
    fn a_timed_out_program_reports_before_its_tree_is_killed() {
        if std::env::var_os("HEW_REPORT_FIXTURE").is_some() {
            report_fixture();
        }
        // The program answers and exits; the bound is never reached.
        let outcome = timed_out_report_run(
            "process::tests::a_timed_out_program_reports_before_its_tree_is_killed",
            true,
            Duration::from_mins(1),
        );
        let BinaryRunOutcome::Timeout { stderr, .. } = outcome else {
            panic!("an exit after the report request is still a timeout: {outcome:?}");
        };
        assert!(
            stderr.contains("hew: held open by 1 actor\n"),
            "report missing from {stderr:?}"
        );
    }

    #[test]
    fn a_program_that_keeps_running_after_its_report_is_killed_at_the_grace() {
        if std::env::var_os("HEW_REPORT_FIXTURE").is_some() {
            report_fixture();
        }
        let grace = Duration::from_millis(200);
        let started = Instant::now();
        let outcome = timed_out_report_run(
            "process::tests::a_program_that_keeps_running_after_its_report_is_killed_at_the_grace",
            false,
            grace,
        );
        assert!(
            matches!(outcome, BinaryRunOutcome::Timeout { .. }),
            "{outcome:?}"
        );
        assert!(started.elapsed() >= grace, "killed before the report grace");
    }

    #[cfg(unix)]
    fn status_of_signalled_shell(signal: &str) -> ExitStatus {
        use std::os::unix::process::CommandExt;
        let mut command = Command::new("sh");
        command.args(["-c", &format!("ulimit -c 0; kill -{signal} $$")]);
        // A harness that ignores a signal (nohup ignores SIGHUP and, run in
        // the background, SIGINT) passes that to the shell, and a
        // non-interactive shell cannot un-ignore it. Give the shell the
        // default dispositions so it dies by the signal it sends itself.
        // SAFETY: `pre_exec` runs in the forked child before exec, and
        // `signal` is async-signal-safe.
        unsafe {
            command.pre_exec(|| {
                for signal in [libc::SIGINT, libc::SIGTERM, libc::SIGHUP, libc::SIGQUIT] {
                    libc::signal(signal, libc::SIG_DFL);
                }
                Ok(())
            });
        }
        BoundedChild::spawn(&mut command)
            .unwrap()
            .child
            .wait()
            .unwrap()
    }

    #[test]
    #[cfg(unix)]
    fn a_signalled_program_ends_its_runner_by_the_same_signal() {
        for (name, signal) in [
            ("INT", libc::SIGINT),
            ("TERM", libc::SIGTERM),
            ("SEGV", libc::SIGSEGV),
            ("KILL", libc::SIGKILL),
        ] {
            assert_eq!(
                ProgramEnd::of(status_of_signalled_shell(name)),
                ProgramEnd::Signalled(signal)
            );
        }
    }

    #[test]
    fn an_exiting_program_ends_its_runner_with_the_same_status() {
        for code in [0, 1, 37, 124, 212] {
            let status = Command::new("sh")
                .args(["-c", &format!("exit {code}")])
                .status()
                .unwrap();
            assert_eq!(ProgramEnd::of(status), ProgramEnd::Exited(code));
        }
    }

    /// Verify that [`BoundedChild::wait_with_timeout`] kills the full process
    /// GROUP on timeout, not just the direct child process.
    ///
    /// The shell script spawns a grandchild `sleep 999` and writes its PID to
    /// stdout. The inherited stdout pipe is the kernel handshake: the PID line
    /// proves startup, and EOF after the timeout proves both the shell and its
    /// grandchild closed their descriptors. Killing only the direct child would
    /// leave the pipe open in `sleep` and this test would hang at the outer test
    /// deadline.
    #[test]
    fn bounded_child_timeout_kills_grandchild_process_group() {
        let dir = tempfile::tempdir().unwrap();

        // Shell script: start a grandchild sleep, publish its PID, then wait.
        // `wait` blocks with zero CPU until the backgrounded sleep exits (when
        // killpg fires). The sleep inherits stdout, so EOF is a process-tree
        // termination event rather than a scheduler-sensitive liveness poll.
        let script = dir.path().join("tree_spinner.sh");
        std::fs::write(&script, "#!/bin/sh\nsleep 999 & echo $!\nwait\n").unwrap();
        std::fs::set_permissions(&script, std::fs::Permissions::from_mode(0o755)).unwrap();

        let mut cmd = Command::new(&script);
        cmd.stdout(Stdio::piped());
        let mut bounded = BoundedChild::spawn(&mut cmd).expect("failed to spawn tree_spinner.sh");
        let stdout = bounded
            .child
            .stdout
            .take()
            .expect("tree spinner stdout should be piped");
        let mut stdout = BufReader::new(stdout);
        let mut pid_str = String::new();
        stdout
            .read_line(&mut pid_str)
            .expect("grandchild PID handshake should be readable");
        let grandchild_pid: u32 = pid_str
            .trim()
            .parse()
            .expect("grandchild PID handshake should contain a numeric PID");

        let outcome = bounded
            .wait_with_timeout(Duration::from_secs(1), None)
            .expect("wait_with_timeout failed");
        assert!(
            matches!(outcome, ChildWaitOutcome::Timeout),
            "expected Timeout outcome, got: {outcome:?}"
        );

        let mut trailing_output = Vec::new();
        stdout
            .read_to_end(&mut trailing_output)
            .unwrap_or_else(|error| {
                panic!("grandchild PID {grandchild_pid} pipe did not reach EOF: {error}")
            });
        assert!(
            trailing_output.is_empty(),
            "tree spinner emitted unexpected output after PID {grandchild_pid}: {:?}",
            String::from_utf8_lossy(&trailing_output)
        );
    }

    #[test]
    fn inherited_test_group_times_out_when_descendant_retains_output_pipe() {
        let dir = tempfile::tempdir().unwrap();
        for (index, script) in [
            "echo started; sleep 5 & echo $! > \"$PID_FILE\"",
            "echo started; sleep 5 & echo $! > \"$PID_FILE\"; sleep 5",
        ]
        .into_iter()
        .enumerate()
        {
            let pid_file = dir.path().join(format!("descendant-{index}.pid"));
            let mut command = Command::new("sh");
            command.args(["-c", script]).env("PID_FILE", &pid_file);
            let started = Instant::now();
            let outcome =
                capture_command(&mut command, Duration::from_millis(200), true, true, None)
                    .expect("inherited-group test run");
            let pid: i32 = std::fs::read_to_string(&pid_file)
                .expect("descendant PID")
                .trim()
                .parse()
                .expect("numeric descendant PID");
            // SAFETY: this PID was published by the child just started above;
            // signal only that descendant, never our inherited process group.
            unsafe { libc::kill(pid, libc::SIGKILL) };
            let BinaryRunOutcome::Timeout { stdout, .. } = outcome else {
                panic!("expected a timeout, got {outcome:?}");
            };
            // What was written before the pipe was abandoned is kept.
            assert_eq!(stdout, "started\n");
            assert!(started.elapsed() < Duration::from_secs(2));
        }
    }

    const CARGO_FIXTURE: &str = "HEW_CARGO_INTERRUPT_FIXTURE";

    // Opening the FIFO waits for Cargo to start reading. Deliver SIGINT
    // synchronously, then let Cargo exit without a single watcher poll.
    pub(super) fn interrupt_before_first_poll() -> bool {
        use std::io::Write as _;
        if std::env::var_os(CARGO_FIXTURE).is_none() {
            return false;
        }
        let mut ack = std::fs::OpenOptions::new().write(true).open("ack").unwrap();
        // SAFETY: this is the fixture process with the build handlers armed.
        assert_eq!(unsafe { libc::raise(libc::SIGINT) }, 0);
        writeln!(ack, "delivered").unwrap();
        true
    }

    #[test]
    fn cargo_exits_before_the_build_handles_ctrl_c() {
        use clap::Parser as _;
        if let Ok(command) = std::env::var(CARGO_FIXTURE) {
            let cli = crate::args::Cli::parse_from(["hew", &command]);
            crate::router::dispatch_command(
                cli.command.as_ref(),
                &mut crate::router::MainCommandDispatcher,
            );
            panic!("the interrupted build returned");
        }

        let fixture = tempfile::tempdir_in(env!("CARGO_MANIFEST_DIR")).unwrap();
        let root = fixture.path();
        std::fs::write(
            root.join("hew.toml"),
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\nedition = \"2026\"\n\
             [native]\ncrate = \"native\"\n",
        )
        .unwrap();
        std::fs::write(root.join("main.hew"), "fn main() {}\n").unwrap();
        std::fs::create_dir(root.join("native")).unwrap();
        std::fs::write(
            root.join("native/Cargo.toml"),
            "[package]\nname = \"app_native\"\nversion = \"0.1.0\"\nedition = \"2021\"\n\
             [lib]\ncrate-type = [\"staticlib\"]\n",
        )
        .unwrap();
        assert!(Command::new("mkfifo")
            .arg(root.join("ack"))
            .status()
            .unwrap()
            .success());
        let cargo = root.join("cargo");
        std::fs::write(
            &cargo,
            r#"#!/bin/sh
set -e
test "$1" = rustc
read -r reply < ../ack
echo "$reply" >&2
exit 1
"#,
        )
        .unwrap();
        std::fs::set_permissions(&cargo, std::fs::Permissions::from_mode(0o755)).unwrap();
        let path = std::env::var_os("PATH").unwrap();
        let path = std::env::join_paths(
            std::iter::once(root.to_path_buf()).chain(std::env::split_paths(&path)),
        )
        .unwrap();
        for command in ["build", "run"] {
            let mut child = Command::new(std::env::current_exe().unwrap());
            child
                .args([
                    "--exact",
                    "process::tests::cargo_exits_before_the_build_handles_ctrl_c",
                    "--nocapture",
                ])
                .current_dir(root)
                .env("PATH", &path)
                .env("TMPDIR", root)
                .env(CARGO_FIXTURE, command);
            let output = hew_testutil::run_command_bounded(
                &mut child,
                command,
                hew_testutil::DEFAULT_COMPILE_TIMEOUT,
            )
            .unwrap();
            let stderr = String::from_utf8_lossy(&output.stderr);
            assert_eq!(
                terminating_signal(output.status),
                Some(libc::SIGINT),
                "{command}: {stderr}"
            );
            assert!(
                stderr.contains("delivered") && !stderr.contains("cargo build failed"),
                "{command}: {stderr}"
            );
            assert!(!root.join("target").exists());
            assert!(!std::fs::read_dir(root).unwrap().any(|entry| entry
                .unwrap()
                .file_name()
                .to_string_lossy()
                .starts_with("hew-run-")));
        }
    }

    /// Hold the compile at the step that creates its output's directory while
    /// an interrupt removes the build.
    #[test]
    fn a_running_compile_cannot_bring_an_interrupted_build_back() {
        const FIXTURE: &str = "HEW_INTERRUPTED_COMPILE_FIXTURE";
        if let Some(directory) = std::env::var_os(FIXTURE) {
            let directory = PathBuf::from(directory);
            let owned = crate::owned_temp::OwnedTempDir::create("hew-owned-").unwrap();
            let armed = BuildInterrupts::arm();
            std::fs::create_dir(&directory).unwrap();
            let _interrupts = armed.watch(&directory);
            // SAFETY: raising SIGINT to this child, whose handlers are armed.
            assert_eq!(unsafe { libc::raise(libc::SIGINT) }, 0);
            loop {
                create_build_parent(&directory).unwrap();
                create_build_parent(owned.path()).unwrap();
            }
        }

        let parent = tempfile::tempdir().unwrap();
        let output = Command::new(std::env::current_exe().unwrap())
            .args([
                "--exact",
                "process::tests::a_running_compile_cannot_bring_an_interrupted_build_back",
                "--nocapture",
            ])
            .env(FIXTURE, parent.path().join("hew-run-build"))
            .env("TMPDIR", parent.path())
            .output()
            .unwrap();
        assert_eq!(terminating_signal(output.status), Some(libc::SIGINT));
        let left: Vec<_> = std::fs::read_dir(parent.path())
            .unwrap()
            .flatten()
            .collect();
        assert!(left.is_empty(), "{left:?}");
    }

    #[test]
    fn armed_build_interrupt_before_watch_removes_directory_and_ends_by_signal() {
        const FIXTURE: &str = "HEW_ARMED_BUILD_INTERRUPT_FIXTURE";
        if let Some(directory) = std::env::var_os(FIXTURE) {
            let directory = std::path::PathBuf::from(directory);
            let armed = BuildInterrupts::arm();
            std::fs::create_dir_all(&directory).expect("create build directory");
            std::fs::write(directory.join("partial.o"), b"partial").expect("write build file");
            // Simulate SIGINT arriving right after directory creation, before
            // `watch` has spawned the watcher thread.
            // SAFETY: raising SIGINT to this child after arming `RunSignals`.
            assert_eq!(unsafe { libc::raise(libc::SIGINT) }, 0);
            let _interrupts = armed.watch(&directory);
            panic!("watch must end the process immediately on a pending interrupt");
        }

        let parent = tempfile::tempdir().unwrap();
        let build_dir = parent.path().join("hew-run-race");
        let output = Command::new(std::env::current_exe().unwrap())
            .args([
                "--exact",
                "process::tests::armed_build_interrupt_before_watch_removes_directory_and_ends_by_signal",
                "--nocapture",
            ])
            .env(FIXTURE, &build_dir)
            .output()
            .expect("run armed build interrupt fixture");
        assert_eq!(
            terminating_signal(output.status),
            Some(libc::SIGINT),
            "expected SIGINT termination, got status={:?}, stderr={}",
            output.status,
            String::from_utf8_lossy(&output.stderr)
        );
        assert!(
            !build_dir.exists(),
            "build directory must be removed even when SIGINT arrives before watch()"
        );
    }

    #[test]
    fn transient_spawn_pressure_is_retried_before_child_execution() {
        let attempts = Cell::new(0);
        let mut command = Command::new("true");
        let mut child = spawn_with_retry(|| {
            let attempt = attempts.get();
            attempts.set(attempt + 1);
            if attempt < 2 {
                Err(std::io::Error::from(ErrorKind::WouldBlock))
            } else {
                command.spawn()
            }
        })
        .expect("transient spawn pressure should recover");
        assert!(child.wait().expect("reap true child").success());
        assert_eq!(attempts.get(), 3);
    }

    #[test]
    fn run_command_captured_caps_output_and_keeps_its_end() {
        let surplus = 1024 * 1024;
        let output_bytes = MAX_CAPTURED_OUTPUT_BYTES + surplus;
        let mut command = Command::new("sh");
        command.arg("-c").arg(format!(
            "yes 0123456789abcdef | head -c {output_bytes}; printf 'last words'"
        ));

        let outcome = run_command_captured(&mut command, Duration::from_mins(1))
            .expect("captured command should run");
        let BinaryRunOutcome::Success { stdout } = outcome else {
            panic!("expected successful capped capture, got {outcome:?}");
        };

        let omitted = surplus + "last words".len() - CAPTURED_OUTPUT_TAIL_BYTES;
        let marker = omission_marker(omitted);
        assert_eq!(
            stdout.len(),
            MAX_CAPTURED_OUTPUT_BYTES + marker.len() + CAPTURED_OUTPUT_TAIL_BYTES,
            "captured stdout should be the head, the marker and the tail"
        );
        assert_eq!(
            &stdout[MAX_CAPTURED_OUTPUT_BYTES..MAX_CAPTURED_OUTPUT_BYTES + marker.len()],
            marker
        );
        assert!(stdout.ends_with("last words"), "the end of output is kept");
    }
}
