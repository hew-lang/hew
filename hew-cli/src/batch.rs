//! `hew tool batch`: many compiler commands in one process.
//!
//! Two processes share the work. The parent keeps the queue and owns no
//! compiler state. It hands commands to a worker, whose threads run each one
//! as a command of its own ([`hew_compile::command::run`]).
//!
//! LLVM ends the process on an internal error, and a thread that is stuck
//! cannot be stopped from outside, so a command can take the worker down with
//! it. The parent then starts another worker and runs each command that was in
//! progress again, alone, in a process of its own. Only the command that is at
//! fault reports the crash.

use rustc_hash::FxHashMap as HashMap;
use std::collections::VecDeque;
use std::ffi::OsString;
use std::io::{BufRead, BufReader, Write};
use std::path::PathBuf;
use std::process::{ChildStdin, Command};
use std::sync::mpsc::{Receiver, RecvTimeoutError, Sender};
use std::sync::{Mutex, PoisonError};
use std::time::{Duration, Instant};

use hew_compile::command::{self, Invocation, Output};
use serde::{Deserialize, Serialize};

use crate::args::{self, OutputFormat, ToolSubcommand};
use crate::failure::{self, Failure, Kind};
use crate::process::ServingChild;
use crate::{diagnostic, RenderStateGuard, COMPILER_STACK_SIZE};

#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
struct Request {
    #[serde(default)]
    id: serde_json::Value,
    args: Vec<String>,
    cwd: Option<PathBuf>,
    timeout_ms: Option<u64>,
}

/// The answer to one request.
#[derive(Debug, Default, Serialize)]
struct Reply {
    id: serde_json::Value,
    /// The exit status, unless a signal or the time limit ended the command.
    exit: Option<i32>,
    signal: Option<i32>,
    timed_out: bool,
    stdout: String,
    stderr: String,
    /// Whether the command had a process of its own: after the one it shared
    /// with others ended early, or where threads cannot have directories.
    alone: bool,
    ms: u64,
}

/// What the parent hands its worker.
#[derive(Debug, Serialize, Deserialize)]
struct Work {
    ticket: u64,
    args: Vec<String>,
    cwd: PathBuf,
}

/// What the worker answers. `output` is missing after a panic.
#[derive(Debug, Serialize, Deserialize)]
struct Done {
    ticket: u64,
    output: Option<Ended>,
}

#[derive(Debug, Serialize, Deserialize)]
struct Ended {
    exit: i32,
    stdout: String,
    stderr: String,
}

pub(crate) fn cmd_batch(args: &args::BatchArgs) {
    let jobs = args
        .jobs
        .or_else(|| std::thread::available_parallelism().ok())
        .map_or(1, std::num::NonZeroUsize::get);
    let ended = if args.worker {
        serve(jobs)
    } else {
        std::env::current_exe()
            .map_err(|error| format!("cannot find this program: {error}"))
            .and_then(|program| {
                let requests = BufReader::new(std::io::stdin());
                Parent::new(jobs, program, std::io::stdout()).run(requests)
            })
    };
    if let Err(error) = ended {
        failure::exit(Kind::Command, error);
    }
}

/// Run one command line, without the program's name, as its own process would.
///
/// # Errors
///
/// Returns the payload of a panic, which leaves this process fit for other
/// commands but the command itself without a result.
pub(crate) fn run_contained(args: &[String]) -> std::thread::Result<Output> {
    let args: Vec<OsString> = std::iter::once("hew".into())
        .chain(args.iter().map(OsString::from))
        .collect();
    let invocation = Invocation {
        json: crate::router::reports_json(&args),
        args: args[1..].to_vec(),
        colour: false,
    };
    let _render = RenderStateGuard::enter(OutputFormat::Text, false);
    let _settings = Settings(Some(diagnostic::take_settings()));
    command::run(invocation, || {
        let cli = crate::router::parse_or_exit(args);
        if let Err(refusal) = admit(&cli) {
            failure::exit_with(&refusal);
        }
        let mut dispatcher = crate::router::MainCommandDispatcher;
        crate::router::dispatch_command(cli.command.as_ref(), &mut dispatcher);
        0
    })
}

struct Settings(Option<diagnostic::Settings>);

impl Drop for Settings {
    fn drop(&mut self) {
        if let Some(settings) = self.0.take() {
            diagnostic::restore_settings(settings);
        }
    }
}

/// Refuse what changes this process or takes over its streams.
fn admit(cli: &args::Cli) -> Result<(), Failure> {
    let refuse = |message: &str| Err(Failure::new(Kind::Usage, message));
    if cli.directory.is_some() {
        return refuse("a batch takes a command's directory as `cwd`, not as `-C`");
    }
    match &cli.command {
        Some(args::Command::Check(check)) if !check.watch => Ok(()),
        Some(args::Command::Build(build)) if !build.watch => Ok(()),
        Some(args::Command::Tool(tool)) if matches!(tool.command, ToolSubcommand::Compile(_)) => {
            Ok(())
        }
        _ => refuse("a batch runs `check`, `build` and `tool compile`, without --watch"),
    }
}

// ---------------------------------------------------------------------------
// Worker
// ---------------------------------------------------------------------------

/// Answer the parent's requests until it closes the input.
fn serve(jobs: usize) -> Result<(), String> {
    let (input, output) = claim_streams().map_err(|error| error.to_string())?;
    let input = Mutex::new(BufReader::new(input));
    let output = Mutex::new(output);
    let next = || {
        let mut line = String::new();
        let read = input
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .read_line(&mut line);
        matches!(read, Ok(1..)).then_some(line)
    };
    let work = || {
        let own_directory = own_directory();
        while let Some(line) = next() {
            let Ok(work) = serde_json::from_str::<Work>(&line) else {
                break;
            };
            // The parent checked the directory, so a failure means that it is
            // gone by now, and the command's own process reports that.
            if own_directory && std::env::set_current_dir(&work.cwd).is_err() {
                break;
            }
            let done = Done {
                ticket: work.ticket,
                output: run_contained(&work.args).ok().map(|output| Ended {
                    exit: output.exit,
                    stdout: output.stdout,
                    stderr: output.stderr,
                }),
            };
            let mut output = output.lock().unwrap_or_else(PoisonError::into_inner);
            if write_line(&mut *output, &done).is_err() {
                break;
            }
        }
    };
    std::thread::scope(|scope| {
        for index in 0..jobs {
            std::thread::Builder::new()
                .name(format!("hew-batch-{index}"))
                .stack_size(COMPILER_STACK_SIZE)
                .spawn_scoped(scope, work)
                .map_err(|error| format!("cannot start a compiler thread: {error}"))?;
        }
        Ok(())
    })
}

/// Give the calling thread a working directory of its own. The threads and
/// processes it starts have the same one.
#[cfg(target_os = "linux")]
fn own_directory() -> bool {
    // SAFETY: the call takes no pointers and only ends the sharing of this
    // thread's working directory, root and file mode mask.
    unsafe { libc::unshare(libc::CLONE_FS) == 0 }
}

#[cfg(not(target_os = "linux"))]
fn own_directory() -> bool {
    false
}

fn write_line(output: &mut impl Write, value: &impl Serialize) -> std::io::Result<()> {
    let mut line = serde_json::to_vec(value)?;
    line.push(b'\n');
    output.write_all(&line)?;
    output.flush()
}

/// Take the pipes to the parent away from the standard streams, so that no
/// linker or other child reads a request or writes into an answer.
#[cfg(unix)]
fn claim_streams() -> std::io::Result<(std::fs::File, std::fs::File)> {
    use std::os::fd::{AsFd as _, AsRawFd as _};
    let input = std::io::stdin().as_fd().try_clone_to_owned()?;
    let output = std::io::stdout().as_fd().try_clone_to_owned()?;
    let null = std::fs::File::open("/dev/null")?;
    // SAFETY: all four descriptors are open, and nothing in this process has
    // used the two it replaces. SIGPIPE is ignored so that a parent that is
    // gone ends the worker through a failed write, after its builds have
    // removed their directories.
    unsafe {
        if libc::dup2(null.as_raw_fd(), 0) < 0 || libc::dup2(2, 1) < 0 {
            return Err(std::io::Error::last_os_error());
        }
        libc::signal(libc::SIGPIPE, libc::SIG_IGN);
    }
    Ok((input.into(), output.into()))
}

#[cfg(windows)]
fn duplicate_win_handle(
    source: windows_sys::Win32::Foundation::HANDLE,
    inherit: bool,
) -> std::io::Result<windows_sys::Win32::Foundation::HANDLE> {
    use windows_sys::Win32::Foundation::{
        DuplicateHandle, DUPLICATE_SAME_ACCESS, FALSE, HANDLE, INVALID_HANDLE_VALUE, TRUE,
    };
    use windows_sys::Win32::System::Threading::GetCurrentProcess;

    if source.is_null() || source == INVALID_HANDLE_VALUE {
        return Err(std::io::Error::new(
            std::io::ErrorKind::BrokenPipe,
            "standard handle is unavailable",
        ));
    }
    let mut cloned: HANDLE = std::ptr::null_mut();
    // SAFETY: `source` is valid per the check above and the pseudo-handle
    // refers to this process.
    let ok = unsafe {
        let process = GetCurrentProcess();
        DuplicateHandle(
            process,
            source,
            process,
            &raw mut cloned,
            0,
            if inherit { TRUE } else { FALSE },
            DUPLICATE_SAME_ACCESS,
        )
    };
    if ok == 0 {
        Err(std::io::Error::last_os_error())
    } else {
        Ok(cloned)
    }
}

#[cfg(windows)]
fn redirect_win_fd(
    target_fd: std::ffi::c_int,
    source: windows_sys::Win32::Foundation::HANDLE,
    flags: std::ffi::c_int,
) -> std::io::Result<windows_sys::Win32::Foundation::HANDLE> {
    use std::ffi::c_int;
    use windows_sys::Win32::Foundation::{
        CloseHandle, SetHandleInformation, HANDLE, HANDLE_FLAG_INHERIT,
    };

    extern "C" {
        fn _open_osfhandle(osfhandle: isize, flags: c_int) -> c_int;
        fn _dup2(fd1: c_int, fd2: c_int) -> c_int;
        fn _close(fd: c_int) -> c_int;
        fn _get_osfhandle(fd: c_int) -> isize;
    }

    let cloned = duplicate_win_handle(source, true)?;
    // SAFETY: `_open_osfhandle` takes ownership of `cloned` on success; on
    // failure we close it here.
    let temp_fd = unsafe { _open_osfhandle(cloned as isize, flags) };
    if temp_fd < 0 {
        let error = std::io::Error::last_os_error();
        // SAFETY: `_open_osfhandle` did not take ownership.
        unsafe {
            CloseHandle(cloned);
        }
        return Err(error);
    }
    // SAFETY: `temp_fd` is live and `target_fd` is 0 or 1.
    let status = unsafe { _dup2(temp_fd, target_fd) };
    let dup_error = (status != 0).then(std::io::Error::last_os_error);
    // SAFETY: `target_fd` owns its own handle after `_dup2` succeeds.
    unsafe {
        _close(temp_fd);
    }
    if let Some(error) = dup_error {
        return Err(error);
    }
    // SAFETY: `target_fd` is open after `_dup2`.
    let installed = unsafe { _get_osfhandle(target_fd) };
    if installed == -1 {
        return Err(std::io::Error::last_os_error());
    }
    let installed = installed as HANDLE;
    // Ensure child processes inheriting stdio receive the redirected
    // standard handle.
    // SAFETY: `installed` is the live handle owned by `target_fd`.
    if unsafe { SetHandleInformation(installed, HANDLE_FLAG_INHERIT, HANDLE_FLAG_INHERIT) } == 0 {
        return Err(std::io::Error::last_os_error());
    }
    Ok(installed)
}

#[cfg(windows)]
fn claim_streams() -> std::io::Result<(std::fs::File, std::fs::File)> {
    use std::ffi::c_int;
    use std::os::windows::io::{AsRawHandle as _, FromRawHandle as _};
    use windows_sys::Win32::Foundation::CloseHandle;
    use windows_sys::Win32::System::Console::{
        GetStdHandle, SetStdHandle, STD_ERROR_HANDLE, STD_INPUT_HANDLE, STD_OUTPUT_HANDLE,
    };

    const O_RDONLY: c_int = 0x0000;
    const O_WRONLY: c_int = 0x0001;

    // Clone the protocol pipes first, non-inheritable, before replacing the
    // standard handles and CRT descriptors.
    // SAFETY: `GetStdHandle` queries the process standard handles.
    let (raw_stdin, raw_stdout, raw_stderr) = unsafe {
        (
            GetStdHandle(STD_INPUT_HANDLE),
            GetStdHandle(STD_OUTPUT_HANDLE),
            GetStdHandle(STD_ERROR_HANDLE),
        )
    };
    let input_handle = duplicate_win_handle(raw_stdin, false)?;
    let output_handle = match duplicate_win_handle(raw_stdout, false) {
        Ok(handle) => handle,
        Err(error) => {
            // SAFETY: `input_handle` is not yet wrapped in a `File`.
            unsafe {
                CloseHandle(input_handle);
            }
            return Err(error);
        }
    };
    // SAFETY: `input_handle` is freshly duplicated and owned uniquely here.
    let input = unsafe { std::fs::File::from_raw_handle(input_handle) };
    // SAFETY: `output_handle` is freshly duplicated and owned uniquely here.
    let output = unsafe { std::fs::File::from_raw_handle(output_handle) };

    let null = std::fs::File::open("NUL")?;
    let null_installed = redirect_win_fd(0, null.as_raw_handle(), O_RDONLY)?;
    let err_installed = redirect_win_fd(1, raw_stderr, O_WRONLY)?;
    // SAFETY: `null_installed` stays open in CRT descriptor 0.
    let stdin_ok = unsafe { SetStdHandle(STD_INPUT_HANDLE, null_installed) } != 0;
    // SAFETY: `err_installed` stays open in CRT descriptor 1.
    let stdout_ok = stdin_ok && unsafe { SetStdHandle(STD_OUTPUT_HANDLE, err_installed) } != 0;
    if !stdout_ok {
        return Err(std::io::Error::last_os_error());
    }
    Ok((input, output))
}

#[cfg(not(any(unix, windows)))]
#[expect(
    clippy::unnecessary_wraps,
    reason = "Unix and Windows can fail, and all targets share one caller"
)]
fn claim_streams() -> std::io::Result<(std::io::Stdin, std::io::Stdout)> {
    Ok((std::io::stdin(), std::io::stdout()))
}

// ---------------------------------------------------------------------------
// Parent
// ---------------------------------------------------------------------------

/// How long a worker without work may take to end by itself.
const WORKER_GRACE: Duration = Duration::from_secs(2);

enum Event {
    Request(String),
    /// No more requests will come.
    InputEnded,
    /// A line from the worker started as this number.
    Answer(u64, String),
    WorkerEnded(u64),
    /// A command that ran in a process of its own.
    Alone(u64, Result<crate::process::Finished, String>),
}

struct Job {
    id: serde_json::Value,
    args: Vec<String>,
    cwd: PathBuf,
    timeout: Option<Duration>,
    /// It gets a process of its own.
    alone: bool,
}

struct Running {
    job: Job,
    started: Instant,
}

impl Running {
    /// When the parent stops waiting. A process of its own keeps its own time.
    fn deadline(&self) -> Option<Instant> {
        self.job
            .timeout
            .filter(|_| !self.job.alone)
            .map(|timeout| self.started + timeout)
    }
}

struct Worker {
    number: u64,
    child: ServingChild,
    input: ChildStdin,
}

struct Parent<Out> {
    jobs: usize,
    program: PathBuf,
    output: Out,
    start: PathBuf,
    threads_have_directories: bool,
    waiting: VecDeque<Job>,
    running: HashMap<u64, Running>,
    worker: Option<Worker>,
    workers_started: u64,
    tickets: u64,
    events: Sender<Event>,
    incoming: Receiver<Event>,
}

impl<Out: Write> Parent<Out> {
    fn new(jobs: usize, program: PathBuf, output: Out) -> Self {
        let (events, incoming) = std::sync::mpsc::channel();
        Self {
            jobs,
            program,
            output,
            start: std::env::current_dir().unwrap_or_default(),
            // A container's policy may refuse it, so ask on a thread that ends.
            threads_have_directories: std::thread::spawn(own_directory).join().unwrap_or(false),
            waiting: VecDeque::new(),
            running: HashMap::default(),
            worker: None,
            workers_started: 0,
            tickets: 0,
            events,
            incoming,
        }
    }

    fn run(mut self, requests: impl BufRead + Send + 'static) -> Result<(), String> {
        let events = self.events.clone();
        std::thread::spawn(move || {
            for line in requests.lines().map_while(Result::ok) {
                if events.send(Event::Request(line)).is_err() {
                    return;
                }
            }
            let _ = events.send(Event::InputEnded);
        });
        let mut input_ended = false;
        while !(input_ended && self.waiting.is_empty() && self.running.is_empty()) {
            let deadline = self.running.values().filter_map(Running::deadline).min();
            let event = match deadline {
                None => self.incoming.recv().map_err(|error| error.to_string())?,
                Some(deadline) => {
                    let left = deadline.saturating_duration_since(Instant::now());
                    match self.incoming.recv_timeout(left) {
                        Ok(event) => event,
                        Err(RecvTimeoutError::Timeout) => {
                            self.expire()?;
                            self.dispatch()?;
                            continue;
                        }
                        Err(error) => return Err(error.to_string()),
                    }
                }
            };
            match event {
                Event::Request(line) if line.trim().is_empty() => {}
                Event::Request(line) => self.accept(&line)?,
                Event::InputEnded => input_ended = true,
                Event::Answer(worker, line) if self.is_current(worker) => self.answer(&line)?,
                Event::WorkerEnded(worker) if self.is_current(worker) => self.worker_ended(),
                Event::Answer(..) | Event::WorkerEnded(_) => {}
                Event::Alone(ticket, finished) => self.finish_alone(ticket, finished)?,
            }
            self.dispatch()?;
        }
        if let Some(worker) = self.worker.take() {
            drop(worker.input);
            worker.child.end(WORKER_GRACE);
        }
        Ok(())
    }

    fn is_current(&self, number: u64) -> bool {
        self.worker
            .as_ref()
            .is_some_and(|worker| worker.number == number)
    }

    fn accept(&mut self, line: &str) -> Result<(), String> {
        let request: Request = serde_json::from_str(line)
            .map_err(|error| format!("a request is not valid: {error}: {line}"))?;
        let cwd = request.cwd.map(|cwd| self.start.join(cwd));
        let elsewhere = cwd.is_some();
        let job = Job {
            id: request.id,
            args: request.args,
            cwd: cwd.unwrap_or_else(|| self.start.clone()),
            timeout: request.timeout_ms.map(Duration::from_millis),
            alone: elsewhere && !self.threads_have_directories,
        };
        if !job.cwd.is_dir() {
            let failure = format!("error: `cwd` is not a directory: {}\n", job.cwd.display());
            let started = Instant::now();
            return self.reply(&Reply {
                exit: Some(Kind::Usage.exit_code()),
                stderr: failure,
                ..Running { job, started }.reply()
            });
        }
        self.waiting.push_back(job);
        Ok(())
    }

    fn dispatch(&mut self) -> Result<(), String> {
        while self.running.len() < self.jobs {
            let Some(job) = self.waiting.pop_front() else {
                break;
            };
            self.tickets += 1;
            let ticket = self.tickets;
            if job.alone {
                self.start_alone(ticket, &job);
            } else {
                let work = Work {
                    ticket,
                    args: job.args.clone(),
                    cwd: job.cwd.clone(),
                };
                // A worker that has just ended leaves the job in `running`,
                // and its end is the next event.
                let _ = write_line(&mut self.worker()?.input, &work);
            }
            let started = Instant::now();
            self.running.insert(ticket, Running { job, started });
        }
        Ok(())
    }

    fn worker(&mut self) -> Result<&mut Worker, String> {
        if self.worker.is_none() {
            self.workers_started += 1;
            let number = self.workers_started;
            let mut command = Command::new(&self.program);
            command
                .args(["tool", "batch", "--worker", "--jobs"])
                .arg(self.jobs.to_string());
            let (child, input, output) = ServingChild::spawn(&mut command)?;
            let events = self.events.clone();
            std::thread::spawn(move || {
                for line in BufReader::new(output).lines().map_while(Result::ok) {
                    if events.send(Event::Answer(number, line)).is_err() {
                        return;
                    }
                }
                let _ = events.send(Event::WorkerEnded(number));
            });
            self.worker = Some(Worker {
                number,
                child,
                input,
            });
        }
        Ok(self.worker.as_mut().expect("the worker was just started"))
    }

    fn start_alone(&self, ticket: u64, job: &Job) {
        let mut command = Command::new(&self.program);
        command.args(&job.args).current_dir(&job.cwd);
        let timeout = job.timeout;
        let events = self.events.clone();
        std::thread::spawn(move || {
            let finished = crate::process::run_to_end(&mut command, timeout);
            let _ = events.send(Event::Alone(ticket, finished));
        });
    }

    fn answer(&mut self, line: &str) -> Result<(), String> {
        let Ok(done) = serde_json::from_str::<Done>(line) else {
            // Something else wrote to the worker's output, so none of its
            // answers can be trusted.
            self.worker_ended();
            return Ok(());
        };
        let Some(running) = self.running.remove(&done.ticket) else {
            return Ok(());
        };
        let Some(ended) = done.output else {
            self.rerun_alone(running.job);
            return Ok(());
        };
        self.reply(&Reply {
            exit: Some(ended.exit),
            stdout: ended.stdout,
            stderr: ended.stderr,
            ..running.reply()
        })
    }

    fn rerun_alone(&mut self, job: Job) {
        self.waiting.push_front(Job { alone: true, ..job });
    }

    /// Take the shared commands in progress out of `running`.
    fn take_shared(&mut self) -> Vec<Running> {
        let mut shared: Vec<_> = self
            .running
            .extract_if(|_, running| !running.job.alone)
            .collect();
        shared.sort_unstable_by_key(|(ticket, _)| std::cmp::Reverse(*ticket));
        shared.into_iter().map(|(_, running)| running).collect()
    }

    fn worker_ended(&mut self) {
        let Some(worker) = self.worker.take() else {
            return;
        };
        drop(worker.input);
        let status = worker.child.end(WORKER_GRACE);
        let shared = self.take_shared();
        eprintln!(
            "hew tool batch: the compiler ended early ({status}); running {} commands again, each alone",
            shared.len()
        );
        for running in shared {
            self.rerun_alone(running.job);
        }
    }

    /// Answer the commands that are out of time. Their threads cannot be
    /// stopped, so the worker goes, and its other commands start over.
    fn expire(&mut self) -> Result<(), String> {
        let now = Instant::now();
        let expired = |running: &Running| running.deadline().is_some_and(|at| at <= now);
        if !self.running.values().any(expired) {
            return Ok(());
        }
        self.worker = None;
        for running in self.take_shared() {
            if expired(&running) {
                self.reply(&Reply {
                    timed_out: true,
                    ..running.reply()
                })?;
            } else {
                self.waiting.push_front(running.job);
            }
        }
        Ok(())
    }

    fn reply(&mut self, reply: &Reply) -> Result<(), String> {
        write_line(&mut self.output, reply)
            .map_err(|error| format!("cannot write an answer: {error}"))
    }

    fn finish_alone(
        &mut self,
        ticket: u64,
        finished: Result<crate::process::Finished, String>,
    ) -> Result<(), String> {
        let Some(running) = self.running.remove(&ticket) else {
            return Ok(());
        };
        let finished = finished?;
        let end = finished.status.map(crate::process::ProgramEnd::of);
        let (exit, signal) = match end {
            Some(crate::process::ProgramEnd::Exited(code)) => (Some(code), None),
            Some(crate::process::ProgramEnd::Signalled(signal)) => (None, Some(signal)),
            None => (None, None),
        };
        self.reply(&Reply {
            exit,
            signal,
            timed_out: end.is_none(),
            stdout: String::from_utf8_lossy(&finished.stdout).into_owned(),
            stderr: String::from_utf8_lossy(&finished.stderr).into_owned(),
            ..running.reply()
        })
    }
}

impl Running {
    fn reply(&self) -> Reply {
        Reply {
            id: self.job.id.clone(),
            alone: self.job.alone,
            ms: u64::try_from(self.started.elapsed().as_millis()).unwrap_or(u64::MAX),
            ..Reply::default()
        }
    }
}

#[cfg(all(test, unix))]
mod tests {
    use super::*;
    use std::os::unix::fs::PermissionsExt as _;

    /// What the parent answers to `requests` when `worker` is the script of
    /// its worker, and any other command prints `alone` and its arguments.
    fn answers(worker: &str, requests: &[serde_json::Value]) -> Vec<serde_json::Value> {
        let dir = tempfile::tempdir().unwrap();
        let program = dir.path().join("hew");
        let script = format!(
            "#!/bin/sh\nif [ \"$1 $2\" = 'tool batch' ]; then\n{worker}\nelse\necho alone \"$@\"\nfi\n"
        );
        std::fs::write(&program, script).unwrap();
        std::fs::set_permissions(&program, std::fs::Permissions::from_mode(0o755)).unwrap();
        let requests: String = requests
            .iter()
            .fold(String::new(), |text, line| text + &format!("{line}\n"));
        let mut output = Vec::new();
        Parent::new(1, program, &mut output)
            .run(std::io::Cursor::new(requests))
            .unwrap();
        String::from_utf8(output)
            .unwrap()
            .lines()
            .map(|line| serde_json::from_str(line).unwrap())
            .collect()
    }

    fn requests() -> [serde_json::Value; 2] {
        [
            serde_json::json!({"id": "a", "args": ["check", "a.hew"]}),
            serde_json::json!({"id": "b", "args": ["check", "b.hew"]}),
        ]
    }

    #[test]
    fn commands_of_a_worker_that_crashes_run_again_alone() {
        let answers = answers("read -r line; kill -SEGV $$", &requests());
        assert_eq!(answers.len(), 2);
        for (answer, name) in answers.iter().zip(["a", "b"]) {
            assert_eq!(answer["id"], name);
            assert_eq!(answer["exit"], 0);
            assert_eq!(answer["alone"], true);
            assert_eq!(answer["stdout"], format!("alone check {name}.hew\n"));
        }
    }

    #[test]
    fn a_command_that_panics_runs_again_alone_and_its_peers_stay() {
        let answers = answers(
            r#"read -r line; echo '{"ticket":1,"output":null}'
read -r line; echo '{"ticket":3,"output":{"exit":1,"stdout":"shared","stderr":""}}'"#,
            &requests(),
        );
        assert_eq!(answers[0]["id"], "a");
        assert_eq!(answers[0]["alone"], true);
        assert_eq!(answers[1]["id"], "b");
        assert_eq!(answers[1]["exit"], 1);
        assert_eq!(answers[1]["stdout"], "shared");
        assert_eq!(answers[1]["alone"], false);
    }

    #[test]
    fn a_command_that_is_out_of_time_ends_with_its_worker() {
        let mut requests = requests();
        requests[0]["timeout_ms"] = 1.into();
        requests[1]["timeout_ms"] = 1.into();
        let answers = answers("exec sleep 600", &requests);
        assert_eq!(answers.len(), 2);
        for answer in answers {
            assert_eq!(answer["timed_out"], true);
            assert_eq!(answer["exit"], serde_json::Value::Null);
        }
    }
}

#[cfg(all(test, windows))]
mod windows_tests {
    use super::*;
    use std::io::Read as _;
    use std::process::Stdio;

    const PROBE_ENV: &str = "HEW_BATCH_CLAIM_STREAMS_PROBE";

    #[test]
    fn claim_streams_isolates_protocol_pipes_from_stray_stdout() {
        if std::env::var_os(PROBE_ENV).is_some() {
            let (mut input, mut output) = claim_streams().expect("claim_streams succeeds");
            // Stray writes from Rust, a child process, and stdin reads must
            // stay off the protocol pipes.
            println!("stray-rust-stdout");
            std::io::stdout().flush().unwrap();
            let status = Command::new("cmd")
                .args(["/C", "echo stray-child-stdout"])
                .status()
                .expect("spawn cmd");
            assert!(status.success());

            let mut from_stdin = String::new();
            std::io::stdin().read_to_string(&mut from_stdin).unwrap();
            assert!(from_stdin.is_empty(), "redirected stdin must be empty");

            let mut request = String::new();
            BufReader::new(&mut input).read_line(&mut request).unwrap();
            assert_eq!(request, "ping\n");
            output.write_all(b"pong\n").unwrap();
            output.flush().unwrap();
            return;
        }

        let current = std::env::current_exe().unwrap();
        let mut child = Command::new(current)
            .args([
                "--exact",
                "batch::windows_tests::claim_streams_isolates_protocol_pipes_from_stray_stdout",
                "--nocapture",
            ])
            .env(PROBE_ENV, "1")
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .unwrap();
        child.stdin.as_mut().unwrap().write_all(b"ping\n").unwrap();
        drop(child.stdin.take());
        let output = child.wait_with_output().unwrap();
        let stdout = String::from_utf8_lossy(&output.stdout);
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            output.status.success(),
            "probe failed\nstdout: {stdout}\nstderr: {stderr}"
        );
        assert!(
            stdout.lines().any(|line| line == "pong"),
            "missing protocol reply on stdout: {stdout}"
        );
        assert!(
            !stdout.contains("stray-rust-stdout"),
            "rust stdout leaked to protocol pipe: {stdout}"
        );
        assert!(
            !stdout.contains("stray-child-stdout"),
            "child stdout leaked to protocol pipe: {stdout}"
        );
        assert!(
            stderr.contains("stray-rust-stdout"),
            "missing rust stdout on stderr: {stderr}"
        );
        assert!(
            stderr.contains("stray-child-stdout"),
            "missing child stdout on stderr: {stderr}"
        );
    }
}
