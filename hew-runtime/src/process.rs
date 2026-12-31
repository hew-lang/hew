//! Hew runtime: child process spawning and management.
//!
//! Runs commands to completion with captured output, or starts a child with
//! inherited, null or piped stdio. A child's pipes become `Stream<bytes>` and
//! `Sink<bytes>` owners; output waits on the I/O reactor and is a select source
//! on every native host. The child handle owns the process until it is
//! reaped: the PID cannot be reused while a signal can still name it, and the
//! reaped status is cached so a second wait returns it again. A wait parks on
//! a stream that ends when the child exits (see [`hew_process_exit_stream`]),
//! so it holds no thread. Command and argument inputs borrow managed handles
//! and reject interior NUL before crossing the OS boundary. Capture and lossy
//! UTF-8 decoding belong to the standard library's concurrent stream consumers.

use crate::stream::HewStreamPair;
use crate::util::{cstr_to_str, MutexExt};
use crate::vec::{ElemKind, HewTypeOwnershipKind, HewVec};
use hew_cabi::string::{string_from_str, string_to_cstring, HewString};
use std::process::{Command, ExitStatus, Stdio};

#[cfg(unix)]
mod exit_watch;
#[cfg(unix)]
pub(crate) use exit_watch::ExitWatch;
#[cfg(windows)]
pub(crate) mod windows_pipe;

/// Handle to a started child process. It owns the process until it is
/// reaped and caches the status from then on. Concurrent waits share it, so
/// reaping, signalling and opening an exit watch all hold its lock: none can
/// name the process ID after the reap frees it.
pub struct HewProcess {
    state: std::sync::Mutex<ChildState>,
    /// The OS error that kept the last wait from watching the child.
    wait_error: std::sync::atomic::AtomicI32,
}

struct ChildState {
    child: std::process::Child,
    status: Option<ExitStatus>,
    /// The child leads a process group that ends with it.
    #[cfg(unix)]
    group: bool,
    #[cfg(windows)]
    output: [Option<std::fs::File>; 2],
}

impl std::fmt::Debug for HewProcess {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("HewProcess").finish_non_exhaustive()
    }
}

/// The signal that ended a process, if a signal did.
fn terminating_signal(status: ExitStatus) -> Option<i32> {
    #[cfg(unix)]
    {
        std::os::unix::process::ExitStatusExt::signal(&status)
    }
    #[cfg(not(unix))]
    {
        let _ = status;
        None
    }
}

/// The exit code, or the signal number for a signalled process.
fn status_number(status: ExitStatus) -> i64 {
    terminating_signal(status)
        .map_or_else(|| i64::from(status.code().unwrap_or_default()), i64::from)
}

impl ChildState {
    #[cfg(not(unix))]
    fn try_reap(&mut self) -> std::io::Result<Option<ExitStatus>> {
        self.child.try_wait()
    }

    #[cfg(not(unix))]
    fn kill(&mut self) -> std::io::Result<()> {
        self.child.kill()
    }

    /// Reap the child if it has exited. The rest of its group is killed first:
    /// until the reap, the child's ID still names the group.
    #[cfg(unix)]
    fn try_reap(&mut self) -> std::io::Result<Option<ExitStatus>> {
        if self.group {
            if !self.exited()? {
                return Ok(None);
            }
            // Fails when the exited child was the only member.
            let _ = self.signal(libc::SIGKILL);
        }
        self.child.try_wait()
    }

    #[cfg(unix)]
    fn kill(&mut self) -> std::io::Result<()> {
        self.signal(libc::SIGKILL)
    }

    /// Whether the unreaped child has exited, leaving it unreaped.
    #[cfg(unix)]
    fn exited(&self) -> std::io::Result<bool> {
        // SAFETY: all-zero is a valid `siginfo_t`, and its zero `si_pid` is
        // what `waitid` leaves when no child has changed state.
        let mut info: libc::siginfo_t = unsafe { std::mem::zeroed() };
        #[allow(trivial_numeric_casts, reason = "FreeBSD's `id_t` is wider than `u32`")]
        let id = self.child.id() as libc::id_t;
        // SAFETY: `info` is writable, and the ID names this unreaped child.
        let result = unsafe {
            libc::waitid(
                libc::P_PID,
                id,
                &raw mut info,
                libc::WEXITED | libc::WNOHANG | libc::WNOWAIT,
            )
        };
        if result != 0 {
            return Err(std::io::Error::last_os_error());
        }
        // SAFETY: a successful `waitid` initialized `info`.
        Ok(unsafe { info.si_pid() } != 0)
    }

    /// Signal the unreaped child, and its group if it leads one.
    #[cfg(unix)]
    fn signal(&self, signal: libc::c_int) -> std::io::Result<()> {
        let pid = libc::pid_t::try_from(self.child.id())
            .map_err(|_| std::io::Error::from_raw_os_error(libc::EINVAL))?;
        // SAFETY: the child is unreaped, so its ID still names it and its group.
        if unsafe { libc::kill(if self.group { -pid } else { pid }, signal) } == 0 {
            return Ok(());
        }
        let error = std::io::Error::last_os_error();
        // macOS refuses to signal a group whose only member has exited.
        if self.group && self.exited()? {
            return Ok(());
        }
        Err(error)
    }
}

/// Copy and validate a managed command or argument at the OS boundary.
unsafe fn process_input(value: *const HewString, context: &str) -> Option<String> {
    // SAFETY: the caller holds a live managed owner for this copy.
    let Ok(foreign) = (unsafe { string_to_cstring(value) }) else {
        crate::set_last_error(format!("{context}: input contains interior NUL"));
        return None;
    };
    // CString and String use Rust ownership; no raw allocation escapes.
    Some(foreign.into_string().expect("managed input is UTF-8"))
}

/// Refuse a new process once a termination request closed root admission,
/// leaving the reason in the last-error slot.
fn refused_for_shutdown(context: &str) -> bool {
    let refused = crate::shutdown::refuses_new_root_work();
    if refused {
        crate::set_last_error(crate::shutdown::refusal_message(context));
    }
    refused
}

impl HewProcess {
    fn status(&self) -> Option<ExitStatus> {
        self.state.lock_or_recover().status
    }

    /// Reap the child if it has exited, without waiting.
    fn poll(&self) -> std::io::Result<Option<ExitStatus>> {
        let mut state = self.state.lock_or_recover();
        if state.status.is_none() {
            state.status = state.try_reap()?;
        }
        Ok(state.status)
    }

    /// Kill an unreaped child and reap it, so dropping a handle never leaves
    /// a running process or a zombie behind.
    fn kill_and_reap(&self) {
        let mut state = self.state.lock_or_recover();
        if state.status.is_some() {
            return;
        }
        let kill_error = state.kill().err();
        match state.child.wait() {
            Ok(status) => state.status = Some(status),
            Err(wait_error) => crate::set_last_error(match kill_error {
                Some(kill_error) => format!(
                    "hew_process_drop: kill failed: {kill_error}; wait failed: {wait_error}"
                ),
                None => format!("hew_process_drop: {wait_error}"),
            }),
        }
    }
}

/// Convert a `Vec<String>`-backed [`HewVec`] into owned Rust strings.
///
/// # Safety
///
/// `args` must be either null (treated as an empty argument vector) or a valid
/// `HewVec` pointer containing string elements.
unsafe fn hewvec_string_args(arg_vec: *mut HewVec, context: &str) -> Option<Vec<String>> {
    if arg_vec.is_null() {
        return Some(Vec::new());
    }

    // SAFETY: caller guarantees arg_vec is a valid HewVec pointer.
    let args_ref = unsafe { &*arg_vec };
    let pointer_size = core::mem::size_of::<*const HewString>();
    let strings = if args_ref.layout.is_null() {
        args_ref.elem_kind == ElemKind::String
    } else {
        // SAFETY: a descriptor-backed vector owns its live layout storage.
        let layout = unsafe { &*args_ref.layout };
        layout.ownership_kind == HewTypeOwnershipKind::String
            && layout.size == pointer_size
            && layout.align == core::mem::align_of::<*const HewString>()
    };
    if !strings || args_ref.elem_size != pointer_size {
        crate::set_last_error(format!("{context}: args must be Vec<String>"));
        return None;
    }

    let mut owned_args = Vec::with_capacity(args_ref.len);
    for index in 0..args_ref.len {
        #[expect(
            clippy::cast_ptr_alignment,
            reason = "validated string vector storage preserves pointer alignment"
        )]
        // SAFETY: the exact string tag and geometry describe live managed
        // handle slots. This call borrows the vector throughout conversion;
        // no retain or release is needed to copy each string into Rust.
        let raw_arg = unsafe { args_ref.data.cast::<*const HewString>().add(index).read() };
        // SAFETY: raw_arg is borrowed from this live string vector.
        owned_args.push(unsafe { process_input(raw_arg, context) }?);
    }

    Some(owned_args)
}

// ---------------------------------------------------------------------------
// C ABI exports
// ---------------------------------------------------------------------------

/// Build a [`Command`] that runs `cmd_str` through the platform's system shell:
/// `sh -c "cmd"` on Unix, `cmd /C "cmd"` on Windows.
fn shell_command(cmd_str: &str) -> Command {
    #[cfg(windows)]
    {
        let mut command = Command::new("cmd");
        command.arg("/C").arg(cmd_str);
        command
    }
    #[cfg(not(windows))]
    {
        let mut command = Command::new("sh");
        command.arg("-c").arg(cmd_str);
        command
    }
}

/// `std.process.Stdio` in declaration order.
fn stdio(code: i32, context: &str) -> Option<Stdio> {
    match code {
        0 => Some(Stdio::inherit()),
        1 => Some(Stdio::null()),
        2 => Some(Stdio::piped()),
        _ => {
            crate::set_last_error(format!("{context}: unknown stdio mode {code}"));
            None
        }
    }
}

/// Start `program` with `args` (never through a shell) and the given stdio
/// modes: 0 inherit, 1 null, 2 piped.
///
/// Returns a heap-allocated [`HewProcess`], or null with the failure in the
/// last-error slot. The caller releases it with [`hew_process_drop`].
///
/// # Safety
///
/// `program` must be a live managed handle, or null (empty). `args` must be
/// null or a valid `Vec<String>`-backed [`HewVec`].
#[no_mangle]
pub unsafe extern "C" fn hew_process_start(
    program: *const HewString,
    args: *mut HewVec,
    stdin: i32,
    stdout: i32,
    stderr: i32,
) -> *mut HewProcess {
    const CONTEXT: &str = "hew_process_start";
    crate::file_io::clear_file_io_error();
    if refused_for_shutdown(CONTEXT) {
        return std::ptr::null_mut();
    }
    // SAFETY: program is a borrowed managed handle at this ABI boundary.
    let Some(program) = (unsafe { process_input(program, CONTEXT) }) else {
        return std::ptr::null_mut();
    };
    // SAFETY: args is either null or a valid Vec<String>-backed HewVec.
    let Some(args) = (unsafe { hewvec_string_args(args, CONTEXT) }) else {
        return std::ptr::null_mut();
    };
    let mut command = Command::new(&program);
    command.args(args);
    spawn_child(command, &program, stdin, stdout, stderr, false, CONTEXT)
}

/// Start a child with per-child environment and working-directory options.
///
/// `inherit` preserves the parent's environment when true; otherwise the child
/// starts with an empty environment. Parallel `names` and `values` vectors apply
/// bindings in order (last wins, using the host's name comparison). `has_cwd`
/// distinguishes inheritance from an explicit `cwd`. `group` starts the child
/// as the leader of a new process group, which ends with it; Windows refuses
/// it. No parent state changes.
/// Validation diagnostics never include environment values.
///
/// Returns the same owned handle as [`hew_process_start`], or null with a
/// diagnostic. Stdio, exit watching, cancellation and reaping are unchanged.
///
/// # Safety
///
/// `program` and `cwd` must be live managed handles or null (empty). `args`,
/// `names` and `values` must be null or valid string-backed [`HewVec`] pointers.
#[no_mangle]
pub unsafe extern "C" fn hew_process_start_with_options(
    program: *const HewString,
    args: *mut HewVec,
    stdin: i32,
    stdout: i32,
    stderr: i32,
    inherit: bool,
    names: *mut HewVec,
    values: *mut HewVec,
    has_cwd: bool,
    cwd: *const HewString,
    group: bool,
) -> *mut HewProcess {
    const CONTEXT: &str = "hew_process_start_with_options";
    crate::file_io::clear_file_io_error();
    if refused_for_shutdown(CONTEXT) {
        return std::ptr::null_mut();
    }
    // SAFETY: all input owners are borrowed through this ABI call.
    let inputs = unsafe {
        (
            process_input(program, CONTEXT),
            hewvec_string_args(args, CONTEXT),
            hewvec_string_args(names, CONTEXT),
            hewvec_string_args(values, CONTEXT),
        )
    };
    let (Some(program), Some(args), Some(names), Some(values)) = inputs else {
        return std::ptr::null_mut();
    };
    if names.len() != values.len() {
        crate::set_last_error(format!("{CONTEXT}: environment vector lengths differ"));
        return std::ptr::null_mut();
    }
    if names
        .iter()
        .any(|name| name.is_empty() || name.contains('='))
    {
        crate::set_last_error(format!("{CONTEXT}: invalid environment variable name"));
        return std::ptr::null_mut();
    }
    let mut command = Command::new(&program);
    command.args(args);
    if !inherit {
        command.env_clear();
    }
    command.envs(names.into_iter().zip(values));
    if has_cwd {
        // SAFETY: cwd is borrowed through this ABI call.
        let Some(cwd) = (unsafe { process_input(cwd, CONTEXT) }) else {
            return std::ptr::null_mut();
        };
        if cwd.is_empty() {
            crate::set_last_error(format!("{CONTEXT}: empty working directory"));
            return std::ptr::null_mut();
        }
        command.current_dir(cwd);
    }
    #[cfg(unix)]
    if group {
        std::os::unix::process::CommandExt::process_group(&mut command, 0);
    }
    #[cfg(not(unix))]
    if group {
        crate::set_last_error(format!("{CONTEXT}: this system has no process groups"));
        return std::ptr::null_mut();
    }
    spawn_child(command, &program, stdin, stdout, stderr, group, CONTEXT)
}

/// Start a captured shell command without waiting for it to finish.
///
/// The shell follows the same platform contract as `std.process.run`.
/// Stdin is null and both output streams are piped to the returned child.
///
/// # Safety
/// `command` is a live borrowed managed string or null (empty).
#[no_mangle]
pub unsafe extern "C" fn hew_process_start_shell(command: *const HewString) -> *mut HewProcess {
    const CONTEXT: &str = "hew_process_run";
    crate::file_io::clear_file_io_error();
    if refused_for_shutdown(CONTEXT) {
        return std::ptr::null_mut();
    }
    // SAFETY: the caller lends this managed command through submission.
    let Some(command) = (unsafe { process_input(command, CONTEXT) }) else {
        return std::ptr::null_mut();
    };
    spawn_child(shell_command(&command), &command, 1, 2, 2, false, CONTEXT)
}

fn spawn_child(
    mut command: Command,
    program: &str,
    stdin: i32,
    stdout: i32,
    stderr: i32,
    #[cfg_attr(
        not(unix),
        expect(unused_variables, reason = "refused before the spawn")
    )]
    group: bool,
    context: &str,
) -> *mut HewProcess {
    #[cfg(windows)]
    let output_modes = [stdout, stderr];
    let (Some(stdin), Some(stdout), Some(stderr)) = (
        stdio(stdin, context),
        stdio(stdout, context),
        stdio(stderr, context),
    ) else {
        return std::ptr::null_mut();
    };
    #[cfg(windows)]
    let mut output = [None, None];
    #[cfg(windows)]
    let (stdout, stderr) = {
        let mut modes = [stdout, stderr];
        for (index, code) in output_modes.into_iter().enumerate() {
            if code == 2 {
                match windows_pipe::output_pipe() {
                    Ok((parent, child)) => {
                        output[index] = Some(parent);
                        modes[index] = Stdio::from(child);
                    }
                    Err(error) => {
                        crate::set_last_error(format!("{context}: create output pipe: {error}"));
                        return std::ptr::null_mut();
                    }
                }
            }
        }
        let [stdout, stderr] = modes;
        (stdout, stderr)
    };
    command.stdin(stdin).stdout(stdout).stderr(stderr);
    // An inheriting child shares stdout and stderr: queued output goes first.
    crate::output::flush();
    let spawned = {
        // macOS creates stdio pipes with pipe() followed by FD_CLOEXEC.
        // Keep another spawn from inheriting an end before that flag is set.
        // Remove this guard once supported Rust/macOS creates them atomically.
        #[cfg(target_os = "macos")]
        static SPAWN_LOCK: std::sync::Mutex<()> = std::sync::Mutex::new(());
        #[cfg(target_os = "macos")]
        let _spawn_guard = SPAWN_LOCK.lock_or_recover();
        // Setup, flushing and the spawn lock can all consume the remaining budget.
        if crate::request_deadline::RequestDeadline::io_cap().expired() {
            crate::file_io::set_file_io_error(context, &std::io::ErrorKind::TimedOut.into());
            return std::ptr::null_mut();
        }
        crate::shutdown_signal::unconfined(|| command.spawn())
    };
    match spawned {
        Ok(child) => {
            crate::file_io::clear_file_io_error();
            Box::into_raw(Box::new(HewProcess {
                state: std::sync::Mutex::new(ChildState {
                    child,
                    status: None,
                    #[cfg(unix)]
                    group,
                    #[cfg(windows)]
                    output,
                }),
                wait_error: std::sync::atomic::AtomicI32::new(0),
            }))
        }
        Err(error) => {
            let error = match command.get_current_dir() {
                Some(directory) => working_directory_error(directory, error),
                None => error,
            };
            crate::file_io::set_file_io_error(
                &format!("{context}: failed to execute '{program}'"),
                &error,
            );
            std::ptr::null_mut()
        }
    }
}

/// Classify a failed spawn with an explicit working directory by that
/// directory, so a missing one is `NotFound` and a file is `NotADirectory`
/// on every host.
///
/// The spawn's own error cannot tell them apart everywhere. Windows reports
/// both as `ERROR_DIRECTORY`. macOS 15's `posix_spawnp` (Libc-1698) turns the
/// kernel's `ENOTDIR` for a file into `ENOENT`, even for a program path that
/// needs no `PATH` search. Only those two kinds are reclassified: any other
/// failure, and a failure with a usable directory, keeps the spawn's error.
fn working_directory_error(directory: &std::path::Path, error: std::io::Error) -> std::io::Error {
    use std::io::ErrorKind;
    if !matches!(error.kind(), ErrorKind::NotFound | ErrorKind::NotADirectory) {
        return error;
    }
    match std::fs::metadata(directory) {
        Err(lookup) => lookup,
        Ok(metadata) if metadata.is_dir() || error.kind() == ErrorKind::NotADirectory => error,
        #[cfg(unix)]
        Ok(_) => std::io::Error::from_raw_os_error(libc::ENOTDIR),
        #[cfg(not(unix))]
        Ok(_) => ErrorKind::NotADirectory.into(),
    }
}

/// Report whether `proc` is a live child handle; [`hew_process_start`]
/// returns null when the launch fails.
///
/// # Safety
///
/// `proc` must be a valid pointer to a [`HewProcess`], or null.
#[no_mangle]
pub unsafe extern "C" fn hew_process_is_valid(proc: *mut HewProcess) -> bool {
    !proc.is_null()
}

/// The child's operating-system process ID.
///
/// # Safety
///
/// `proc` must be a valid pointer to a [`HewProcess`].
#[no_mangle]
pub unsafe extern "C" fn hew_process_id(proc: *mut HewProcess) -> i64 {
    if proc.is_null() {
        return -1;
    }
    // SAFETY: proc is a live HewProcess per caller contract.
    i64::from(unsafe { &*proc }.state.lock_or_recover().child.id())
}

/// The parent's end of a child pipe as a file.
#[cfg(unix)]
fn file(handle: impl Into<std::os::fd::OwnedFd>) -> std::fs::File {
    std::fs::File::from(handle.into())
}

/// The parent's end of a child pipe as a file.
#[cfg(windows)]
fn file(handle: impl Into<std::os::windows::io::OwnedHandle>) -> std::fs::File {
    std::fs::File::from(handle.into())
}

/// Take the parent's end of the child's stdin (0), stdout (1) or stderr (2)
/// pipe as a stream pair holding only that half. Returns null when the stream
/// was not piped or was already taken.
///
/// # Safety
///
/// `proc` must be a valid pointer to a [`HewProcess`].
#[no_mangle]
pub unsafe extern "C" fn hew_process_take_pipe(
    proc: *mut HewProcess,
    which: i32,
) -> *mut HewStreamPair {
    if proc.is_null() {
        return std::ptr::null_mut();
    }
    // SAFETY: proc is a live HewProcess per caller contract.
    let mut state = unsafe { &*proc }.state.lock_or_recover();
    #[cfg(windows)]
    if which == 1 || which == 2 {
        return state.output[usize::from(which == 2)]
            .take()
            .map_or(std::ptr::null_mut(), crate::stream::child_pipe_stream);
    }
    let child = &mut state.child;
    let pair = match which {
        0 => child
            .stdin
            .take()
            .map(|pipe| crate::stream::child_pipe_sink(file(pipe))),
        1 => child
            .stdout
            .take()
            .map(|pipe| crate::stream::child_pipe_stream(file(pipe))),
        2 => child
            .stderr
            .take()
            .map(|pipe| crate::stream::child_pipe_stream(file(pipe))),
        _ => None,
    };
    pair.unwrap_or(std::ptr::null_mut())
}

/// A stream with no items that ends once the child has exited, leaving it
/// unreaped: `Child.wait` reads it to park until the exit, holding no thread,
/// then reaps. Each wait takes its own stream; dropping it, as a cancelled
/// wait does, withdraws the watch. A child already reaped gets a stream that
/// has ended. Returns null when the OS refuses the watch;
/// [`hew_process_wait_error`] then has its error.
///
/// On Unix the stream waits on the I/O reactor for a pidfd (Linux) or a
/// kqueue `EVFILT_PROC` filter (FreeBSD, macOS). On Windows the system thread
/// pool's wait on the process handle ends it.
///
/// # Safety
///
/// `proc` must be a valid pointer to a [`HewProcess`].
#[no_mangle]
pub unsafe extern "C" fn hew_process_exit_stream(proc: *mut HewProcess) -> *mut HewStreamPair {
    if proc.is_null() {
        return std::ptr::null_mut();
    }
    // SAFETY: proc is a live HewProcess per caller contract.
    let proc = unsafe { &*proc };
    // Held while the watch names the child, so no concurrent wait reaps it
    // and frees its ID first.
    let state = proc.state.lock_or_recover();
    if state.status.is_some() {
        return crate::stream::ended_stream();
    }
    #[cfg(unix)]
    let watched = ExitWatch::open(state.child.id()).map(crate::stream::child_exit_stream);
    #[cfg(windows)]
    let watched = {
        use std::os::windows::io::AsHandle;
        state
            .child
            .as_handle()
            .try_clone_to_owned()
            .and_then(crate::stream::child_exit_stream)
    };
    drop(state);
    watched.unwrap_or_else(|error| {
        proc.wait_error.store(
            error.raw_os_error().unwrap_or(libc::EIO),
            std::sync::atomic::Ordering::SeqCst,
        );
        std::ptr::null_mut()
    })
}

/// The OS error that kept the last [`hew_process_exit_stream`] from
/// watching the child.
///
/// # Safety
///
/// `proc` must be a valid pointer to a [`HewProcess`].
#[no_mangle]
pub unsafe extern "C" fn hew_process_wait_error(proc: *mut HewProcess) -> i32 {
    if proc.is_null() {
        return libc::EINVAL;
    }
    // SAFETY: proc is a live HewProcess per caller contract.
    unsafe { &*proc }
        .wait_error
        .load(std::sync::atomic::Ordering::SeqCst)
}

/// Reap the child if it has exited, without waiting: 1 when it has (its
/// status is then cached), 0 while it runs, or the negated OS error.
///
/// # Safety
///
/// `proc` must be a valid pointer to a [`HewProcess`].
#[no_mangle]
pub unsafe extern "C" fn hew_process_poll(proc: *mut HewProcess) -> i32 {
    if proc.is_null() {
        return -libc::EINVAL;
    }
    // SAFETY: proc is a live HewProcess per caller contract.
    match unsafe { (*proc).poll() } {
        Ok(Some(_)) => 1,
        Ok(None) => 0,
        Err(error) => -error.raw_os_error().unwrap_or(libc::EIO),
    }
}

/// Whether the reaped child was ended by a signal. Valid after
/// [`hew_process_poll`] answered 1.
///
/// # Safety
///
/// `proc` must be a valid pointer to a [`HewProcess`].
#[no_mangle]
pub unsafe extern "C" fn hew_process_signalled(proc: *mut HewProcess) -> bool {
    if proc.is_null() {
        return false;
    }
    // SAFETY: proc is a live HewProcess per caller contract.
    unsafe { &*proc }
        .status()
        .is_some_and(|status| terminating_signal(status).is_some())
}

/// The reaped child's exit code, or its signal number when signalled. Valid
/// after [`hew_process_poll`] answered 1.
///
/// # Safety
///
/// `proc` must be a valid pointer to a [`HewProcess`].
#[no_mangle]
pub unsafe extern "C" fn hew_process_status(proc: *mut HewProcess) -> i64 {
    if proc.is_null() {
        return 0;
    }
    // SAFETY: proc is a live HewProcess per caller contract.
    unsafe { &*proc }.status().map_or(0, status_number)
}

/// Ask the child to stop (`force` false: SIGTERM) or stop it (`force` true:
/// SIGKILL). Windows has one way to stop a process, so both terminate it. A
/// reaped child is not signalled. Returns 0, or the OS error.
///
/// # Safety
///
/// `proc` must be a valid pointer to a [`HewProcess`].
#[no_mangle]
pub unsafe extern "C" fn hew_process_signal(proc: *mut HewProcess, force: bool) -> i32 {
    if proc.is_null() {
        return libc::EINVAL;
    }
    #[cfg_attr(
        unix,
        expect(unused_mut, reason = "only Windows kills through the Child")
    )]
    // SAFETY: proc is a live HewProcess per caller contract.
    let mut state = unsafe { &*proc }.state.lock_or_recover();
    if state.status.is_some() {
        return 0;
    }
    #[cfg(unix)]
    let result = state.signal(if force { libc::SIGKILL } else { libc::SIGTERM });
    #[cfg(not(unix))]
    let result = {
        let _ = force;
        state.child.kill()
    };
    match result {
        Ok(()) => 0,
        Err(error) => error.raw_os_error().unwrap_or(libc::EIO),
    }
}

/// Release a [`HewProcess`] at scope exit. A child still running is killed
/// and reaped first, so no process or zombie outlives its owner.
///
/// # Safety
///
/// `p` must be a pointer previously returned by [`hew_process_start`],
/// and must not have been freed already. Null is accepted (no-op).
#[no_mangle]
pub unsafe extern "C" fn hew_process_drop(p: *mut HewProcess) {
    if p.is_null() {
        return;
    }
    // SAFETY: p was allocated with Box::into_raw and has not been freed.
    let proc = unsafe { Box::from_raw(p) };
    let _ = proc.poll();
    proc.kill_and_reap();
}

/// Return an owned managed copy of the current thread's last process error.
#[no_mangle]
pub extern "C" fn hew_process_last_error() -> *mut HewString {
    let ptr = crate::hew_last_error();
    if ptr.is_null() {
        return string_from_str("");
    }
    // SAFETY: ptr comes from thread-local storage and remains valid until the
    // next error mutation; we duplicate it immediately.
    let Some(text) = (unsafe { cstr_to_str(&ptr, "hew_process_last_error") }) else {
        return std::ptr::null_mut();
    };
    string_from_str(text)
}

// ---------------------------------------------------------------------------
// Tests
// ---------------------------------------------------------------------------

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_string::ManagedString;
    use hew_cabi::string::string_as_str;
    use std::ffi::CStr;

    /// Helper: read the thread-local last error string.
    ///
    /// # Safety
    ///
    /// The runtime must have already populated `hew_last_error()` for this thread.
    unsafe fn read_last_error() -> String {
        let ptr = crate::hew_last_error();
        assert!(!ptr.is_null(), "expected hew_last_error to be populated");
        // SAFETY: hew_last_error returns a borrowed NUL-terminated TLS diagnostic,
        // valid until the next error update on this thread.
        unsafe { CStr::from_ptr(ptr) }.to_str().unwrap().to_owned()
    }

    /// A managed `Vec<String>` holding `args`; the caller frees it.
    fn string_vec(items: &[&str]) -> *mut HewVec {
        // SAFETY: each pushed managed value is retained by the vector.
        unsafe {
            let mut strings = crate::vec::hew_vec_new_str();
            for item in items {
                let value = ManagedString::new(item);
                crate::vec::hew_vec_push_str(&raw mut strings, value.as_ptr());
            }
            strings
        }
    }

    /// Start `program` with every stdio mode set to `mode`.
    fn start(program: &str, args: &[&str], mode: i32) -> *mut HewProcess {
        let program = ManagedString::new(program);
        let args = string_vec(args);
        // SAFETY: the program and argv stay live through the call.
        unsafe {
            let child = hew_process_start(program.as_ptr(), args, mode, mode, mode);
            crate::vec::hew_vec_free(args);
            child
        }
    }

    /// Block until the child exits and reap it, caching its status.
    fn wait(child: *mut HewProcess) -> (bool, i64) {
        // SAFETY: the test owns this live child.
        unsafe {
            {
                let mut state = (*child).state.lock_or_recover();
                let status = state.child.wait().unwrap();
                state.status = Some(status);
            }
            assert_eq!(hew_process_poll(child), 1);
            (hew_process_signalled(child), hew_process_status(child))
        }
    }

    fn start_options(
        program: &str,
        args: &[&str],
        inherit: bool,
        bindings: &[(&str, &str)],
        cwd: Option<&str>,
    ) -> *mut HewProcess {
        let program = ManagedString::new(program);
        let directory = ManagedString::new(cwd.unwrap_or_default());
        let args = string_vec(args);
        let names = string_vec(&bindings.iter().map(|(name, _)| *name).collect::<Vec<_>>());
        let values = string_vec(&bindings.iter().map(|(_, value)| *value).collect::<Vec<_>>());
        // SAFETY: all managed inputs remain live until the call returns.
        unsafe {
            let child = hew_process_start_with_options(
                program.as_ptr(),
                args,
                1,
                2,
                2,
                inherit,
                names,
                values,
                cwd.is_some(),
                directory.as_ptr(),
                false,
            );
            for vector in [args, names, values] {
                crate::vec::hew_vec_free(vector);
            }
            child
        }
    }

    #[test]
    fn options_reject_invalid_inputs_without_disclosing_values() {
        let secret = "environment-value-not-for-diagnostics";
        for bindings in [
            vec![("", secret)],
            vec![("BAD=NAME", secret)],
            vec![("BAD\0NAME", secret)],
            vec![("NAME", "environment-value-not-for-diagnostics\0")],
        ] {
            assert!(start_options("unused", &[], false, &bindings, None).is_null());
            // SAFETY: this thread's failed call populated the last-error slot.
            unsafe {
                assert!(!read_last_error().contains(secret));
                crate::hew_clear_error();
            }
        }
        for directory in ["", "bad\0directory"] {
            assert!(start_options("unused", &[], true, &[], Some(directory)).is_null());
        }
        let program = ManagedString::new("unused");
        let names = string_vec(&["NAME"]);
        // SAFETY: a valid name vector with mismatched empty values is refused.
        unsafe {
            assert!(hew_process_start_with_options(
                program.as_ptr(),
                std::ptr::null_mut(),
                1,
                2,
                2,
                false,
                names,
                std::ptr::null_mut(),
                false,
                std::ptr::null(),
                false,
            )
            .is_null());
            assert!(read_last_error().contains("lengths differ"));
            crate::vec::hew_vec_free(names);
            crate::hew_clear_error();
        }
    }

    #[test]
    fn options_report_a_missing_cwd_as_not_found_and_a_file_as_a_launch_failure() {
        use crate::stream_error::{IO_ERROR_KIND_NOT_FOUND, IO_ERROR_KIND_UNCLASSIFIED};
        let program = std::env::current_exe().expect("test binary path");
        let program = program.to_str().expect("UTF-8 test binary path");
        let id = std::process::id();
        let missing = std::env::temp_dir().join(format!("hew-process-missing-cwd-{id}"));
        let file = std::env::temp_dir().join(format!("hew-process-file-cwd-{id}"));
        let directory = std::env::temp_dir();
        let absent_program = directory.join(format!("hew-process-missing-program-{id}"));
        std::fs::write(&file, b"not a directory").expect("create file cwd");
        // An absolute program path takes macOS's posix_spawnp path, where an
        // older Libc reports a file cwd as ENOENT.
        for (program, cwd, expected) in [
            (program, &missing, IO_ERROR_KIND_NOT_FOUND),
            (program, &file, IO_ERROR_KIND_UNCLASSIFIED),
            // A usable cwd keeps the spawn's own error for a missing program.
            (
                absent_program.to_str().expect("UTF-8 program"),
                &directory,
                IO_ERROR_KIND_NOT_FOUND,
            ),
        ] {
            let cwd = cwd.to_str().expect("UTF-8 cwd");
            // A child that did start would only list one absent test.
            let args = ["--exact", "hew-process-cwd-child-never-runs"];
            assert!(start_options(program, &args, true, &[], Some(cwd)).is_null());
            let kind = crate::stream_error::take_last_error_kind();
            assert_eq!(kind, expected, "{program} in {cwd}");
            crate::hew_clear_error();
        }
        std::fs::remove_file(&file).expect("remove file cwd");
    }

    #[test]
    #[cfg(unix)]
    fn options_isolate_concurrent_children_and_preserve_parent() {
        use std::io::Read;

        let parent_path = std::env::var_os("PATH");
        let parent_binding = std::env::var_os("HEW_CHILD_ONLY");
        let parent_cwd = std::env::current_dir().unwrap();
        let child_cwd = std::env::temp_dir();
        let child_cwd = child_cwd.to_str().unwrap();
        // A clear environment also removes PATH. Absolute executable paths
        // avoid depending on the host's search fallback for this test.
        let inherited = start_options(
            "/bin/sh",
            &[
                "-c",
                "test \"${PATH+x}\" = x && test \"$HEW_CHILD_ONLY\" = inherited",
            ],
            true,
            &[("HEW_CHILD_ONLY", "inherited")],
            None,
        );
        let cleared = start_options(
            "/bin/sh",
            &[
                "-c",
                "test -z \"${HOME+x}\" && test \"$HEW_CHILD_ONLY\" = cleared",
            ],
            false,
            &[
                ("HEW_CHILD_ONLY", "replaced"),
                ("HEW_CHILD_ONLY", "cleared"),
            ],
            Some(child_cwd),
        );
        assert!(!inherited.is_null());
        assert!(!cleared.is_null());
        assert_eq!(wait(inherited), (false, 0));
        assert_eq!(wait(cleared), (false, 0));
        // SAFETY: both returned handles belong to this test.
        unsafe {
            hew_process_drop(inherited);
            hew_process_drop(cleared);
        }
        let directory = start_options("/bin/pwd", &[], false, &[], Some(child_cwd));
        assert!(!directory.is_null());
        // SAFETY: this test owns the child and has not taken stdout.
        unsafe {
            let mut output = String::new();
            (*directory)
                .state
                .lock_or_recover()
                .child
                .stdout
                .take()
                .unwrap()
                .read_to_string(&mut output)
                .unwrap();
            assert_eq!(wait(directory), (false, 0));
            assert_eq!(
                std::path::Path::new(output.trim()).canonicalize().unwrap(),
                std::path::Path::new(child_cwd).canonicalize().unwrap()
            );
            hew_process_drop(directory);
        }
        assert_eq!(std::env::var_os("PATH"), parent_path);
        assert_eq!(std::env::var_os("HEW_CHILD_ONLY"), parent_binding);
        assert_eq!(std::env::current_dir().unwrap(), parent_cwd);
    }

    #[test]
    #[cfg(unix)]
    fn options_empty_environment_and_failed_launch_release_resources() {
        use std::io::Read;

        let empty = start_options("/usr/bin/env", &[], false, &[], None);
        assert!(!empty.is_null());
        // SAFETY: this test owns the child and has not taken stdout.
        unsafe {
            let mut output = String::new();
            (*empty)
                .state
                .lock_or_recover()
                .child
                .stdout
                .take()
                .unwrap()
                .read_to_string(&mut output)
                .unwrap();
            assert_eq!(wait(empty), (false, 0));
            assert!(output.is_empty());
            hew_process_drop(empty);
            for _ in 0..16 {
                assert!(start_options(
                    "/bin/sh",
                    &[],
                    false,
                    &[("CHILD_ONLY", "private")],
                    Some("/hew-process-directory-that-does-not-exist"),
                )
                .is_null());
                assert!(!read_last_error().contains("private"));
                assert!(start_options(
                    "/hew-process-program-that-does-not-exist",
                    &[],
                    false,
                    &[],
                    None,
                )
                .is_null());
                // Null handles from a failed spawn have the usual drop contract.
                hew_process_drop(std::ptr::null_mut());
            }
            crate::hew_clear_error();
        }
        let next = start_options("/bin/sh", &["-c", "exit 9"], false, &[], None);
        assert!(!next.is_null());
        assert_eq!(wait(next), (false, 9));
        // SAFETY: this test owns the final successful handle.
        unsafe { hew_process_drop(next) };
    }

    #[test]
    fn managed_command_and_argv_reject_interior_nul() {
        let cmd = ManagedString::new("unused");
        let nul = ManagedString::new("prefix\0suffix");
        // SAFETY: managed values remain live; no OS call may run.
        unsafe {
            assert!(hew_process_start_shell(nul.as_ptr()).is_null());
            assert!(read_last_error().contains("interior NUL"));
            let args = string_vec(&["prefix\0suffix"]);
            assert!(hew_process_start(cmd.as_ptr(), args, 0, 0, 0).is_null());
            assert!(read_last_error().contains("interior NUL"));
            crate::vec::hew_vec_free(args);
            assert!(hew_process_start(nul.as_ptr(), std::ptr::null_mut(), 0, 0, 0).is_null());
            assert!(read_last_error().contains("interior NUL"));
        }
    }

    #[test]
    fn descriptor_argv_borrows_strings_and_rejects_interior_nul() {
        let spaced = ManagedString::new("hello world");
        let empty = ManagedString::new("");
        let nul = ManagedString::new("a\0b");
        let layout = crate::vec::HewTypeLayout {
            size: core::mem::size_of::<*const HewString>(),
            align: core::mem::align_of::<*const HewString>(),
            ownership_kind: HewTypeOwnershipKind::String,
        };
        // SAFETY: the String descriptor creates managed handle slots, and
        // each pushed value remains live while its vector owner is retained.
        unsafe {
            let mut argv = crate::vec::hew_vec_new_with_layout(&raw const layout);
            for value in [spaced.as_ptr(), empty.as_ptr()] {
                crate::vec::hew_vec_push_owned(&raw mut argv, (&raw const value).cast());
            }
            assert_eq!(
                hewvec_string_args(argv, "test").unwrap(),
                ["hello world", ""]
            );
            let value = nul.as_ptr();
            crate::vec::hew_vec_push_owned(&raw mut argv, (&raw const value).cast());
            assert!(hewvec_string_args(argv, "test").is_none());
            assert!(read_last_error().contains("interior NUL"));
            crate::vec::hew_vec_free_owned(argv);
            assert_eq!(string_as_str(spaced.as_ptr()), "hello world");
            assert_eq!(string_as_str(nul.as_ptr()), "a\0b");
            crate::hew_clear_error();
        }
    }

    #[test]
    fn start_rejects_non_string_vec() {
        let cmd = ManagedString::new("printf");
        // SAFETY: an i32 vector is the wrong element kind on purpose.
        unsafe {
            let mut args = crate::vec::hew_vec_new();
            crate::vec::hew_vec_push_i32(&raw mut args, 7);
            assert!(hew_process_start(cmd.as_ptr(), args, 0, 0, 0).is_null());
            assert!(read_last_error().contains("Vec<String>"));
            crate::vec::hew_vec_free(args);
            crate::hew_clear_error();
        }
    }

    #[test]
    fn missing_executable_is_a_launch_failure_with_detail() {
        let child = start("hew-process-executable-that-does-not-exist", &[], 0);
        assert!(child.is_null());
        // SAFETY: null is accepted by the predicate; the error is this thread's.
        unsafe {
            assert!(!hew_process_is_valid(child));
            let err = read_last_error();
            assert!(
                err.contains("hew-process-executable-that-does-not-exist")
                    && err.contains("failed to execute"),
                "unexpected last error: {err}"
            );
            crate::hew_clear_error();
        }
    }

    #[test]
    fn unknown_stdio_mode_is_refused_before_launch() {
        let program = ManagedString::new("unused");
        // SAFETY: the program is live; no OS call may run.
        unsafe {
            assert!(hew_process_start(program.as_ptr(), std::ptr::null_mut(), 0, 3, 0).is_null());
            assert!(read_last_error().contains("unknown stdio mode 3"));
            crate::hew_clear_error();
        }
    }

    #[test]
    #[cfg(unix)]
    fn wait_reports_the_exit_code_and_caches_the_status() {
        let child = start("sh", &["-c", "exit 7"], 1);
        assert!(!child.is_null());
        assert_eq!(wait(child), (false, 7));
        // SAFETY: the test owns this live child.
        unsafe {
            // A second poll answers from the cached status.
            assert_eq!(hew_process_poll(child), 1);
            assert_eq!(hew_process_status(child), 7);
            // A reaped child is never signalled.
            assert_eq!(hew_process_signal(child, true), 0);
            hew_process_drop(child);
        }
    }

    #[test]
    #[cfg(unix)]
    fn exit_watch_reports_the_exit_without_reaping() {
        let child = start("sh", &["-c", "read -r gate; exit 7"], 2);
        assert!(!child.is_null());
        // SAFETY: the test owns this live child.
        let pid = u32::try_from(unsafe { hew_process_id(child) }).unwrap();
        let watch = ExitWatch::open(pid).unwrap();
        assert!(!watch.exited());
        {
            // SAFETY: the test owns this live child; its piped stdin gates exit.
            let mut state = unsafe { &*child }.state.lock_or_recover();
            std::io::Write::write_all(state.child.stdin.as_mut().unwrap(), b"exit\n").unwrap();
        }
        let mut ready = libc::pollfd {
            fd: watch.fd(),
            events: libc::POLLIN,
            revents: 0,
        };
        // SAFETY: one live descriptor; blocks until the child exits.
        assert_eq!(unsafe { libc::poll(&raw mut ready, 1, 10_000) }, 1);
        assert!(watch.exited());
        // An exit notification can precede publication of the waitable status.
        // Reaping still fails if observing the watch already reaped the child.
        assert_eq!(wait(child), (false, 7));
        // SAFETY: the test owns this live child.
        unsafe {
            // Reaped: a later wait's stream has already ended.
            let pair = hew_process_exit_stream(child);
            assert!(!pair.is_null() && (*pair).sink.is_null());
            assert_eq!(crate::stream::hew_stream_is_closed((*pair).stream), 1);
            crate::stream::hew_stream_pair_free(pair);
            hew_process_drop(child);
        }
    }

    #[test]
    #[cfg(target_os = "linux")]
    fn failed_probe_does_not_report_child_exit() {
        const PROBE_CHILD: &str = "HEW_TEST_FAILED_EXIT_PROBE";
        const PROBE_PASSED: &str = "observed the actual child exit";
        if std::env::var_os(PROBE_CHILD).is_none() {
            let output = std::process::Command::new(std::env::current_exe().unwrap())
                .args([
                    "--exact",
                    "process::tests::failed_probe_does_not_report_child_exit",
                    "--nocapture",
                ])
                .env(PROBE_CHILD, "1")
                .output()
                .unwrap();
            let stdout = String::from_utf8_lossy(&output.stdout);
            assert!(
                output.status.success() && stdout.contains(PROBE_PASSED),
                "{stdout}\n{}",
                String::from_utf8_lossy(&output.stderr)
            );
            return;
        }

        let mut child = std::process::Command::new("sh")
            .args(["-c", "read -r gate; exit 7"])
            .stdin(std::process::Stdio::piped())
            .spawn()
            .unwrap();
        let watch = ExitWatch::open(child.id()).unwrap();
        let mut saved = libc::rlimit {
            rlim_cur: 0,
            rlim_max: 0,
        };
        // SAFETY: saved is writable and the limit affects only this subprocess.
        let got_limit = unsafe { libc::getrlimit(libc::RLIMIT_NOFILE, &raw mut saved) };
        assert_eq!(got_limit, 0);
        let reduced = libc::rlimit {
            rlim_cur: 0,
            rlim_max: saved.rlim_max,
        };
        // SAFETY: reduced leaves the hard limit intact, so we can restore it.
        let lowered_limit = unsafe { libc::setrlimit(libc::RLIMIT_NOFILE, &raw const reduced) };
        assert_eq!(lowered_limit, 0);
        let exited = watch.exited();
        // SAFETY: saved holds this process's original limits.
        let restored_limit = unsafe { libc::setrlimit(libc::RLIMIT_NOFILE, &raw const saved) };
        assert_eq!(restored_limit, 0);
        // EOF releases the child so we can observe and reap its actual exit.
        drop(child.stdin.take());
        let mut event = libc::pollfd {
            fd: watch.fd(),
            events: libc::POLLIN,
            revents: 0,
        };
        // SAFETY: one live descriptor with a bounded wait.
        assert_eq!(unsafe { libc::poll(&raw mut event, 1, 10_000) }, 1);
        assert!(watch.exited());
        assert_eq!(child.wait().unwrap().code(), Some(7));
        assert!(!exited);
        println!("{PROBE_PASSED}");
    }

    #[test]
    #[cfg(unix)]
    fn terminate_and_kill_report_their_signals() {
        for (force, signal) in [(false, libc::SIGTERM), (true, libc::SIGKILL)] {
            let child = start("sleep", &["60"], 1);
            assert!(!child.is_null());
            // SAFETY: the test owns this live child.
            unsafe {
                assert_eq!(hew_process_poll(child), 0);
                assert_eq!(hew_process_signal(child, force), 0);
            }
            assert_eq!(wait(child), (true, i64::from(signal)));
            // SAFETY: the test owns this live child.
            unsafe { hew_process_drop(child) };
        }
    }

    #[test]
    #[cfg(windows)]
    fn kill_ends_a_running_child() {
        let child = start("ping", &["-n", "61", "127.0.0.1"], 1);
        assert!(!child.is_null());
        // SAFETY: the test owns this live child.
        unsafe {
            assert_eq!(hew_process_signal(child, false), 0);
        }
        let (signalled, code) = wait(child);
        assert!(!signalled && code != 0);
        // SAFETY: the test owns this live child.
        unsafe { hew_process_drop(child) };
    }

    #[test]
    #[cfg(unix)]
    fn dropping_a_running_child_kills_and_reaps_it() {
        let child = start("sleep", &["60"], 1);
        assert!(!child.is_null());
        // SAFETY: the test owns this live child.
        let pid = unsafe { hew_process_id(child) };
        // SAFETY: as above; drop releases it once.
        unsafe { hew_process_drop(child) };
        // Reaped: the ID no longer names a child of this process.
        // SAFETY: waitpid with WNOHANG on a local status.
        let rc = unsafe {
            libc::waitpid(
                libc::pid_t::try_from(pid).unwrap(),
                std::ptr::null_mut(),
                libc::WNOHANG,
            )
        };
        assert_eq!(rc, -1);
        assert_eq!(
            std::io::Error::last_os_error().raw_os_error(),
            Some(libc::ECHILD)
        );
    }

    #[test]
    #[cfg(windows)]
    fn dropping_a_running_child_terminates_the_exact_process() {
        use std::os::windows::io::{AsHandle, AsRawHandle};
        use windows_sys::Win32::Foundation::{WAIT_OBJECT_0, WAIT_TIMEOUT};
        use windows_sys::Win32::System::Threading::WaitForSingleObject;

        let child = start("ping", &["-n", "61", "127.0.0.1"], 1);
        assert!(!child.is_null());
        // SAFETY: the test owns the child; retain its exact process identity
        // across cleanup, independently of PID reuse or object retention.
        let process = unsafe { &*child }
            .state
            .lock_or_recover()
            .child
            .as_handle()
            .try_clone_to_owned()
            .unwrap();
        // SAFETY: the retained handle names the live child process.
        let running = unsafe { WaitForSingleObject(process.as_raw_handle(), 0) };
        assert_eq!(running, WAIT_TIMEOUT);
        // SAFETY: drop consumes the owned child exactly once.
        unsafe { hew_process_drop(child) };
        // SAFETY: the duplicate remains valid after the child's owner closes.
        let exited = unsafe { WaitForSingleObject(process.as_raw_handle(), 0) };
        assert_eq!(exited, WAIT_OBJECT_0);
    }

    #[test]
    fn pipes_are_taken_once_and_only_when_piped() {
        #[cfg(windows)]
        let (program, args) = ("cmd", vec!["/C", "exit 0"]);
        #[cfg(not(windows))]
        let (program, args) = ("true", vec![]);
        let inherited = start(program, &args, 1);
        let piped = start(program, &args, 2);
        assert!(!inherited.is_null() && !piped.is_null());
        // SAFETY: the test owns both children and frees each taken pair.
        unsafe {
            for which in 0..3 {
                assert!(hew_process_take_pipe(inherited, which).is_null());
                let pair = hew_process_take_pipe(piped, which);
                assert!(!pair.is_null());
                assert_eq!((*pair).sink.is_null(), which != 0);
                assert_eq!((*pair).stream.is_null(), which == 0);
                drop(Box::from_raw(pair));
                assert!(hew_process_take_pipe(piped, which).is_null());
            }
            hew_process_drop(inherited);
            hew_process_drop(piped);
        }
    }

    #[test]
    fn null_release_is_a_side_effect_free_noop() {
        crate::set_last_error("sentinel process error".to_owned());
        // SAFETY: null is explicitly accepted by all process release functions.
        unsafe {
            hew_process_drop(std::ptr::null_mut());
            assert_eq!(read_last_error(), "sentinel process error");
        }
        crate::hew_clear_error();
    }

    #[test]
    fn wave4b_process_null_pointers_fail_closed() {
        // SAFETY: every exported process accessor must handle null pointers without UB.
        unsafe {
            assert_eq!(hew_process_id(std::ptr::null_mut()), -1);
            assert!(hew_process_take_pipe(std::ptr::null_mut(), 0).is_null());
            assert!(hew_process_exit_stream(std::ptr::null_mut()).is_null());
            assert_eq!(hew_process_wait_error(std::ptr::null_mut()), libc::EINVAL);
            assert_eq!(hew_process_poll(std::ptr::null_mut()), -libc::EINVAL);
            assert!(!hew_process_signalled(std::ptr::null_mut()));
            assert_eq!(hew_process_status(std::ptr::null_mut()), 0);
            assert_eq!(
                hew_process_signal(std::ptr::null_mut(), false),
                libc::EINVAL
            );
        }
    }
}
