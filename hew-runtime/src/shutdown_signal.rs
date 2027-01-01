//! Termination signals: SIGTERM and SIGINT on Unix, console control events on
//! Windows.
//!
//! With no subscriber, a signal is a shutdown request (spec §5.9) made from
//! the dispatcher or Windows console thread: admission closes and accepted
//! work finishes with no limit, unless `HEW_SHUTDOWN_WITHIN` sets one. When
//! work remains, the request says so and what holds the program. While a
//! program holds an `os.shutdown_signal()` stream, a signal instead delivers
//! one `()` to every subscriber and the program decides when to stop. Its own
//! shutdown request ends every such stream. A program without the actor runtime
//! reacts the same way when its `main` has cleanup to run, and otherwise keeps
//! the platform default and ends.
//!
//! On Unix the handler only writes one byte to a self-pipe; a dispatcher thread
//! reads it and feeds the subscribers' queues. Windows runs console control
//! handlers on their own thread, so delivery happens there directly. Windows
//! ends the process once the handler returns from `CTRL_CLOSE_EVENT`, so a
//! console close is delivered but the program cannot rely on acting on it.
//!
//! A second termination signal after the request ends the process at once,
//! the platform's way. A shutdown requested by SIGINT (Ctrl-C) that completes
//! ends the process by SIGINT once it has stopped, so shells and `make` stop
//! too; one requested by SIGTERM exits with the program's own status.
//!
//! Hang diagnosis rides the same machinery, from process start. `SIGQUIT` (and
//! `SIGINFO` where the platform has it, Ctrl-T on macOS and FreeBSD; Ctrl-Break
//! on Windows) prints what holds the program open, and the program carries on.

use std::ffi::c_int;
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::sync::{Arc, Mutex, Once, OnceLock};
use std::time::Duration;

use crate::channel_core::ChannelCore;
use crate::util::MutexExt;

/// Live subscriber queues, each the core of one `shutdown_signal()` stream.
static SUBSCRIBERS: Mutex<Vec<Arc<ChannelCore>>> = Mutex::new(Vec::new());
/// How many subscribers are registered. The signal handler reads only this.
static SUBSCRIBED: AtomicUsize = AtomicUsize::new(0);
/// The actor runtime has started and owns the default reaction.
static RUNTIME_HANDLES: AtomicBool = AtomicBool::new(false);
/// A program with the actor runtime has done its work and is being taken down.
static PROGRAM_DONE: AtomicBool = AtomicBool::new(false);
#[cfg(unix)]
static INSTALL: Once = Once::new();
static INSTALL_REPORT: Once = Once::new();
/// The termination signal that requested the runtime's shutdown, or 0.
static SHUTDOWN_SIGNAL: std::sync::atomic::AtomicI32 = std::sync::atomic::AtomicI32::new(0);
/// The operator's bound on a signal-requested shutdown.
static SIGNAL_WITHIN: OnceLock<Result<Option<Duration>, String>> = OnceLock::new();

/// Process start, before any Hew code runs: answer a report request from the
/// first instant, take Ctrl-C back from a parent that disabled it, and refuse
/// a malformed operator deadline.
pub(crate) fn process_start() {
    install_report_handlers();
    if let Err(reason) = signal_within() {
        crate::output::write(
            crate::output::Stream::Err,
            format!("hew: {reason}\n").as_bytes(),
        );
        crate::output::flush();
        crate::test_report::finish(1);
        // JUSTIFIED: the process has not entered its program.
        std::process::exit(1);
    }
}

/// `HEW_SHUTDOWN_WITHIN`, read once; none when unset.
fn signal_within() -> &'static Result<Option<Duration>, String> {
    SIGNAL_WITHIN.get_or_init(|| match std::env::var("HEW_SHUTDOWN_WITHIN") {
        Ok(text) => parse_within(&text)
            .map(Some)
            .map_err(|reason| format!("HEW_SHUTDOWN_WITHIN: {reason}")),
        Err(std::env::VarError::NotPresent) => Ok(None),
        Err(error @ std::env::VarError::NotUnicode(_)) => {
            Err(format!("HEW_SHUTDOWN_WITHIN: {error}"))
        }
    })
}

/// Install the handlers and make the actor runtime the default reaction: a
/// signal with no subscriber requests shutdown. Called once the scheduler
/// starts.
///
/// # Errors
/// Returns an error if `HEW_SHUTDOWN_WITHIN` is not a duration or the signal
/// dispatcher cannot start.
pub fn install_runtime_handlers() -> Result<(), String> {
    signal_within().clone()?;
    install_report_handlers();
    install();
    #[cfg(unix)]
    {
        unix::ensure_dispatcher()?;
        // Before the workers start, so they and every thread after them
        // inherit the mask.
        unix::confine_to_dispatcher(true);
    }
    RUNTIME_HANDLES.store(true, Ordering::Release);
    Ok(())
}

/// Give a program that never starts the actor runtime the same reaction, when
/// its `main` has cleanup to run: the signal ends `main`, whose deferred
/// actions and closes run. A signal the program was started with ignored, as a
/// shell starts a background job, stays ignored. Without a dispatcher the
/// signal keeps the platform default.
#[no_mangle]
pub extern "C" fn hew_main_signals_start() {
    #[cfg(unix)]
    {
        if unix::ensure_dispatcher().is_err() {
            return;
        }
        INSTALL.call_once(|| {
            let heard: Vec<c_int> = [libc::SIGTERM, libc::SIGINT]
                .into_iter()
                .filter(|&signal| !unix::is_ignored(signal))
                .collect();
            // SAFETY: the handler performs only async-signal-safe operations.
            unsafe { unix::install_handlers(&heard) };
        });
    }
    RUNTIME_HANDLES.store(true, Ordering::Release);
}

/// Parse a duration spelled as a Hew literal: digits and one of `ns`, `us`,
/// `ms`, `s`, `m` or `h`.
fn parse_within(text: &str) -> Result<Duration, String> {
    let text = text.trim();
    let split = text
        .find(|c: char| !c.is_ascii_digit())
        .ok_or_else(|| format!("`{text}` has no unit (write e.g. `25s`)"))?;
    let (digits, unit) = text.split_at(split);
    let value: u64 = digits
        .parse()
        .map_err(|_| format!("`{text}` is not a duration (write e.g. `25s`)"))?;
    let nanos_per = match unit {
        "ns" => 1,
        "us" => 1_000,
        "ms" => 1_000_000,
        "s" => 1_000_000_000,
        "m" => 60_000_000_000,
        "h" => 3_600_000_000_000,
        _ => return Err(format!("`{text}` has an unknown unit `{unit}`")),
    };
    value
        .checked_mul(nanos_per)
        .map(Duration::from_nanos)
        .ok_or_else(|| format!("`{text}` is too long"))
}

/// A signal with no subscriber to receive it.
fn request_runtime_shutdown(signal: c_int) -> bool {
    if RUNTIME_HANDLES.load(Ordering::Acquire) {
        let _ = SHUTDOWN_SIGNAL.compare_exchange(0, signal, Ordering::AcqRel, Ordering::Acquire);
        crate::shutdown::request_from_signal();
        true
    } else {
        // The program is done: nothing is left to request.
        note_while_ending(signal)
    }
}

/// Record a first signal that finds the program done, so that it changes only
/// how the process ends. False when the program still runs, or never started
/// the actor runtime. Async-signal-safe.
fn note_while_ending(signal: c_int) -> bool {
    PROGRAM_DONE.load(Ordering::Acquire)
        && SHUTDOWN_SIGNAL
            .compare_exchange(0, signal, Ordering::AcqRel, Ordering::Acquire)
            .is_ok()
}

/// The program's work and its stop are over. Cleanup withdraws the runtime's
/// reaction next, and a signal that arrives from then on, or that the
/// dispatcher has yet to read, must not end the process before its final
/// status and its last output.
pub(crate) fn program_done() {
    if RUNTIME_HANDLES.load(Ordering::Acquire) {
        PROGRAM_DONE.store(true, Ordering::Release);
    }
}

/// Make a signal's shutdown request, bounded by `HEW_SHUTDOWN_WITHIN`, on
/// the thread that owns the runtime's progress: the dispatcher, the console
/// thread, or the driver's process thread.
pub(crate) fn request_now() {
    crate::program_end::request(
        crate::program_end::Origin::Signal,
        signal_within().as_ref().ok().copied().flatten(),
    );
}

/// The deadline of a stop the runtime requests on its own behalf, such as
/// for a `main` that failed: `HEW_SHUTDOWN_WITHIN` when set, otherwise now.
pub(crate) fn operator_within_or_now() -> Duration {
    operator_within().unwrap_or(Duration::ZERO)
}

/// The operator's deadline for a stop, `HEW_SHUTDOWN_WITHIN`; none when unset.
pub(crate) fn operator_within() -> Option<Duration> {
    signal_within().as_ref().ok().copied().flatten()
}

/// Whether a `shutdown_signal()` stream is open: a signal can still arrive
/// and wake its reader.
pub(crate) fn has_subscribers() -> bool {
    SUBSCRIBED.load(Ordering::Acquire) > 0
}

/// Whether SIGINT requested the shutdown, so that the process ends by it.
pub(crate) fn ends_by_interrupt() -> bool {
    SHUTDOWN_SIGNAL.load(Ordering::Acquire) == libc::SIGINT
}

/// A shutdown requested by SIGINT has stopped: end the process by SIGINT, as
/// it would have ended without a runtime. Any other ending returns.
pub(crate) fn end_as_signalled() {
    if !ends_by_interrupt() {
        return;
    }
    // The fault line, if any, is part of the run's report.
    let _ = crate::exit_status::final_exit_code(0);
    crate::output::flush();
    crate::test_report::finish(128 + libc::SIGINT);
    end_by_interrupt();
}

#[cfg(unix)]
fn end_by_interrupt() {
    unix::confine_to_dispatcher(false);
    platform_default(libc::SIGINT);
    // JUSTIFIED: SIGINT is blocked on this thread; report the status a shell
    // shows for it.
    std::process::exit(128 + libc::SIGINT);
}

#[cfg(windows)]
fn end_by_interrupt() {
    /// The status the default console handler ends a process with on Ctrl-C.
    const STATUS_CONTROL_C_EXIT: u32 = 0xC000_013A;
    // JUSTIFIED: the default Ctrl-C reaction, taken after the orderly stop.
    std::process::exit(STATUS_CONTROL_C_EXIT.cast_signed());
}

/// Run `spawn`, which starts a child process, with SIGTERM and SIGINT as the
/// process started with them: the race build blocks them on this thread (see
/// `unix::confine_to_dispatcher`), and a child inherits its parent thread's
/// mask.
#[cfg(all(unix, hew_tsan))]
pub(crate) fn unconfined<T>(spawn: impl FnOnce() -> T) -> T {
    unix::unconfined(spawn)
}

/// Run `spawn`: only the race build confines termination signals.
#[cfg(not(all(unix, hew_tsan)))]
pub(crate) fn unconfined<T>(spawn: impl FnOnce() -> T) -> T {
    spawn()
}

/// Withdraw signal admission before shutdown work is joined and swept.
pub(crate) fn disarm_runtime_handlers() {
    RUNTIME_HANDLES.store(false, Ordering::Release);
}

fn unclaimed(signal: c_int) {
    if !request_runtime_shutdown(signal) {
        platform_default(signal);
    }
}

/// Hand one request to every subscriber. A subscriber whose queue already
/// holds an unread request keeps that one: requests coalesce until read.
fn deliver(signal: c_int) {
    let subscribers = SUBSCRIBERS.lock_or_recover();
    if subscribers.is_empty() {
        drop(subscribers);
        unclaimed(signal);
        return;
    }
    for core in subscribers.iter() {
        let _ = core.try_send_owned(Vec::new());
    }
}

/// Register a new subscriber queue, holding at most one unread request.
#[cfg_attr(
    not(unix),
    allow(
        clippy::unnecessary_wraps,
        reason = "only the Unix dispatcher start can fail"
    )
)]
fn subscribe() -> Result<Arc<ChannelCore>, String> {
    install();
    #[cfg(unix)]
    unix::ensure_dispatcher()?;
    let core = Arc::new(ChannelCore::new(1));
    let mut subscribers = SUBSCRIBERS.lock_or_recover();
    if crate::program_end::is_requested() {
        // The request this stream would wait for has been made.
        drop(subscribers);
        core.close_sink();
        return Ok(core);
    }
    subscribers.push(Arc::clone(&core));
    SUBSCRIBED.fetch_add(1, Ordering::AcqRel);
    Ok(core)
}

/// End every subscription: the program's shutdown was requested, so no stream
/// decides about the next signal.
pub(crate) fn end_subscriptions() {
    let ended = {
        let mut subscribers = SUBSCRIBERS.lock_or_recover();
        SUBSCRIBED.store(0, Ordering::Release);
        std::mem::take(&mut *subscribers)
    };
    for core in ended {
        core.close_sink();
    }
}

/// Withdraw a subscriber; with none left, signals take the default reaction.
pub(crate) fn unsubscribe(core: &Arc<ChannelCore>) {
    let mut subscribers = SUBSCRIBERS.lock_or_recover();
    if let Some(index) = subscribers.iter().position(|live| Arc::ptr_eq(live, core)) {
        subscribers.swap_remove(index);
        SUBSCRIBED.fetch_sub(1, Ordering::AcqRel);
        crate::program_end::idle_edge();
    }
}

/// Start receiving termination signals as a `Stream<()>`; the program owns the
/// shutdown decision while the stream lives. Null, with the stream error set,
/// when the dispatcher cannot start.
#[no_mangle]
pub extern "C" fn hew_shutdown_signal_stream() -> *mut crate::stream::HewStreamPair {
    crate::generator::refuse("receive signals");
    crate::driver::refuse_host("receive signals");
    crate::program_end::note_main_takes_part();
    match subscribe() {
        Ok(core) => crate::stream::shutdown_signal_stream(core),
        Err(message) => {
            crate::stream_error::set_last_error(message);
            std::ptr::null_mut()
        }
    }
}

#[cfg(unix)]
fn install() {
    INSTALL.call_once(|| {
        // SAFETY: the handler performs only async-signal-safe operations.
        unsafe { unix::install_handlers(&[libc::SIGTERM, libc::SIGINT]) };
    });
}

/// Windows has one console handler for every event.
#[cfg(windows)]
fn install() {
    install_report_handlers();
}

/// Answer report requests.
#[cfg(unix)]
fn install_report_handlers() {
    INSTALL_REPORT.call_once(|| {
        // SAFETY: the handler performs only async-signal-safe operations, and
        // unblocking snapshot signals afterwards delivers any request that
        // arrived while the runner masked SIGQUIT across exec.
        unsafe {
            unix::install_handlers(&unix::SNAPSHOT_SIGNALS);
            unix::unblock_signals(&unix::SNAPSHOT_SIGNALS);
        }
    });
}

/// Answer report requests, and Ctrl-C even when a parent started this process
/// in its own group, which disables it.
#[cfg(windows)]
fn install_report_handlers() {
    INSTALL_REPORT.call_once(|| {
        // SAFETY: the handler runs on the console control thread and uses only
        // ordinary synchronization.
        unsafe { windows::install_handler() };
    });
}

#[cfg(unix)]
fn platform_default(signal: c_int) {
    // SAFETY: restoring the default action and re-raising are async-signal-safe.
    unsafe {
        libc::signal(signal, libc::SIG_DFL);
        libc::raise(signal);
    }
}

#[cfg(windows)]
fn platform_default(_signal: c_int) {
    // The control handler reports the event unhandled instead; see `windows`.
}

#[cfg(unix)]
mod unix {
    use std::ffi::c_int;
    use std::sync::atomic::{AtomicI32, Ordering};
    use std::sync::Mutex;

    use crate::util::MutexExt;

    /// The self-pipe's write end, or -1 before the dispatcher starts.
    static WAKE_FD: AtomicI32 = AtomicI32::new(-1);
    /// The signal the handler last forwarded through the pipe.
    static LAST_SIGNAL: AtomicI32 = AtomicI32::new(libc::SIGTERM);
    /// Serializes the dispatcher's one start.
    static DISPATCHER: Mutex<()> = Mutex::new(());

    /// Pipe byte asking the dispatcher to deliver a termination request.
    const WAKE_TERMINATE: u8 = 1;
    /// Pipe byte asking the dispatcher to print what holds the program open.
    const WAKE_SNAPSHOT: u8 = 2;

    /// Signals that ask what holds the program open.
    #[cfg(any(target_os = "macos", target_os = "freebsd"))]
    pub(super) const SNAPSHOT_SIGNALS: [c_int; 2] = [libc::SIGQUIT, libc::SIGINFO];
    #[cfg(not(any(target_os = "macos", target_os = "freebsd")))]
    pub(super) const SNAPSHOT_SIGNALS: [c_int; 1] = [libc::SIGQUIT];

    /// Install this module's handler for `signals`.
    pub(super) unsafe fn install_handlers(signals: &[c_int]) {
        // SAFETY: zeroed `sigaction` is populated before registration with `sigaction`.
        let mut action: libc::sigaction = unsafe { std::mem::zeroed() };
        action.sa_sigaction =
            handler as extern "C" fn(c_int, *mut libc::siginfo_t, *mut std::ffi::c_void) as usize;
        // SAFETY: caller installs handlers during runtime startup with valid pointers.
        unsafe {
            libc::sigemptyset(&raw mut action.sa_mask);
            for &signal in signals {
                action.sa_flags = libc::SA_SIGINFO | restart(signal);
                libc::sigaction(signal, &raw const action, std::ptr::null_mut());
            }
        }
    }

    /// `SA_RESTART`, except for SIGTERM and SIGINT in the race build.
    ///
    /// The thread sanitizer may hold a signal that arrives during an
    /// intercepted blocking call, such as the dispatcher's `read`, until the
    /// call returns. With `SA_RESTART` the kernel resumes the `read` and it
    /// never returns, so the held handler never runs. Without it the `read`
    /// fails with `EINTR`, the sanitizer runs the handler, and the dispatcher
    /// reads the byte it wrote.
    fn restart(signal: c_int) -> c_int {
        #[cfg(hew_tsan)]
        if signal == libc::SIGTERM || signal == libc::SIGINT {
            return 0;
        }
        let _ = signal;
        libc::SA_RESTART
    }

    /// Whether this process ignores `signal`.
    pub(super) fn is_ignored(signal: c_int) -> bool {
        // SAFETY: a null action only reads the current one into a live local.
        unsafe {
            let mut current: libc::sigaction = std::mem::zeroed();
            libc::sigaction(signal, std::ptr::null(), &raw mut current) == 0
                && current.sa_sigaction == libc::SIG_IGN
        }
    }

    /// Unblock `signals` on the calling thread after a runner masked them
    /// across `exec`.
    pub(super) unsafe fn unblock_signals(signals: &[c_int]) {
        // SAFETY: valid signal numbers; the mask applies to this thread only.
        let _ = unsafe { set_mask(libc::SIG_UNBLOCK, signals) };
    }

    /// Change the calling thread's mask of `signals` by `how`; returns the
    /// previous mask.
    unsafe fn set_mask(how: c_int, signals: &[c_int]) -> libc::sigset_t {
        // SAFETY: `sigset_t` is initialized via `sigemptyset` and populated
        // with valid signal numbers before `pthread_sigmask`.
        unsafe {
            let mut set: libc::sigset_t = std::mem::zeroed();
            let mut previous: libc::sigset_t = std::mem::zeroed();
            libc::sigemptyset(&raw mut set);
            for &signal in signals {
                libc::sigaddset(&raw mut set, signal);
            }
            libc::pthread_sigmask(how, &raw const set, &raw mut previous);
            previous
        }
    }

    /// In the race build, block (`true`) or unblock SIGTERM and SIGINT on the
    /// calling thread; elsewhere do nothing.
    ///
    /// The thread sanitizer holds an asynchronous signal until the thread that
    /// took it next makes a call it intercepts. Rust's futex waits make none,
    /// so a parked thread could keep a termination request forever. In that
    /// build only the dispatcher takes these signals, and only while it waits
    /// in `read`, which the sanitizer intercepts, so the handler runs at once.
    /// A shipped runtime leaves every thread's mask alone, so foreign code and
    /// children inherit the mask the process started with.
    pub(super) fn confine_to_dispatcher(block: bool) {
        #[cfg(hew_tsan)]
        {
            let how = if block {
                libc::SIG_BLOCK
            } else {
                libc::SIG_UNBLOCK
            };
            // SAFETY: valid signal numbers; the mask applies to this thread only.
            let _ = unsafe { set_mask(how, &TERMINATION) };
        }
        #[cfg(not(hew_tsan))]
        let _ = block;
    }

    /// The termination signals the race build confines to the dispatcher.
    #[cfg(hew_tsan)]
    const TERMINATION: [c_int; 2] = [libc::SIGTERM, libc::SIGINT];

    /// Run `spawn` with the termination signals unblocked on this thread,
    /// then put its mask back.
    #[cfg(hew_tsan)]
    pub(super) fn unconfined<T>(spawn: impl FnOnce() -> T) -> T {
        // SAFETY: valid signal numbers; the mask applies to this thread only.
        let previous = unsafe { set_mask(libc::SIG_UNBLOCK, &TERMINATION) };
        let spawned = spawn();
        // SAFETY: a mask this thread had; it applies to this thread only.
        unsafe {
            libc::pthread_sigmask(libc::SIG_SETMASK, &raw const previous, std::ptr::null_mut())
        };
        spawned
    }

    fn wake(fd: c_int, byte: u8) {
        let saved = errno::get();
        // SAFETY: a nonblocking write of one byte from a live local. A full
        // pipe already holds an undelivered request.
        unsafe { libc::write(fd, (&raw const byte).cast(), 1) };
        errno::set(saved);
    }

    /// Only async-signal-safe work: atomics, `write`, `signal` and `raise`.
    extern "C" fn handler(signal: c_int, _info: *mut libc::siginfo_t, _ctx: *mut std::ffi::c_void) {
        let fd = WAKE_FD.load(Ordering::Acquire);
        if SNAPSHOT_SIGNALS.contains(&signal) {
            if fd >= 0 && super::RUNTIME_HANDLES.load(Ordering::Acquire) {
                wake(fd, WAKE_SNAPSHOT);
            } else {
                // No actor runtime to describe: the report is a constant.
                let report = crate::program_end::NO_RUNTIME_REPORT.as_bytes();
                let saved = errno::get();
                // SAFETY: writing a live constant is async-signal-safe.
                unsafe {
                    libc::write(libc::STDERR_FILENO, report.as_ptr().cast(), report.len());
                }
                errno::set(saved);
            }
            return;
        }
        if super::SHUTDOWN_SIGNAL.load(Ordering::Acquire) != 0 {
            // An earlier signal already requested shutdown: a second one ends
            // the process now.
            super::platform_default(signal);
            return;
        }
        if fd >= 0
            && (super::SUBSCRIBED.load(Ordering::Acquire) > 0
                || super::RUNTIME_HANDLES.load(Ordering::Acquire))
        {
            LAST_SIGNAL.store(signal, Ordering::Release);
            wake(fd, WAKE_TERMINATE);
            return;
        }
        if super::note_while_ending(signal) {
            return;
        }
        super::platform_default(signal);
    }

    /// Create the self-pipe and the thread that turns its bytes into requests.
    /// A failed start is reported to this caller and retried by the next.
    pub(super) fn ensure_dispatcher() -> Result<(), String> {
        let _start = DISPATCHER.lock_or_recover();
        if WAKE_FD.load(Ordering::Acquire) >= 0 {
            return Ok(());
        }
        let mut fds = [-1; 2];
        // SAFETY: `fds` is a writable two-descriptor array.
        if unsafe { libc::pipe(fds.as_mut_ptr()) } != 0 {
            return Err(format!(
                "cannot create the signal pipe: {}",
                std::io::Error::last_os_error()
            ));
        }
        for fd in fds {
            // SAFETY: fcntl on descriptors this call just created.
            unsafe { libc::fcntl(fd, libc::F_SETFD, libc::FD_CLOEXEC) };
        }
        // SAFETY: as above; the handler must never block on a full pipe.
        unsafe {
            let flags = libc::fcntl(fds[1], libc::F_GETFL);
            libc::fcntl(fds[1], libc::F_SETFL, flags | libc::O_NONBLOCK);
        }
        let read_fd = fds[0];
        let spawned = std::thread::Builder::new()
            .name("hew-signal".into())
            .spawn(move || dispatch(read_fd));
        if let Err(error) = spawned {
            for fd in fds {
                // SAFETY: closing the descriptors this call created.
                unsafe { libc::close(fd) };
            }
            return Err(format!("cannot start the signal dispatcher: {error}"));
        }
        WAKE_FD.store(fds[1], Ordering::Release);
        Ok(())
    }

    fn dispatch(read_fd: c_int) {
        let mut buffer = [0u8; 64];
        loop {
            // Threads this one starts while it delivers inherit the block.
            confine_to_dispatcher(false);
            // SAFETY: a blocking read into a live local buffer.
            let count = unsafe { libc::read(read_fd, buffer.as_mut_ptr().cast(), buffer.len()) };
            let interrupted = count < 0
                && std::io::Error::last_os_error().kind() == std::io::ErrorKind::Interrupted;
            confine_to_dispatcher(true);
            if count > 0 {
                let bytes = &buffer[..usize::try_from(count).unwrap_or(0)];
                if bytes.contains(&WAKE_SNAPSHOT) {
                    crate::program_end::write_held_open_report();
                }
                if bytes.contains(&WAKE_TERMINATE) {
                    super::deliver(LAST_SIGNAL.load(Ordering::Acquire));
                }
            } else if !interrupted {
                return;
            }
        }
    }

    /// The calling thread's `errno`, preserved across the handler's write.
    mod errno {
        #[cfg(any(target_os = "linux", target_os = "android"))]
        unsafe fn location() -> *mut libc::c_int {
            // SAFETY: thread-local errno pointer lookup is valid on any OS thread.
            unsafe { libc::__errno_location() }
        }
        #[cfg(any(target_os = "macos", target_os = "ios", target_os = "freebsd"))]
        unsafe fn location() -> *mut libc::c_int {
            // SAFETY: thread-local errno pointer lookup is valid on any OS thread.
            unsafe { libc::__error() }
        }
        #[cfg(any(target_os = "netbsd", target_os = "openbsd"))]
        unsafe fn location() -> *mut libc::c_int {
            // SAFETY: thread-local errno pointer lookup is valid on any OS thread.
            unsafe { libc::__errno() }
        }

        pub(super) fn get() -> libc::c_int {
            // SAFETY: the thread's errno slot is always live.
            unsafe { *location() }
        }

        pub(super) fn set(value: libc::c_int) {
            // SAFETY: as above.
            unsafe { *location() = value };
        }
    }
}

#[cfg(windows)]
mod windows {
    use std::sync::atomic::Ordering;

    #[link(name = "kernel32")]
    unsafe extern "system" {
        fn SetConsoleCtrlHandler(
            handler: Option<unsafe extern "system" fn(u32) -> i32>,
            add: i32,
        ) -> i32;
    }

    /// `CTRL_C_EVENT`, `CTRL_BREAK_EVENT` and `CTRL_CLOSE_EVENT`.
    const LAST_HANDLED_EVENT: u32 = 2;
    const CTRL_BREAK_EVENT: u32 = 1;

    unsafe extern "system" fn handler(event: u32) -> i32 {
        if event > LAST_HANDLED_EVENT {
            return 0;
        }
        // The console thread is ordinary thread context.
        if event == CTRL_BREAK_EVENT {
            crate::program_end::write_held_open_report();
            return 1;
        }
        let signal = if event == 0 {
            libc::SIGINT
        } else {
            libc::SIGTERM
        };
        if super::SHUTDOWN_SIGNAL.load(Ordering::Acquire) != 0 {
            // A second request after the first: end now.
            return 0;
        }
        if super::SUBSCRIBED.load(Ordering::Acquire) > 0 {
            super::deliver(signal);
            return 1;
        }
        if super::request_runtime_shutdown(signal) {
            return 1;
        }
        // Unhandled: the next handler, ultimately the default, ends the process.
        0
    }

    pub(super) unsafe fn install_handler() {
        // SAFETY: `handler` uses the system ABI expected by
        // `SetConsoleCtrlHandler`. The null handler, removed, makes this
        // process receive Ctrl-C again after its parent disabled it.
        unsafe {
            SetConsoleCtrlHandler(None, 0);
            SetConsoleCtrlHandler(Some(handler), 1);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::parse_within;
    use std::time::Duration;

    /// A request ends the streams that would receive the next signal, and one
    /// opened afterwards has already ended. The signal then takes the default
    /// reaction.
    #[test]
    fn a_shutdown_request_ends_every_subscription() {
        let _runtime = crate::runtime_test_guard();
        let open = super::subscribe().expect("subscribe");
        assert!(super::has_subscribers());
        let (readiness, waker) = crate::wake::blocking::Readiness::new();
        let waker = std::sync::Arc::new(waker);
        assert_eq!(open.poll_recv_ready(&waker), 0, "the reader is parked");

        crate::program_end::hew_shutdown_request(-1, 0, false);
        assert!(!super::has_subscribers());
        assert!(readiness.take_ready(), "the parked reader is woken");
        assert_eq!(open.blocking_recv(), None);
        let later = super::subscribe().expect("subscribe after the request");
        assert!(!super::has_subscribers());
        assert_eq!(later.blocking_recv(), None);

        super::unsubscribe(&open);
        super::unsubscribe(&later);
        crate::reactor::reset_listener_admission();
        crate::timer_periodic::reset_periodic_admission();
    }

    /// The first signal that finds the program done leaves its exit status
    /// alone, whether it arrives after cleanup withdrew the runtime's reaction
    /// or was waiting for the dispatcher then. A second one ends the process.
    #[test]
    #[cfg(unix)]
    #[cfg_attr(miri, ignore = "spawns a subprocess; Miri cannot posix_spawn")]
    fn a_signal_during_cleanup_keeps_the_exit_status() {
        use std::os::unix::process::ExitStatusExt;

        let run = |order: &str| {
            std::process::Command::new(std::env::current_exe().expect("current_exe"))
                .args([
                    "--exact",
                    "shutdown_signal::tests::_helper_signal_during_cleanup",
                ])
                .env("HEW_SIGNAL_DURING_CLEANUP", order)
                .status()
                .expect("run the helper")
        };
        assert_eq!(run("arrives").code(), Some(7));
        assert_eq!(run("unread").code(), Some(7));
        assert_eq!(run("twice").signal(), Some(libc::SIGTERM));
    }

    #[test]
    #[cfg(unix)]
    fn _helper_signal_during_cleanup() {
        let Some(order) = std::env::var_os("HEW_SIGNAL_DURING_CLEANUP") else {
            return;
        };
        super::install_runtime_handlers().expect("install the handlers");
        // The race build leaves these signals to the dispatcher; here this
        // thread takes them.
        super::unix::confine_to_dispatcher(false);
        super::program_done();
        super::disarm_runtime_handlers();
        if order == "unread" {
            super::deliver(libc::SIGTERM);
        } else {
            // SAFETY: the handler runs on this thread before `raise` returns.
            unsafe { libc::raise(libc::SIGTERM) };
        }
        if order == "twice" {
            // SAFETY: as above.
            unsafe { libc::raise(libc::SIGTERM) };
        }
        std::process::exit(7);
    }

    #[test]
    fn the_operator_deadline_is_a_hew_duration_literal() {
        assert_eq!(parse_within("25s"), Ok(Duration::from_secs(25)));
        assert_eq!(parse_within("0s"), Ok(Duration::ZERO));
        assert_eq!(parse_within("1500ms"), Ok(Duration::from_millis(1_500)));
        assert_eq!(parse_within(" 2m "), Ok(Duration::from_mins(2)));
        assert_eq!(parse_within("1h"), Ok(Duration::from_hours(1)));
        for bad in ["", "25", "s", "25 s", "25sec", "-1s", "1.5s"] {
            assert!(parse_within(bad).is_err(), "`{bad}` must be refused");
        }
    }
}
