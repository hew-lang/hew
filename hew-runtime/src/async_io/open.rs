//! File acquisitions own the descriptor until the consumer takes its handle.
//! A FIFO waiting for its peer never occupies the deterministic driver.

use super::{AsyncIoStatus, HewAsyncIo, IoFailure, IoValue, State};
use crate::generator::Access;
#[cfg(unix)]
use crate::util::MutexExt as _;
use crate::wake::HewWaker;
use hew_cabi::string::HewString;
use std::fs::File;
use std::sync::Arc;

#[derive(Clone, Copy)]
pub(super) enum Mode {
    Read,
    Write,
    Stream,
}

impl Mode {
    fn name(self) -> &'static str {
        match self {
            Self::Read => "open read file",
            Self::Write => "open write file",
            Self::Stream => "open file stream",
        }
    }
}

#[cfg(not(target_arch = "wasm32"))]
pub(super) struct Acquisition {
    path: std::path::PathBuf,
    directory: Option<crate::directory_resources::Dir>,
    mode: Mode,
}

#[cfg(not(target_arch = "wasm32"))]
impl Acquisition {
    fn open(&self, retry: bool) -> std::io::Result<File> {
        let writing = matches!(self.mode, Mode::Write);
        let mut options = cap_std::fs::OpenOptions::new();
        // A retry waits for a peer on the existing FIFO. It must never
        // recreate or truncate a path that was removed or replaced.
        options
            .read(!writing)
            .write(writing)
            .create(writing && !retry)
            .truncate(writing && !retry);
        #[cfg(unix)]
        {
            use cap_std::fs::OpenOptionsExt as _;
            // Darwin reads use a blocking rendezvous: a nonblocking reader
            // there could see EOF before a writer ever arrived.
            if writing || !cfg!(target_vendor = "apple") {
                options.custom_flags(libc::O_NONBLOCK);
            }
        }
        let file = match &self.directory {
            Some(directory) => directory.open_with(&self.path, &options),
            None => cap_std::fs::File::open_ambient_with(
                &self.path,
                &options,
                cap_std::ambient_authority(),
            ),
        }?
        .into_std();
        #[cfg(unix)]
        if writing || !cfg!(target_vendor = "apple") {
            crate::file_wait::set_blocking(&file)?;
        }
        Ok(file)
    }

    #[cfg(unix)]
    fn fifo_identity(&self) -> Option<(u64, u64)> {
        use cap_std::fs::{FileTypeExt as _, MetadataExt as _};
        use std::os::unix::fs::{FileTypeExt as _, MetadataExt as _};
        if let Some(dir) = &self.directory {
            let metadata = dir.metadata(&self.path).ok()?;
            metadata
                .file_type()
                .is_fifo()
                .then(|| (metadata.dev(), metadata.ino()))
        } else {
            let metadata = std::fs::metadata(&self.path).ok()?;
            metadata
                .file_type()
                .is_fifo()
                .then(|| (metadata.dev(), metadata.ino()))
        }
    }

    #[cfg(unix)]
    fn acquire_native(
        &self,
        caller: &super::library::SocketCancellation,
        host_source: &mut Option<crate::shutdown::HostSource>,
    ) -> std::io::Result<File> {
        if matches!(self.mode, Mode::Write) {
            // Opening the writer of a FIFO has no descriptor to poll until
            // a reader arrives. Retry ENXIO, releasing the pool slot, and
            // wake immediately on cancellation.
            let expected = self.fifo_identity();
            let mut result = self.open(false);
            if result
                .as_ref()
                .is_err_and(|e| e.raw_os_error() == Some(libc::ENXIO))
            {
                let Some(expected) = expected else {
                    // ENXIO also describes devices with no available endpoint.
                    return result;
                };
                let replaced = || {
                    std::io::Error::new(
                        std::io::ErrorKind::NotFound,
                        "FIFO was replaced during open",
                    )
                };
                // The peer may be outside the program. Keep it visible as a
                // possible wake while this waiting worker gives up its pool slot,
                // until completion publishes the result.
                *host_source = Some(crate::shutdown::HostSource::register());
                if let Some(detach) = crate::blocking_pool::Detach::current() {
                    detach.detach();
                }
                let wake = Arc::new((std::sync::Mutex::new(false), std::sync::Condvar::new()));
                let stopped = Arc::clone(&wake);
                caller.on_interrupt(move || {
                    *stopped.0.lock_or_recover() = true;
                    stopped.1.notify_one();
                });
                while result
                    .as_ref()
                    .is_err_and(|e| e.raw_os_error() == Some(libc::ENXIO))
                {
                    use crate::util::CondvarExt as _;
                    let cancelled = wake.0.lock_or_recover();
                    if *cancelled {
                        return Err(std::io::ErrorKind::Interrupted.into());
                    }
                    let (cancelled, _) = wake
                        .1
                        .wait_timeout_or_recover(cancelled, std::time::Duration::from_millis(10));
                    if *cancelled {
                        return Err(std::io::ErrorKind::Interrupted.into());
                    }
                    drop(cancelled);
                    if self.fifo_identity() != Some(expected) {
                        return Err(replaced());
                    }
                    result = self.open(true);
                    if let Ok(file) = &result {
                        use std::os::unix::fs::MetadataExt as _;
                        let metadata = file.metadata()?;
                        if (metadata.dev(), metadata.ino()) != expected {
                            return Err(replaced());
                        }
                    }
                }
            }
            return result;
        }
        #[cfg(target_vendor = "apple")]
        {
            self.open_reader(caller, host_source)
        }
        #[cfg(not(target_vendor = "apple"))]
        {
            self.open(false)
        }
    }

    #[cfg(target_vendor = "apple")]
    fn open_reader(
        &self,
        caller: &super::library::SocketCancellation,
        host_source: &mut Option<crate::shutdown::HostSource>,
    ) -> std::io::Result<File> {
        *host_source = self.fifo_identity().map(|_| {
            let source = crate::shutdown::HostSource::register();
            if let Some(detach) = crate::blocking_pool::Detach::current() {
                detach.detach();
            }
            source
        });
        // The worker owns this borrowed Mach port until it withdraws the
        // registration. An interrupted worker retires before running another job.
        let opening = Arc::new(DarwinOpen {
            // SAFETY: the current worker's pthread handle and Mach port are live.
            thread: unsafe { libc::pthread_mach_thread_np(libc::pthread_self()) },
            active: std::sync::Mutex::new(false),
            finished: std::sync::Condvar::new(),
        });
        let target = Arc::clone(&opening);
        caller.on_interrupt(move || target.interrupt());
        *opening.active.lock_or_recover() = true;
        let result = loop {
            if caller.is_cancelled() {
                break Err(std::io::ErrorKind::Interrupted.into());
            }
            let result = self.open(false);
            if !result
                .as_ref()
                .is_err_and(|e| e.kind() == std::io::ErrorKind::Interrupted)
            {
                break result;
            }
        };
        *opening.active.lock_or_recover() = false;
        opening.finished.notify_all();
        if caller.is_cancelled() {
            crate::blocking_pool::retire_interrupted_worker();
        }
        result
    }

    pub(super) fn acquire(
        self,
        caller: &super::library::SocketCancellation,
        host_source: &mut Option<crate::shutdown::HostSource>,
    ) -> Result<IoValue, IoFailure> {
        #[cfg(unix)]
        let result = self.acquire_native(caller, host_source);
        #[cfg(not(unix))]
        let result = {
            let _ = host_source;
            if caller.is_cancelled() {
                Err(std::io::ErrorKind::Interrupted.into())
            } else {
                self.open(false)
            }
        };
        result
            .map(IoValue::OpenedFile)
            .map_err(|error| IoFailure::from_io(self.mode.name(), &error))
    }
}

#[cfg(target_vendor = "apple")]
struct DarwinOpen {
    thread: libc::mach_port_t,
    active: std::sync::Mutex<bool>,
    finished: std::sync::Condvar,
}

#[cfg(target_vendor = "apple")]
impl DarwinOpen {
    /// A caller can cancel between its worker's last check and entry to
    /// open(2). Retry on the system queue without holding up the scheduler.
    fn interrupt(self: &Arc<Self>) {
        unsafe extern "C" {
            fn dispatch_get_global_queue(priority: isize, flags: usize) -> *mut std::ffi::c_void;
            fn dispatch_async_f(
                queue: *mut std::ffi::c_void,
                context: *mut std::ffi::c_void,
                work: unsafe extern "C" fn(*mut std::ffi::c_void),
            );
        }
        unsafe extern "C" fn interrupt_open(context: *mut std::ffi::c_void) {
            unsafe extern "C" {
                fn thread_abort_safely(thread: libc::mach_port_t) -> libc::kern_return_t;
            }
            use crate::util::CondvarExt as _;
            // SAFETY: dispatch_async_f invokes this callback exactly once.
            let opening = unsafe { Arc::from_raw(context.cast::<DarwinOpen>()) };
            let mut active = opening.active.lock_or_recover();
            loop {
                if !*active {
                    return;
                }
                // SAFETY: the worker withdraws its borrowed port under this lock.
                unsafe { thread_abort_safely(opening.thread) };
                (active, _) = opening
                    .finished
                    .wait_timeout_or_recover(active, std::time::Duration::from_millis(10));
            }
        }
        if *self.active.lock_or_recover() {
            let context = Arc::into_raw(Arc::clone(self)).cast_mut().cast();
            // SAFETY: zero selects the system's default-priority queue. Its
            // callback owns the retained registration until the worker leaves.
            unsafe { dispatch_async_f(dispatch_get_global_queue(0, 0), context, interrupt_open) };
        }
    }
}

unsafe fn start(
    path: *const HewString,
    waker: *const HewWaker,
    mode: Mode,
    directory: Option<&crate::directory_resources::Dir>,
) -> *const HewAsyncIo {
    // SAFETY: the caller lends the managed UTF-8 path through submission.
    let path = unsafe { crate::file_io::managed_path(path) }
        .map_err(|reason| std::io::Error::new(std::io::ErrorKind::InvalidInput, reason))
        .and_then(|path| {
            if directory.is_some() {
                return Ok(path);
            }
            let access = if matches!(mode, Mode::Write) {
                Access::Write
            } else {
                Access::Read
            };
            crate::generator::checked_path(&path, access)
        });
    #[cfg(not(target_arch = "wasm32"))]
    {
        let request = path
            .and_then(|path| {
                Ok(Acquisition {
                    path,
                    directory: directory
                        .map(crate::directory_resources::Dir::try_clone)
                        .transpose()?,
                    mode,
                })
            })
            .map_err(|error| IoFailure::from_io(mode.name(), &error));
        // SAFETY: the worker owns its path and directory and retains the supplied waker.
        unsafe { super::file::start_open(request, waker) }
    }
    #[cfg(target_os = "wasi")]
    {
        // Preview 1 has no descriptor duplication. Open under the caller's
        // borrowed directory while this synchronous host call retains its grant.
        // SAFETY: the caller lends the descriptor through this submission.
        let operation = unsafe { HewAsyncIo::new(waker) };
        if !operation.admit() {
            return Arc::into_raw(operation);
        }
        let opened = path.and_then(|path| match (directory, mode) {
            (Some(dir), Mode::Write) => dir.create(path),
            (Some(dir), _) => dir.open(path),
            (None, Mode::Write) => File::create(path),
            (None, _) => File::open(path),
        });
        operation.complete(
            opened
                .map(IoValue::OpenedFile)
                .map_err(|error| IoFailure::from_io(mode.name(), &error)),
        );
        Arc::into_raw(operation)
    }
}

unsafe fn take<T>(
    operation: *const HewAsyncIo,
    out: *mut *mut T,
    new: impl FnOnce(File) -> *mut T,
) -> i32 {
    // SAFETY: both pointers remain live for this call.
    let (Some(operation), Some(out)) = (unsafe { operation.as_ref() }, unsafe { out.as_mut() })
    else {
        return 0;
    };
    let result = {
        let mut state = operation.state.lock();
        match &*state {
            State::Ready(Ok(IoValue::OpenedFile(_)) | Err(_)) => {
                std::mem::replace(&mut *state, State::Taken)
            }
            _ => return 0,
        }
    };
    *out = match result {
        State::Ready(Ok(IoValue::OpenedFile(file))) => {
            crate::file_io::clear_file_io_error();
            new(file)
        }
        State::Ready(Err(error)) => {
            crate::set_last_error(&error.message);
            crate::stream_error::set_last_error_with_errno_and_kind(
                error.message,
                error.errno,
                error.kind,
            );
            std::ptr::null_mut()
        }
        _ => unreachable!("validated under the operation lock"),
    };
    AsyncIoStatus::Success as i32
}

/// Start acquisition of an owned read descriptor.
/// # Safety
/// The caller lends the path and waker through submission.
#[no_mangle]
pub unsafe extern "C" fn hew_async_file_open_read(
    path: *const HewString,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: both inputs are borrowed through submission.
    unsafe { start(path, waker, Mode::Read, None) }
}

/// Start acquisition of an owned write descriptor.
/// # Safety
/// The caller lends the path and waker through submission.
#[no_mangle]
pub unsafe extern "C" fn hew_async_file_open_write(
    path: *const HewString,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: both inputs are borrowed through submission.
    unsafe { start(path, waker, Mode::Write, None) }
}

/// Start acquisition of the read descriptor of a byte stream.
/// # Safety
/// The caller lends the path and waker through submission.
#[no_mangle]
pub unsafe extern "C" fn hew_async_stream_open_file(
    path: *const HewString,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: both inputs are borrowed through submission.
    unsafe { start(path, waker, Mode::Stream, None) }
}

/// Transfer a completed acquisition to a read handle.
/// # Safety
/// The caller owns the operation and a writable handle slot.
#[no_mangle]
pub unsafe extern "C" fn hew_async_take_read_file(
    operation: *const HewAsyncIo,
    out: *mut *mut crate::file_resources::HewReadFile,
) -> i32 {
    // SAFETY: a successful take transfers the owned file exactly once.
    unsafe {
        take(operation, out, |file| {
            Box::into_raw(Box::new(crate::file_resources::HewReadFile::new(file)))
        })
    }
}

/// Transfer a completed acquisition to a write handle.
/// # Safety
/// The caller owns the operation and a writable handle slot.
#[no_mangle]
pub unsafe extern "C" fn hew_async_take_write_file(
    operation: *const HewAsyncIo,
    out: *mut *mut crate::file_resources::HewWriteFile,
) -> i32 {
    // SAFETY: a successful take transfers the owned file exactly once.
    unsafe {
        take(operation, out, |file| {
            Box::into_raw(Box::new(crate::file_resources::HewWriteFile::new(file)))
        })
    }
}

/// Transfer a completed acquisition to a byte stream.
/// # Safety
/// The caller owns the operation and a writable stream slot.
#[no_mangle]
pub unsafe extern "C" fn hew_async_take_file_stream(
    operation: *const HewAsyncIo,
    out: *mut *mut crate::stream::HewStream,
) -> i32 {
    // SAFETY: a successful take transfers the owned file exactly once.
    unsafe { take(operation, out, crate::stream::opened_file_stream) }
}

/// Open a child file through its retained read directory authority.
/// # Safety
/// The caller lends a live directory, managed path and wake descriptor.
#[no_mangle]
pub unsafe extern "C" fn hew_async_dir_read_open_file(
    directory: *const crate::directory_resources::HewReadDir,
    path: *const HewString,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: a valid directory remains borrowed until its clone is taken.
    if let Some(directory) = unsafe { directory.as_ref() } {
        // SAFETY: the supplied inputs are live throughout submission.
        unsafe { start(path, waker, Mode::Read, Some(&directory.0)) }
    } else {
        // SAFETY: a borrowed waker is valid through this immediate refusal.
        let operation = unsafe { HewAsyncIo::new(waker) };
        operation.complete(Err(IoFailure::invalid("closed directory resource")));
        Arc::into_raw(operation)
    }
}

/// Open a child file through its retained write directory authority.
/// # Safety
/// The caller lends a live directory, managed path and wake descriptor.
#[no_mangle]
pub unsafe extern "C" fn hew_async_dir_write_open_file(
    directory: *const crate::directory_resources::HewWriteDir,
    path: *const HewString,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: a valid directory remains borrowed until its clone is taken.
    if let Some(directory) = unsafe { directory.as_ref() } {
        // SAFETY: the supplied inputs are live throughout submission.
        unsafe { start(path, waker, Mode::Write, Some(&directory.0)) }
    } else {
        // SAFETY: a borrowed waker is valid through this immediate refusal.
        let operation = unsafe { HewAsyncIo::new(waker) };
        operation.complete(Err(IoFailure::invalid("closed directory resource")));
        Arc::into_raw(operation)
    }
}
