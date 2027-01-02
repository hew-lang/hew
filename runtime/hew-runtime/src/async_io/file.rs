//! Content-backed stream and sink chunks submitted to the blocking pool.
//!
//! Submission never waits for the syscall. The queued job owns its inputs and
//! an operation reference even if its coroutine is cancelled immediately.

use std::ffi::c_void;
use std::sync::Arc;

use super::{HewAsyncIo, IoFailure, IoProducer, IoValue};
use crate::blocking_pool::{shared_blocking_pool_opt, submit_waiting_joined, HewBlockingPool};
use crate::wake::HewWaker;

enum FileRequest {
    Open(
        super::open::Acquisition,
        Arc<super::library::SocketCancellation>,
    ),
    StreamRead(
        *mut crate::stream::HewStream,
        Arc<super::library::SocketCancellation>,
        crate::request_deadline::RequestDeadline,
    ),
    SinkWrite {
        sink: *mut crate::stream::HewSink,
        content: Arc<super::content::Content>,
    },
    SinkFinish(hew_cabi::sink::PendingFinish),
    ReadFile(
        *const crate::file_resources::HewReadFile,
        Arc<super::library::SocketCancellation>,
    ),
    WriteFile(
        *const crate::file_resources::HewWriteFile,
        Vec<u8>,
        Arc<super::library::SocketCancellation>,
    ),
}

// SAFETY: submissions retain their heap-resource loans until the caller
// observes producer quiescence. File resources serialize borrowed operations;
// stream/sink loans are exclusive. No job points into a coroutine frame.
unsafe impl Send for FileRequest {}

impl FileRequest {
    fn discard(self) {
        if let Self::SinkFinish(pending) = self {
            pending.finish();
        }
    }
    #[cfg(windows)]
    fn cancellation_handle(&self) -> Option<usize> {
        match self {
            Self::SinkWrite { sink, .. } => {
                // SAFETY: this request retains the exclusive sink loan.
                unsafe { (**sink).native_pipe_handle() }
            }
            Self::SinkFinish(pending) => pending.native_pipe_handle(),
            Self::StreamRead(stream, _, _) => {
                // SAFETY: this request retains the exclusive stream loan.
                unsafe { (**stream).native_pipe_handle() }
            }
            Self::Open(..) | Self::ReadFile(..) | Self::WriteFile(..) => None,
        }
    }

    fn run(
        self,
        #[cfg(windows)] cancellation: &FileCancellation,
        host_source: &mut Option<crate::shutdown::HostSource>,
        read_owner: Option<&crate::owned_value_budget::ValueOwner>,
    ) -> Result<IoValue, IoFailure> {
        match self {
            Self::Open(request, caller) => request.acquire(&caller, host_source),
            Self::ReadFile(file, caller) => {
                // SAFETY: the producer retains the caller's resource loan.
                let file = unsafe { file.as_ref() }
                    .ok_or_else(|| IoFailure::invalid("closed read resource"))?;
                #[cfg(unix)]
                let content = file.read_remaining_for(&caller);
                #[cfg(windows)]
                let content = file.lock().and_then(|mut file| {
                    use std::io::Read as _;
                    let _guard = cancellation.register_file(&file, &caller)?;
                    let mut content = Vec::new();
                    if cancellation.is_cancelled() || caller.is_explicitly_cancelled() {
                        return Err(std::io::ErrorKind::Interrupted.into());
                    }
                    if caller.is_timed_out() {
                        return Err(std::io::ErrorKind::TimedOut.into());
                    }
                    file.read_to_end(&mut content)?;
                    Ok(content)
                });
                #[cfg(not(any(unix, windows)))]
                let content = {
                    drop(caller);
                    file.read_remaining()
                };
                content
                    .map(IoValue::Bytes)
                    .map_err(|error| IoFailure::from_io("read file resource", &error))
            }
            Self::WriteFile(file, bytes, caller) => {
                // SAFETY: the producer retains the caller's resource loan.
                let file = unsafe { file.as_ref() }
                    .ok_or_else(|| IoFailure::invalid("closed write resource"))?;
                #[cfg(unix)]
                let written = file.write_for(&bytes, &caller);
                #[cfg(windows)]
                let written = file.lock().and_then(|mut file| {
                    use std::io::Write as _;
                    let _guard = cancellation.register_file(&file, &caller)?;
                    if cancellation.is_cancelled() || caller.is_explicitly_cancelled() {
                        return Err(std::io::ErrorKind::Interrupted.into());
                    }
                    if caller.is_timed_out() {
                        return Err(std::io::ErrorKind::TimedOut.into());
                    }
                    file.write_all(&bytes)
                });
                #[cfg(not(any(unix, windows)))]
                let written = {
                    drop(caller);
                    file.write(&bytes)
                };
                written.map_err(|error| IoFailure::from_io("write file resource", &error))?;
                // The source wrapper declares a status, not a byte count.
                Ok(IoValue::Count(0))
            }
            Self::StreamRead(stream, caller, deadline) => {
                #[cfg(target_vendor = "apple")]
                // SAFETY: the producer lease keeps the caller's exclusive loan live.
                unsafe { (*stream).wait_to_read(&caller) }
                    .map_err(|error| IoFailure::from_io("read stream", &error))?;
                drop(caller);
                // SAFETY: the producer lease keeps the caller's exclusive loan live.
                unsafe { crate::stream::native::read_content(stream, deadline, read_owner) }
                    .map(IoValue::StreamItem)
            }
            Self::SinkWrite { sink, content, .. } => {
                // SAFETY: the producer lease keeps the caller's exclusive loan live.
                unsafe { crate::stream::native::write_content(sink, &content) }?;
                Ok(IoValue::Count(
                    i64::try_from(content.len()).expect("stream item size"),
                ))
            }
            Self::SinkFinish(pending) => {
                let _ = crate::stream_error::take_last_error();
                // SAFETY: the producer retains the sink loan until quiescence.
                pending.finish();
                match IoFailure::take_recorded() {
                    Some(failure) => Err(failure),
                    None => Ok(IoValue::Count(0)),
                }
            }
        }
    }
}

pub(super) unsafe fn start_sink_finish(
    pending: hew_cabi::sink::PendingFinish,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: the caller retains the exclusive sink loan and supplies the waker.
    unsafe {
        submit(
            shared_blocking_pool_opt(),
            waker,
            Ok(FileRequest::SinkFinish(pending)),
            None,
        )
    }
}

struct FileJob {
    request: FileRequest,
    operation: IoProducer,
}

unsafe extern "C" fn run_file_job(context: *mut c_void) {
    // SAFETY: a successful submit transfers this unique Box to one pool callback.
    let FileJob { operation, request } = *unsafe { Box::from_raw(context.cast::<FileJob>()) };
    if let Some(detach) = crate::blocking_pool::Detach::current() {
        operation.produced_by(detach);
    }
    #[cfg(windows)]
    let _cancellation = match operation
        .file_cancel
        .register(request.cancellation_handle())
    {
        Ok(guard) => guard,
        Err(error) => {
            request.discard();
            operation.complete(Err(IoFailure::from_io(
                "register pipe cancellation",
                &error,
            )));
            return;
        }
    };
    // Stream readiness was decided before dispatch. Deliver a ready chunk
    // or EOF even when the worker starts after expiry.
    let admitted = if matches!(request, FileRequest::StreamRead(..)) {
        operation.is_pending()
    } else {
        operation.can_start()
    };
    if !admitted {
        request.discard();
        return;
    }
    let mut host_source = None;
    let read_owner = operation.read_owner();
    let result = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        request.run(
            #[cfg(windows)]
            &operation.file_cancel,
            &mut host_source,
            read_owner.as_ref(),
        )
    }))
    .unwrap_or_else(|_| {
        Err(IoFailure::from_io(
            "file operation worker panicked",
            &std::io::Error::other("worker panicked"),
        ))
    });
    crate::blocking_pool::job_finishing();
    operation.complete(result);
    drop(host_source);
}

#[allow(
    clippy::option_option,
    reason = "None is a non-stream operation; Some(None) is an unbounded stream read"
)]
unsafe fn submit(
    pool: Option<*mut HewBlockingPool>,
    waker: *const HewWaker,
    mut request: Result<FileRequest, IoFailure>,
    stream_owner: Option<Option<crate::owned_value_budget::ValueOwner>>,
) -> *const HewAsyncIo {
    // SAFETY: the start entrypoint lends the waker for this call.
    let mut operation = unsafe { HewAsyncIo::with_net(waker, None, stream_owner) };
    if let Ok(
        FileRequest::Open(_, caller)
        | FileRequest::StreamRead(_, caller, _)
        | FileRequest::ReadFile(_, caller)
        | FileRequest::WriteFile(_, _, caller),
    ) = &mut request
    {
        *caller = Arc::new(super::library::SocketCancellation::with_cap(operation.cap));
        // The operation has not been published or cloned yet.
        Arc::get_mut(&mut operation)
            .expect("unpublished file operation")
            .native
            .socket_cancel = Some(Arc::clone(caller));
    }
    if let Ok(FileRequest::StreamRead(stream, _, _)) = &request {
        // A regular file is ready at once, and a pipe holding bytes answers
        // its read even past the deadline. Only a read that would wait
        // needs a timer while its worker is blocked.
        if operation.cap.raw() >= 0
            // SAFETY: the job still holds the exclusive stream loan here.
            && unsafe { (**stream).select_readiness() } != crate::stream::SelectReadiness::Ready
            // SAFETY: as above.
            && !unsafe { (**stream).read_ready_now() }
            && !operation.arm_reader_deadline(None)
        {
            return Arc::into_raw(operation);
        }
    } else if !operation.admit() {
        if let Ok(request) = request {
            request.discard();
        }
        return Arc::into_raw(operation);
    }
    match (pool, request) {
        (_, Err(error)) => operation.complete(Err(error)),
        (None, Ok(request)) => {
            request.discard();
            operation.complete(Err(IoFailure::invalid(
                "asynchronous file I/O requires an installed runtime",
            )));
        }
        (Some(pool), Ok(request)) => {
            submit_to(pool, &operation, request);
        }
    }
    Arc::into_raw(operation)
}

fn submit_to(pool: *mut HewBlockingPool, operation: &Arc<HewAsyncIo>, request: FileRequest) {
    // Opens carry only owned data. A cancelled open can leave the pool,
    // while file I/O on an existing handle must finish its operand loan.
    let submit = if matches!(request, FileRequest::Open(..)) {
        crate::blocking_pool::submit_waiting_owned
    } else {
        submit_waiting_joined
    };
    let job = Box::new(FileJob {
        operation: IoProducer::new(Arc::clone(operation)),
        request,
    });
    // SAFETY: pool is installed for this call; the job is owned until
    // its sole callback runs. Runtime shutdown joins submitted work.
    if let Err(job) = unsafe { submit(pool, run_file_job, job) } {
        job.request.discard();
        operation.complete(Err(IoFailure::invalid("file I/O pool is stopped")));
    }
}

pub(super) unsafe fn start_open(
    request: Result<super::open::Acquisition, IoFailure>,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: the job owns its inputs and retains the borrowed descriptor.
    unsafe {
        submit(
            shared_blocking_pool_opt(),
            waker,
            request.map(|request| FileRequest::Open(request, Arc::default())),
            None,
        )
    }
}

/// An exclusive stream loan its receive keeps until quiescence.
#[cfg(unix)]
#[derive(Clone, Copy)]
pub(super) struct StreamLoan(*mut crate::stream::HewStream);

// SAFETY: one operation holds the loan, and its wait and its pool job run in
// turn.
#[cfg(unix)]
unsafe impl Send for StreamLoan {}

#[cfg(unix)]
impl StreamLoan {
    pub(super) fn new(stream: *mut crate::stream::HewStream) -> Self {
        Self(stream)
    }
}

/// Run the read `operation` waited to make, now that it would not wait.
#[cfg(unix)]
pub(super) fn read_stream(
    operation: &Arc<HewAsyncIo>,
    stream: StreamLoan,
    deadline: crate::request_deadline::RequestDeadline,
) {
    let Some(pool) = shared_blocking_pool_opt() else {
        operation.complete(Err(IoFailure::invalid(
            "asynchronous file I/O requires an installed runtime",
        )));
        return;
    };
    submit_to(
        pool,
        operation,
        FileRequest::StreamRead(
            stream.0,
            Arc::new(super::library::SocketCancellation::with_cap(operation.cap)),
            deadline,
        ),
    );
}

/// Submit a content-backed read while retaining the caller's exclusive heap
/// handle loan through producer quiescence.
///
/// # Safety
/// `stream` remains live and untouched until the operation's cleanup status is
/// ready. `waker` is a borrowed live descriptor.
pub(crate) unsafe fn start_stream_read(
    stream: *mut crate::stream::HewStream,
    waker: *const HewWaker,
    owner: Option<crate::owned_value_budget::ValueOwner>,
) -> *const HewAsyncIo {
    let deadline = crate::request_deadline::RequestDeadline::io_cap();
    // SAFETY: the caller keeps the borrowed heap handle live through quiescence.
    unsafe {
        submit(
            shared_blocking_pool_opt(),
            waker,
            Ok(FileRequest::StreamRead(stream, Arc::default(), deadline)),
            Some(owner),
        )
    }
}

/// Submit owned content while retaining the sink loan through quiescence.
///
/// # Safety
/// `sink` remains live and untouched until cleanup is ready. `waker` is borrowed.
pub(crate) unsafe fn start_sink_write(
    sink: *mut crate::stream::HewSink,
    content: Arc<super::content::Content>,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: the job owns data and the caller retains the exclusive heap loan.
    unsafe {
        submit(
            shared_blocking_pool_opt(),
            waker,
            Ok(FileRequest::SinkWrite { sink, content }),
            None,
        )
    }
}

/// Submit a read while retaining its source resource until quiescence.
///
/// # Safety
/// `file` is a live resource loan until cleanup is ready; `waker` is borrowed.
#[no_mangle]
pub unsafe extern "C" fn hew_async_file_read(
    file: *const crate::file_resources::HewReadFile,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: the compiler retains the caller's resource loan through cleanup.
    unsafe {
        submit(
            shared_blocking_pool_opt(),
            waker,
            Ok(FileRequest::ReadFile(file, Arc::default())),
            None,
        )
    }
}

/// Copy the submitted bytes and retain the write-resource loan to quiescence.
///
/// # Safety
/// `file` remains live until cleanup is ready. `data` lends a valid bytes triple
/// and storage through submission; `waker` is a borrowed descriptor.
#[no_mangle]
pub unsafe extern "C" fn hew_async_file_write(
    file: *const crate::file_resources::HewWriteFile,
    data: *const crate::bytes::BytesTriple,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: the caller lends the triple and its storage through submission.
    let request = unsafe { data.as_ref() }.map_or_else(
        || Err(IoFailure::invalid("null bytes triple")),
        |data| {
            let bytes = if data.len == 0 {
                Vec::new()
            } else if data.ptr.is_null() {
                return Err(IoFailure::invalid(
                    "bytes triple has a null data pointer with non-zero length",
                ));
            } else {
                // SAFETY: the triple lends data.len initialized bytes at offset.
                unsafe {
                    std::slice::from_raw_parts(
                        data.ptr.add(data.offset as usize),
                        data.len as usize,
                    )
                }
                .to_vec()
            };
            Ok(FileRequest::WriteFile(file, bytes, Arc::default()))
        },
    );
    // SAFETY: the job owns its bytes and the compiler retains the file loan.
    unsafe { submit(shared_blocking_pool_opt(), waker, request, None) }
}

#[cfg(windows)]
#[derive(Default)]
pub(super) struct FileCancellation {
    handle: std::sync::Mutex<Option<std::os::windows::io::OwnedHandle>>,
    cancelled: std::sync::atomic::AtomicBool,
}

#[cfg(windows)]
impl FileCancellation {
    pub(super) fn is_cancelled(&self) -> bool {
        self.cancelled.load(std::sync::atomic::Ordering::Acquire)
    }

    /// The file resource lock excludes concurrent users of this handle until
    /// the guard is dropped. A cancel retry can safely target this one request.
    pub(super) fn register_file(
        &self,
        file: &std::fs::File,
        caller: &super::library::SocketCancellation,
    ) -> std::io::Result<FileCancellationGuard<'_>> {
        use std::os::windows::io::AsRawHandle as _;
        let guard = self.register(Some(file.as_raw_handle() as usize))?;
        if self.is_cancelled() || caller.is_explicitly_cancelled() {
            return Err(std::io::ErrorKind::Interrupted.into());
        }
        if caller.is_timed_out() {
            return Err(std::io::ErrorKind::TimedOut.into());
        }
        Ok(guard)
    }

    #[cfg(test)]
    pub(super) fn is_registered(&self) -> bool {
        use crate::util::MutexExt as _;
        self.handle.lock_or_recover().is_some()
    }

    fn register(&self, handle: Option<usize>) -> std::io::Result<FileCancellationGuard<'_>> {
        use crate::util::MutexExt;
        use std::os::windows::io::BorrowedHandle;
        let handle = handle
            .map(|handle| {
                // SAFETY: the producer retains the exclusive backing loan until
                // this guard is dropped, including any pending kernel operation.
                unsafe { BorrowedHandle::borrow_raw(handle as *mut c_void) }.try_clone_to_owned()
            })
            .transpose()?;
        let mut slot = self.handle.lock_or_recover();
        if self.is_cancelled() {
            return Err(std::io::ErrorKind::Interrupted.into());
        }
        *slot = handle;
        Ok(FileCancellationGuard(self))
    }

    pub(super) fn cancel(&self) -> bool {
        use crate::util::MutexExt;
        use std::os::windows::io::AsRawHandle;
        use std::sync::atomic::Ordering;
        use windows_sys::Win32::Foundation::ERROR_NOT_FOUND;
        use windows_sys::Win32::System::IO::CancelIoEx;
        self.cancelled.store(true, Ordering::Release);
        let handle = self.handle.lock_or_recover();
        let Some(handle) = handle.as_ref() else {
            return false;
        };
        // SAFETY: the registered duplicate belongs only to this producer;
        // clearing registration uses this same lock before releasing its loan.
        (unsafe { CancelIoEx(handle.as_raw_handle(), std::ptr::null()) }) == 0
            && std::io::Error::last_os_error().raw_os_error() == Some(ERROR_NOT_FOUND.cast_signed())
    }
}

#[cfg(windows)]
pub(super) struct FileCancellationGuard<'a>(&'a FileCancellation);

#[cfg(windows)]
impl Drop for FileCancellationGuard<'_> {
    fn drop(&mut self) {
        use crate::util::MutexExt;
        drop(self.0.handle.lock_or_recover().take());
    }
}
