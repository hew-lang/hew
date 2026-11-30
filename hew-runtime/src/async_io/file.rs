//! Content-backed stream and sink chunks submitted to the blocking pool.
//!
//! Submission never waits for the syscall. The queued job owns its inputs and
//! an operation reference even if its coroutine is cancelled immediately.

use std::ffi::c_void;
use std::sync::Arc;

use super::{HewAsyncIo, IoFailure, IoProducer, IoValue};
use crate::blocking_pool::{shared_blocking_pool_opt, submit_owned, HewBlockingPool};
use crate::wake::HewWaker;

enum FileRequest {
    StreamRead(
        *mut crate::stream::HewStream,
        Arc<super::library::SocketCancellation>,
    ),
    SinkWrite {
        sink: *mut crate::stream::HewSink,
        content: Arc<super::content::Content>,
        #[cfg_attr(not(windows), expect(dead_code, reason = "only Windows ends it"))]
        forwarding: bool,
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
    /// The pipe whose wait a shutdown request ends. A finish, and the send of
    /// a forwarder, have no outcome to report that through.
    #[cfg(windows)]
    fn ending_handle(&self) -> Option<usize> {
        match self {
            Self::SinkFinish(_)
            | Self::SinkWrite {
                forwarding: true, ..
            } => None,
            _ => self.cancellation_handle(),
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
            Self::StreamRead(stream, _) => {
                // SAFETY: this request retains the exclusive stream loan.
                unsafe { (**stream).native_pipe_handle() }
            }
            Self::ReadFile(..) | Self::WriteFile(..) => None,
        }
    }

    fn run(self) -> Result<IoValue, IoFailure> {
        match self {
            Self::ReadFile(file, caller) => {
                // SAFETY: the producer retains the caller's resource loan.
                let file = unsafe { file.as_ref() }
                    .ok_or_else(|| IoFailure::invalid("closed read resource"))?;
                #[cfg(unix)]
                let content = file.read_remaining_for(&caller);
                #[cfg(not(unix))]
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
                #[cfg(not(unix))]
                let written = {
                    drop(caller);
                    file.write(&bytes)
                };
                written.map_err(|error| IoFailure::from_io("write file resource", &error))?;
                // The source wrapper declares a status, not a byte count.
                Ok(IoValue::Count(0))
            }
            Self::StreamRead(stream, caller) => {
                #[cfg(target_vendor = "apple")]
                // SAFETY: the producer lease keeps the caller's exclusive loan live.
                unsafe { (*stream).wait_to_read(&caller) }.map_err(|error| {
                    if error.raw_os_error() == Some(crate::stream_error::CANCELLED_ERRNO) {
                        IoFailure::ended_by_shutdown("pipe")
                    } else {
                        IoFailure::from_io("read stream", &error)
                    }
                })?;
                drop(caller);
                // SAFETY: the producer lease keeps the caller's exclusive loan live.
                unsafe { crate::stream::native::read_content(stream) }.map(IoValue::StreamItem)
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
    submitter: super::library::Submitter,
    /// The wait a shutdown request ends, if the request waits on a pipe.
    #[cfg(windows)]
    wait: super::library::LibraryWait,
}

impl FileJob {
    fn new(operation: &Arc<HewAsyncIo>, request: FileRequest) -> Self {
        Self {
            #[cfg(windows)]
            wait: match request.ending_handle() {
                Some(_) => {
                    let operation = Arc::downgrade(operation);
                    super::library::LibraryWait::begin(move || {
                        if let Some(operation) = operation.upgrade() {
                            operation.file_cancel.end_wait();
                        }
                    })
                }
                None => super::library::LibraryWait::default(),
            },
            operation: IoProducer::new(Arc::clone(operation)),
            submitter: super::library::Submitter::current(),
            request,
        }
    }
}

unsafe extern "C" fn run_file_job(context: *mut c_void) {
    // SAFETY: a successful submit transfers this unique Box to one pool callback.
    let job = *unsafe { Box::from_raw(context.cast::<FileJob>()) };
    #[cfg(windows)]
    let wait = job.wait;
    let FileJob {
        operation,
        request,
        submitter,
        ..
    } = job;
    #[cfg(windows)]
    let cancellation = match operation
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
    if !operation.is_pending() {
        request.discard();
        return;
    }
    #[cfg(windows)]
    if wait.ended() {
        request.discard();
        operation.complete(Err(IoFailure::ended_by_shutdown("pipe")));
        return;
    }
    let result = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        submitter.run(|| request.run())
    }))
    .unwrap_or_else(|_| {
        Err(IoFailure::from_io(
            "file operation worker panicked",
            &std::io::Error::other("worker panicked"),
        ))
    });
    #[cfg(windows)]
    let result = {
        // The job has left its pipe: nothing may cancel what comes next.
        drop(cancellation);
        match result {
            Err(failure) if wait.ended() && failure.is_aborted_syscall() => {
                Err(IoFailure::ended_by_shutdown("pipe"))
            }
            result => result,
        }
    };
    operation.complete(result);
}

#[allow(
    clippy::option_option,
    reason = "None is a non-stream operation; Some(None) is an unbounded stream read"
)]
unsafe fn submit(
    pool: Option<*mut HewBlockingPool>,
    waker: *const HewWaker,
    request: Result<FileRequest, IoFailure>,
    stream_owner: Option<Option<crate::owned_value_budget::ValueOwner>>,
) -> *const HewAsyncIo {
    // SAFETY: the start entrypoint lends the waker for this call.
    let mut operation = unsafe { HewAsyncIo::with_net(waker, None, stream_owner) };
    if let Ok(
        FileRequest::StreamRead(_, caller)
        | FileRequest::ReadFile(_, caller)
        | FileRequest::WriteFile(_, _, caller),
    ) = &request
    {
        // The operation has not been published or cloned yet.
        Arc::get_mut(&mut operation)
            .expect("unpublished file operation")
            .native
            .socket_cancel = Some(Arc::clone(caller));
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
    let job = Box::new(FileJob::new(operation, request));
    // SAFETY: pool is installed for this call; the job is owned until
    // its sole callback runs. Runtime shutdown joins submitted work.
    if let Err(job) = unsafe { submit_owned(pool, run_file_job, job) } {
        job.request.discard();
        operation.complete(Err(IoFailure::invalid("file I/O pool is stopped")));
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
pub(super) fn read_stream(operation: &Arc<HewAsyncIo>, stream: StreamLoan) {
    let Some(pool) = shared_blocking_pool_opt() else {
        operation.complete(Err(IoFailure::invalid(
            "asynchronous file I/O requires an installed runtime",
        )));
        return;
    };
    submit_to(
        pool,
        operation,
        FileRequest::StreamRead(stream.0, Arc::default()),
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
    // SAFETY: the caller keeps the borrowed heap handle live through quiescence.
    unsafe {
        submit(
            shared_blocking_pool_opt(),
            waker,
            Ok(FileRequest::StreamRead(stream, Arc::default())),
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
    forwarding: bool,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: the job owns data and the caller retains the exclusive heap loan.
    unsafe {
        submit(
            shared_blocking_pool_opt(),
            waker,
            Ok(FileRequest::SinkWrite {
                sink,
                content,
                forwarding,
            }),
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
}

#[cfg(windows)]
impl FileCancellation {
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
        *self.handle.lock_or_recover() = handle;
        Ok(FileCancellationGuard(self))
    }

    pub(super) fn cancel(&self) -> bool {
        use crate::util::MutexExt;
        use std::os::windows::io::AsRawHandle;
        use windows_sys::Win32::Foundation::ERROR_NOT_FOUND;
        use windows_sys::Win32::System::IO::CancelIoEx;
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
impl FileCancellation {
    /// End the pipe wait in progress. A cancellation can precede kernel
    /// submission, so it repeats until it lands or the job has left its pipe.
    fn end_wait(&self) {
        while self.cancel() {
            std::thread::yield_now();
        }
    }
}

#[cfg(windows)]
struct FileCancellationGuard<'a>(&'a FileCancellation);

#[cfg(windows)]
impl Drop for FileCancellationGuard<'_> {
    fn drop(&mut self) {
        use crate::util::MutexExt;
        drop(self.0.handle.lock_or_recover().take());
    }
}
