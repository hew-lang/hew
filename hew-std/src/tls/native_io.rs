//! TLS producers retain owned inputs and restore diagnostics on resumption.

use crate::managed_bytes::bytes_view;
use hew_runtime::async_io::library::{submit_connect_job, submit_socket_job, take_library_result};
use hew_runtime::async_io::{AsyncIoStatus, HewAsyncIo};
use hew_runtime::wake::HewWaker;

use std::os::raw::c_int;
use std::sync::Arc;

use super::{
    caller_read_size, clear_tls_last_error, connect_validated, empty_bytes_triple,
    get_tls_last_errno, get_tls_last_error, get_tls_last_error_kind, read_tls_shared,
    set_connect_failure, set_tls_last_error, set_tls_last_error_full, write_tls_shared,
    BytesTriple, HewString, HewTlsReadResult, HewTlsStream, HewTlsWriteResult, TLS_CONNECT_OS,
    TLS_CONNECT_TIMED_OUT, TLS_STATUS_IO_ERROR,
};
use hew_cabi::string::string_as_str;

enum Value {
    Connect(Option<HewTlsStream>),
    Read(HewTlsReadResult),
    Write(HewTlsWriteResult),
}

struct Completion {
    value: Value,
    error: String,
    errno: i64,
    error_kind: i32,
    connect_failure: Option<(c_int, i64)>,
}

// SAFETY: the read result uniquely owns its atomic-refcounted bytes allocation;
// the other variants contain only owned Send values. Publication transfers
// access from the producer to the consumer under the operation state lock.
unsafe impl Send for Completion {}

impl Drop for Completion {
    fn drop(&mut self) {
        if let Value::Read(result) = &mut self.value {
            // SAFETY: this completion owns the bytes until take transfers them.
            unsafe { hew_runtime::bytes::hew_bytes_drop(result.data.ptr) };
        }
    }
}

impl Completion {
    fn io(value: Value) -> Self {
        Self {
            value,
            error: get_tls_last_error(),
            errno: get_tls_last_errno(),
            error_kind: get_tls_last_error_kind(),
            connect_failure: None,
        }
    }

    fn restore(&self) {
        if self.error.is_empty() && self.errno == 0 && self.error_kind == 0 {
            clear_tls_last_error();
        } else {
            set_tls_last_error_full(self.errno, self.error_kind, &self.error);
        }
        if let Some((class, errno)) = self.connect_failure {
            set_connect_failure(class, errno);
        }
    }
}

/// Start a verified TLS connection without occupying the caller's worker.
///
/// # Safety
/// String, bytes and waker arguments are null or live borrowed values.
#[no_mangle]
pub unsafe extern "C" fn hew_async_tls_connect(
    host: *const HewString,
    port: c_int,
    trust: c_int,
    pem: *const BytesTriple,
    handshake_ms: i64,
    io_ms: i64,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: the caller lends both inputs through submission; the job copies them.
    let (host, pem) = unsafe { (string_as_str(host).to_owned(), bytes_view(pem).to_vec()) };
    // SAFETY: the caller lends the descriptor, and the closure owns every input.
    unsafe {
        submit_connect_job(waker, move |cancellation| {
            match connect_validated(
                &host,
                port,
                trust,
                &pem,
                handshake_ms,
                io_ms,
                Some(cancellation),
            ) {
                Ok(stream) => Completion {
                    value: Value::Connect(Some(stream)),
                    error: String::new(),
                    errno: 0,
                    error_kind: hew_runtime::stream_error::IO_ERROR_KIND_UNCLASSIFIED,
                    connect_failure: Some((0, 0)),
                },
                Err(failure) => Completion {
                    value: Value::Connect(None),
                    error: format!("tls.connect: {}", failure.message),
                    errno: failure.errno,
                    error_kind: failure.kind,
                    connect_failure: Some((failure.class, failure.errno)),
                },
            }
        })
    }
}

/// Read TLS bytes while unrelated actors continue to run.
///
/// # Safety
/// `stream` is null or a live borrowed TLS handle; `waker` is null or live.
#[no_mangle]
pub unsafe extern "C" fn hew_async_tls_read(
    stream: *const HewTlsStream,
    size: c_int,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: the caller lends its handle until we clone the shared stream owner.
    let stream = unsafe { stream.as_ref() }.map(|stream| Arc::clone(&stream.inner));
    // The read runs on a pool thread; size it for the reader here.
    let size = caller_read_size(size);
    // SAFETY: the descriptor is borrowed for submit and the job owns its stream.
    unsafe {
        submit_socket_job(waker, move |cancellation| {
            let result = if let Some(stream) = &stream {
                read_tls_shared(stream, size, Some(cancellation))
            } else {
                set_tls_last_error("hew_tls_read: invalid stream");
                HewTlsReadResult {
                    data: empty_bytes_triple(),
                    status: TLS_STATUS_IO_ERROR,
                }
            };
            Completion::io(Value::Read(result))
        })
    }
}

/// Write TLS bytes while unrelated actors continue to run.
///
/// # Safety
/// `stream`, `data` and `waker` are null or live borrowed values.
#[no_mangle]
pub unsafe extern "C" fn hew_async_tls_write(
    stream: *const HewTlsStream,
    data: *const BytesTriple,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: both inputs are borrowed through submission and copied into the job.
    let (stream, data) = unsafe {
        (
            stream.as_ref().map(|stream| Arc::clone(&stream.inner)),
            bytes_view(data).to_vec(),
        )
    };
    // SAFETY: the descriptor is borrowed for submit and the job owns its inputs.
    unsafe {
        submit_socket_job(waker, move |cancellation| {
            let result = if let Some(stream) = &stream {
                write_tls_shared(stream, &data, Some(cancellation))
            } else {
                set_tls_last_error("hew_tls_write: invalid stream");
                HewTlsWriteResult {
                    written: -1,
                    status: TLS_STATUS_IO_ERROR,
                }
            };
            Completion::io(Value::Write(result))
        })
    }
}

/// Why a request has no completion to take.
struct Untaken {
    /// It failed before its job could answer; otherwise it is still pending
    /// or was cancelled.
    failed: bool,
}

unsafe fn take(operation: *const HewAsyncIo) -> Result<Completion, Untaken> {
    // SAFETY: the matching native-I/O resume adapter owns the operation.
    if let Some(completion) = unsafe { take_library_result::<Completion>(operation) } {
        completion.restore();
        return Ok(completion);
    }
    // SAFETY: the caller still owns the operation after an unsuccessful take.
    let status = unsafe { hew_runtime::async_io::hew_async_io_restore_error(operation) };
    let failed = status == AsyncIoStatus::Error as i32;
    if failed {
        let (kind, errno) = hew_runtime::stream_error::take_last_error_kind_and_errno();
        let detail = hew_runtime::stream_error::take_last_error()
            .unwrap_or_else(|| "TLS operation failed".into());
        set_tls_last_error_full(i64::from(errno), kind, detail);
    }
    Err(Untaken { failed })
}

/// Transfer a completed connection and restore its failure metadata.
///
/// # Safety
/// `operation` is a live TLS-connect request; `out` is writable pointer storage.
#[no_mangle]
pub unsafe extern "C" fn hew_async_tls_take_connect(
    operation: *const HewAsyncIo,
    out: *mut *mut HewTlsStream,
) -> i32 {
    // SAFETY: the caller owns this request and its writable result storage.
    unsafe {
        match take(operation) {
            Ok(mut completion) => {
                let Value::Connect(stream) = &mut completion.value else {
                    return 0;
                };
                *out = stream.take().map_or(std::ptr::null_mut(), |stream| {
                    Box::into_raw(Box::new(stream))
                });
            }
            Err(untaken) if untaken.failed => {
                let class = if get_tls_last_error_kind()
                    == hew_runtime::stream_error::IO_ERROR_KIND_TIMED_OUT
                {
                    TLS_CONNECT_TIMED_OUT
                } else {
                    TLS_CONNECT_OS
                };
                set_connect_failure(class, get_tls_last_errno());
                *out = std::ptr::null_mut();
            }
            Err(_) => return 0,
        }
    }
    1
}

/// Transfer completed bytes and restore the TLS error detail.
///
/// # Safety
/// `operation` is a live TLS-read request; `out` is writable result storage.
#[no_mangle]
pub unsafe extern "C" fn hew_async_tls_take_read(
    operation: *const HewAsyncIo,
    out: *mut HewTlsReadResult,
) -> i32 {
    // SAFETY: the caller owns this request and its writable result storage.
    unsafe {
        match take(operation) {
            Ok(mut completion) => {
                let Value::Read(result) = &mut completion.value else {
                    return 0;
                };
                *out = HewTlsReadResult {
                    data: std::mem::replace(&mut result.data, empty_bytes_triple()),
                    status: result.status,
                };
            }
            Err(untaken) if untaken.failed => {
                *out = HewTlsReadResult {
                    data: empty_bytes_triple(),
                    status: TLS_STATUS_IO_ERROR,
                };
            }
            Err(_) => return 0,
        }
    }
    1
}

/// Transfer a completed write count and restore the TLS error detail.
///
/// # Safety
/// `operation` is a live TLS-write request; `out` is writable result storage.
#[no_mangle]
pub unsafe extern "C" fn hew_async_tls_take_write(
    operation: *const HewAsyncIo,
    out: *mut HewTlsWriteResult,
) -> i32 {
    // SAFETY: the caller owns this request and its writable result storage.
    unsafe {
        match take(operation) {
            Ok(mut completion) => {
                let Value::Write(result) = &mut completion.value else {
                    return 0;
                };
                *out = HewTlsWriteResult {
                    written: result.written,
                    status: result.status,
                };
            }
            Err(untaken) if untaken.failed => {
                *out = HewTlsWriteResult {
                    written: -1,
                    status: TLS_STATUS_IO_ERROR,
                };
            }
            Err(_) => return 0,
        }
    }
    1
}

#[test]
fn expired_tls_connect_reports_timeout() {
    use std::ptr;
    // SAFETY: null strings and bytes mean empty inputs. The adapter matches the job.
    unsafe {
        let operation = crate::test_operation::Pending::expired(|waker| {
            hew_async_tls_connect(ptr::null(), 0, 0, ptr::null(), 0, 0, waker)
        });
        assert!(operation
            .take(ptr::null_mut(), hew_async_tls_take_connect)
            .is_null());
    }
    assert_eq!(super::hew_tls_connect_failure(), TLS_CONNECT_TIMED_OUT);
    assert_eq!(
        super::hew_tls_last_error_kind(),
        hew_runtime::stream_error::IO_ERROR_KIND_TIMED_OUT
    );
}
