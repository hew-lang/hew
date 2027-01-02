//! QUIC waits use the shared cancellable native I/O lifecycle.
//!
//! Each request lends its handle until the request is quiescent: giving up
//! ends the wait the call is in, and the call returns.

use std::ffi::c_int;
use std::sync::Arc;

use hew_cabi::string::{string_as_str, string_from_str, string_release, HewString};
use hew_runtime::async_io::library::{
    submit_connect_job, submit_listener_job, submit_socket_job, take_library_result,
    SocketCancellation,
};
use hew_runtime::async_io::{AsyncIoStatus, HewAsyncIo};
use hew_runtime::wake::HewWaker;

use super::{
    bytes_slice_from_triple, caller_read_limit, clear_constructor_last_error, empty_bytes_triple,
    event_ptr, get_constructor_last_error, get_last_error_errno, get_last_error_kind,
    hew_quic_conn_accept_stream, hew_quic_conn_on_event, hew_quic_conn_open_stream,
    hew_quic_endpoint_accept, hew_quic_endpoint_connect, hew_quic_endpoint_on_event,
    hew_quic_stream_last_recv_status, recv_hew_up_to, send_within,
    set_constructor_last_error_typed, set_last_error_meta, set_last_wait_status, BytesTriple,
    HewQuicConn, HewQuicEndpoint, HewQuicEvent, HewQuicStream, EVENT_ERROR,
    HEW_QUIC_ERR_ABSENT_HANDLE, HEW_QUIC_ERR_CANCELLED, QUIC_ERR_KIND_CANCELLED,
    QUIC_ERR_KIND_INVALID_ARGUMENT, QUIC_ERR_KIND_IO, QUIC_ERR_KIND_NONE, QUIC_ERR_KIND_TIMED_OUT,
    REQUEST,
};

/// A handle the request borrows, or the copied bytes it sends.
struct Lent<T>(T);

// SAFETY: a request is the only user of the handle it borrows until it is
// quiescent, apart from other calls on the same handle, which QUIC handles
// admit from any thread; an owned handle or allocation moves with its request.
unsafe impl<T> Send for Lent<T> {}

/// What a call answered, as its thread saw it.
struct Outcome<T: Answer> {
    value: Option<Lent<T>>,
    status: c_int,
    error_kind: c_int,
    errno: i64,
    error: String,
}

impl<T: Answer> Drop for Outcome<T> {
    fn drop(&mut self) {
        if let Some(Lent(value)) = self.value.take() {
            value.discard();
        }
    }
}

/// A call's result and the value its ABI uses to report a failure.
trait Answer: Sized + 'static {
    fn failure(status: c_int) -> Self;
    /// Release a result its caller gave up on.
    fn discard(self) {}
}

impl Answer for c_int {
    fn failure(status: c_int) -> Self {
        status
    }
}

impl Answer for BytesTriple {
    fn failure(_: c_int) -> Self {
        empty_bytes_triple()
    }
    fn discard(self) {
        // SAFETY: the undelivered result owns its allocation.
        unsafe { hew_runtime::bytes::hew_bytes_drop(self.ptr) };
    }
}

impl Answer for *mut HewQuicEvent {
    fn failure(_: c_int) -> Self {
        event_ptr(EVENT_ERROR)
    }
    fn discard(self) {
        // SAFETY: the undelivered result owns its event.
        unsafe { super::hew_quic_event_free(self) };
    }
}

impl Answer for *mut HewQuicConn {
    fn failure(_: c_int) -> Self {
        std::ptr::null_mut()
    }
    fn discard(self) {
        // SAFETY: the undelivered result owns its connection.
        unsafe { super::hew_quic_conn_disconnect(self) };
    }
}

impl Answer for *mut HewQuicStream {
    fn failure(_: c_int) -> Self {
        std::ptr::null_mut()
    }
    fn discard(self) {
        // SAFETY: the undelivered result owns its stream.
        unsafe { super::hew_quic_stream_close(self) };
    }
}

/// Make `call` on this thread for the request `cancellation` belongs to.
fn answer<T: Answer>(
    cancellation: &Arc<SocketCancellation>,
    call: impl FnOnce() -> T,
) -> Outcome<T> {
    REQUEST.with(|request| *request.borrow_mut() = Some(Arc::clone(cancellation)));
    set_last_wait_status(0);
    clear_constructor_last_error();
    let value = call();
    REQUEST.with(|request| *request.borrow_mut() = None);
    Outcome {
        value: Some(Lent(value)),
        status: hew_quic_stream_last_recv_status(),
        error_kind: get_last_error_kind(),
        errno: get_last_error_errno(),
        error: get_constructor_last_error(),
    }
}

/// Take a request's answer on its caller's thread.
///
/// # Safety
/// `operation` is a live request for a `T` and `out` is writable storage.
unsafe fn take<T: Answer>(operation: *const HewAsyncIo, out: *mut T) -> i32 {
    // SAFETY: the caller owns the matching request and its output storage.
    unsafe {
        if let Some(mut outcome) = take_library_result::<Outcome<T>>(operation) {
            let Some(Lent(value)) = outcome.value.take() else {
                unreachable!("a request answers once")
            };
            out.write(value);
            set_last_wait_status(outcome.status);
            if outcome.error_kind == QUIC_ERR_KIND_NONE
                && outcome.error.is_empty()
                && outcome.errno == 0
            {
                clear_constructor_last_error();
            } else {
                set_constructor_last_error_typed(
                    outcome.error_kind,
                    outcome.errno,
                    std::mem::take(&mut outcome.error),
                );
            }
            return 1;
        }
        let status = hew_runtime::async_io::hew_async_io_restore_error(operation);
        if status != AsyncIoStatus::Error as i32 {
            return 0;
        }
        let (kind, errno) = hew_runtime::stream_error::take_last_error_kind_and_errno();
        let detail = hew_runtime::stream_error::take_last_error().unwrap_or_default();
        let (status, kind) = if kind == hew_runtime::stream_error::IO_ERROR_KIND_TIMED_OUT {
            (-2, QUIC_ERR_KIND_TIMED_OUT)
        } else if errno == hew_runtime::async_io::library::CANCELLED_ERRNO {
            (HEW_QUIC_ERR_CANCELLED, QUIC_ERR_KIND_CANCELLED)
        } else {
            (EVENT_ERROR, QUIC_ERR_KIND_IO)
        };
        out.write(T::failure(status));
        set_last_wait_status(status);
        set_constructor_last_error_typed(kind, i64::from(errno), detail);
        1
    }
}

/// # Safety
/// `endpoint` is null or stays live until the request is quiescent. Both
/// strings are null or live, and `waker` is null or live, during submission.
#[no_mangle]
pub unsafe extern "C" fn hew_async_quic_connect(
    endpoint: *mut HewQuicEndpoint,
    addr: *const HewString,
    server_name: *const HewString,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: the caller lends both strings through submission.
    let (addr, server_name) = unsafe {
        (
            string_as_str(addr).to_owned(),
            string_as_str(server_name).to_owned(),
        )
    };
    let endpoint = Lent(endpoint);
    // SAFETY: the caller lends the descriptor, and the handle to quiescence.
    unsafe {
        submit_connect_job(waker, move |cancellation| {
            let endpoint = endpoint;
            answer(cancellation, || {
                let (addr, server_name) = (string_from_str(&addr), string_from_str(&server_name));
                let connection = hew_quic_endpoint_connect(endpoint.0, addr, server_name);
                string_release(addr);
                string_release(server_name);
                connection
            })
        })
    }
}

/// # Safety
/// As [`hew_async_quic_connect`].
#[no_mangle]
pub unsafe extern "C" fn hew_async_quic_accept(
    endpoint: *mut HewQuicEndpoint,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    let endpoint = Lent(endpoint);
    // SAFETY: the caller lends the descriptor, and the handle to quiescence.
    unsafe {
        submit_listener_job(waker, move |cancellation| {
            let endpoint = endpoint;
            answer(cancellation, || hew_quic_endpoint_accept(endpoint.0))
        })
    }
}

/// # Safety
/// As [`hew_async_quic_connect`].
#[no_mangle]
pub unsafe extern "C" fn hew_async_quic_endpoint_event(
    endpoint: *mut HewQuicEndpoint,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    let endpoint = Lent(endpoint);
    // SAFETY: the caller lends the descriptor, and the handle to quiescence.
    unsafe {
        submit_socket_job(waker, move |cancellation| {
            let endpoint = endpoint;
            answer(cancellation, || hew_quic_endpoint_on_event(endpoint.0))
        })
    }
}

/// # Safety
/// `connection` is null or stays live until the request is quiescent, and
/// `waker` is null or live during submission.
#[no_mangle]
pub unsafe extern "C" fn hew_async_quic_open_stream(
    connection: *mut HewQuicConn,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    let connection = Lent(connection);
    // SAFETY: the caller lends the descriptor, and the handle to quiescence.
    unsafe {
        submit_socket_job(waker, move |cancellation| {
            let connection = connection;
            answer(cancellation, || hew_quic_conn_open_stream(connection.0))
        })
    }
}

/// # Safety
/// As [`hew_async_quic_open_stream`].
#[no_mangle]
pub unsafe extern "C" fn hew_async_quic_accept_stream(
    connection: *mut HewQuicConn,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    let connection = Lent(connection);
    // SAFETY: the caller lends the descriptor, and the handle to quiescence.
    unsafe {
        submit_socket_job(waker, move |cancellation| {
            let connection = connection;
            answer(cancellation, || hew_quic_conn_accept_stream(connection.0))
        })
    }
}

/// # Safety
/// As [`hew_async_quic_open_stream`].
#[no_mangle]
pub unsafe extern "C" fn hew_async_quic_connection_event(
    connection: *mut HewQuicConn,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    let connection = Lent(connection);
    // SAFETY: the caller lends the descriptor, and the handle to quiescence.
    unsafe {
        submit_socket_job(waker, move |cancellation| {
            let connection = connection;
            answer(cancellation, || hew_quic_conn_on_event(connection.0))
        })
    }
}

/// Send, within `deadline_ms` when it is positive.
///
/// # Safety
/// `stream` is null or stays live until the request is quiescent. `data` is
/// null or a live triple, and `waker` is null or live, during submission.
#[no_mangle]
pub unsafe extern "C" fn hew_async_quic_send(
    stream: *mut HewQuicStream,
    data: *const BytesTriple,
    deadline_ms: i32,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: the caller lends the triple through submission.
    let data = unsafe { bytes_slice_from_triple(data) }.to_vec();
    let stream = Lent(stream);
    // SAFETY: the caller lends the descriptor, and the handle to quiescence.
    unsafe {
        submit_socket_job(waker, move |cancellation| {
            let stream = stream;
            answer(cancellation, || {
                if let Some(stream) = stream.0.as_ref() {
                    send_within(stream, &data, deadline_ms)
                } else {
                    set_last_error_meta(QUIC_ERR_KIND_INVALID_ARGUMENT, 0);
                    HEW_QUIC_ERR_ABSENT_HANDLE
                }
            })
        })
    }
}

/// Receive, within `deadline_ms` when it is positive.
///
/// # Safety
/// `stream` is null or stays live until the request is quiescent, and `waker`
/// is null or live during submission.
#[no_mangle]
pub unsafe extern "C" fn hew_async_quic_recv(
    stream: *mut HewQuicStream,
    deadline_ms: i32,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    let stream = Lent(stream);
    // The receive runs on a pool thread; size it for the reader here.
    let limit = caller_read_limit();
    // SAFETY: the caller lends the descriptor, and the handle to quiescence.
    unsafe {
        submit_socket_job(waker, move |cancellation| {
            let stream = stream;
            answer(cancellation, || {
                recv_hew_up_to(stream.0, deadline_ms, limit)
            })
        })
    }
}

/// # Safety
/// `operation` is a live connect or accept and `out` is writable storage.
#[no_mangle]
pub unsafe extern "C" fn hew_async_quic_take_connection(
    operation: *const HewAsyncIo,
    out: *mut *mut HewQuicConn,
) -> i32 {
    // SAFETY: forwarded from the caller's contract.
    unsafe { take(operation, out) }
}

/// # Safety
/// `operation` is a live stream open or accept and `out` is writable storage.
#[no_mangle]
pub unsafe extern "C" fn hew_async_quic_take_stream(
    operation: *const HewAsyncIo,
    out: *mut *mut HewQuicStream,
) -> i32 {
    // SAFETY: forwarded from the caller's contract.
    unsafe { take(operation, out) }
}

/// # Safety
/// `operation` is a live event wait and `out` is writable storage.
#[no_mangle]
pub unsafe extern "C" fn hew_async_quic_take_event(
    operation: *const HewAsyncIo,
    out: *mut *mut HewQuicEvent,
) -> i32 {
    // SAFETY: forwarded from the caller's contract.
    unsafe { take(operation, out) }
}

/// # Safety
/// `operation` is a live send and `out` is writable storage.
#[no_mangle]
pub unsafe extern "C" fn hew_async_quic_take_send(
    operation: *const HewAsyncIo,
    out: *mut c_int,
) -> i32 {
    // SAFETY: forwarded from the caller's contract.
    unsafe { take(operation, out) }
}

/// # Safety
/// `operation` is a live receive and `out` is writable storage.
#[no_mangle]
pub unsafe extern "C" fn hew_async_quic_take_recv(
    operation: *const HewAsyncIo,
    out: *mut BytesTriple,
) -> i32 {
    // SAFETY: forwarded from the caller's contract.
    unsafe { take(operation, out) }
}

#[test]
fn expired_quic_send_reports_timeout() {
    use std::ptr;
    // SAFETY: the send accepts null inputs. The adapter matches the job.
    unsafe {
        let operation = crate::test_operation::Pending::expired(|waker| {
            hew_async_quic_send(ptr::null_mut(), ptr::null(), 0, waker)
        });
        assert_eq!(operation.take(0, hew_async_quic_take_send), -2);
    }
    assert_eq!(super::hew_quic_last_error_kind(), QUIC_ERR_KIND_TIMED_OUT);
}
