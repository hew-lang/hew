//! WebSocket operations use the shared cancellable native I/O lifecycle.

use crate::managed_bytes::bytes_view;
use hew_runtime::async_io::library::{
    submit_blocking_job, submit_connect_job, submit_listener_job, submit_socket_job,
    take_library_result, OperationKind, SocketCancellation, CANCELLED_ERRNO,
};
use hew_runtime::async_io::{AsyncIoStatus, HewAsyncIo};
use hew_runtime::wake::HewWaker;

use super::{
    accept_connection, clear_ws_last_error, connect_client, lock_or_recover, lock_receive, receive,
    send_shared, set_ws_last_error, websocket_config_from_env, ws_errno_of, ActiveCallGuard,
    BytesTriple, ConnectError, ConnectOptions, HewString, HewWsAcceptResult, HewWsConn,
    HewWsConnInner, HewWsServer, Received, SendCompletion, RECV_BINARY, RECV_CLOSED, RECV_FAILED,
    RECV_TEXT, RECV_TIMED_OUT, WS_INVALID_ARGUMENT, WS_TIMED_OUT,
};
use hew_cabi::string::string_as_str;
use std::sync::Arc;
use std::time::{Duration, Instant};
use tungstenite::Message;

/// Connect to a WebSocket server.
///
/// `protocols` is the comma-separated subprotocol offer, in preference
/// order, or empty. `wss://` verifies the server with `trust` (`0` bundled
/// roots, `1` only the CAs in `pem`). `handshake_ms` bounds the TCP connect,
/// the TLS handshake and the upgrade together; `io_ms` then bounds each
/// write. Zero means no bound.
///
/// # Safety
/// `url` and `protocols` are live managed strings (null means empty), `pem` is
/// null or a live `BytesTriple`, and `waker` is null or live, during submission.
#[no_mangle]
pub unsafe extern "C" fn hew_async_ws_connect(
    url: *const HewString,
    protocols: *const HewString,
    trust: i32,
    pem: *const BytesTriple,
    handshake_ms: i64,
    io_ms: i64,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: inputs are borrowed for submission and copied into the request.
    let (url, protocols, pem) = unsafe {
        (
            string_as_str(url).to_owned(),
            string_as_str(protocols).to_owned(),
            bytes_view(pem).to_vec(),
        )
    };
    // SAFETY: the caller lends the descriptor; the job owns its inputs.
    unsafe {
        submit_connect_job(waker, move |cancellation| {
            let options = ConnectOptions::new(&protocols, trust, &pem, handshake_ms, io_ms)?;
            connect(&url, &options, Some(cancellation))
        })
    }
}

type Connected = Result<HewWsConn, ConnectError>;

pub(super) fn connect(
    url: &str,
    options: &ConnectOptions<'_>,
    cancellation: Option<&SocketCancellation>,
) -> Connected {
    let config = websocket_config_from_env()
        .map_err(|err| (WS_INVALID_ARGUMENT, format!("invalid config: {err}")))?;
    let (ws, subprotocol) = connect_client(url, config, 3, options, cancellation)?;
    Ok(HewWsConn::new(ws, subprotocol, None))
}

/// Hand a connection to the program, or null with this actor's error slot set:
/// the errno (`-1` invalid argument, `-2` timed out) and detail.
pub(super) fn publish_connect(connected: Connected) -> *mut HewWsConn {
    match connected {
        Ok(connection) => {
            clear_ws_last_error();
            Box::into_raw(Box::new(connection))
        }
        Err((errno, detail)) => {
            set_ws_last_error(errno, format!("websocket.connect: {detail}"));
            std::ptr::null_mut()
        }
    }
}

/// Transfer a connection, or null with this actor's error slot set.
///
/// # Safety
/// `operation` is a live connect request and `out` is writable pointer storage.
#[no_mangle]
pub unsafe extern "C" fn hew_async_ws_take_connect(
    operation: *const HewAsyncIo,
    out: *mut *mut HewWsConn,
) -> i32 {
    // SAFETY: the caller owns the matching request and its output storage.
    unsafe {
        *out = std::ptr::null_mut();
        match take_library_result::<Connected>(operation) {
            Some(connected) => {
                *out = publish_connect(connected);
                1
            }
            None => i32::from(record_operation_failure(
                operation,
                "websocket.connect failed",
            )),
        }
    }
}

/// What a receive read. One that its caller gave up on leaves it to the next.
struct Receipt {
    inner: Arc<HewWsConnInner>,
    received: Option<Received>,
}

impl Drop for Receipt {
    fn drop(&mut self) {
        if let Some(message @ (Received::Text(_) | Received::Binary(_))) = self.received.take() {
            lock_or_recover(&self.inner.unread).push_front(message);
        }
    }
}

/// Receive the next text or binary message, waiting at most `deadline_ms`
/// (negative waits indefinitely, zero only checks what has arrived).
///
/// # Safety
/// `connection` and `waker` are null or live borrowed values for submit.
#[no_mangle]
pub unsafe extern "C" fn hew_async_ws_recv(
    connection: *const HewWsConn,
    deadline_ms: i64,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: the caller lends the handle until its shared owner is retained.
    let inner = unsafe { connection.as_ref() }.map(|conn| Arc::clone(&conn.inner));
    let deadline = u64::try_from(deadline_ms)
        .ok()
        .map(|ms| Instant::now() + Duration::from_millis(ms));
    // SAFETY: the caller lends the descriptor; the job retains its connection.
    unsafe {
        submit_blocking_job(waker, OperationKind::Socket, move |operation| {
            let inner = inner?;
            let receiving = lock_receive(&inner.receiving, deadline, || operation.is_pending());
            let received = if receiving.is_some() {
                let _active = ActiveCallGuard::new(&inner.active_recvs);
                receive(&inner, deadline, || !operation.is_pending())
            } else {
                Received::TimedOut
            };
            operation.complete(Some(Receipt {
                inner: Arc::clone(&inner),
                received: Some(received),
            }));
            None
        })
    }
}

/// Take a receive's outcome: `0` text or `1` binary, with the payload held for
/// `hew_ws_take_text` or `hew_ws_take_binary`; `2` when the connection closed;
/// `3` when the deadline passed; `4` on failure, with the errno and detail in
/// the error slot.
///
/// # Safety
/// `operation` is a live receive and `out` is writable i32 storage.
#[no_mangle]
pub unsafe extern "C" fn hew_async_ws_take_recv(
    operation: *const HewAsyncIo,
    out: *mut i32,
) -> i32 {
    // SAFETY: the caller owns the matching request and its output storage.
    unsafe {
        *out = RECV_FAILED;
        let Some(receipt) = take_library_result::<Option<Receipt>>(operation) else {
            return i32::from(record_operation_failure(operation, "websocket.recv failed"));
        };
        let Some(mut receipt) = receipt else {
            set_ws_last_error(
                WS_INVALID_ARGUMENT,
                "websocket.recv: null connection".to_owned(),
            );
            return 1;
        };
        let received = receipt.received.take().unwrap_or(Received::Closed);
        *out = publish_received(&receipt.inner, received);
    }
    1
}

/// Hold a message's payload for the program and return its status.
pub(super) fn publish_received(inner: &HewWsConnInner, received: Received) -> i32 {
    let (status, payload) = match received {
        Received::Text(text) => (RECV_TEXT, text.into_bytes()),
        Received::Binary(data) => (RECV_BINARY, data),
        Received::Closed | Received::Cancelled => (RECV_CLOSED, Vec::new()),
        Received::TimedOut => (RECV_TIMED_OUT, Vec::new()),
        Received::Failed(err) => {
            set_ws_last_error(ws_errno_of(&err), format!("websocket.recv: {err}"));
            (RECV_FAILED, Vec::new())
        }
    };
    *lock_or_recover(&inner.pending) = payload;
    status
}

/// Submit a text send with request-owned connection and message storage.
///
/// # Safety
/// `connection`, `text` and `waker` are null or live borrowed values for submit.
#[no_mangle]
pub unsafe extern "C" fn hew_async_ws_send_text(
    connection: *const HewWsConn,
    text: *const HewString,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: inputs are borrowed for submission and copied into the request.
    let (inner, text) = unsafe {
        (
            connection.as_ref().map(|conn| Arc::clone(&conn.inner)),
            string_as_str(text).to_owned(),
        )
    };
    // SAFETY: the descriptor is borrowed for submit; the closure owns its inputs.
    unsafe {
        submit_socket_job(waker, move |cancellation| {
            let inner = inner.ok_or_else(|| {
                (
                    WS_INVALID_ARGUMENT,
                    "websocket.send_text: null connection".to_owned(),
                )
            })?;
            send_shared(
                &inner,
                Message::text(text),
                "websocket.send_text",
                Some(cancellation),
            )
        })
    }
}

/// Submit a binary send without lending message storage to a blocking worker.
///
/// # Safety
/// `connection`, `data` and `waker` are null or live borrowed values for submit.
#[no_mangle]
pub unsafe extern "C" fn hew_async_ws_send_binary(
    connection: *const HewWsConn,
    data: *const BytesTriple,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: inputs are borrowed for submission and copied into the request.
    let (inner, data) = unsafe {
        (
            connection.as_ref().map(|conn| Arc::clone(&conn.inner)),
            bytes_view(data).to_vec(),
        )
    };
    // SAFETY: the descriptor is borrowed for submit; the closure owns its inputs.
    unsafe {
        submit_socket_job(waker, move |cancellation| {
            let inner = inner.ok_or_else(|| {
                (
                    WS_INVALID_ARGUMENT,
                    "websocket.send_binary: null connection".to_owned(),
                )
            })?;
            send_shared(
                &inner,
                Message::binary(data),
                "websocket.send_binary",
                Some(cancellation),
            )
        })
    }
}

/// Record why the runtime ended `operation` before its job could answer.
/// Returns false when it did not fail.
///
/// # Safety
/// `operation` is a live request.
unsafe fn record_operation_failure(operation: *const HewAsyncIo, fallback: &str) -> bool {
    // SAFETY: the caller owns the live request.
    let status = unsafe { hew_runtime::async_io::hew_async_io_restore_error(operation) };
    if status != AsyncIoStatus::Error as i32 {
        return false;
    }
    let (kind, errno) = hew_runtime::stream_error::take_last_error_kind_and_errno();
    let errno = if kind == hew_runtime::stream_error::IO_ERROR_KIND_TIMED_OUT {
        WS_TIMED_OUT
    } else {
        i64::from(errno)
    };
    set_ws_last_error(
        errno,
        hew_runtime::stream_error::take_last_error().unwrap_or_else(|| fallback.to_owned()),
    );
    true
}

/// Restore the send's ordinary result/error on its caller's resume thread.
///
/// # Safety
/// `operation` is a live send request and `out` is writable i32 result storage.
#[no_mangle]
pub unsafe extern "C" fn hew_async_ws_take_send(
    operation: *const HewAsyncIo,
    out: *mut i32,
) -> i32 {
    // SAFETY: the caller owns the matching request and result storage.
    unsafe {
        if let Some(completion) = take_library_result::<SendCompletion>(operation) {
            match completion {
                Ok(()) => {
                    clear_ws_last_error();
                    *out = 0;
                }
                Err((errno, detail)) => {
                    set_ws_last_error(errno, detail);
                    *out = -1;
                }
            }
            1
        } else if record_operation_failure(operation, "WebSocket send failed") {
            *out = -1;
            1
        } else {
            0
        }
    }
}

type Accepted = Result<HewWsConn, ConnectError>;

/// Submit an accept without lending the source server to the blocking worker.
///
/// # Safety
/// `server` and `waker` are null or live borrowed handles during submission.
#[no_mangle]
pub unsafe extern "C" fn hew_async_ws_server_accept(
    server: *const HewWsServer,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: the caller lends the handle until its shared owner is retained.
    let inner = unsafe { server.as_ref() }.map(|server| Arc::clone(&server.inner));
    // SAFETY: the caller lends the descriptor; the job retains its own server.
    unsafe {
        submit_listener_job(waker, move |cancellation| -> Accepted {
            let Some(inner) = inner else {
                return Err((
                    WS_INVALID_ARGUMENT,
                    "websocket.accept: null server".to_owned(),
                ));
            };
            let Some(_accept_guard) = inner.active_accepts.begin(&inner.cancel) else {
                return Err((
                    i64::from(CANCELLED_ERRNO),
                    "websocket.accept: server closed".to_owned(),
                ));
            };
            match accept_connection(&inner, Some(cancellation)) {
                HewWsAcceptResult::Accepted(ws) => inner
                    .active_accepts
                    .publish_if_open(&inner.cancel, || {
                        HewWsConn::new(*ws, None, Some(inner.runtime))
                    })
                    .ok_or_else(|| {
                        (
                            i64::from(CANCELLED_ERRNO),
                            "websocket.accept: server closed".to_owned(),
                        )
                    }),
                HewWsAcceptResult::Cancelled => Err((
                    i64::from(CANCELLED_ERRNO),
                    "websocket.accept: cancelled".to_owned(),
                )),
                HewWsAcceptResult::Error(errno, detail) => Err((errno, detail)),
            }
        })
    }
}

/// Transfer an accepted connection; undelivered connections close on request drop.
///
/// # Safety
/// `operation` is a live accept request and `out` is writable pointer storage.
#[no_mangle]
pub unsafe extern "C" fn hew_async_ws_take_accept(
    operation: *const HewAsyncIo,
    out: *mut *mut HewWsConn,
) -> i32 {
    // SAFETY: the caller owns the matching request and its output storage.
    unsafe {
        if let Some(accepted) = take_library_result::<Accepted>(operation) {
            match accepted {
                Ok(conn) => {
                    clear_ws_last_error();
                    *out = Box::into_raw(Box::new(conn));
                }
                Err((errno, detail)) => {
                    set_ws_last_error(errno, detail);
                    *out = std::ptr::null_mut();
                }
            }
            1
        } else if record_operation_failure(operation, "WebSocket accept failed") {
            *out = std::ptr::null_mut();
            1
        } else {
            0
        }
    }
}

#[test]
fn expired_websocket_connect_reports_timeout() {
    use std::ptr;
    // SAFETY: null strings and bytes mean empty inputs. The adapter matches the job.
    unsafe {
        let operation = crate::test_operation::Pending::expired(|waker| {
            hew_async_ws_connect(ptr::null(), ptr::null(), 0, ptr::null(), 0, 0, waker)
        });
        assert!(operation
            .take(ptr::null_mut(), hew_async_ws_take_connect)
            .is_null());
    }
    assert_eq!(super::hew_ws_last_errno(), WS_TIMED_OUT);
}
