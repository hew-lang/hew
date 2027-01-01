//! Hew runtime: HTTP server on a `wasm32` host. See `server.rs` for the
//! contract of each entry; this twin differs only in who owns the connection.

#![expect(
    clippy::missing_safety_doc,
    reason = "each entry has the contract its native twin documents"
)]

use std::collections::{HashMap, VecDeque};
use std::sync::{Arc, LazyLock, Mutex, MutexGuard, PoisonError};

use hew_cabi::sink::{into_nonblocking_sink_ptr, set_last_error, HewSink};
use hew_cabi::string::{string_as_bytes, string_as_str, string_from_utf8, HewString};
use hew_runtime::async_io::library::{
    self, start_operation, take_library_result, LibraryOperation, OperationKind,
};
use hew_runtime::async_io::HewAsyncIo;
use hew_runtime::io_deadline;
use hew_runtime::wake::HewWaker;
use serde_json::{json, Value};

use super::client::{
    clear_http_last_error, set_http_last_error, set_http_last_error_with_errno as fail,
};
use super::host;
use super::runtime::record_failure;
pub use super::server_entries::*;
use crate::bind_addr::normalize_bind_addr;

const MAX_BODY_SIZE: usize = 10 * 1024 * 1024;
const MAX_CONNECTIONS: i64 = 1024;

#[derive(Default)]
struct Queue {
    arrived: VecDeque<Box<HewHttpRequest>>,
    accepts: VecDeque<LibraryOperation<Accepted>>,
}

/// What an accept returns. One that its caller gave up on goes back.
struct Accepted {
    port: u16,
    request: Option<Box<HewHttpRequest>>,
}

impl Drop for Accepted {
    fn drop(&mut self) {
        if let Some(request) = self.request.take() {
            deliver(self.port, request, true);
        }
    }
}

static LISTENERS: LazyLock<Mutex<HashMap<u16, Queue>>> = LazyLock::new(Mutex::default);

fn listeners() -> MutexGuard<'static, HashMap<u16, Queue>> {
    LISTENERS.lock().unwrap_or_else(PoisonError::into_inner)
}

/// Opaque HTTP server handle.
#[derive(Debug)]
pub struct HewHttpServer {
    port: u16,
}

impl HewHttpServer {
    pub(super) fn port(&self) -> u16 {
        self.port
    }

    pub(super) fn cancel_connections(&self) {
        host::send(
            &json!({ "type": "cancel_connections", "port": self.port }),
            &[],
        );
    }

    pub(super) fn stop_accepting(&self) {
        let Some(queue) = listeners().remove(&self.port) else {
            return;
        };
        host::send(&json!({ "type": "close", "port": self.port }), &[]);
        for accept in queue.accepts {
            accept.complete(Accepted {
                port: self.port,
                request: None,
            });
        }
    }
}

impl Drop for HewHttpServer {
    fn drop(&mut self) {
        self.stop_accepting();
    }
}

/// Incoming HTTP request handle.
#[derive(Debug)]
pub struct HewHttpRequest {
    /// `None` once it was answered.
    inner: Option<Inner>,
}

#[derive(Debug)]
struct Inner {
    id: u32,
    head: Head,
    body: Vec<u8>,
}

impl HewHttpRequest {
    pub(super) fn head(&self) -> Option<&Head> {
        Some(&self.inner.as_ref()?.head)
    }
}

impl Drop for HewHttpRequest {
    fn drop(&mut self) {
        if let Some(inner) = self.inner.take() {
            respond(inner.id, 500, "", b"");
        }
    }
}

fn respond(id: u32, status: i32, content_type: &str, body: &[u8]) -> bool {
    host::send(
        &json!({ "type": "respond", "id": id, "status": status, "content_type": content_type }),
        body,
    )
}

pub(super) fn arrived(header: &Value, body: &[u8]) {
    let port = header["port"]
        .as_u64()
        .and_then(|port| u16::try_from(port).ok());
    let request = Box::new(HewHttpRequest {
        inner: Some(Inner {
            id: host::id(header),
            head: Head::Text {
                method: host::text(header, "method"),
                target: host::text(header, "target"),
                headers: host::headers(header),
            },
            body: body.to_vec(),
        }),
    });
    deliver(port.unwrap_or(0), request, false);
}

fn deliver(port: u16, request: Box<HewHttpRequest>, first: bool) {
    let mut listeners = listeners();
    let Some(queue) = listeners.get_mut(&port) else {
        drop(listeners);
        return;
    };
    queue.accepts.retain(LibraryOperation::is_pending);
    if let Some(accept) = queue.accepts.pop_front() {
        drop(listeners);
        accept.complete(Accepted {
            port,
            request: Some(request),
        });
    } else if first {
        queue.arrived.push_front(request);
    } else {
        queue.arrived.push_back(request);
    }
}

#[no_mangle]
pub unsafe extern "C" fn hew_http_server_new(addr: *const HewString) -> *mut HewHttpServer {
    // SAFETY: the caller lends a live address for the call.
    let addr = unsafe { string_as_str(addr) };
    if library::refuses_new_work() {
        fail(
            i64::from(library::CANCELLED_ERRNO),
            library::refusal_message("http.listen"),
        );
        return std::ptr::null_mut();
    }
    let normalized = normalize_bind_addr(addr);
    let port = normalized
        .rsplit_once(':')
        .filter(|(host, _)| !host.is_empty())
        .and_then(|(_, port)| port.parse().ok());
    let Some(port) = port else {
        fail(
            -1,
            format!("http.listen: cannot bind `{addr}`: invalid socket address"),
        );
        return std::ptr::null_mut();
    };
    match host::listen(port) {
        Ok(port) => {
            clear_http_last_error();
            listeners().insert(port, Queue::default());
            Box::into_raw(Box::new(HewHttpServer { port }))
        }
        Err(errno) => {
            let error = std::io::Error::from_raw_os_error(errno);
            fail(
                i64::from(errno),
                format!("http.listen: cannot bind `{addr}`: {error}"),
            );
            std::ptr::null_mut()
        }
    }
}

/// The host has no slow clients and no connections to age, so the limits are
/// checked and then have nothing to act on.
#[no_mangle]
pub unsafe extern "C" fn hew_http_server_new_with_limits(
    addr: *const HewString,
    max_connections: i64,
    request_timeout_ms: i64,
    max_connection_age_ms: i64,
) -> *mut HewHttpServer {
    if !(1..=MAX_CONNECTIONS).contains(&max_connections) {
        fail(
            -1,
            format!("http.listen: max_connections must be between 1 and {MAX_CONNECTIONS}"),
        );
        return std::ptr::null_mut();
    }
    if request_timeout_ms <= 0 || max_connection_age_ms < 0 {
        fail(
            -1,
            "http.listen: deadlines must be positive, representable durations",
        );
        return std::ptr::null_mut();
    }
    // SAFETY: the caller lends a live address for the call.
    unsafe { hew_http_server_new(addr) }
}

#[no_mangle]
pub unsafe extern "C" fn hew_http_server_set_request_timeout_ms(
    srv: *mut HewHttpServer,
    timeout_ms: i64,
) -> i32 {
    if srv.is_null() || timeout_ms <= 0 {
        fail(
            -1,
            format!(
                "http.server.set_request_timeout: timeout {timeout_ms} ms must be a positive, representable duration"
            ),
        );
        return -1;
    }
    clear_http_last_error();
    0
}

#[no_mangle]
pub unsafe extern "C" fn hew_async_http_server_recv(
    srv: *const HewHttpServer,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: the caller lends the handle and the descriptor.
    unsafe {
        let port = srv.as_ref().map(|server| server.port);
        start_operation(waker, OperationKind::Listener, |accept| {
            let port = port.unwrap_or(0);
            let mut listeners = listeners();
            let request = match listeners.get_mut(&port) {
                Some(queue) => match queue.arrived.pop_front() {
                    Some(request) => Some(request),
                    None => return queue.accepts.push_back(accept),
                },
                None => None,
            };
            drop(listeners);
            accept.complete(Accepted { port, request });
        })
    }
}

#[no_mangle]
pub unsafe extern "C" fn hew_async_http_take_request(
    operation: *const HewAsyncIo,
    out: *mut *mut HewHttpRequest,
) -> i32 {
    clear_http_last_error();
    // SAFETY: the caller owns the matching operation and its output storage.
    unsafe {
        *out = std::ptr::null_mut();
        if let Some(mut accepted) = take_library_result::<Accepted>(operation) {
            match accepted.request.take() {
                Some(request) => *out = Box::into_raw(request),
                None => fail(
                    i64::from(library::CANCELLED_ERRNO),
                    library::refusal_message("http.accept"),
                ),
            }
            return 1;
        }
        i32::from(record_failure(operation, "http.accept").is_some())
    }
}

/// The host delivers a request with its whole body.
#[no_mangle]
pub unsafe extern "C" fn hew_async_http_request_body(
    req: *const HewHttpRequest,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: the descriptor and request remain live through admission; the
    // guest's one thread holds no other reference to the request.
    unsafe {
        start_operation(waker, OperationKind::Socket, |operation| {
            let request = req.cast_mut().as_mut();
            let read = match request {
                Some(HewHttpRequest { inner: Some(inner) })
                    if inner.body.len() <= MAX_BODY_SIZE =>
                {
                    Ok(std::mem::take(&mut inner.body))
                }
                Some(HewHttpRequest {
                    inner: refused @ Some(_),
                }) => {
                    if let Some(inner) = refused.take() {
                        respond(inner.id, 413, "", b"Payload Too Large");
                    }
                    Err(format!("http.request.body: exceeds {MAX_BODY_SIZE} bytes"))
                }
                _ => Err("http.request.body: request is unavailable".to_owned()),
            };
            operation.complete(read);
        })
    }
}

#[no_mangle]
pub unsafe extern "C" fn hew_async_http_take_body(
    operation: *const HewAsyncIo,
    out: *mut *mut HewString,
) -> i32 {
    clear_http_last_error();
    // SAFETY: the caller owns the matching operation and its output storage.
    unsafe {
        *out = std::ptr::null_mut();
        if let Some(read) = take_library_result::<Result<Vec<u8>, String>>(operation) {
            match read.map(|body| string_from_utf8(&body)) {
                Ok(Ok(text)) => *out = text,
                Ok(Err(_)) => set_http_last_error("http.request.body: body is not valid UTF-8"),
                Err(detail) => set_http_last_error(detail),
            }
            return 1;
        }
        i32::from(record_failure(operation, "http.request.body").is_some())
    }
}

/// The content type of a response, or why it cannot be sent.
unsafe fn response_head<'a>(
    status: i32,
    content_type: *const HewString,
) -> Result<&'a str, String> {
    // SAFETY: the caller lends the string.
    let content_type = unsafe { string_as_str(content_type) };
    check_response_head(status, content_type)?;
    Ok(content_type)
}

unsafe fn answer(req: *mut HewHttpRequest, call: &str) -> Result<Inner, String> {
    // SAFETY: the caller lends the request exclusively.
    unsafe { req.as_mut() }
        .ok_or_else(|| format!("{call}: invalid request"))?
        .inner
        .take()
        .ok_or_else(|| format!("{call}: request already responded to"))
}

#[no_mangle]
pub unsafe extern "C" fn hew_async_http_respond(
    req: *mut HewHttpRequest,
    status: i32,
    content_type: *const HewString,
    body: *const HewString,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: the descriptor and all inputs remain live through admission.
    unsafe {
        start_operation(waker, OperationKind::Socket, |operation| {
            let sent = response_head(status, content_type).and_then(|content_type| {
                let inner = answer(req, "http.respond")?;
                // As natively, a client that left is no failure of the program.
                respond(inner.id, status, content_type, string_as_bytes(body));
                Ok(())
            });
            operation.complete(sent);
        })
    }
}

#[no_mangle]
pub unsafe extern "C" fn hew_async_http_take_respond(
    operation: *const HewAsyncIo,
    out: *mut i32,
) -> i32 {
    clear_http_last_error();
    // SAFETY: the caller owns the matching operation and its output storage.
    unsafe {
        *out = -1;
        if let Some(sent) = take_library_result::<Result<(), String>>(operation) {
            match sent {
                Ok(()) => *out = 0,
                Err(detail) => set_http_last_error(detail),
            }
            return 1;
        }
        i32::from(record_failure(operation, "http.respond").is_some())
    }
}

#[no_mangle]
pub unsafe extern "C" fn hew_http_respond_stream(
    req: *mut HewHttpRequest,
    status: i32,
    content_type: *const HewString,
) -> *mut HewSink {
    clear_http_last_error();
    if io_deadline::deadline_expired(io_deadline::current_deadline_ns()) {
        let message = "http.respond_stream: deadline exceeded".to_owned();
        set_last_error(message.clone());
        fail(i64::from(library::TIMED_OUT_ERRNO), message);
        return std::ptr::null_mut();
    }
    // SAFETY: the caller lends both handles for this call.
    let begun = unsafe {
        response_head(status, content_type)
            .and_then(|head| Ok((head, answer(req, "http.respond_stream")?.id)))
    };
    match begun {
        Ok((content_type, id)) => {
            host::send(
                &json!({
                    "type": "respond", "id": id, "status": status,
                    "content_type": content_type, "stream": true,
                }),
                &[],
            );
            into_nonblocking_sink_ptr(
                id,
                |id, chunk| host::send(&json!({ "type": "chunk", "id": id }), chunk),
                |id, chunk| {
                    if host::send(&json!({ "type": "chunk", "id": id }), chunk) {
                        Ok(chunk.len())
                    } else {
                        Err(std::io::ErrorKind::BrokenPipe.into())
                    }
                },
                |_| {},
                |id| {
                    host::send(&json!({ "type": "end", "id": id }), &[]);
                },
            )
        }
        Err(detail) => {
            set_last_error(detail);
            std::ptr::null_mut()
        }
    }
}
