//! Hew runtime: synchronous HTTP server.
//!
//! Provides an HTTP server built on [`tiny_http`] that can be driven from
//! compiled Hew programs via the C ABI functions below.
//!
//! Request bodies are fail-closed by a conservative 30s read deadline by
//! default so slow trickle-feed clients cannot hold the server indefinitely.
//! Use [`hew_http_server_set_request_timeout_ms`] to tune that deadline.

use super::headers_vec::{string_pair_elem_layout, HewStringPair};
use crate::bind_addr::normalize_bind_addr;
use hew_cabi::cabi::malloc_bytes;
use hew_cabi::sink::{into_write_sink_ptr, set_last_error, HewSink};
use hew_cabi::string::{
    string_as_bytes, string_as_str, string_from_str, string_from_utf8, string_release,
    string_to_cstring, HewString,
};
use hew_cabi::vec::HewVec;
use hew_runtime::async_io::library::{self, LibraryWait};
use std::ffi::{c_char, c_void, CStr};
use std::io::{self, Read, Write};
use std::sync::{
    atomic::{AtomicBool, AtomicUsize, Ordering},
    mpsc, Arc, Mutex, PoisonError,
};
use std::thread::{self, JoinHandle};
use std::time::{Duration, Instant};

fn set_listen_error(errno: i64, detail: String) {
    crate::http::client::set_http_last_error_with_errno(errno, detail);
}

fn clear_listen_error() {
    crate::http::client::clear_http_last_error();
}

/// Return the errno of this actor's most recent failed
/// [`hew_http_server_new`], or 0 when the last call succeeded.
#[no_mangle]
pub extern "C" fn hew_http_last_listen_errno() -> i64 {
    hew_runtime::parse_error_slot::get_errno(hew_runtime::parse_error_slot::ErrorSlotKind::Http)
}

/// Report whether `srv` is backed by a bound listener.
///
/// A failed [`hew_http_server_new`] returns null, which is indistinguishable
/// from a live server until it is asked.
///
/// # Safety
///
/// `srv` must be null or a pointer previously returned by
/// [`hew_http_server_new`].
#[no_mangle]
pub unsafe extern "C" fn hew_http_server_is_valid(srv: *const HewHttpServer) -> bool {
    !srv.is_null()
}

/// Return the TCP port selected for a bound server, or -1 for an invalid
/// handle/non-IP listener address.
///
/// # Safety
///
/// `srv` must be null or a pointer returned by [`hew_http_server_new`].
#[no_mangle]
pub unsafe extern "C" fn hew_http_server_port(srv: *const HewHttpServer) -> i32 {
    if srv.is_null() {
        return -1;
    }
    // SAFETY: non-null `srv` is valid per the caller contract.
    let server = unsafe { &*srv };
    server
        .inner
        .server_addr()
        .to_ip()
        .map_or(-1, |addr| i32::from(addr.port()))
}

const MAX_BODY_SIZE: usize = 10 * 1024 * 1024;
const DEFAULT_REQUEST_BODY_TIMEOUT: Duration = Duration::from_secs(30);
const RESPONSE_THREAD_POLL_INTERVAL: Duration = Duration::from_millis(50);
const RESPONSE_THREAD_JOIN_TIMEOUT: Duration = Duration::from_secs(2);

/// Opaque HTTP server handle.
pub struct HewHttpServer {
    inner: Arc<tiny_http::Server>,
    max_body_size: usize,
    request_body_timeout: Duration,
    response_threads: ResponseThreadTracker,
}

impl std::fmt::Debug for HewHttpServer {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("HewHttpServer").finish_non_exhaustive()
    }
}

/// Incoming HTTP request handle.
pub struct HewHttpRequest {
    inner: Option<tiny_http::Request>,
    max_body_size: usize,
    request_body_timeout: Duration,
    response_threads: Option<ResponseThreadTracker>,
}

impl std::fmt::Debug for HewHttpRequest {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("HewHttpRequest").finish_non_exhaustive()
    }
}

struct TrackedResponseThread {
    done_rx: mpsc::Receiver<()>,
    handle: JoinHandle<()>,
}

#[derive(Clone)]
struct ResponseThreadTracker {
    active_count: Arc<AtomicUsize>,
    cancel: Arc<AtomicBool>,
    threads: Arc<Mutex<Vec<TrackedResponseThread>>>,
}

impl ResponseThreadTracker {
    fn new() -> Self {
        Self {
            active_count: Arc::new(AtomicUsize::new(0)),
            cancel: Arc::new(AtomicBool::new(false)),
            threads: Arc::new(Mutex::new(Vec::new())),
        }
    }

    fn cancel_flag(&self) -> Arc<AtomicBool> {
        Arc::clone(&self.cancel)
    }

    fn spawn_response(
        &self,
        request: tiny_http::Request,
        status: u16,
        content_type: Option<tiny_http::Header>,
        reader: ChannelReader,
    ) {
        self.reap_completed();
        let (done_tx, done_rx) = mpsc::channel();
        let active_count = Arc::clone(&self.active_count);
        active_count.fetch_add(1, Ordering::AcqRel);
        let handle = thread::spawn(move || {
            struct ActiveCountGuard(Arc<AtomicUsize>);

            impl Drop for ActiveCountGuard {
                fn drop(&mut self) {
                    self.0.fetch_sub(1, Ordering::AcqRel);
                }
            }

            let _active_count = ActiveCountGuard(active_count);
            let mut response = tiny_http::Response::new(
                tiny_http::StatusCode(status),
                Vec::new(),
                reader,
                None, // No Content-Length — tiny_http uses chunked encoding
                None,
            );
            if let Some(header) = content_type {
                response = response.with_header(header);
            }
            if let Err(err) = request.respond(response) {
                eprintln!("hew_http: streaming response thread failed to respond: {err}");
            }
            if done_tx.send(()).is_err() {
                eprintln!("hew_http: response thread completion receiver dropped before join");
            }
        });
        self.threads
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .push(TrackedResponseThread { done_rx, handle });
    }

    fn reap_completed(&self) {
        let completed = {
            let mut threads = self.threads.lock().unwrap_or_else(PoisonError::into_inner);
            let mut completed = Vec::new();
            let mut idx = 0;
            while idx < threads.len() {
                let is_done = match threads[idx].done_rx.try_recv() {
                    Ok(()) | Err(mpsc::TryRecvError::Disconnected) => true,
                    Err(mpsc::TryRecvError::Empty) => false,
                };
                if is_done {
                    completed.push(threads.swap_remove(idx));
                } else {
                    idx += 1;
                }
            }
            completed
        };
        for thread in completed {
            join_response_thread(thread.handle);
        }
    }

    /// Spawn a worker that reads the request body and either returns the
    /// finished `(body, request)` pair or sends an error response itself.
    ///
    /// WHY: `tiny_http::Request::as_reader()` returns a `&mut dyn Read` whose
    /// underlying stream has no read timeout (`tiny_http` never calls
    /// `set_read_timeout` on its accepted sockets). A peer that completes the
    /// headers but sends zero body bytes parks the inner `read()` call
    /// indefinitely — there is no `WouldBlock` for an in-trait poll loop to
    /// react to. Moving the read onto a worker thread lets the calling thread
    /// bound the wait via a channel `recv_timeout`, while the worker itself is
    /// tracked here so server shutdown can join (or detach) it.
    ///
    /// Returns the receiver. The worker reports read and size failures through
    /// this channel before releasing the request. The trickle-deadline
    /// 408 reply is dispatched from inside the worker so a slow-reader peer
    /// can only park the worker thread, not the request-handling thread; the
    /// 2 s join timeout on shutdown then backstops a stuck write.
    fn spawn_body_read(
        &self,
        request: tiny_http::Request,
        max_body_size: usize,
        request_body_timeout: Duration,
    ) -> mpsc::Receiver<Result<(Vec<u8>, tiny_http::Request), String>> {
        self.reap_completed();
        let (body_tx, body_rx) = mpsc::sync_channel(1);
        let (done_tx, done_rx) = mpsc::channel();
        let active_count = Arc::clone(&self.active_count);
        active_count.fetch_add(1, Ordering::AcqRel);
        let handle = thread::spawn(move || {
            struct ActiveCountGuard(Arc<AtomicUsize>);

            impl Drop for ActiveCountGuard {
                fn drop(&mut self) {
                    self.0.fetch_sub(1, Ordering::AcqRel);
                }
            }

            let _active_count = ActiveCountGuard(active_count);
            let mut request = request;
            let mut buf = Vec::new();
            let read_result = {
                let mut reader = DeadlineReader::new(request.as_reader(), request_body_timeout);
                Read::take(&mut reader, max_body_size as u64 + 1).read_to_end(&mut buf)
            };
            match read_result {
                Ok(_) if buf.len() > max_body_size => {
                    let _ = body_tx.send(Err(format!(
                        "http.request.body: exceeds {max_body_size} bytes"
                    )));
                    let response = tiny_http::Response::from_string("Payload Too Large")
                        .with_status_code(tiny_http::StatusCode(413));
                    if let Err(err) = request.respond(response) {
                        eprintln!("hew_http: failed to send 413 response: {err}");
                    }
                }
                Ok(_) => {
                    if body_tx.send(Ok((buf, request))).is_err() {
                        // Receiver was dropped (caller already returned). The
                        // request is dropped here; the connection closes.
                    }
                }
                Err(err) if err.kind() == io::ErrorKind::TimedOut => {
                    let _ = body_tx.send(Err(format!("http.request.body: {err}")));
                    let response = tiny_http::Response::from_string("Request Timeout")
                        .with_status_code(tiny_http::StatusCode(408));
                    if let Err(err) = request.respond(response) {
                        eprintln!("hew_http: failed to send 408 response: {err}");
                    }
                }
                Err(error) => {
                    let _ = body_tx.send(Err(format!("http.request.body: {error}")));
                    // Drop the request; the peer observes a closed connection.
                }
            }
            if done_tx.send(()).is_err() {
                eprintln!("hew_http: body-read thread completion receiver dropped before join");
            }
        });
        self.threads
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .push(TrackedResponseThread { done_rx, handle });
        body_rx
    }

    fn cancel_and_join_all(&self) {
        self.cancel.store(true, Ordering::Release);
        let threads =
            std::mem::take(&mut *self.threads.lock().unwrap_or_else(PoisonError::into_inner));
        for thread in threads {
            match thread.done_rx.recv_timeout(RESPONSE_THREAD_JOIN_TIMEOUT) {
                Ok(()) | Err(mpsc::RecvTimeoutError::Disconnected) => {
                    join_response_thread(thread.handle);
                }
                Err(mpsc::RecvTimeoutError::Timeout) => {
                    eprintln!(
                        "hew_http: response thread exceeded {RESPONSE_THREAD_JOIN_TIMEOUT:?} shutdown timeout; detaching"
                    );
                }
            }
        }
    }

    #[cfg(test)]
    fn active_response_count(&self) -> usize {
        self.active_count.load(Ordering::Acquire)
    }

    #[cfg(test)]
    fn tracked_thread_count(&self) -> usize {
        self.threads
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .len()
    }

    #[cfg(test)]
    fn push_tracked_thread(&self, thread: TrackedResponseThread) {
        self.threads
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .push(thread);
    }
}

fn join_response_thread(handle: JoinHandle<()>) {
    if let Err(err) = handle.join() {
        eprintln!("hew_http: response thread panicked: {err:?}");
    }
}

struct DeadlineReader<R> {
    inner: R,
    started_at: Instant,
    timeout: Duration,
}

impl<R> DeadlineReader<R> {
    fn new(inner: R, timeout: Duration) -> Self {
        Self {
            inner,
            started_at: Instant::now(),
            timeout,
        }
    }
}

impl<R: Read> Read for DeadlineReader<R> {
    fn read(&mut self, buf: &mut [u8]) -> io::Result<usize> {
        if self.started_at.elapsed() >= self.timeout {
            return Err(io::Error::new(
                io::ErrorKind::TimedOut,
                "request body read deadline exceeded",
            ));
        }
        self.inner.read(buf)
    }
}

impl Drop for HewHttpServer {
    fn drop(&mut self) {
        self.response_threads.cancel_and_join_all();
    }
}

// ---------------------------------------------------------------------------
// Internal helpers
// ---------------------------------------------------------------------------

// ---------------------------------------------------------------------------
// C ABI functions
// ---------------------------------------------------------------------------

/// Create an HTTP server bound to `addr` (e.g. `"0.0.0.0:8080"`).
///
/// Returns a heap-allocated [`HewHttpServer`], or null on error.
///
/// # Safety
///
/// `addr` must be a live managed string handle.
#[no_mangle]
pub unsafe extern "C" fn hew_http_server_new(addr: *const HewString) -> *mut HewHttpServer {
    if addr.is_null() {
        set_listen_error(-1, "http.listen: address is null".to_owned());
        return std::ptr::null_mut();
    }
    // SAFETY: the caller borrows a live managed string.
    let addr_str = unsafe { string_as_str(addr) };
    if addr_str.contains('\0') {
        set_listen_error(-1, "http.listen: address contains NUL".to_owned());
        return std::ptr::null_mut();
    }

    if library::refuses_new_work() {
        set_listen_error(
            i64::from(library::CANCELLED_ERRNO),
            library::refusal_message("http.listen"),
        );
        return std::ptr::null_mut();
    }
    let bind_addr = normalize_bind_addr(addr_str);
    match tiny_http::Server::http(bind_addr.as_ref()) {
        Ok(server) => {
            clear_listen_error();
            Box::into_raw(Box::new(HewHttpServer {
                inner: Arc::new(server),
                max_body_size: MAX_BODY_SIZE,
                request_body_timeout: DEFAULT_REQUEST_BODY_TIMEOUT,
                response_threads: ResponseThreadTracker::new(),
            }))
        }
        Err(err) => {
            let errno = io_errno_of(err.as_ref());
            set_listen_error(
                errno,
                format!("http.listen: cannot bind `{addr_str}`: {err}"),
            );
            std::ptr::null_mut()
        }
    }
}

/// Recover the OS errno from a boxed error, walking the source chain because
/// `tiny_http` wraps the `io::Error` the bind produced.
fn io_errno_of(err: &(dyn std::error::Error + 'static)) -> i64 {
    let mut current = Some(err);
    while let Some(e) = current {
        if let Some(io_err) = e.downcast_ref::<io::Error>() {
            if let Some(errno) = io_err.raw_os_error() {
                return i64::from(errno);
            }
            if matches!(
                io_err.kind(),
                io::ErrorKind::InvalidInput | io::ErrorKind::InvalidData
            ) {
                // No syscall produced this error: the listener grammar was
                // rejected before bind, so the Hew surface must classify the
                // failure as InvalidArgument rather than Other(0).
                return -1;
            }
            return 0;
        }
        current = e.source();
    }
    0
}

/// Block until the next request arrives. A shutdown request stops the server
/// admitting any more and ends the wait.
///
/// Returns a heap-allocated [`HewHttpRequest`], or null on error.
///
/// # Safety
///
/// `srv` must be a valid pointer to a [`HewHttpServer`] previously returned by
/// [`hew_http_server_new`].
#[no_mangle]
pub unsafe extern "C" fn hew_http_server_recv(srv: *mut HewHttpServer) -> *mut HewHttpRequest {
    crate::http::client::clear_http_last_error();
    if srv.is_null() {
        crate::http::client::set_http_last_error("http.accept: invalid server");
        return std::ptr::null_mut();
    }
    // SAFETY: srv was allocated by hew_http_server_new and is valid.
    let server = unsafe { &*srv };
    server.response_threads.reap_completed();

    let acceptor = Arc::clone(&server.inner);
    // One waiting accept takes each unblock; none begins once listeners close.
    let wait = LibraryWait::begin(move || acceptor.unblock());
    if wait.began_after_close() || library::listeners_closed() {
        set_accept_cancelled();
        return std::ptr::null_mut();
    }
    match server.inner.recv() {
        Ok(req) => Box::into_raw(Box::new(HewHttpRequest {
            inner: Some(req),
            max_body_size: server.max_body_size,
            request_body_timeout: server.request_body_timeout,
            response_threads: Some(server.response_threads.clone()),
        })),
        Err(_) if wait.ended() => {
            set_accept_cancelled();
            std::ptr::null_mut()
        }
        Err(error) => {
            crate::http::client::set_http_last_error(format!("http.accept: {error}"));
            std::ptr::null_mut()
        }
    }
}

fn set_accept_cancelled() {
    crate::http::client::set_http_last_error_with_errno(
        i64::from(library::CANCELLED_ERRNO),
        "http.accept: the runtime is shutting down",
    );
}

/// Whether a request handle is live.
#[no_mangle]
pub extern "C" fn hew_http_request_is_valid(req: *const HewHttpRequest) -> bool {
    !req.is_null()
}

/// Whether an incoming request contains a header, including an empty value.
///
/// # Safety
/// `req` and `name` must be live borrowed handles or null.
#[no_mangle]
pub unsafe extern "C" fn hew_http_request_has_header(
    req: *const HewHttpRequest,
    name: *const HewString,
) -> bool {
    // SAFETY: the caller lends both handles for this call.
    let (Some(request), name) = (unsafe { req.as_ref() }, unsafe { string_as_str(name) }) else {
        return false;
    };
    request.inner.as_ref().is_some_and(|inner| {
        inner
            .headers()
            .iter()
            .any(|header| header.field.as_str().as_str().eq_ignore_ascii_case(name))
    })
}

/// Set max request body size (in bytes) for future received requests.
///
/// Returns 0 on success, -1 on invalid input.
///
/// # Safety
///
/// `srv` must be a valid pointer to a [`HewHttpServer`] previously returned by
/// [`hew_http_server_new`].
#[no_mangle]
pub unsafe extern "C" fn hew_http_server_set_max_body(
    srv: *mut HewHttpServer,
    max_bytes: i64,
) -> i32 {
    if srv.is_null() || max_bytes <= 0 {
        return -1;
    }
    let Ok(max_body_size) = usize::try_from(max_bytes) else {
        return -1;
    };
    // SAFETY: srv was allocated by hew_http_server_new and is valid.
    let server = unsafe { &mut *srv };
    server.max_body_size = max_body_size;
    0
}

/// Set the per-request body read deadline (in milliseconds) for future
/// received requests.
///
/// Returns 0 on success, -1 on invalid input.
///
/// # Safety
///
/// `srv` must be a valid pointer to a [`HewHttpServer`] previously returned by
/// [`hew_http_server_new`].
#[no_mangle]
pub unsafe extern "C" fn hew_http_server_set_request_timeout_ms(
    srv: *mut HewHttpServer,
    timeout_ms: i64,
) -> i32 {
    if srv.is_null() || timeout_ms <= 0 {
        return -1;
    }
    let Ok(timeout_ms) = u64::try_from(timeout_ms) else {
        return -1;
    };
    // SAFETY: srv was allocated by hew_http_server_new and is valid.
    let server = unsafe { &mut *srv };
    server.request_body_timeout = Duration::from_millis(timeout_ms);
    0
}

/// Return the HTTP method of the request as an owned managed string.
///
/// # Safety
///
/// `req` must be a valid pointer to a [`HewHttpRequest`] whose `inner` is
/// `Some`.
#[no_mangle]
pub unsafe extern "C" fn hew_http_request_method(req: *const HewHttpRequest) -> *mut HewString {
    if req.is_null() {
        return std::ptr::null_mut();
    }
    // SAFETY: req was allocated by hew_http_server_recv and is valid.
    let request = unsafe { &*req };
    match request.inner.as_ref() {
        Some(r) => string_from_str(r.method().as_str()),
        None => std::ptr::null_mut(),
    }
}

/// Return the URL path of the request as an owned managed string.
///
/// # Safety
///
/// `req` must be a valid pointer to a [`HewHttpRequest`] whose `inner` is
/// `Some`.
#[no_mangle]
pub unsafe extern "C" fn hew_http_request_path(req: *const HewHttpRequest) -> *mut HewString {
    if req.is_null() {
        return std::ptr::null_mut();
    }
    // SAFETY: req was allocated by hew_http_server_recv and is valid.
    let request = unsafe { &*req };
    match request.inner.as_ref() {
        Some(r) => string_from_str(r.url()),
        None => std::ptr::null_mut(),
    }
}

/// Read the request body into a `malloc`-allocated buffer.
///
/// On success, `*out_len` is set to the number of bytes read and the return
/// value points to the buffer. On error, returns null.
///
/// # Safety
///
/// * `req` must be a valid, mutable pointer to a [`HewHttpRequest`] whose
///   `inner` is `Some`.
/// * `out_len` must be a valid pointer to a `usize`.
#[no_mangle]
pub unsafe extern "C" fn hew_http_request_body(
    req: *mut HewHttpRequest,
    out_len: *mut usize,
) -> *mut u8 {
    crate::http::client::clear_http_last_error();
    if req.is_null() || out_len.is_null() {
        crate::http::client::set_http_last_error("http.request.body: request is unavailable");
        return std::ptr::null_mut();
    }
    // SAFETY: req was allocated by hew_http_server_recv and is valid.
    let request = unsafe { &mut *req };
    let Some(inner) = request.inner.take() else {
        crate::http::client::set_http_last_error("http.request.body: request is unavailable");
        return std::ptr::null_mut();
    };
    let Some(response_threads) = request.response_threads.clone() else {
        // No tracker means the request was constructed in a unit test without
        // server backing — drop the request and signal failure.
        drop(inner);
        crate::http::client::set_http_last_error("http.request.body: request is unavailable");
        return std::ptr::null_mut();
    };

    // WHY: the body read happens on a worker thread because tiny_http's
    // `as_reader()` returns a blocking `&mut dyn Read` we cannot interrupt
    // from outside. The main thread bounds its wait via `recv_timeout`; the
    // worker is tracked by `ResponseThreadTracker` so server shutdown can
    // join (or detach) it. The deadline budget is doubled here so the
    // trickle-feed `DeadlineReader` inside the worker normally fires before
    // the outer recv_timeout, which is reserved for the full-stall case
    // where zero bytes ever arrive.
    let request_body_timeout = request.request_body_timeout;
    let max_body_size = request.max_body_size;
    let body_rx = response_threads.spawn_body_read(inner, max_body_size, request_body_timeout);
    let outer_deadline = request_body_timeout.saturating_mul(2);
    let (buf, returned_inner) = match body_rx.recv_timeout(outer_deadline) {
        Ok(Ok(result)) => result,
        Ok(Err(detail)) => {
            crate::http::client::set_http_last_error(detail);
            return std::ptr::null_mut();
        }
        Err(error) => {
            crate::http::client::set_http_last_error(format!("http.request.body: {error}"));
            return std::ptr::null_mut();
        }
    };
    request.inner = Some(returned_inner);

    let len = buf.len();
    let ptr = malloc_bytes(&buf);
    if ptr.is_null() {
        crate::http::client::set_http_last_error("http.request.body: allocation failed");
        return std::ptr::null_mut();
    }
    // SAFETY: out_len is valid per caller contract.
    unsafe { *out_len = len };
    ptr
}

/// Read the request body and return it as an owned managed UTF-8 string.
///
/// This is the bridge function that matches the Hew-side ABI
/// `body(req, encoding) -> String`. The `encoding` parameter is accepted for
/// forward-compatibility but currently only UTF-8 is produced.
///
/// # Safety
///
/// * `req` must be a valid, mutable pointer to a [`HewHttpRequest`] whose
///   `inner` is `Some`.
/// * `encoding` must be a live managed string handle (null means empty).
#[no_mangle]
pub unsafe extern "C" fn hew_http_request_body_string(
    req: *mut HewHttpRequest,
    _encoding: *const HewString,
) -> *mut HewString {
    let mut out_len: usize = 0;
    // SAFETY: req validity is the caller's responsibility; out_len is a
    // valid local variable.
    let ptr = unsafe { hew_http_request_body(req, &raw mut out_len) };
    if ptr.is_null() {
        return std::ptr::null_mut();
    }
    // SAFETY: ptr is valid for out_len bytes per hew_http_request_body's contract.
    let bytes = unsafe { std::slice::from_raw_parts(ptr, out_len) };
    let result = if let Ok(text) = string_from_utf8(bytes) {
        text
    } else {
        crate::http::client::set_http_last_error("http.request.body: body is not valid UTF-8");
        std::ptr::null_mut()
    };
    // SAFETY: ptr came from hew_http_request_body's sized-block allocation.
    unsafe { hew_cabi::mem::buf_free(ptr.cast()) };
    result
}

/// Return the value of the named HTTP header as an owned managed string.
///
/// Header name matching is case-insensitive. Returns null if the header is
/// absent or if any argument is invalid.
///
/// # Safety
///
/// * `req` must be a valid pointer to a [`HewHttpRequest`] whose `inner` is
///   `Some`.
/// * `name` must be a live managed string handle.
#[no_mangle]
pub unsafe extern "C" fn hew_http_request_header(
    req: *const HewHttpRequest,
    name: *const HewString,
) -> *mut HewString {
    crate::http::client::clear_http_last_error();
    if req.is_null() || name.is_null() {
        return std::ptr::null_mut();
    }
    // SAFETY: req was allocated by hew_http_server_recv and is valid.
    let request = unsafe { &*req };
    // SAFETY: the caller borrows a live managed string.
    let name_str = unsafe { string_as_str(name) };
    if name_str.contains('\0') {
        crate::http::client::set_http_last_error("http.request.header: name contains NUL");
        return std::ptr::null_mut();
    }

    let Some(inner) = request.inner.as_ref() else {
        crate::http::client::set_http_last_error(
            "http.request.header: request already responded to",
        );
        return std::ptr::null_mut();
    };

    for header in inner.headers() {
        if header
            .field
            .as_str()
            .as_str()
            .eq_ignore_ascii_case(name_str)
        {
            return string_from_str(header.value.as_str());
        }
    }
    std::ptr::null_mut()
}

/// Send an HTTP response for the given request.
///
/// Takes ownership of the request's inner handle (sets it to `None`).
/// Returns 0 on success, -1 on error.
///
/// # Safety
///
/// * `req` must be a valid, mutable pointer to a [`HewHttpRequest`] whose
///   `inner` is `Some`.
/// * If `body_len > 0`, `body` must point to at least `body_len` readable
///   bytes.
/// * `content_type` must be a valid NUL-terminated C string (or null for no
///   `Content-Type` header).
#[no_mangle]
pub unsafe extern "C" fn hew_http_respond(
    req: *mut HewHttpRequest,
    status: i32,
    body: *const u8,
    body_len: usize,
    content_type: *const c_char,
) -> i32 {
    if req.is_null() {
        set_last_error("http.respond: invalid request".into());
        return -1;
    }
    let Ok(status_code) = validate_http_status(status) else {
        set_last_error(format!(
            "invalid HTTP response status {status}: expected 100..=599"
        ));
        return -1;
    };
    let content_type = match response_content_type_header(content_type) {
        Ok(header) => header,
        Err(message) => {
            set_last_error(message);
            return -1;
        }
    };
    // SAFETY: req was allocated by hew_http_server_recv and is valid.
    let request = unsafe { &mut *req };
    let Some(inner) = request.inner.take() else {
        set_last_error("http.respond: request already responded to".into());
        return -1;
    };

    let body_vec = if body.is_null() || body_len == 0 {
        Vec::new()
    } else {
        // SAFETY: body is valid for body_len bytes per caller contract.
        unsafe { std::slice::from_raw_parts(body, body_len) }.to_vec()
    };

    let mut response = tiny_http::Response::from_data(body_vec)
        .with_status_code(tiny_http::StatusCode(status_code));
    if let Some(header) = content_type {
        response = response.with_header(header);
    }

    match inner.respond(response) {
        Ok(()) => 0,
        Err(error) => {
            set_last_error(format!("http.respond: {error}"));
            -1
        }
    }
}

/// Bridge for the Hew-side `respond(req, status, content_type, body)` ABI.
///
/// Accepts arguments in the order emitted by codegen (matching the Hew API
/// surface) and forwards to [`hew_http_respond`] with the correct C ABI
/// argument order. The `Content-Length` header is derived from `body`
/// automatically; callers must not pass it separately.
///
/// # Safety
///
/// * `req` must be a valid, mutable pointer to a [`HewHttpRequest`] whose
///   `inner` is `Some`.
/// * `content_type` must be a live managed string handle (null means empty).
/// * `body` must be a live managed string handle (null means empty).
#[no_mangle]
pub unsafe extern "C" fn hew_http_respond_bridge(
    req: *mut HewHttpRequest,
    status: i32,
    content_type: *const HewString,
    body: *const HewString,
) -> i32 {
    // SAFETY: both strings are borrowed managed values for this call.
    let body = unsafe { string_as_bytes(body) };
    // The raw response API borrows its C header copy only during the call.
    // SAFETY: content_type is a borrowed managed string.
    let Ok(content_type) = (unsafe { string_to_cstring(content_type) }) else {
        set_last_error("invalid Content-Type: value contains NUL".into());
        return -1;
    };
    // SAFETY: the body slice and temporary C header copy remain live.
    unsafe {
        hew_http_respond(
            req,
            status,
            body.as_ptr(),
            body.len(),
            content_type.as_ptr(),
        )
    }
}

/// Send a `text/plain` response.
///
/// Convenience wrapper around [`hew_http_respond`].
///
/// # Safety
///
/// * `req` must be a valid, mutable pointer to a [`HewHttpRequest`].
/// * `text` must be a live managed string handle.
#[no_mangle]
pub unsafe extern "C" fn hew_http_respond_text(
    req: *mut HewHttpRequest,
    status: i32,
    text: *const HewString,
) -> i32 {
    if req.is_null() {
        return -1;
    }
    // SAFETY: the caller borrows a managed string; null means empty.
    let text_bytes = unsafe { string_as_bytes(text) };
    let ct = c"text/plain; charset=utf-8";
    // SAFETY: All pointers are valid; text_bytes.len() matches the buffer.
    unsafe {
        hew_http_respond(
            req,
            status,
            text_bytes.as_ptr(),
            text_bytes.len(),
            ct.as_ptr(),
        )
    }
}

/// Send an `application/json` response.
///
/// Convenience wrapper around [`hew_http_respond`].
///
/// # Safety
///
/// * `req` must be a valid, mutable pointer to a [`HewHttpRequest`].
/// * `json` must be a live managed string handle containing JSON.
#[no_mangle]
pub unsafe extern "C" fn hew_http_respond_json(
    req: *mut HewHttpRequest,
    status: i32,
    json: *const HewString,
) -> i32 {
    if req.is_null() {
        return -1;
    }
    // SAFETY: the caller borrows a managed string; null means empty.
    let json_bytes = unsafe { string_as_bytes(json) };
    let ct = c"application/json";
    // SAFETY: All pointers are valid; json_bytes.len() matches the buffer.
    unsafe {
        hew_http_respond(
            req,
            status,
            json_bytes.as_ptr(),
            json_bytes.len(),
            ct.as_ptr(),
        )
    }
}

// ---------------------------------------------------------------------------
// Streaming response support
// ---------------------------------------------------------------------------

/// Adapter that bridges a `mpsc::Receiver<Vec<u8>>` into `std::io::Read`
/// so that `tiny_http` can stream the response body chunk by chunk.
struct ChannelReader {
    rx: mpsc::Receiver<Vec<u8>>,
    buf: Vec<u8>,
    cancel: Arc<AtomicBool>,
    offset: usize,
}

impl Read for ChannelReader {
    fn read(&mut self, out: &mut [u8]) -> std::io::Result<usize> {
        // Refill from channel when the current buffer is exhausted.
        while self.offset >= self.buf.len() {
            if self.cancel.load(Ordering::Acquire) {
                return Ok(0);
            }
            match self.rx.recv_timeout(RESPONSE_THREAD_POLL_INTERVAL) {
                Ok(data) => {
                    self.buf = data;
                    self.offset = 0;
                }
                Err(mpsc::RecvTimeoutError::Timeout) => {}
                Err(mpsc::RecvTimeoutError::Disconnected) => return Ok(0), // Sender dropped → EOF
            }
        }
        let avail = self.buf.len() - self.offset;
        let n = avail.min(out.len());
        out[..n].copy_from_slice(&self.buf[self.offset..self.offset + n]);
        self.offset += n;
        Ok(n)
    }
}

/// Sink backend that forwards writes to a channel for HTTP streaming.
#[derive(Debug)]
struct HttpResponseSink {
    cancel: Arc<AtomicBool>,
    tx: Option<mpsc::SyncSender<Vec<u8>>>,
}

impl Write for HttpResponseSink {
    fn write(&mut self, data: &[u8]) -> std::io::Result<usize> {
        if self.cancel.load(Ordering::Acquire) {
            return Err(std::io::Error::new(
                std::io::ErrorKind::BrokenPipe,
                "HTTP response sink cancelled during server shutdown",
            ));
        }
        if let Some(ref tx) = self.tx {
            tx.send(data.to_vec()).map_err(|_| {
                std::io::Error::new(
                    std::io::ErrorKind::BrokenPipe,
                    "failed to send to HTTP response sink",
                )
            })?;
        }
        Ok(data.len())
    }

    fn flush(&mut self) -> std::io::Result<()> {
        // tiny_http flushes on its own schedule; nothing to do here.
        Ok(())
    }
}

/// Begin a streaming HTTP response, returning a `Sink` that writes directly
/// to the response body.
///
/// The response uses `Transfer-Encoding: chunked` so no `Content-Length` is
/// needed. Each `sink.write()` sends a chunk to the client immediately.
/// Call `sink.close()` (or drop the sink) to finish the response.
///
/// Returns a `*mut HewSink`, or null on error.
///
/// # Safety
///
/// * `req` must be a valid, mutable pointer to a [`HewHttpRequest`] whose
///   `inner` is `Some`.
/// * `content_type` must be a live managed string handle (null means empty).
#[no_mangle]
pub unsafe extern "C" fn hew_http_respond_stream(
    req: *mut HewHttpRequest,
    status: i32,
    content_type: *const HewString,
) -> *mut HewSink {
    if req.is_null() {
        set_last_error("invalid request pointer".into());
        return std::ptr::null_mut();
    }
    let Ok(status_u16) = validate_http_status(status) else {
        set_last_error(format!(
            "invalid HTTP response status {status}: expected 100..=599"
        ));
        return std::ptr::null_mut();
    };
    // SAFETY: content_type is a borrowed managed string.
    let Ok(content_type) = (unsafe { string_to_cstring(content_type) }) else {
        set_last_error("invalid Content-Type: value contains NUL".into());
        return std::ptr::null_mut();
    };
    let ct_header = match response_content_type_header(content_type.as_ptr()) {
        Ok(header) => header,
        Err(message) => {
            set_last_error(message);
            return std::ptr::null_mut();
        }
    };
    // SAFETY: req was allocated by hew_http_server_recv and is valid.
    let request = unsafe { &mut *req };
    let Some(inner) = request.inner.take() else {
        set_last_error("request already responded to".into());
        return std::ptr::null_mut();
    };

    let Some(response_threads) = request.response_threads.clone() else {
        request.inner = Some(inner);
        set_last_error("request is missing response thread tracker".into());
        return std::ptr::null_mut();
    };

    // Bounded channel — backpressure if the network is slower than the producer.
    let (tx, rx) = mpsc::sync_channel::<Vec<u8>>(64);
    let cancel = response_threads.cancel_flag();
    let reader = ChannelReader {
        rx,
        buf: Vec::new(),
        cancel: Arc::clone(&cancel),
        offset: 0,
    };

    response_threads.spawn_response(inner, status_u16, ct_header, reader);
    into_write_sink_ptr(HttpResponseSink {
        cancel,
        tx: Some(tx),
    })
}

fn validate_http_status(status: i32) -> Result<u16, ()> {
    let status = u16::try_from(status).map_err(|_| ())?;
    if (100..=599).contains(&status) {
        Ok(status)
    } else {
        Err(())
    }
}

fn response_content_type_header(
    content_type: *const c_char,
) -> Result<Option<tiny_http::Header>, String> {
    if content_type.is_null() {
        return Ok(None);
    }
    // SAFETY: caller guarantees a valid NUL-terminated C string.
    let value = unsafe { CStr::from_ptr(content_type) }
        .to_str()
        .map_err(|_| "invalid Content-Type: value is not UTF-8".to_string())?;
    if value.bytes().any(|byte| byte < b' ' || byte == 0x7f) {
        return Err("invalid Content-Type: value contains forbidden bytes".to_string());
    }
    tiny_http::Header::from_bytes("Content-Type", value)
        .map(Some)
        .map_err(|()| "invalid Content-Type: value contains forbidden bytes".to_string())
}

/// Close and free the HTTP server.
///
/// # Safety
///
/// `srv` must be a valid pointer previously returned by [`hew_http_server_new`],
/// and must not have been freed already.
#[no_mangle]
pub unsafe extern "C" fn hew_http_server_close(srv: *mut HewHttpServer) {
    if srv.is_null() {
        return;
    }
    // SAFETY: srv was allocated with Box::into_raw in hew_http_server_new.
    drop(unsafe { Box::from_raw(srv) });
}

/// Free a request handle without sending a response.
///
/// The underlying connection is dropped (client sees a connection reset).
///
/// # Safety
///
/// `req` must be a valid pointer previously returned by [`hew_http_server_recv`],
/// and must not have been freed already.
#[no_mangle]
pub unsafe extern "C" fn hew_http_request_free(req: *mut HewHttpRequest) {
    if req.is_null() {
        return;
    }
    // SAFETY: req was allocated with Box::into_raw in hew_http_server_recv.
    drop(unsafe { Box::from_raw(req) });
}

// ---------------------------------------------------------------------------
// Bulk header accessor
// ---------------------------------------------------------------------------

/// Return a new `Vec<(String, String)>` containing all headers from `req`.
///
/// Each element is a `(name, value)` pair of managed strings.  The
/// returned `HewVec` is backed by an owned-element descriptor
/// (`string_pair_elem_layout`) so that Hew's compiled destructor can call
/// `hew_vec_free_owned` when the binding goes out of scope — freeing both
/// strings in every pair via `string_pair_drop_thunk`.
///
/// Returns an empty vector if `req` is null or has no inner request; never
/// returns null.
///
/// # Safety
///
/// `req` must be a valid [`HewHttpRequest`] pointer, or null.
#[no_mangle]
pub unsafe extern "C" fn hew_http_request_headers(req: *const HewHttpRequest) -> *mut HewVec {
    // Build an owned-element Vec backed by the string-pair descriptor.  The
    // Hew drop spine calls `hew_vec_free_owned` on this binding, which invokes
    // `string_pair_drop_thunk` on every live element.
    let layout = string_pair_elem_layout();
    // SAFETY: `layout` is a fully-populated descriptor on the caller's stack;
    // `hew_vec_new_with_elem_layout` copies it into the vec's inline storage.
    let vec = unsafe { hew_cabi::vec::hew_vec_new_with_elem_layout(&raw const layout) };
    if req.is_null() {
        return vec;
    }
    // SAFETY: req is a valid HewHttpRequest per caller contract.
    let request = unsafe { &*req };
    let Some(inner) = request.inner.as_ref() else {
        return vec;
    };
    for header in inner.headers() {
        let pair = HewStringPair {
            name: string_from_str(header.field.as_str().as_str()),
            value: string_from_str(header.value.as_str()),
        };
        // push_owned: memcpy the pair into the slot, then `string_pair_clone_thunk`
        // bumps the refcount on both strings (rc: 1→2).
        // SAFETY: vec is a valid owned-layout HewVec; &pair is a HewStringPair.
        unsafe {
            hew_cabi::vec::hew_vec_push_owned(vec, std::ptr::addr_of!(pair).cast::<c_void>());
        }
        // Release the source copy (rc: 2→1).  The vec slot is now the sole owner.
        // SAFETY: pair.name and pair.value are managed strings.
        unsafe {
            string_release(pair.name);
            string_release(pair.value);
        }
    }
    vec
}

// ---------------------------------------------------------------------------
// Tests
// ---------------------------------------------------------------------------

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_string::ManagedString;
    use std::net::{Shutdown, SocketAddr, TcpStream};

    fn http_last_error_text() -> String {
        let ptr = crate::http::client::hew_http_last_error();
        // SAFETY: accessor returns an owned managed string.
        let text = unsafe { string_as_str(ptr) }.to_owned();
        // SAFETY: pointer came from hew_http_last_error.
        unsafe { string_release(ptr) };
        text
    }

    #[test]
    fn http_error_and_errno_follow_actor_across_worker_threads() {
        use crate::net_error_slot_test_support::{
            spawn_error_slot_test_actor, with_actor_context, NetErrorSlotRuntimeGuard,
        };

        let _runtime = NetErrorSlotRuntimeGuard::new();
        for _ in 0..3 {
            let actor = spawn_error_slot_test_actor();
            assert!(!actor.is_null());
            let actor_addr = actor as usize;
            let barrier = Arc::new(std::sync::Barrier::new(2));
            let worker_barrier = Arc::clone(&barrier);
            let worker = std::thread::spawn(move || {
                worker_barrier.wait();
                let actor = actor_addr as *mut hew_runtime::actor::HewActor;
                with_actor_context(actor, || {
                    (hew_http_last_listen_errno(), http_last_error_text())
                })
            });

            with_actor_context(actor, || {
                // SAFETY: null is the documented invalid-address path.
                let server = unsafe { hew_http_server_new(std::ptr::null()) };
                assert!(server.is_null());
            });
            barrier.wait();
            assert_eq!(
                worker.join().expect("worker should read actor error"),
                (-1, "http.listen: address is null".to_owned())
            );

            // Reading the classification while building NetError must not
            // consume the detail observed by a later last_error call.
            with_actor_context(actor, || {
                assert_eq!(hew_http_last_listen_errno(), -1);
                assert_eq!(http_last_error_text(), "http.listen: address is null");
            });

            // SAFETY: actor is live and owned by this test.
            unsafe { hew_runtime::actor::hew_actor_stop(actor) };
            // SAFETY: actor was stopped immediately above and is freed once.
            assert_eq!(unsafe { hew_runtime::actor::hew_actor_free(actor) }, 0);
        }
    }

    #[test]
    fn invalid_response_status_is_rejected_exactly() {
        assert_eq!(validate_http_status(99), Err(()));
        assert_eq!(validate_http_status(600), Err(()));
        assert_eq!(validate_http_status(200), Ok(200));
    }

    #[test]
    fn invalid_content_type_is_rejected_exactly() {
        let invalid = c"text/plain\r\nX-Injected: yes";
        assert_eq!(
            response_content_type_header(invalid.as_ptr()).unwrap_err(),
            "invalid Content-Type: value contains forbidden bytes"
        );

        let mut req = HewHttpRequest {
            inner: None,
            max_body_size: MAX_BODY_SIZE,
            request_body_timeout: DEFAULT_REQUEST_BODY_TIMEOUT,
            response_threads: None,
        };
        // SAFETY: req is a valid local handle and invalid is a valid C string.
        let result =
            unsafe { hew_http_respond(&raw mut req, 200, std::ptr::null(), 0, invalid.as_ptr()) };
        assert_eq!(result, -1);
        assert_eq!(
            hew_cabi::sink::take_last_error().as_deref(),
            Some("invalid Content-Type: value contains forbidden bytes")
        );
    }

    #[test]
    fn debug_impls_compile() {
        fn assert_debug<T: std::fmt::Debug>() {}

        let req = HewHttpRequest {
            inner: None,
            max_body_size: MAX_BODY_SIZE,
            request_body_timeout: DEFAULT_REQUEST_BODY_TIMEOUT,
            response_threads: None,
        };
        let dbg = format!("{req:?}");
        assert!(dbg.contains("HewHttpRequest"));

        assert_debug::<HewHttpServer>();
    }

    #[test]
    fn respond_on_consumed_request_returns_error() {
        let mut req = HewHttpRequest {
            inner: None,
            max_body_size: MAX_BODY_SIZE,
            request_body_timeout: DEFAULT_REQUEST_BODY_TIMEOUT,
            response_threads: None,
        };
        let ct = c"text/plain";
        // SAFETY: req is a valid local struct; body is empty.
        let result =
            unsafe { hew_http_respond(&raw mut req, 200, std::ptr::null(), 0, ct.as_ptr()) };
        assert_eq!(result, -1);
    }

    #[test]
    fn respond_stream_on_consumed_request_sets_last_error() {
        let mut req = HewHttpRequest {
            inner: None,
            max_body_size: MAX_BODY_SIZE,
            request_body_timeout: DEFAULT_REQUEST_BODY_TIMEOUT,
            response_threads: None,
        };
        let ct = ManagedString::new("text/plain");
        // SAFETY: req is a valid mutable pointer; ct is a valid C string literal.
        let sink = unsafe { hew_http_respond_stream(&raw mut req, 200, ct.as_ptr()) };
        assert!(sink.is_null());

        let err = hew_cabi::sink::hew_stream_last_error();
        assert!(!err.is_null());
        // SAFETY: the getter transferred a managed string owner that remains live.
        let err_msg = unsafe { hew_cabi::string::string_as_str(err) };
        assert_eq!(err_msg, "request already responded to");
        // SAFETY: the managed borrow has ended; this releases the transferred owner.
        unsafe { hew_cabi::string::string_release(err) };
    }

    #[test]
    fn null_guards_return_safely() {
        // SAFETY: Passing null is the exact scenario we are testing.
        unsafe {
            assert!(hew_http_server_new(std::ptr::null()).is_null());
            assert!(hew_http_server_recv(std::ptr::null_mut()).is_null());
            assert!(hew_http_request_method(std::ptr::null()).is_null());
            assert!(hew_http_request_path(std::ptr::null()).is_null());
            assert!(hew_http_request_body(std::ptr::null_mut(), std::ptr::null_mut()).is_null());
            assert!(hew_http_request_header(std::ptr::null(), std::ptr::null()).is_null());
            assert_eq!(
                hew_http_respond(
                    std::ptr::null_mut(),
                    200,
                    std::ptr::null(),
                    0,
                    std::ptr::null()
                ),
                -1
            );
            assert_eq!(
                hew_http_respond_text(std::ptr::null_mut(), 200, std::ptr::null()),
                -1
            );
            assert_eq!(
                hew_http_respond_json(std::ptr::null_mut(), 200, std::ptr::null()),
                -1
            );
            hew_http_server_close(std::ptr::null_mut());
            hew_http_request_free(std::ptr::null_mut());
        }
    }

    // -- Server construction ------------------------------------------

    #[test]
    fn server_new_loopback_returns_non_null() {
        let addr = ManagedString::new("127.0.0.1:0");
        // SAFETY: addr is a live managed string.
        let srv = unsafe { hew_http_server_new(addr.as_ptr()) };
        assert!(!srv.is_null(), "binding to loopback:0 should succeed");
        // SAFETY: srv was allocated by hew_http_server_new.
        unsafe { hew_http_server_close(srv) };
    }

    #[test]
    fn server_new_invalid_addr_returns_null() {
        let addr = ManagedString::new("not-a-valid-address");
        // SAFETY: addr is a live managed string.
        let srv = unsafe { hew_http_server_new(addr.as_ptr()) };
        assert!(srv.is_null(), "invalid address should return null");
        assert_eq!(hew_http_last_listen_errno(), -1);
        let detail = http_last_error_text();
        let prefix = "http.listen: cannot bind `not-a-valid-address`: ";
        assert!(detail.starts_with(prefix), "{detail}");
        assert!(
            detail.len() > prefix.len(),
            "bind detail must include the underlying error: {detail}"
        );
        // Classification and detail are observational; neither read consumes
        // the actor-local pair needed by the Hew surface.
        assert_eq!(hew_http_last_listen_errno(), -1);
        assert_eq!(http_last_error_text(), detail);
    }

    // -- set_max_body -------------------------------------------------

    #[test]
    fn set_max_body_null_server_returns_error() {
        // SAFETY: null pointer is the tested scenario.
        let result = unsafe { hew_http_server_set_max_body(std::ptr::null_mut(), 1024) };
        assert_eq!(result, -1);
    }

    #[test]
    fn set_max_body_zero_returns_error() {
        let addr = ManagedString::new("127.0.0.1:0");
        // SAFETY: addr is a live managed string.
        let srv = unsafe { hew_http_server_new(addr.as_ptr()) };
        assert!(!srv.is_null());
        // SAFETY: srv is valid; 0 is an invalid max body size.
        let result = unsafe { hew_http_server_set_max_body(srv, 0) };
        assert_eq!(result, -1, "zero max body should be rejected");
        // SAFETY: srv was allocated by hew_http_server_new.
        unsafe { hew_http_server_close(srv) };
    }

    #[test]
    fn set_max_body_negative_returns_error() {
        let addr = ManagedString::new("127.0.0.1:0");
        // SAFETY: addr is a live managed string.
        let srv = unsafe { hew_http_server_new(addr.as_ptr()) };
        assert!(!srv.is_null());
        // SAFETY: srv is valid; -1 is invalid.
        let result = unsafe { hew_http_server_set_max_body(srv, -1) };
        assert_eq!(result, -1, "negative max body should be rejected");
        // SAFETY: srv was allocated by hew_http_server_new.
        unsafe { hew_http_server_close(srv) };
    }

    #[test]
    fn set_max_body_valid_returns_success() {
        let addr = ManagedString::new("127.0.0.1:0");
        // SAFETY: addr is a live managed string.
        let srv = unsafe { hew_http_server_new(addr.as_ptr()) };
        assert!(!srv.is_null());
        // SAFETY: srv is valid; 4096 is a valid size.
        let result = unsafe { hew_http_server_set_max_body(srv, 4096) };
        assert_eq!(result, 0);
        // SAFETY: srv was allocated by hew_http_server_new.
        unsafe { hew_http_server_close(srv) };
    }

    // -- set_request_timeout_ms ---------------------------------------

    #[test]
    fn set_request_timeout_ms_null_server_returns_error() {
        // SAFETY: null pointer is the tested scenario.
        let result = unsafe { hew_http_server_set_request_timeout_ms(std::ptr::null_mut(), 1000) };
        assert_eq!(result, -1);
    }

    #[test]
    fn set_request_timeout_ms_zero_returns_error() {
        let addr = ManagedString::new("127.0.0.1:0");
        // SAFETY: addr is a live managed string.
        let srv = unsafe { hew_http_server_new(addr.as_ptr()) };
        assert!(!srv.is_null());
        // SAFETY: srv is valid; 0 is an invalid timeout.
        let result = unsafe { hew_http_server_set_request_timeout_ms(srv, 0) };
        assert_eq!(result, -1, "zero timeout should be rejected");
        // SAFETY: srv was allocated by hew_http_server_new.
        unsafe { hew_http_server_close(srv) };
    }

    #[test]
    fn set_request_timeout_ms_negative_returns_error() {
        let addr = ManagedString::new("127.0.0.1:0");
        // SAFETY: addr is a live managed string.
        let srv = unsafe { hew_http_server_new(addr.as_ptr()) };
        assert!(!srv.is_null());
        // SAFETY: srv is valid; -1 is invalid.
        let result = unsafe { hew_http_server_set_request_timeout_ms(srv, -1) };
        assert_eq!(result, -1, "negative timeout should be rejected");
        // SAFETY: srv was allocated by hew_http_server_new.
        unsafe { hew_http_server_close(srv) };
    }

    #[test]
    fn set_request_timeout_ms_valid_returns_success() {
        let addr = ManagedString::new("127.0.0.1:0");
        // SAFETY: addr is a live managed string.
        let srv = unsafe { hew_http_server_new(addr.as_ptr()) };
        assert!(!srv.is_null());
        // SAFETY: srv is valid; 250 is a valid timeout.
        let result = unsafe { hew_http_server_set_request_timeout_ms(srv, 250) };
        assert_eq!(result, 0);
        // SAFETY: srv was allocated by hew_http_server_new.
        unsafe { hew_http_server_close(srv) };
    }

    // -- Request accessors on consumed request ------------------------

    #[test]
    fn request_method_consumed_returns_null() {
        let req = HewHttpRequest {
            inner: None,
            max_body_size: MAX_BODY_SIZE,
            request_body_timeout: DEFAULT_REQUEST_BODY_TIMEOUT,
            response_threads: None,
        };
        // SAFETY: req is a valid local struct with inner = None.
        let result = unsafe { hew_http_request_method(&raw const req) };
        assert!(result.is_null());
    }

    #[test]
    fn request_path_consumed_returns_null() {
        let req = HewHttpRequest {
            inner: None,
            max_body_size: MAX_BODY_SIZE,
            request_body_timeout: DEFAULT_REQUEST_BODY_TIMEOUT,
            response_threads: None,
        };
        // SAFETY: req is a valid local struct with inner = None.
        let result = unsafe { hew_http_request_path(&raw const req) };
        assert!(result.is_null());
    }

    #[test]
    fn request_body_consumed_returns_null() {
        let mut req = HewHttpRequest {
            inner: None,
            max_body_size: MAX_BODY_SIZE,
            request_body_timeout: DEFAULT_REQUEST_BODY_TIMEOUT,
            response_threads: None,
        };
        let mut out_len: usize = 99;
        // SAFETY: req and out_len are valid local variables.
        let result = unsafe { hew_http_request_body(&raw mut req, &raw mut out_len) };
        assert!(result.is_null());
    }

    #[test]
    fn request_header_consumed_returns_null() {
        let req = HewHttpRequest {
            inner: None,
            max_body_size: MAX_BODY_SIZE,
            request_body_timeout: DEFAULT_REQUEST_BODY_TIMEOUT,
            response_threads: None,
        };
        let name = ManagedString::new("content-type");
        // SAFETY: req is valid with inner = None; name is a live managed string.
        let result = unsafe { hew_http_request_header(&raw const req, name.as_ptr()) };
        assert!(result.is_null());
    }

    #[test]
    fn request_header_null_name_returns_null() {
        let req = HewHttpRequest {
            inner: None,
            max_body_size: MAX_BODY_SIZE,
            request_body_timeout: DEFAULT_REQUEST_BODY_TIMEOUT,
            response_threads: None,
        };
        // SAFETY: null name is the tested scenario.
        let result = unsafe { hew_http_request_header(&raw const req, std::ptr::null()) };
        assert!(result.is_null());
    }

    #[test]
    fn request_body_null_out_len_returns_null() {
        let mut req = HewHttpRequest {
            inner: None,
            max_body_size: MAX_BODY_SIZE,
            request_body_timeout: DEFAULT_REQUEST_BODY_TIMEOUT,
            response_threads: None,
        };
        // SAFETY: out_len is null (tested scenario).
        let result = unsafe { hew_http_request_body(&raw mut req, std::ptr::null_mut()) };
        assert!(result.is_null());
    }

    // -- Request headers() accessor -----------------------------------

    #[test]
    fn request_headers_null_req_returns_empty_vec() {
        // SAFETY: null is explicitly handled; returns a valid empty vec.
        let vec = unsafe { hew_http_request_headers(std::ptr::null()) };
        assert!(!vec.is_null());
        // SAFETY: vec was just allocated by hew_http_request_headers.
        let len = unsafe { hew_cabi::vec::hew_vec_len(vec) };
        assert_eq!(len, 0);
        // SAFETY: vec is a valid HewVec; no string elements to free (ElemKind::Plain, len=0).
        unsafe { hew_cabi::vec::hew_vec_free(vec) };
    }

    #[test]
    fn request_headers_consumed_req_returns_empty_vec() {
        let req = HewHttpRequest {
            inner: None,
            max_body_size: MAX_BODY_SIZE,
            request_body_timeout: DEFAULT_REQUEST_BODY_TIMEOUT,
            response_threads: None,
        };
        // SAFETY: req is a valid local struct with inner = None.
        let vec = unsafe { hew_http_request_headers(&raw const req) };
        assert!(!vec.is_null());
        // SAFETY: vec was allocated by hew_http_request_headers.
        let len = unsafe { hew_cabi::vec::hew_vec_len(vec) };
        assert_eq!(len, 0);
        // SAFETY: vec is a valid HewVec; no elements to free.
        unsafe { hew_cabi::vec::hew_vec_free(vec) };
    }

    #[test]
    fn loopback_request_headers_single_pair_roundtrip() {
        let addr = ManagedString::new("127.0.0.1:0");
        // SAFETY: addr is a live managed string.
        let srv = unsafe { hew_http_server_new(addr.as_ptr()) };
        assert!(!srv.is_null());
        let base = server_addr(srv);

        let handle = std::thread::spawn(move || {
            reqwest::blocking::Client::new()
                .get(format!("{base}/headers-single"))
                .header("X-Custom", "hello")
                .send()
                .unwrap()
        });

        // SAFETY: srv is valid.
        let req = unsafe { hew_http_server_recv(srv) };
        assert!(!req.is_null());

        // SAFETY: req is valid.
        let vec = unsafe { hew_http_request_headers(req) };
        assert!(!vec.is_null());
        // SAFETY: vec is valid.
        let len = unsafe { hew_cabi::vec::hew_vec_len(vec) };
        assert!(len >= 1, "expected at least the X-Custom header");

        // Find the X-Custom header among the returned pairs.
        let mut found = false;
        for i in 0..len {
            let index = usize::try_from(i).expect("non-negative in-bounds header index");
            // SAFETY: vec is valid; i is in bounds.
            let elem_ptr = unsafe { (*vec).data.add(index * (*vec).elem_size) };
            // SAFETY: elem_ptr addresses one complete HewStringPair slot.
            let pair = unsafe { elem_ptr.cast::<HewStringPair>().read_unaligned() };
            assert!(!pair.name.is_null());
            assert!(!pair.value.is_null());
            // SAFETY: pair.name is an owned managed string from hew_http_request_headers.
            let name = unsafe { string_as_str(pair.name) }.to_owned();
            // SAFETY: pair.value is a borrowed managed string from hew_http_request_headers.
            let value = unsafe { string_as_str(pair.value) }.to_owned();
            if name.eq_ignore_ascii_case("x-custom") {
                assert_eq!(value, "hello");
                found = true;
            }
        }
        assert!(found, "X-Custom header not found in request headers");

        // SAFETY: descriptor-driven free releases every header pair recursively.
        unsafe { hew_cabi::vec::hew_vec_free(vec) };

        let text = ManagedString::new("ok");
        // SAFETY: req is valid; text is a live managed string.
        let result = unsafe { hew_http_respond_text(req, 200, text.as_ptr()) };
        assert_eq!(result, 0);
        handle.join().unwrap();

        // SAFETY: req was already responded to.
        unsafe { hew_http_request_free(req) };
        // SAFETY: srv was allocated by hew_http_server_new.
        unsafe { hew_http_server_close(srv) };
    }

    #[test]
    fn loopback_request_headers_multiple_pairs_order_preserved() {
        let addr = ManagedString::new("127.0.0.1:0");
        // SAFETY: addr is a live managed string.
        let srv = unsafe { hew_http_server_new(addr.as_ptr()) };
        assert!(!srv.is_null());
        let base = server_addr(srv);

        let handle = std::thread::spawn(move || {
            reqwest::blocking::Client::new()
                .get(format!("{base}/headers-multi"))
                .header("X-First", "alpha")
                .header("X-Second", "beta")
                .send()
                .unwrap()
        });

        // SAFETY: srv is valid.
        let req = unsafe { hew_http_server_recv(srv) };
        assert!(!req.is_null());

        // SAFETY: req is valid.
        let vec = unsafe { hew_http_request_headers(req) };
        assert!(!vec.is_null());
        // SAFETY: vec is valid.
        let len = unsafe { hew_cabi::vec::hew_vec_len(vec) };
        assert!(len >= 2, "expected at least X-First and X-Second headers");

        let mut pairs: Vec<(String, String)> = Vec::new();
        for i in 0..len {
            let index = usize::try_from(i).expect("non-negative in-bounds header index");
            // SAFETY: vec is valid; i is in bounds.
            let elem_ptr = unsafe { (*vec).data.add(index * (*vec).elem_size) };
            // SAFETY: elem_ptr addresses one complete HewStringPair slot.
            let pair = unsafe { elem_ptr.cast::<HewStringPair>().read_unaligned() };
            assert!(!pair.name.is_null());
            assert!(!pair.value.is_null());
            // SAFETY: pair.name is an owned managed string from hew_http_request_headers.
            let name = unsafe { string_as_str(pair.name) }.to_owned();
            // SAFETY: pair.value is a borrowed managed string from hew_http_request_headers.
            let value = unsafe { string_as_str(pair.value) }.to_owned();
            pairs.push((name, value));
        }

        let first_pos = pairs
            .iter()
            .position(|(k, _)| k.eq_ignore_ascii_case("x-first"));
        let second_pos = pairs
            .iter()
            .position(|(k, _)| k.eq_ignore_ascii_case("x-second"));
        assert!(first_pos.is_some(), "X-First header not found");
        assert!(second_pos.is_some(), "X-Second header not found");
        assert_eq!(
            pairs
                .iter()
                .find(|(k, _)| k.eq_ignore_ascii_case("x-first"))
                .unwrap()
                .1,
            "alpha"
        );
        assert_eq!(
            pairs
                .iter()
                .find(|(k, _)| k.eq_ignore_ascii_case("x-second"))
                .unwrap()
                .1,
            "beta"
        );
        assert!(
            first_pos.unwrap() < second_pos.unwrap(),
            "X-First must appear before X-Second"
        );

        // SAFETY: descriptor-driven free releases every header pair recursively.
        unsafe { hew_cabi::vec::hew_vec_free(vec) };

        let text = ManagedString::new("ok");
        // SAFETY: req is valid; text is a live managed string.
        let result = unsafe { hew_http_respond_text(req, 200, text.as_ptr()) };
        assert_eq!(result, 0);
        handle.join().unwrap();

        // SAFETY: req was already responded to.
        unsafe { hew_http_request_free(req) };
        // SAFETY: srv was allocated by hew_http_server_new.
        unsafe { hew_http_server_close(srv) };
    }

    // -- respond_text and respond_json null text ----------------------

    #[test]
    fn respond_text_null_text_returns_error() {
        let mut req = HewHttpRequest {
            inner: None,
            max_body_size: MAX_BODY_SIZE,
            request_body_timeout: DEFAULT_REQUEST_BODY_TIMEOUT,
            response_threads: None,
        };
        // SAFETY: text is null (tested scenario); req is valid.
        let result = unsafe { hew_http_respond_text(&raw mut req, 200, std::ptr::null()) };
        assert_eq!(result, -1);
    }

    #[test]
    fn respond_json_null_json_returns_error() {
        let mut req = HewHttpRequest {
            inner: None,
            max_body_size: MAX_BODY_SIZE,
            request_body_timeout: DEFAULT_REQUEST_BODY_TIMEOUT,
            response_threads: None,
        };
        // SAFETY: json is null (tested scenario); req is valid.
        let result = unsafe { hew_http_respond_json(&raw mut req, 200, std::ptr::null()) };
        assert_eq!(result, -1);
    }

    // -- respond_stream null request ----------------------------------

    #[test]
    fn respond_stream_null_request_returns_null() {
        let ct = ManagedString::new("text/plain");
        // SAFETY: null request is the tested scenario.
        let sink = unsafe { hew_http_respond_stream(std::ptr::null_mut(), 200, ct.as_ptr()) };
        assert!(sink.is_null());
    }

    // -- Loopback integration tests -----------------------------------

    /// Read and release one owned managed string, including canonical empty.
    unsafe fn take_string(ptr: *mut HewString) -> String {
        // SAFETY: ptr is an owned managed string, including canonical empty.
        let s = unsafe { string_as_str(ptr) }.to_owned();
        // SAFETY: ptr is the outstanding string result owned by this caller.
        unsafe { string_release(ptr) };
        s
    }

    /// Get the server's bound address as `http://127.0.0.1:<port>`.
    fn server_addr(srv: *mut HewHttpServer) -> String {
        format!("http://{}", server_socket_addr(srv))
    }

    fn server_socket_addr(srv: *mut HewHttpServer) -> SocketAddr {
        // SAFETY: srv is valid and was just created.
        let server = unsafe { &*srv };
        server.inner.server_addr().to_ip().unwrap()
    }

    #[test]
    fn loopback_get_recv_respond_text() {
        let addr = ManagedString::new("127.0.0.1:0");
        // SAFETY: addr is a live managed string.
        let srv = unsafe { hew_http_server_new(addr.as_ptr()) };
        assert!(!srv.is_null());
        let base = server_addr(srv);

        let handle = std::thread::spawn(move || {
            reqwest::blocking::Client::new()
                .get(format!("{base}/hello"))
                .send()
                .unwrap()
        });

        // SAFETY: srv is valid.
        let req = unsafe { hew_http_server_recv(srv) };
        assert!(!req.is_null());

        // SAFETY: req is valid with inner = Some.
        let method = unsafe { take_string(hew_http_request_method(req)) };
        assert_eq!(method, "GET");

        // SAFETY: req is valid with inner = Some.
        let path = unsafe { take_string(hew_http_request_path(req)) };
        assert_eq!(path, "/hello");

        let text = ManagedString::new("world");
        // SAFETY: req is valid; text is a live managed string.
        let result = unsafe { hew_http_respond_text(req, 200, text.as_ptr()) };
        assert_eq!(result, 0);

        let resp = handle.join().unwrap();
        assert_eq!(resp.status().as_u16(), 200);
        let body = resp.text().unwrap();
        assert_eq!(body, "world");

        // SAFETY: req was already responded to; free is safe.
        unsafe { hew_http_request_free(req) };
        // SAFETY: srv was allocated by hew_http_server_new.
        unsafe { hew_http_server_close(srv) };
    }

    #[test]
    fn loopback_post_recv_read_body() {
        let addr = ManagedString::new("127.0.0.1:0");
        // SAFETY: addr is a live managed string.
        let srv = unsafe { hew_http_server_new(addr.as_ptr()) };
        assert!(!srv.is_null());
        let base = server_addr(srv);

        let handle = std::thread::spawn(move || {
            reqwest::blocking::Client::new()
                .post(format!("{base}/submit"))
                .header("Content-Type", "application/json")
                .body(b"{\"key\":\"value\"}" as &[u8])
                .send()
                .unwrap()
        });

        // SAFETY: srv is valid.
        let req = unsafe { hew_http_server_recv(srv) };
        assert!(!req.is_null());

        let mut out_len: usize = 0;
        // SAFETY: req is valid, out_len is valid.
        let body_ptr = unsafe { hew_http_request_body(req, &raw mut out_len) };
        assert!(!body_ptr.is_null());
        assert!(out_len > 0);
        // SAFETY: body_ptr is valid for out_len bytes.
        let received = unsafe { std::slice::from_raw_parts(body_ptr, out_len) };
        let received_str = std::str::from_utf8(received).unwrap();
        assert_eq!(received_str, "{\"key\":\"value\"}");
        // SAFETY: body_ptr came from hew_http_request_body's sized-block allocation.
        unsafe { hew_cabi::mem::buf_free(body_ptr.cast()) }; // CSTRING-FREE: sized-block (body_ptr = hew_http_request_body malloc_bytes)

        let ct_name = ManagedString::new("Content-Type");
        // SAFETY: req and ct_name are valid.
        let ct_val = unsafe { hew_http_request_header(req, ct_name.as_ptr()) };
        assert!(!ct_val.is_null());
        // SAFETY: ct_val is an owned managed string.
        let ct = unsafe { take_string(ct_val) };
        assert_eq!(ct, "application/json");

        let json = ManagedString::new("{\"status\":\"ok\"}");
        // SAFETY: req is valid; json is a live managed string.
        let result = unsafe { hew_http_respond_json(req, 200, json.as_ptr()) };
        assert_eq!(result, 0);

        let resp = handle.join().unwrap();
        assert_eq!(resp.status().as_u16(), 200);

        // SAFETY: req and srv are valid.
        unsafe { hew_http_request_free(req) };
        // SAFETY: srv was allocated by hew_http_server_new.
        unsafe { hew_http_server_close(srv) };
    }

    #[test]
    fn loopback_respond_with_raw_body() {
        let addr = ManagedString::new("127.0.0.1:0");
        // SAFETY: addr is a live managed string.
        let srv = unsafe { hew_http_server_new(addr.as_ptr()) };
        assert!(!srv.is_null());
        let base = server_addr(srv);

        let handle = std::thread::spawn(move || {
            reqwest::blocking::Client::new()
                .get(format!("{base}/raw"))
                .send()
                .unwrap()
        });

        // SAFETY: srv is valid.
        let req = unsafe { hew_http_server_recv(srv) };
        assert!(!req.is_null());

        let body = b"raw bytes here";
        let ct = c"application/octet-stream";
        // SAFETY: req is valid; body and ct are valid.
        let result = unsafe { hew_http_respond(req, 200, body.as_ptr(), body.len(), ct.as_ptr()) };
        assert_eq!(result, 0);

        let resp = handle.join().unwrap();
        assert_eq!(resp.status().as_u16(), 200);
        let body_str = resp.text().unwrap();
        assert_eq!(body_str, "raw bytes here");

        // SAFETY: req and srv are valid.
        unsafe { hew_http_request_free(req) };
        // SAFETY: srv was allocated by hew_http_server_new.
        unsafe { hew_http_server_close(srv) };
    }

    #[test]
    fn loopback_respond_empty_body() {
        let addr = ManagedString::new("127.0.0.1:0");
        // SAFETY: addr is a live managed string.
        let srv = unsafe { hew_http_server_new(addr.as_ptr()) };
        assert!(!srv.is_null());
        let base = server_addr(srv);

        let handle = std::thread::spawn(move || {
            reqwest::blocking::Client::new()
                .get(format!("{base}/empty"))
                .send()
                .unwrap()
        });

        // SAFETY: srv is valid.
        let req = unsafe { hew_http_server_recv(srv) };
        assert!(!req.is_null());

        let ct = c"text/plain";
        // SAFETY: req is valid; null body with zero length is allowed.
        let result = unsafe { hew_http_respond(req, 204, std::ptr::null(), 0, ct.as_ptr()) };
        assert_eq!(result, 0);

        let resp = handle.join().unwrap();
        assert_eq!(resp.status().as_u16(), 204);

        // SAFETY: req and srv are valid.
        unsafe { hew_http_request_free(req) };
        // SAFETY: srv was allocated by hew_http_server_new.
        unsafe { hew_http_server_close(srv) };
    }

    #[test]
    fn loopback_respond_stream_sends_chunks() {
        let addr = ManagedString::new("127.0.0.1:0");
        // SAFETY: addr is a live managed string.
        let srv = unsafe { hew_http_server_new(addr.as_ptr()) };
        assert!(!srv.is_null());
        let base = server_addr(srv);

        let handle = std::thread::spawn(move || {
            reqwest::blocking::Client::new()
                .get(format!("{base}/stream"))
                .send()
                .unwrap()
        });

        // SAFETY: srv is valid.
        let req = unsafe { hew_http_server_recv(srv) };
        assert!(!req.is_null());

        let ct = ManagedString::new("text/plain");
        // SAFETY: req and ct are valid.
        let sink = unsafe { hew_http_respond_stream(req, 200, ct.as_ptr()) };
        assert!(!sink.is_null(), "respond_stream should return a valid sink");

        // SAFETY: sink is a valid HewSink from into_sink_ptr.
        let sink_ref = unsafe { &mut *sink };
        sink_ref.write_item(b"chunk1");
        sink_ref.write_item(b"chunk2");
        sink_ref.close();

        let resp = handle.join().unwrap();
        assert_eq!(resp.status().as_u16(), 200);
        let body = resp.text().unwrap();
        assert_eq!(body, "chunk1chunk2");

        // SAFETY: sink was allocated by into_sink_ptr.
        drop(unsafe { Box::from_raw(sink) });

        // SAFETY: req and srv are valid.
        unsafe { hew_http_request_free(req) };
        // SAFETY: srv was allocated by hew_http_server_new.
        unsafe { hew_http_server_close(srv) };
    }

    #[test]
    fn server_close_cancels_streaming_responses_and_drains_threads() {
        let addr = ManagedString::new("127.0.0.1:0");
        // SAFETY: addr is a live managed string.
        let srv = unsafe { hew_http_server_new(addr.as_ptr()) };
        assert!(!srv.is_null());
        let tracker = {
            // SAFETY: srv is valid until hew_http_server_close consumes it below.
            let server = unsafe { &*srv };
            server.response_threads.clone()
        };
        let base = server_addr(srv);
        let (done_tx, done_rx) = mpsc::channel();

        let client = std::thread::spawn(move || {
            let result = reqwest::blocking::Client::new()
                .get(format!("{base}/stream-close"))
                .send()
                .unwrap();
            let body = result.text();
            done_tx
                .send(body)
                .expect("server-close test receiver must still be present");
        });

        // SAFETY: srv is valid.
        let req = unsafe { hew_http_server_recv(srv) };
        assert!(!req.is_null());

        let ct = ManagedString::new("text/plain");
        // SAFETY: req and ct are valid.
        let sink = unsafe { hew_http_respond_stream(req, 200, ct.as_ptr()) };
        assert!(!sink.is_null(), "respond_stream should return a valid sink");
        assert_eq!(
            tracker.active_response_count(),
            1,
            "streaming response thread should be tracked while active"
        );

        // SAFETY: req is valid after respond_stream consumes its inner request.
        unsafe { hew_http_request_free(req) };
        // SAFETY: srv was allocated by hew_http_server_new.
        unsafe { hew_http_server_close(srv) };

        // The stream never ends on its own, so a client that gets here saw
        // server close cancel it.
        let body_result = done_rx
            .recv()
            .expect("client should observe server-close cancellation");
        let body = body_result.expect("cancelled stream should still finish cleanly");
        assert_eq!(body, "");
        assert_eq!(
            tracker.active_response_count(),
            0,
            "all tracked streaming response threads must be gone after server drop"
        );

        // SAFETY: sink was allocated by into_sink_ptr.
        drop(unsafe { Box::from_raw(sink) });
        client.join().expect("client thread should not panic");
    }

    #[test]
    fn server_close_cancels_concurrent_streaming_responses_and_reaps_completed_threads() {
        const STREAM_COUNT: usize = 4;

        let addr = ManagedString::new("127.0.0.1:0");
        // SAFETY: addr is a live managed string.
        let srv = unsafe { hew_http_server_new(addr.as_ptr()) };
        assert!(!srv.is_null());
        let tracker = {
            // SAFETY: srv is valid until hew_http_server_close consumes it below.
            let server = unsafe { &*srv };
            server.response_threads.clone()
        };
        let base = server_addr(srv);

        let clients: Vec<_> = (0..STREAM_COUNT)
            .map(|idx| {
                let base = base.clone();
                std::thread::spawn(move || {
                    reqwest::blocking::Client::new()
                        .get(format!("{base}/stream-load/{idx}"))
                        .send()
                        .unwrap()
                        .text()
                        .unwrap()
                })
            })
            .collect();

        let mut sinks = Vec::with_capacity(STREAM_COUNT);
        for _ in 0..STREAM_COUNT {
            // SAFETY: srv is valid until hew_http_server_close consumes it below.
            let req = unsafe { hew_http_server_recv(srv) };
            assert!(!req.is_null());
            let ct = ManagedString::new("text/plain");
            // SAFETY: req and ct are valid.
            let sink = unsafe { hew_http_respond_stream(req, 200, ct.as_ptr()) };
            assert!(!sink.is_null(), "respond_stream should return a valid sink");
            sinks.push(sink);
            // SAFETY: req is valid after respond_stream consumes its inner request.
            unsafe { hew_http_request_free(req) };
        }

        // All response threads tracked.
        while tracker.active_response_count() != STREAM_COUNT {
            std::thread::sleep(Duration::from_millis(5));
        }
        assert_eq!(
            tracker.tracked_thread_count(),
            STREAM_COUNT,
            "all streaming response threads should be tracked before shutdown"
        );

        let completed_sink = sinks.pop().expect("one sink should be available");
        // SAFETY: completed_sink was allocated by into_sink_ptr.
        drop(unsafe { Box::from_raw(completed_sink) });

        // One stream completes before reap.
        while tracker.active_response_count() != STREAM_COUNT - 1 {
            std::thread::sleep(Duration::from_millis(5));
        }
        assert_eq!(
            tracker.tracked_thread_count(),
            STREAM_COUNT,
            "completed threads stay queued until reap_completed runs"
        );

        tracker.reap_completed();
        assert_eq!(
            tracker.tracked_thread_count(),
            STREAM_COUNT - 1,
            "reap_completed should remove finished response threads while others are still active"
        );

        // The streams never end on their own, so close returns only by
        // cancelling them.
        // SAFETY: srv was allocated by hew_http_server_new.
        unsafe { hew_http_server_close(srv) };

        // Remaining response threads cancel.
        while tracker.active_response_count() != 0 {
            std::thread::sleep(Duration::from_millis(5));
        }
        assert_eq!(
            tracker.tracked_thread_count(),
            0,
            "cancel_and_join_all should drain the tracked thread list"
        );

        for sink in sinks {
            // SAFETY: sink was allocated by into_sink_ptr.
            drop(unsafe { Box::from_raw(sink) });
        }
        for client in clients {
            assert_eq!(client.join().unwrap(), "");
        }
    }

    #[test]
    fn server_close_detaches_hung_response_thread_after_timeout() {
        let addr = ManagedString::new("127.0.0.1:0");
        // SAFETY: addr is a live managed string.
        let srv = unsafe { hew_http_server_new(addr.as_ptr()) };
        assert!(!srv.is_null());
        let tracker = {
            // SAFETY: srv is valid until hew_http_server_close consumes it below.
            let server = unsafe { &*srv };
            server.response_threads.clone()
        };

        let release = Arc::new(AtomicBool::new(false));
        let release_for_thread = Arc::clone(&release);
        let active_count = Arc::clone(&tracker.active_count);
        let (done_tx, done_rx) = mpsc::channel();
        active_count.fetch_add(1, Ordering::AcqRel);
        let handle = std::thread::spawn(move || {
            struct ActiveCountGuard(Arc<AtomicUsize>);

            impl Drop for ActiveCountGuard {
                fn drop(&mut self) {
                    self.0.fetch_sub(1, Ordering::AcqRel);
                }
            }

            let _active_count = ActiveCountGuard(active_count);
            while !release_for_thread.load(Ordering::Acquire) {
                std::thread::park_timeout(Duration::from_millis(5));
            }
            let _ = done_tx.send(());
        });
        tracker.push_tracked_thread(TrackedResponseThread { done_rx, handle });

        // The response thread is held until release below, so close returns
        // only by detaching it after its join timeout.
        // SAFETY: srv was allocated by hew_http_server_new.
        unsafe { hew_http_server_close(srv) };
        assert_eq!(
            tracker.tracked_thread_count(),
            0,
            "detach path should empty the tracked thread list even when a thread outlives close"
        );
        assert_eq!(
            tracker.active_response_count(),
            1,
            "detached response thread should still be running immediately after close"
        );

        release.store(true, Ordering::Release);
        // The detached response thread exits after release.
        while tracker.active_response_count() != 0 {
            std::thread::sleep(Duration::from_millis(5));
        }
    }

    #[test]
    fn loopback_request_header_missing_returns_null() {
        let addr = ManagedString::new("127.0.0.1:0");
        // SAFETY: addr is a live managed string.
        let srv = unsafe { hew_http_server_new(addr.as_ptr()) };
        assert!(!srv.is_null());
        let base = server_addr(srv);

        let handle = std::thread::spawn(move || {
            reqwest::blocking::Client::new()
                .get(format!("{base}/hdr"))
                .send()
                .unwrap()
        });

        // SAFETY: srv is valid.
        let req = unsafe { hew_http_server_recv(srv) };
        assert!(!req.is_null());

        let name = ManagedString::new("X-Nonexistent");
        // SAFETY: req and name are valid.
        let val = unsafe { hew_http_request_header(req, name.as_ptr()) };
        assert!(val.is_null(), "missing header should return null");

        let text = ManagedString::new("ok");
        // SAFETY: req is valid; text is a live managed string.
        let _ = unsafe { hew_http_respond_text(req, 200, text.as_ptr()) };
        handle.join().unwrap();

        // SAFETY: req and srv are valid.
        unsafe { hew_http_request_free(req) };
        // SAFETY: srv was allocated by hew_http_server_new.
        unsafe { hew_http_server_close(srv) };
    }

    #[test]
    fn loopback_request_header_case_insensitive() {
        let addr = ManagedString::new("127.0.0.1:0");
        // SAFETY: addr is a live managed string.
        let srv = unsafe { hew_http_server_new(addr.as_ptr()) };
        assert!(!srv.is_null());
        let base = server_addr(srv);

        let handle = std::thread::spawn(move || {
            reqwest::blocking::Client::new()
                .get(format!("{base}/ci"))
                .header("X-My-Header", "found-it")
                .send()
                .unwrap()
        });

        // SAFETY: srv is valid.
        let req = unsafe { hew_http_server_recv(srv) };
        assert!(!req.is_null());

        let name = ManagedString::new("x-my-header");
        // SAFETY: req and name are valid.
        let val = unsafe { hew_http_request_header(req, name.as_ptr()) };
        assert!(!val.is_null());
        // SAFETY: val is an owned managed string.
        let s = unsafe { take_string(val) };
        assert_eq!(s, "found-it");

        let text = ManagedString::new("ok");
        // SAFETY: req is valid; text is a live managed string.
        let _ = unsafe { hew_http_respond_text(req, 200, text.as_ptr()) };
        handle.join().unwrap();

        // SAFETY: req and srv are valid.
        unsafe { hew_http_request_free(req) };
        // SAFETY: srv was allocated by hew_http_server_new.
        unsafe { hew_http_server_close(srv) };
    }

    #[test]
    fn loopback_empty_post_body() {
        let addr = ManagedString::new("127.0.0.1:0");
        // SAFETY: addr is a live managed string.
        let srv = unsafe { hew_http_server_new(addr.as_ptr()) };
        assert!(!srv.is_null());
        let base = server_addr(srv);

        let handle = std::thread::spawn(move || {
            reqwest::blocking::Client::new()
                .post(format!("{base}/empty"))
                .header("Content-Type", "text/plain")
                .body(b"" as &[u8])
                .send()
                .unwrap()
        });

        // SAFETY: srv is valid.
        let req = unsafe { hew_http_server_recv(srv) };
        assert!(!req.is_null());

        let mut out_len: usize = 99;
        // SAFETY: req and out_len are valid.
        let body_ptr = unsafe { hew_http_request_body(req, &raw mut out_len) };
        assert!(!body_ptr.is_null());
        assert_eq!(out_len, 0);
        // SAFETY: body_ptr came from the sized-block allocator.
        unsafe { hew_cabi::mem::buf_free(body_ptr.cast()) }; // CSTRING-FREE: sized-block (body_ptr = malloc_bytes)

        let text = ManagedString::new("ok");
        // SAFETY: req is valid; text is a live managed string.
        let _ = unsafe { hew_http_respond_text(req, 200, text.as_ptr()) };
        handle.join().unwrap();

        // SAFETY: req and srv are valid.
        unsafe { hew_http_request_free(req) };
        // SAFETY: srv was allocated by hew_http_server_new.
        unsafe { hew_http_server_close(srv) };
    }

    #[test]
    fn loopback_max_body_exceeded_returns_413() {
        let addr = ManagedString::new("127.0.0.1:0");
        // SAFETY: addr is a live managed string.
        let srv = unsafe { hew_http_server_new(addr.as_ptr()) };
        assert!(!srv.is_null());
        // SAFETY: srv is valid; 5 is a valid max body size.
        let result = unsafe { hew_http_server_set_max_body(srv, 5) };
        assert_eq!(result, 0);
        let base = server_addr(srv);

        let handle = std::thread::spawn(move || {
            reqwest::blocking::Client::new()
                .post(format!("{base}/big"))
                .header("Content-Type", "text/plain")
                .body(b"this body is longer than 5 bytes" as &[u8])
                .send()
        });

        // SAFETY: srv is valid.
        let req = unsafe { hew_http_server_recv(srv) };
        assert!(!req.is_null());

        let mut out_len: usize = 0;
        // SAFETY: req and out_len are valid.
        let body_ptr = unsafe { hew_http_request_body(req, &raw mut out_len) };
        assert!(body_ptr.is_null(), "oversized body should be rejected");
        // SAFETY: the error accessor transfers one managed string owner.
        let detail = unsafe { take_string(crate::http::client::hew_http_last_error()) };
        assert!(detail.contains("exceeds 5 bytes"), "{detail}");

        let client_result = handle.join().unwrap();
        assert_eq!(client_result.unwrap().status().as_u16(), 413);

        // SAFETY: req and srv are valid.
        unsafe { hew_http_request_free(req) };
        // SAFETY: srv was allocated by hew_http_server_new.
        unsafe { hew_http_server_close(srv) };
    }

    #[test]
    fn loopback_request_body_timeout_returns_408() {
        let addr = ManagedString::new("127.0.0.1:0");
        // SAFETY: addr is a live managed string.
        let srv = unsafe { hew_http_server_new(addr.as_ptr()) };
        assert!(!srv.is_null());
        // SAFETY: srv is valid; 100ms is a valid timeout.
        let result = unsafe { hew_http_server_set_request_timeout_ms(srv, 100) };
        assert_eq!(result, 0);
        let socket_addr = server_socket_addr(srv);

        // Hold the rest of the body until the server has observed the
        // deadline. This keeps the timeout outcome independent of when the
        // client thread is scheduled.
        let (release_tx, release_rx) = mpsc::channel();
        let handle = std::thread::spawn(move || {
            let mut stream = TcpStream::connect(socket_addr).unwrap();
            stream
                .write_all(
                    b"POST /slow HTTP/1.1\r\nHost: localhost\r\nContent-Length: 2048\r\n\r\nx",
                )
                .unwrap();
            release_rx
                .recv()
                .expect("server should finish the body read");
            let _ = stream.write_all(b"y");
            let _ = stream.shutdown(Shutdown::Write);

            let mut response = String::new();
            let _ = stream.read_to_string(&mut response);
            response
        });

        // SAFETY: srv is valid.
        let req = unsafe { hew_http_server_recv(srv) };
        assert!(!req.is_null());

        let mut out_len: usize = usize::MAX;
        // SAFETY: req and out_len are valid.
        let body_ptr = unsafe { hew_http_request_body(req, &raw mut out_len) };
        if !body_ptr.is_null() {
            // SAFETY: body_ptr came from the sized-block allocator.
            unsafe { hew_cabi::mem::buf_free(body_ptr.cast()) }; // CSTRING-FREE: sized-block (body_ptr = malloc_bytes)
            let text = ManagedString::new("late");
            // SAFETY: req is valid; text is a live managed string.
            let _ = unsafe { hew_http_respond_text(req, 200, text.as_ptr()) };
        }
        release_tx.send(()).expect("client should still be present");

        let response = handle.join().unwrap();
        assert!(body_ptr.is_null(), "timed out body should be rejected");
        // SAFETY: the error accessor transfers one managed string owner.
        let detail = unsafe { take_string(crate::http::client::hew_http_last_error()) };
        assert!(
            detail.contains("timed out") || detail.contains("deadline"),
            "{detail}"
        );
        assert!(
            response.starts_with("HTTP/1.1 408") || response.starts_with("HTTP/1.0 408"),
            "expected 408 response, got {response:?}"
        );
        assert!(response.contains("Request Timeout"));

        // SAFETY: req and srv are valid.
        unsafe { hew_http_request_free(req) };
        // SAFETY: srv was allocated by hew_http_server_new.
        unsafe { hew_http_server_close(srv) };
    }

    #[test]
    fn loopback_request_body_within_timeout_succeeds() {
        let addr = ManagedString::new("127.0.0.1:0");
        // SAFETY: addr is a live managed string.
        let srv = unsafe { hew_http_server_new(addr.as_ptr()) };
        assert!(!srv.is_null());
        // SAFETY: srv is valid; 250ms is a valid timeout.
        let result = unsafe { hew_http_server_set_request_timeout_ms(srv, 250) };
        assert_eq!(result, 0);
        let socket_addr = server_socket_addr(srv);
        let body = vec![b'a'; 2048];
        let (ready_tx, ready_rx) = mpsc::channel();

        let handle = std::thread::spawn(move || {
            let mut stream = TcpStream::connect(socket_addr).expect("connect to server");
            stream
                .write_all(b"POST /timely HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\nContent-Type: text/plain\r\nContent-Length: 2048\r\n\r\n")
                .expect("write request headers");
            stream.write_all(&body).expect("write complete body");
            ready_tx.send(()).expect("server should still be present");
            let mut response = String::new();
            stream.read_to_string(&mut response).expect("read response");
            response
        });

        // Start the server-side body deadline only after the complete body is
        // available. A scheduling delay cannot turn this positive case into a
        // timeout, and the separate stalled-body cases test expiry.
        ready_rx
            .recv()
            .expect("client should send the complete body");

        // SAFETY: srv is valid.
        let req = unsafe { hew_http_server_recv(srv) };
        assert!(!req.is_null());

        let mut out_len: usize = 0;
        // SAFETY: req and out_len are valid.
        let body_ptr = unsafe { hew_http_request_body(req, &raw mut out_len) };
        assert!(!body_ptr.is_null());
        assert_eq!(out_len, 2048);
        // SAFETY: body_ptr points to `out_len` bytes from the sized-block allocator.
        let body = unsafe { std::slice::from_raw_parts(body_ptr, out_len) };
        assert_eq!(body, vec![b'a'; 2048].as_slice());
        // SAFETY: body_ptr came from the sized-block allocator.
        unsafe { hew_cabi::mem::buf_free(body_ptr.cast()) }; // CSTRING-FREE: sized-block (body_ptr = malloc_bytes)

        let text = ManagedString::new("ok");
        // SAFETY: req is valid; text is a live managed string.
        let _ = unsafe { hew_http_respond_text(req, 200, text.as_ptr()) };

        let response = handle.join().unwrap();
        assert!(response.starts_with("HTTP/1.1 200") || response.starts_with("HTTP/1.0 200"));

        // SAFETY: req and srv are valid.
        unsafe { hew_http_request_free(req) };
        // SAFETY: srv was allocated by hew_http_server_new.
        unsafe { hew_http_server_close(srv) };
    }

    #[test]
    fn freeing_an_unanswered_request_returns_server_error() {
        let addr = ManagedString::new("127.0.0.1:0");
        // SAFETY: addr is a live managed string.
        let srv = unsafe { hew_http_server_new(addr.as_ptr()) };
        assert!(!srv.is_null());
        let base = server_addr(srv);

        let handle = std::thread::spawn(move || {
            reqwest::blocking::Client::new()
                .get(format!("{base}/dropped"))
                .send()
        });

        // SAFETY: srv is valid.
        let req = unsafe { hew_http_server_recv(srv) };
        assert!(!req.is_null());

        // SAFETY: req was allocated by hew_http_server_recv.
        unsafe { hew_http_request_free(req) };

        let response = handle
            .join()
            .unwrap()
            .expect("server completed the unanswered request");
        assert_eq!(response.status().as_u16(), 500);

        // SAFETY: srv was allocated by hew_http_server_new.
        unsafe { hew_http_server_close(srv) };
    }

    // -- Bridge function unit tests -----------------------------------

    #[test]
    fn body_string_null_request_returns_null() {
        let encoding = ManagedString::new("utf-8");
        // SAFETY: null request is the tested scenario.
        let result =
            unsafe { hew_http_request_body_string(std::ptr::null_mut(), encoding.as_ptr()) };
        assert!(result.is_null());
    }

    #[test]
    fn body_string_consumed_request_returns_null() {
        let mut req = HewHttpRequest {
            inner: None,
            max_body_size: MAX_BODY_SIZE,
            request_body_timeout: DEFAULT_REQUEST_BODY_TIMEOUT,
            response_threads: None,
        };
        let encoding = ManagedString::new("utf-8");
        // SAFETY: req is a valid local struct with inner = None.
        let result = unsafe { hew_http_request_body_string(&raw mut req, encoding.as_ptr()) };
        assert!(result.is_null());
    }

    #[test]
    fn body_string_null_encoding_accepted() {
        let mut req = HewHttpRequest {
            inner: None,
            max_body_size: MAX_BODY_SIZE,
            request_body_timeout: DEFAULT_REQUEST_BODY_TIMEOUT,
            response_threads: None,
        };
        // SAFETY: null encoding should not crash; consumed request returns null.
        let result = unsafe { hew_http_request_body_string(&raw mut req, std::ptr::null()) };
        assert!(result.is_null());
    }

    #[test]
    fn respond_bridge_null_request_returns_error() {
        let ct = ManagedString::new("text/plain");
        let body = ManagedString::new("hello");
        // SAFETY: null request is the tested scenario.
        let result = unsafe {
            hew_http_respond_bridge(std::ptr::null_mut(), 200, ct.as_ptr(), body.as_ptr())
        };
        assert_eq!(result, -1);
    }

    #[test]
    fn respond_bridge_consumed_request_returns_error() {
        let mut req = HewHttpRequest {
            inner: None,
            max_body_size: MAX_BODY_SIZE,
            request_body_timeout: DEFAULT_REQUEST_BODY_TIMEOUT,
            response_threads: None,
        };
        let ct = ManagedString::new("text/plain");
        let body = ManagedString::new("hello");
        // SAFETY: req is valid with inner = None; all C strings are valid.
        let result =
            unsafe { hew_http_respond_bridge(&raw mut req, 200, ct.as_ptr(), body.as_ptr()) };
        assert_eq!(result, -1);
    }

    #[test]
    fn respond_bridge_null_body_accepted() {
        let mut req = HewHttpRequest {
            inner: None,
            max_body_size: MAX_BODY_SIZE,
            request_body_timeout: DEFAULT_REQUEST_BODY_TIMEOUT,
            response_threads: None,
        };
        let ct = ManagedString::new("text/plain");
        // SAFETY: null body is valid (empty response); consumed request returns -1.
        let result =
            unsafe { hew_http_respond_bridge(&raw mut req, 200, ct.as_ptr(), std::ptr::null()) };
        assert_eq!(result, -1);
    }

    #[test]
    fn respond_bridge_null_content_type_accepted() {
        let mut req = HewHttpRequest {
            inner: None,
            max_body_size: MAX_BODY_SIZE,
            request_body_timeout: DEFAULT_REQUEST_BODY_TIMEOUT,
            response_threads: None,
        };
        let body = ManagedString::new("hello");
        // SAFETY: null content_type is valid; consumed request returns -1.
        let result =
            unsafe { hew_http_respond_bridge(&raw mut req, 200, std::ptr::null(), body.as_ptr()) };
        assert_eq!(result, -1);
    }

    // -- Bridge function loopback integration tests -------------------

    #[test]
    fn loopback_body_string_reads_post() {
        let addr = ManagedString::new("127.0.0.1:0");
        // SAFETY: addr is a live managed string.
        let srv = unsafe { hew_http_server_new(addr.as_ptr()) };
        assert!(!srv.is_null());
        let base = server_addr(srv);

        let handle = std::thread::spawn(move || {
            reqwest::blocking::Client::new()
                .post(format!("{base}/body-string"))
                .header("Content-Type", "text/plain")
                .body(b"hello bridge" as &[u8])
                .send()
                .unwrap()
        });

        // SAFETY: srv is valid.
        let req = unsafe { hew_http_server_recv(srv) };
        assert!(!req.is_null());

        let encoding = ManagedString::new("utf-8");
        // SAFETY: req is valid; encoding is a live managed string.
        let body_string = unsafe { hew_http_request_body_string(req, encoding.as_ptr()) };
        // SAFETY: body_string is an owned managed string.
        let body = unsafe { take_string(body_string) };
        assert_eq!(body, "hello bridge");

        let text = ManagedString::new("ok");
        // SAFETY: req is valid; text is a live managed string.
        let result = unsafe { hew_http_respond_text(req, 200, text.as_ptr()) };
        assert_eq!(result, 0);

        let resp = handle.join().unwrap();
        assert_eq!(resp.status().as_u16(), 200);

        // SAFETY: req was already responded to.
        unsafe { hew_http_request_free(req) };
        // SAFETY: srv was allocated by hew_http_server_new.
        unsafe { hew_http_server_close(srv) };
    }

    #[test]
    fn loopback_body_string_empty_body() {
        let addr = ManagedString::new("127.0.0.1:0");
        // SAFETY: addr is a live managed string.
        let srv = unsafe { hew_http_server_new(addr.as_ptr()) };
        assert!(!srv.is_null());
        let base = server_addr(srv);

        let handle = std::thread::spawn(move || {
            reqwest::blocking::Client::new()
                .post(format!("{base}/body-string-empty"))
                .header("Content-Type", "text/plain")
                .body(b"" as &[u8])
                .send()
                .unwrap()
        });

        // SAFETY: srv is valid.
        let req = unsafe { hew_http_server_recv(srv) };
        assert!(!req.is_null());

        let encoding = ManagedString::new("utf-8");
        // SAFETY: req is valid; encoding is a live managed string.
        let body_string = unsafe { hew_http_request_body_string(req, encoding.as_ptr()) };
        // SAFETY: body_string is an owned managed string.
        let body = unsafe { take_string(body_string) };
        assert_eq!(body, "");

        let text = ManagedString::new("ok");
        // SAFETY: req is valid; text is a live managed string.
        let result = unsafe { hew_http_respond_text(req, 200, text.as_ptr()) };
        assert_eq!(result, 0);

        let resp = handle.join().unwrap();
        assert_eq!(resp.status().as_u16(), 200);

        // SAFETY: req was already responded to.
        unsafe { hew_http_request_free(req) };
        // SAFETY: srv was allocated by hew_http_server_new.
        unsafe { hew_http_server_close(srv) };
    }

    #[test]
    fn loopback_respond_bridge_full_response() {
        let addr = ManagedString::new("127.0.0.1:0");
        // SAFETY: addr is a live managed string.
        let srv = unsafe { hew_http_server_new(addr.as_ptr()) };
        assert!(!srv.is_null());
        let base = server_addr(srv);

        let handle = std::thread::spawn(move || {
            reqwest::blocking::Client::new()
                .get(format!("{base}/bridge-respond"))
                .send()
                .unwrap()
        });

        // SAFETY: srv is valid.
        let req = unsafe { hew_http_server_recv(srv) };
        assert!(!req.is_null());

        let ct = ManagedString::new("text/html");
        let body = ManagedString::new("<h1>café\0雪</h1>");
        // SAFETY: req, ct, and body are all valid.
        let result = unsafe { hew_http_respond_bridge(req, 200, ct.as_ptr(), body.as_ptr()) };
        assert_eq!(result, 0);

        let resp = handle.join().unwrap();
        assert_eq!(resp.status().as_u16(), 200);
        let ct_header = resp
            .headers()
            .get("Content-Type")
            .unwrap()
            .to_str()
            .unwrap()
            .to_string();
        assert_eq!(ct_header, "text/html");
        let resp_body = resp.text().unwrap();
        assert_eq!(resp_body, "<h1>café\0雪</h1>");

        // SAFETY: req was already responded to.
        unsafe { hew_http_request_free(req) };
        // SAFETY: srv was allocated by hew_http_server_new.
        unsafe { hew_http_server_close(srv) };
    }

    #[test]
    fn loopback_respond_bridge_null_body_sends_empty() {
        let addr = ManagedString::new("127.0.0.1:0");
        // SAFETY: addr is a live managed string.
        let srv = unsafe { hew_http_server_new(addr.as_ptr()) };
        assert!(!srv.is_null());
        let base = server_addr(srv);

        let handle = std::thread::spawn(move || {
            reqwest::blocking::Client::new()
                .get(format!("{base}/bridge-empty"))
                .send()
                .unwrap()
        });

        // SAFETY: srv is valid.
        let req = unsafe { hew_http_server_recv(srv) };
        assert!(!req.is_null());

        let ct = ManagedString::new("text/plain");
        // SAFETY: req and ct are valid; null body means empty response.
        let result = unsafe { hew_http_respond_bridge(req, 204, ct.as_ptr(), std::ptr::null()) };
        assert_eq!(result, 0);

        let resp = handle.join().unwrap();
        assert_eq!(resp.status().as_u16(), 204);

        // SAFETY: req was already responded to.
        unsafe { hew_http_request_free(req) };
        // SAFETY: srv was allocated by hew_http_server_new.
        unsafe { hew_http_server_close(srv) };
    }

    // -- DeadlineReader unit tests ------------------------------------

    /// `Read` impl that returns `WouldBlock` for every call until cancelled
    /// (then returns `Ok(0)` to signal EOF). Used to drive the trickle-poll
    /// path of `DeadlineReader` without involving sockets.
    struct WouldBlockReader {
        cancel: Arc<AtomicBool>,
    }

    impl Read for WouldBlockReader {
        fn read(&mut self, _buf: &mut [u8]) -> io::Result<usize> {
            if self.cancel.load(Ordering::Acquire) {
                return Ok(0);
            }
            Err(io::Error::new(io::ErrorKind::WouldBlock, "no data yet"))
        }
    }

    #[test]
    fn deadline_reader_returns_timed_out_when_inner_keeps_blocking() {
        // The deadline check runs before each inner `read`, so a reader that
        // returns `WouldBlock` (the trickle case) lets `DeadlineReader` fire
        // its deadline reliably.
        let cancel = Arc::new(AtomicBool::new(false));
        let inner = WouldBlockReader {
            cancel: Arc::clone(&cancel),
        };
        let started = Instant::now();
        let mut reader = DeadlineReader::new(inner, Duration::from_millis(100));
        let mut buf = [0u8; 16];
        // Loop because the WouldBlock errors propagate; we want to see TimedOut
        // eventually within the deadline.
        let result = loop {
            match reader.read(&mut buf) {
                Err(err) if err.kind() == io::ErrorKind::TimedOut => break Err(err),
                Err(_) => {}
                Ok(n) => break Ok(n),
            }
        };
        let elapsed = started.elapsed();
        let err = result.expect_err("DeadlineReader should return an error");
        assert_eq!(err.kind(), io::ErrorKind::TimedOut);
        // One-sided: the deadline must not fire early. How late it fires on a
        // loaded host is not this test's subject; a reader that never fires
        // hangs, and the test runner's timeout reports that.
        assert!(
            elapsed >= Duration::from_millis(100),
            "deadline fired before the configured timeout, got {elapsed:?}"
        );
        cancel.store(true, Ordering::Release);
    }

    #[test]
    fn deadline_reader_passes_through_when_data_arrives() {
        // A reader that immediately returns data should yield `Ok(n)` and not
        // be misclassified as a timeout.
        let inner: &[u8] = b"hello";
        let mut reader = DeadlineReader::new(inner, Duration::from_secs(1));
        let mut buf = [0u8; 8];
        let n = reader.read(&mut buf).expect("inner read should succeed");
        assert_eq!(n, 5);
        assert_eq!(&buf[..5], b"hello");
    }

    // -- Full-stall and slow-reader integration tests -----------------

    #[test]
    fn loopback_request_body_full_stall_returns_within_deadline() {
        // Regression for #1480: a peer that sends complete headers but zero
        // body bytes must not park the request-handling thread indefinitely.
        let addr = ManagedString::new("127.0.0.1:0");
        // SAFETY: addr is a live managed string.
        let srv = unsafe { hew_http_server_new(addr.as_ptr()) };
        assert!(!srv.is_null());
        // SAFETY: srv is valid; 200ms is a valid timeout.
        let result = unsafe { hew_http_server_set_request_timeout_ms(srv, 200) };
        assert_eq!(result, 0);
        let socket_addr = server_socket_addr(srv);

        let stall_done = Arc::new(AtomicBool::new(false));
        let stall_done_for_thread = Arc::clone(&stall_done);
        let handle = std::thread::spawn(move || {
            let mut stream = TcpStream::connect(socket_addr).unwrap();
            stream
                .set_read_timeout(Some(Duration::from_secs(2)))
                .unwrap();
            // Send headers announcing a 4096-byte body, then send zero body
            // bytes. Content-Length must exceed 1024 because tiny_http
            // eagerly buffers the body during header parsing for shorter
            // requests (which is its own header-parse-time stall — out of
            // scope for this fix). Above the threshold the body read is
            // deferred to `as_reader()`, which is where our worker bounds it.
            stream
                .write_all(
                    b"POST /stall HTTP/1.1\r\nHost: localhost\r\nContent-Length: 4096\r\n\r\n",
                )
                .unwrap();
            // Do not send any body bytes; just hold the connection open until
            // the test releases us.
            while !stall_done_for_thread.load(Ordering::Acquire) {
                std::thread::sleep(Duration::from_millis(10));
            }
            let _ = stream.shutdown(Shutdown::Both);
        });

        // SAFETY: srv is valid.
        let req = unsafe { hew_http_server_recv(srv) };
        assert!(!req.is_null());

        let mut out_len: usize = usize::MAX;
        // The peer stalls until the test ends, so only the outer deadline
        // can end this read.
        // SAFETY: req and out_len are valid.
        let body_ptr = unsafe { hew_http_request_body(req, &raw mut out_len) };

        assert!(
            body_ptr.is_null(),
            "full-stall body read should return null"
        );

        stall_done.store(true, Ordering::Release);
        let _ = handle.join();

        // SAFETY: req and srv are valid.
        unsafe { hew_http_request_free(req) };
        // SAFETY: srv was allocated by hew_http_server_new.
        unsafe { hew_http_server_close(srv) };
    }

    #[test]
    fn loopback_slow_reader_408_does_not_block_server_close() {
        // Regression for #1481: a peer that triggers the trickle deadline
        // (some bytes arrive, then it stalls) and then refuses to drain its
        // receive buffer must not park the server beyond the 2s join window.

        let addr = ManagedString::new("127.0.0.1:0");
        // SAFETY: addr is a live managed string.
        let srv = unsafe { hew_http_server_new(addr.as_ptr()) };
        assert!(!srv.is_null());
        // SAFETY: srv is valid; 100ms is a valid timeout.
        let result = unsafe { hew_http_server_set_request_timeout_ms(srv, 100) };
        assert_eq!(result, 0);
        let socket_addr = server_socket_addr(srv);

        let release = Arc::new(AtomicBool::new(false));
        let release_for_thread = Arc::clone(&release);
        let client_handle = std::thread::spawn(move || {
            let mut stream = TcpStream::connect(socket_addr).unwrap();
            // Announce a body but only ever send one byte. Critically, the
            // peer never reads from the socket; if the server's 408 write is
            // not bounded, it will park on a full kernel send buffer.
            stream
                .write_all(
                    b"POST /slow-reader HTTP/1.1\r\nHost: localhost\r\nContent-Length: 4096\r\n\r\nx",
                )
                .unwrap();
            // Hold the connection until the test ends.
            while !release_for_thread.load(Ordering::Acquire) {
                std::thread::sleep(Duration::from_millis(10));
            }
            let _ = stream.shutdown(Shutdown::Both);
        });

        // SAFETY: srv is valid.
        let req = unsafe { hew_http_server_recv(srv) };
        assert!(!req.is_null());

        let mut out_len: usize = usize::MAX;
        // SAFETY: req and out_len are valid.
        let body_ptr = unsafe { hew_http_request_body(req, &raw mut out_len) };
        assert!(
            body_ptr.is_null(),
            "trickle-deadline body read should return null"
        );

        // The body-read worker is still alive trying to send the 408 to a
        // peer that never reads until the test ends. Closing the server must
        // still return, because the cancel + join machinery backstops the
        // stuck write.
        // SAFETY: srv was allocated by hew_http_server_new and req is the
        // only outstanding handle for this server.
        unsafe { hew_http_request_free(req) };
        // SAFETY: srv was allocated by hew_http_server_new.
        unsafe { hew_http_server_close(srv) };

        release.store(true, Ordering::Release);
        let _ = client_handle.join();
    }
}
