//! Hew runtime: HTTP server.
//!
//! Connections live on the HTTP event loop; a program's waits for a request,
//! for a request's body and for a response to be written suspend their task.
//! A request and its response belong to the program from the accept on, so
//! closing the server ends neither.
//!
//! A client has a 30s deadline by default to send each request head, and the
//! same again for its body, so idle and trickle-feed clients cannot hold the
//! server. Use [`hew_http_server_set_request_timeout_ms`] to tune it. A server
//! serves at most [`MAX_CONNECTIONS`] clients at once. The default listener
//! leaves further clients in the backlog. Explicit limits reject excess clients.

use super::headers_vec::{string_pair_elem_layout, HewStringPair};
use super::runtime::record_failure;
use crate::bind_addr::normalize_bind_addr;
use crate::network_runtime::runtime;
use bytes::Bytes;
use connection::{plain_response, Body, Content, Outgoing, Wire};
use hew_cabi::sink::{set_last_error, HewSink};
use hew_cabi::string::{
    string_as_bytes, string_as_str, string_from_str, string_from_utf8, string_release, HewString,
};
use hew_cabi::vec::HewVec;
use hew_runtime::async_io::library::{
    self, start_operation, take_library_result, LibraryOperation, OperationKind,
};
use hew_runtime::async_io::HewAsyncIo;
use hew_runtime::stream::library::content_sink;
use hew_runtime::wake::HewWaker;
use http_body::Body as _;
use hyper::body::Incoming;
use hyper::header::HeaderValue;
use hyper::{Request, Response, StatusCode};
use std::collections::VecDeque;
use std::ffi::c_void;
use std::io;
use std::net::SocketAddr;
use std::pin::Pin;
use std::sync::atomic::{AtomicI64, Ordering};
use std::sync::{mpsc, Arc, Mutex, MutexGuard, PoisonError};
use std::time::Duration;
use tokio::sync::{oneshot, watch, Notify};
use tokio::time::Instant;

mod connection;

fn set_listen_error(errno: i64, detail: String) {
    crate::http::client::set_http_last_error_with_errno(errno, detail);
}

fn clear_listen_error() {
    crate::http::client::clear_http_last_error();
}

/// Return the errno of this actor's most recent failed HTTP server call, or 0
/// when it failed without one or succeeded.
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
/// handle.
///
/// # Safety
///
/// `srv` must be null or a pointer returned by [`hew_http_server_new`].
#[no_mangle]
pub unsafe extern "C" fn hew_http_server_port(srv: *const HewHttpServer) -> i32 {
    // SAFETY: non-null `srv` is valid per the caller contract.
    unsafe { srv.as_ref() }.map_or(-1, |server| i32::from(server.address.port()))
}

const MAX_BODY_SIZE: i64 = 10 * 1024 * 1024;
const DEFAULT_REQUEST_BODY_TIMEOUT_MS: i64 = 30_000;
/// Client connections one server serves at once.
const MAX_CONNECTIONS: usize = 1024;

#[derive(Clone, Copy)]
struct Limits {
    max_connections: usize,
    request_timeout_ms: i64,
    max_connection_age: Option<Duration>,
}

/// Opaque HTTP server handle.
pub struct HewHttpServer {
    queue: Arc<Queue>,
    address: SocketAddr,
    _observer: library::CloseObserver,
    /// Disconnected once the listener has released its address.
    listener: Mutex<mpsc::Receiver<()>>,
}

impl std::fmt::Debug for HewHttpServer {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("HewHttpServer").finish_non_exhaustive()
    }
}

impl HewHttpServer {
    fn stop_accepting(&self) {
        self.queue.close();
        let listener = self.listener.lock().unwrap_or_else(PoisonError::into_inner);
        let _ = listener.recv();
    }
}

impl Drop for HewHttpServer {
    fn drop(&mut self) {
        self.stop_accepting();
    }
}

/// Incoming HTTP request handle.
pub struct HewHttpRequest {
    inner: Option<Arc<Inner>>,
    max_body_size: usize,
    request_body_timeout: Duration,
}

impl std::fmt::Debug for HewHttpRequest {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("HewHttpRequest").finish_non_exhaustive()
    }
}

/// A request that awaits its response.
struct Inner {
    method: String,
    target: String,
    headers: Vec<(String, String)>,
    /// Held by a body read in progress.
    exchange: tokio::sync::Mutex<Option<Exchange>>,
    /// The part of the body no read has returned yet.
    read: Mutex<Vec<u8>>,
    wire: Arc<Wire>,
}

impl Inner {
    fn read(&self) -> MutexGuard<'_, Vec<u8>> {
        self.read.lock().unwrap_or_else(PoisonError::into_inner)
    }
}

struct Exchange {
    body: RequestBody,
    response: oneshot::Sender<Response<Body>>,
}

impl HewHttpRequest {
    /// A request a client sent. Its headers are text.
    fn received(
        request: Request<Incoming>,
        headers: Vec<(String, String)>,
        response: oneshot::Sender<Response<Body>>,
        wire: Arc<Wire>,
    ) -> Self {
        let uri = request.uri();
        let target = match (uri.scheme(), uri.path_and_query()) {
            (None, Some(target)) => target.to_string(),
            _ => uri.to_string(),
        };
        Self {
            inner: Some(Arc::new(Inner {
                method: request.method().to_string(),
                target,
                headers,
                exchange: tokio::sync::Mutex::new(Some(Exchange {
                    body: RequestBody {
                        incoming: Some(request.into_body()),
                        deadline: None,
                    },
                    response,
                })),
                read: Mutex::default(),
                wire,
            })),
            max_body_size: 0,
            request_body_timeout: Duration::ZERO,
        }
    }

    fn header(&self, name: &str) -> Option<&str> {
        self.inner
            .as_ref()?
            .headers
            .iter()
            .find(|(field, _)| field.eq_ignore_ascii_case(name))
            .map(|(_, value)| value.as_str())
    }
}

// ---------------------------------------------------------------------------
// Accepted requests
// ---------------------------------------------------------------------------

enum Arrival {
    Request(Box<HewHttpRequest>),
    /// The listener failed, and asks again once an accept has reported it.
    Failed {
        error: io::Error,
        _reported: oneshot::Sender<()>,
    },
}

impl Arrival {
    fn wire(&self) -> Option<&Arc<Wire>> {
        match self {
            Self::Request(request) => Some(&request.inner.as_ref()?.wire),
            Self::Failed { .. } => None,
        }
    }
}

/// Requests that wait for an accept, and accepts that wait for a request.
struct Queue {
    state: Mutex<QueueState>,
    max_body_size: AtomicI64,
    request_body_timeout_ms: AtomicI64,
    stopped: watch::Sender<()>,
    // Connections retain the queue. Releasing the server must not force them closed.
    cancelled: watch::Sender<()>,
}

#[derive(Default)]
struct QueueState {
    arrived: VecDeque<Arrival>,
    accepts: VecDeque<LibraryOperation<Accepted>>,
    closed: bool,
}

impl Queue {
    fn state(&self) -> MutexGuard<'_, QueueState> {
        self.state.lock().unwrap_or_else(PoisonError::into_inner)
    }

    /// The deadline a client has to send a request head, and then its body.
    fn request_timeout(&self) -> Duration {
        Duration::from_millis(
            u64::try_from(self.request_body_timeout_ms.load(Ordering::Relaxed)).unwrap_or(0),
        )
    }

    fn discard(&self, wire: &Arc<Wire>) {
        self.state().arrived.retain(|arrival| {
            !arrival
                .wire()
                .is_some_and(|current| Arc::ptr_eq(current, wire))
        });
    }

    fn push(self: &Arc<Self>, arrival: Arrival) {
        self.admit(arrival, false);
    }

    /// Give `arrival` to a waiting accept, or keep it for the next one, ahead
    /// of the others if it was already given once.
    fn admit(self: &Arc<Self>, arrival: Arrival, first: bool) {
        let accept = {
            let mut state = self.state();
            if state.closed
                || library::listeners_closed()
                || (first && arrival.wire().is_some_and(|wire| wire.aborted()))
            {
                return;
            }
            state.accepts.retain(LibraryOperation::is_pending);
            match state.accepts.pop_front() {
                Some(accept) => accept,
                None if first => return state.arrived.push_front(arrival),
                None => return state.arrived.push_back(arrival),
            }
        };
        accept.complete(Accepted {
            arrival: Some(arrival),
            queue: Arc::clone(self),
        });
    }

    fn accept(self: &Arc<Self>, accept: &LibraryOperation<Accepted>) {
        let arrival = {
            let mut state = self.state();
            if state.closed {
                drop(state);
                accept.complete(Accepted {
                    arrival: None,
                    queue: Arc::clone(self),
                });
                return;
            }
            let arrival = state.arrived.pop_front();
            if arrival.is_none() {
                state.accepts.push_back(accept.clone());
            }
            arrival
        };
        if arrival.is_some() {
            accept.complete(Accepted {
                arrival,
                queue: Arc::clone(self),
            });
            return;
        }
        let queue = Arc::downgrade(self);
        accept.on_interrupt(move |_| {
            if let Some(queue) = queue.upgrade() {
                queue.state().accepts.retain(LibraryOperation::is_pending);
            }
        });
    }

    fn close(self: &Arc<Self>) {
        let state = {
            let mut state = self.state();
            if state.closed {
                return;
            }
            std::mem::replace(
                &mut *state,
                QueueState {
                    closed: true,
                    ..QueueState::default()
                },
            )
        };
        self.stopped.send_replace(());
        for accept in state.accepts {
            accept.complete(Accepted {
                arrival: None,
                queue: Arc::clone(self),
            });
        }
    }

    fn is_closed(&self) -> bool {
        self.state().closed || library::listeners_closed()
    }
}

/// What an accept returns. One that its caller gave up on goes back.
struct Accepted {
    arrival: Option<Arrival>,
    queue: Arc<Queue>,
}

impl Drop for Accepted {
    fn drop(&mut self) {
        if let Some(arrival) = self.arrival.take() {
            self.queue.admit(arrival, true);
        }
    }
}

/// Keep the close acknowledgement with the socket from before the first poll.
/// Fields drop in declaration order, so the receiver observes disconnection
/// only after shutdown and release of the listener's own descriptor.
struct Listener {
    socket: tokio::net::TcpListener,
    _closed: mpsc::Sender<()>,
}

impl Drop for Listener {
    fn drop(&mut self) {
        // A forked child may still hold a descriptor for this socket.
        library::stop_listening(&self.socket);
    }
}

/// How long to wait for room after the system refused another connection.
const SHORTAGE_RETRY: Duration = Duration::from_millis(100);

/// How often a lasting shortage is reported.
const SHORTAGE_REPORT_INTERVAL: Duration = Duration::from_mins(1);

/// Whether the process or the system has run out of descriptors or memory for
/// another connection. The listener itself still works.
fn is_shortage(error: &io::Error) -> bool {
    #[cfg(unix)]
    let shortages = [libc::EMFILE, libc::ENFILE, libc::ENOBUFS, libc::ENOMEM];
    #[cfg(windows)]
    let shortages = {
        use windows_sys::Win32::Networking::WinSock::{WSAEMFILE, WSAENOBUFS};
        [WSAEMFILE, WSAENOBUFS]
    };
    error
        .raw_os_error()
        .is_some_and(|code| shortages.contains(&code))
}

async fn admit(
    listener: &tokio::net::TcpListener,
    queue: &Arc<Queue>,
    mut open: watch::Receiver<()>,
    limits: Option<Limits>,
) {
    let cap = limits.map_or(MAX_CONNECTIONS, |limits| limits.max_connections);
    let connections = Arc::new(tokio::sync::Semaphore::new(cap));
    let mut shortage_reported: Option<Instant> = None;
    loop {
        // The default listener waits for room before accepting. A configured
        // listener takes a socket first so it can reject excess clients promptly.
        let reserved = if limits.is_none() {
            tokio::select! {
                biased;
                _ = open.changed() => return,
                permit = Arc::clone(&connections).acquire_owned() => permit.ok(),
            }
        } else {
            None
        };
        let accepted = tokio::select! {
            biased;
            _ = open.changed() => return,
            accepted = listener.accept() => accepted,
        };
        match accepted {
            Ok((stream, _)) => {
                let Some(permit) =
                    reserved.or_else(|| Arc::clone(&connections).try_acquire_owned().ok())
                else {
                    continue;
                };
                let expires = limits
                    .and_then(|limits| limits.max_connection_age)
                    .map(|age| Instant::now() + age);
                let cancelled = queue.cancelled.subscribe();
                let (queue, open) = (Arc::clone(queue), open.clone());
                tokio::spawn(async move {
                    connection::serve(stream, queue, open, cancelled, expires).await;
                    drop(permit);
                });
            }
            // The client left before it was admitted.
            Err(error) if error.kind() == io::ErrorKind::ConnectionAborted => {}
            // Connections close and give the process room again, so a busy
            // server waits instead of failing its accept loop.
            Err(error) if is_shortage(&error) => {
                let now = Instant::now();
                if shortage_reported.is_none_or(|last| now - last >= SHORTAGE_REPORT_INTERVAL) {
                    shortage_reported = Some(now);
                    eprintln!(
                        "hew: the HTTP server cannot take another connection yet: {error}; \
                         new clients wait until others close."
                    );
                }
                tokio::select! {
                    () = tokio::time::sleep(SHORTAGE_RETRY) => {}
                    _ = open.changed() => return,
                }
            }
            Err(error) => {
                let (reported, taken) = oneshot::channel();
                queue.push(Arrival::Failed {
                    error,
                    _reported: reported,
                });
                tokio::select! {
                    _ = taken => {}
                    _ = open.changed() => return,
                }
            }
        }
    }
}

// ---------------------------------------------------------------------------
// Request bodies
// ---------------------------------------------------------------------------

struct RequestBody {
    /// `None` once all of it was read.
    incoming: Option<Incoming>,
    /// Set by the first read: a client has this long for the whole body.
    deadline: Option<Instant>,
}

enum BodyError {
    TooLarge,
    TimedOut,
    Failed(hyper::Error),
}

impl RequestBody {
    /// Read to the end into `inner`, where it stays until a read returns it.
    async fn read(
        &mut self,
        inner: &Inner,
        limit: usize,
        timeout: Duration,
    ) -> Result<(), BodyError> {
        let deadline = *self
            .deadline
            .get_or_insert_with(|| Instant::now() + timeout);
        let Some(incoming) = &mut self.incoming else {
            return Ok(());
        };
        // Refuse a declared length before asking the client to send any of it.
        let declared = http_body::Body::size_hint(incoming).lower();
        let room = limit.saturating_sub(inner.read().len());
        if usize::try_from(declared).map_or(true, |declared| declared > room) {
            return Err(BodyError::TooLarge);
        }
        loop {
            let frame = std::future::poll_fn(|cx| Pin::new(&mut *incoming).poll_frame(cx));
            match tokio::time::timeout_at(deadline, frame).await {
                Err(_) => return Err(BodyError::TimedOut),
                Ok(None) => break,
                Ok(Some(Err(error))) => return Err(BodyError::Failed(error)),
                Ok(Some(Ok(frame))) => {
                    let mut read = inner.read();
                    if let Some(data) = frame.data_ref() {
                        read.extend_from_slice(data);
                    }
                    if read.len() > limit {
                        return Err(BodyError::TooLarge);
                    }
                }
            }
        }
        self.incoming = None;
        Ok(())
    }
}

/// A body read's answer: the request that holds the body, or why it has none.
enum ReadBody {
    Complete(Arc<Inner>),
    TimedOut,
    Failed(String),
}

async fn read_body(
    inner: Arc<Inner>,
    limit: usize,
    timeout: Duration,
    operation: LibraryOperation<ReadBody>,
) {
    if !operation.can_start() {
        return;
    }
    let interrupted = Arc::new(Notify::new());
    let notify = Arc::clone(&interrupted);
    operation.on_interrupt(move |_| notify.notify_one());
    let mut slot = tokio::select! {
        biased;
        () = interrupted.notified() => return,
        slot = inner.exchange.lock() => slot,
    };
    let Some(exchange) = slot.as_mut() else {
        drop(slot);
        operation.complete(ReadBody::Failed(
            "http.request.body: request is unavailable".to_owned(),
        ));
        return;
    };
    let outcome = tokio::select! {
        biased;
        () = interrupted.notified() => None,
        outcome = exchange.body.read(&inner, limit, timeout) => Some(outcome),
    };
    let error = match outcome {
        Some(Ok(())) if inner.wire.aborted() => {
            slot.take();
            drop(slot);
            operation.complete(ReadBody::Failed(
                "http.request.body: connection closed".to_owned(),
            ));
            return;
        }
        Some(Ok(())) => {
            drop(slot);
            operation.complete(ReadBody::Complete(inner));
            return;
        }
        // The request is as it was: a later read continues where this one was.
        None => return,
        Some(Err(error)) => error,
    };
    let exchange = slot.take().expect("the exchange this read holds");
    let (answer, (status, text)) = match error {
        BodyError::TooLarge => (
            ReadBody::Failed(format!("http.request.body: exceeds {limit} bytes")),
            (StatusCode::PAYLOAD_TOO_LARGE, "Payload Too Large"),
        ),
        BodyError::TimedOut => (
            ReadBody::TimedOut,
            (StatusCode::REQUEST_TIMEOUT, "Request Timeout"),
        ),
        // A client that ended its body early may still read the answer.
        BodyError::Failed(error) => (
            ReadBody::Failed(format!("http.request.body: {error}")),
            (StatusCode::BAD_REQUEST, "Bad Request"),
        ),
    };
    let wire = Arc::clone(&inner.wire);
    let _ = exchange
        .response
        .send(plain_response(status, text, Outgoing::Unwatched, wire));
    drop(slot);
    operation.complete(answer);
}

// ---------------------------------------------------------------------------
// Responses
// ---------------------------------------------------------------------------

/// A response's answer.
struct Responded(Result<(), String>);

/// Hand a response to the connection, once a body read in progress is over.
/// The request may already be refused, for its body.
async fn send_response(
    inner: Arc<Inner>,
    head: (StatusCode, Option<HeaderValue>),
    content: Content,
    outgoing: Outgoing,
) {
    let Some(exchange) = inner.exchange.lock().await.take() else {
        outgoing.complete(Err("http.respond: request already responded to".to_owned()));
        return;
    };
    if !outgoing.can_start() {
        outgoing.fail_timed_out();
        return;
    }
    let (status, content_type) = head;
    let body = Body::new(content, outgoing, Arc::clone(&inner.wire));
    let mut response = Response::new(body);
    *response.status_mut() = status;
    if let Some(value) = content_type {
        response
            .headers_mut()
            .insert(hyper::header::CONTENT_TYPE, value);
    }
    // A connection that is gone drops it, which settles it.
    let _ = exchange.response.send(response);
}

fn validate_http_status(status: i32) -> Option<StatusCode> {
    let status = u16::try_from(status).ok()?;
    if !(100..=599).contains(&status) {
        return None;
    }
    StatusCode::from_u16(status).ok()
}

/// The head of a response, or why it cannot be sent.
///
/// # Safety
/// `content_type` is null or a live managed string.
unsafe fn response_head(
    status: i32,
    content_type: *const HewString,
) -> Result<(StatusCode, Option<HeaderValue>), String> {
    let status_code = validate_http_status(status)
        .ok_or_else(|| format!("invalid HTTP response status {status}: expected 100..=599"))?;
    // SAFETY: the caller lends the string.
    let content_type = unsafe { string_as_str(content_type) };
    Ok((status_code, content_type_header(content_type)?))
}

fn content_type_header(value: &str) -> Result<Option<HeaderValue>, String> {
    if value.contains('\0') {
        return Err("invalid Content-Type: value contains NUL".to_owned());
    }
    if value.is_empty() {
        return Ok(None);
    }
    if !value.bytes().all(|byte| (b' '..0x7f).contains(&byte)) {
        return Err("invalid Content-Type: value contains forbidden bytes".to_owned());
    }
    HeaderValue::from_str(value)
        .map(Some)
        .map_err(|_| "invalid Content-Type: value contains forbidden bytes".to_owned())
}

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
    // SAFETY: the caller lends a live address for the call.
    unsafe { new_server(addr, None) }
}

/// Bind with an explicit admission limit and deadlines, in milliseconds.
/// A zero age disables the absolute connection deadline.
///
/// # Safety
///
/// `addr` must be a live managed string handle.
#[no_mangle]
pub unsafe extern "C" fn hew_http_server_new_with_limits(
    addr: *const HewString,
    max_connections: i64,
    request_timeout_ms: i64,
    max_connection_age_ms: i64,
) -> *mut HewHttpServer {
    let Some(cap) = usize::try_from(max_connections)
        .ok()
        .filter(|n| (1..=MAX_CONNECTIONS).contains(n))
    else {
        set_listen_error(
            -1,
            format!("http.listen_with: max_connections must be between 1 and {MAX_CONNECTIONS}"),
        );
        return std::ptr::null_mut();
    };
    if !valid_timeout(request_timeout_ms)
        || (max_connection_age_ms != 0 && !valid_timeout(max_connection_age_ms))
    {
        set_listen_error(
            -1,
            "http.listen_with: deadlines must be positive, representable durations".to_owned(),
        );
        return std::ptr::null_mut();
    }
    let limits = Limits {
        max_connections: cap,
        request_timeout_ms,
        max_connection_age: (max_connection_age_ms != 0)
            .then(|| Duration::from_millis(max_connection_age_ms.unsigned_abs())),
    };
    // SAFETY: the caller lends a live address for the call.
    unsafe { new_server(addr, Some(limits)) }
}

fn valid_timeout(ms: i64) -> bool {
    ms > 0
        && ms.checked_mul(1_000_000).is_some()
        && Instant::now()
            .checked_add(Duration::from_millis(ms.unsigned_abs()))
            .is_some()
}

unsafe fn new_server(addr: *const HewString, limits: Option<Limits>) -> *mut HewHttpServer {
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
    match bind(normalize_bind_addr(addr_str).as_ref(), limits) {
        Ok(server) => {
            clear_listen_error();
            Box::into_raw(Box::new(server))
        }
        Err(err) => {
            set_listen_error(
                io_errno_of(&err),
                format!("http.listen: cannot bind `{addr_str}`: {err}"),
            );
            std::ptr::null_mut()
        }
    }
}

fn bind(addr: &str, limits: Option<Limits>) -> io::Result<HewHttpServer> {
    serve(std::net::TcpListener::bind(addr)?, runtime()?, limits)
}

fn serve(
    listener: std::net::TcpListener,
    runtime: &tokio::runtime::Runtime,
    limits: Option<Limits>,
) -> io::Result<HewHttpServer> {
    listener.set_nonblocking(true)?;
    let address = listener.local_addr()?;
    let listener = {
        let _entered = runtime.enter();
        tokio::net::TcpListener::from_std(listener)?
    };
    let (stopped, open) = watch::channel(());
    let queue = Arc::new(Queue {
        state: Mutex::default(),
        max_body_size: AtomicI64::new(MAX_BODY_SIZE),
        request_body_timeout_ms: AtomicI64::new(
            limits.map_or(DEFAULT_REQUEST_BODY_TIMEOUT_MS, |limits| {
                limits.request_timeout_ms
            }),
        ),
        stopped,
        cancelled: watch::channel(()).0,
    });
    let (closing, closed) = mpsc::channel();
    let listener = Listener {
        socket: listener,
        _closed: closing,
    };
    let incoming = Arc::clone(&queue);
    runtime.spawn(async move {
        admit(&listener.socket, &incoming, open, limits).await;
    });
    let accepting = Arc::clone(&queue);
    Ok(HewHttpServer {
        queue,
        address,
        _observer: library::CloseObserver::new(move || accepting.close()),
        listener: Mutex::new(closed),
    })
}

/// The errno of a failed bind.
fn io_errno_of(err: &io::Error) -> i64 {
    match err.raw_os_error() {
        Some(errno) => i64::from(errno),
        // No syscall produced this error: the listener grammar was rejected
        // before bind, so the Hew surface must classify the failure as
        // InvalidArgument rather than Other(0).
        None if matches!(
            err.kind(),
            io::ErrorKind::InvalidInput | io::ErrorKind::InvalidData
        ) =>
        {
            -1
        }
        None => 0,
    }
}

/// Wait for the next request. A shutdown request stops the server admitting
/// any more and ends the wait.
///
/// # Safety
///
/// `srv` and `waker` are null or live borrowed handles during submission.
#[no_mangle]
pub unsafe extern "C" fn hew_async_http_server_recv(
    srv: *const HewHttpServer,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: the caller lends the handle until its shared queue is retained.
    let queue = unsafe { srv.as_ref() }.map(|server| Arc::clone(&server.queue));
    // SAFETY: the caller lends the descriptor; the operation retains the queue.
    unsafe {
        start_operation(waker, OperationKind::Listener, |accept| {
            if let Some(queue) = queue {
                queue.accept(&accept);
            }
        })
    }
}

/// Take the accepted request, or null with this actor's HTTP error set.
///
/// # Safety
///
/// `operation` is a live accept and `out` is writable pointer storage.
#[no_mangle]
pub unsafe extern "C" fn hew_async_http_take_request(
    operation: *const HewAsyncIo,
    out: *mut *mut HewHttpRequest,
) -> i32 {
    crate::http::client::clear_http_last_error();
    // SAFETY: the caller owns the matching operation and its output storage.
    unsafe {
        *out = std::ptr::null_mut();
        if let Some(mut accepted) = take_library_result::<Accepted>(operation) {
            match accepted.arrival.take() {
                Some(Arrival::Request(mut request)) => {
                    let queue = &accepted.queue;
                    request.max_body_size =
                        usize::try_from(queue.max_body_size.load(Ordering::Relaxed))
                            .unwrap_or(usize::MAX);
                    request.request_body_timeout = Duration::from_millis(
                        queue
                            .request_body_timeout_ms
                            .load(Ordering::Relaxed)
                            .unsigned_abs(),
                    );
                    *out = Box::into_raw(request);
                }
                Some(Arrival::Failed { error, .. }) => {
                    crate::http::client::set_http_last_error_with_errno(
                        io_errno_of(&error),
                        format!("http.accept: {error}"),
                    );
                }
                None => set_listen_error(
                    i64::from(library::CANCELLED_ERRNO),
                    library::refusal_message("http.accept"),
                ),
            }
            return 1;
        }
        i32::from(record_failure(operation, "http.accept").is_some())
    }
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
    request.header(name).is_some()
}

/// Set max request body size (in bytes) for future received requests.
///
/// Returns 0 on success, -1 on invalid input.
///
/// # Safety
///
/// `srv` must be a valid pointer to a [`HewHttpServer`] previously returned by
/// [`hew_http_server_new`].
pub unsafe extern "C" fn hew_http_server_set_max_body(
    srv: *mut HewHttpServer,
    max_bytes: i64,
) -> i32 {
    clear_listen_error();
    // SAFETY: srv is null or was allocated by hew_http_server_new.
    let Some(server) = (unsafe { srv.as_ref() }) else {
        set_listen_error(
            -1,
            "http.server.set_max_body: invalid server handle".to_owned(),
        );
        return -1;
    };
    if max_bytes <= 0 {
        set_listen_error(
            -1,
            format!("http.server.set_max_body: max_bytes {max_bytes} must be positive"),
        );
        return -1;
    }
    server
        .queue
        .max_body_size
        .store(max_bytes, Ordering::Relaxed);
    0
}

/// Set the per-request body read deadline (in milliseconds) for future
/// received requests.
///
/// Returns 0 on success, -1 on invalid input with this actor's HTTP error set.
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
    clear_listen_error();
    // SAFETY: srv is null or was allocated by hew_http_server_new.
    let Some(server) = (unsafe { srv.as_ref() }) else {
        set_listen_error(
            -1,
            "http.server.set_request_timeout: invalid server handle".to_owned(),
        );
        return -1;
    };
    if !valid_timeout(timeout_ms) {
        set_listen_error(
            -1,
            format!(
                "http.server.set_request_timeout: timeout {timeout_ms} ms must be a positive, representable duration"
            ),
        );
        return -1;
    }
    server
        .queue
        .request_body_timeout_ms
        .store(timeout_ms, Ordering::Relaxed);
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
    // SAFETY: req is null or was allocated by hew_async_http_take_request.
    match unsafe { req.as_ref() }.and_then(|request| request.inner.as_ref()) {
        Some(inner) => string_from_str(&inner.method),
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
    // SAFETY: req is null or was allocated by hew_async_http_take_request.
    match unsafe { req.as_ref() }.and_then(|request| request.inner.as_ref()) {
        Some(inner) => string_from_str(&inner.target),
        None => std::ptr::null_mut(),
    }
}

/// Read the request body to its end.
///
/// # Safety
///
/// `req` and `waker` are null or live borrowed handles during submission.
#[no_mangle]
pub unsafe extern "C" fn hew_async_http_request_body(
    req: *const HewHttpRequest,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: the descriptor and request remain live through admission.
    unsafe {
        start_operation(waker, OperationKind::Socket, |operation| {
            let read = req.as_ref().and_then(|request| {
                Some((
                    Arc::clone(request.inner.as_ref()?),
                    request.max_body_size,
                    request.request_body_timeout,
                    runtime().ok()?,
                ))
            });
            let Some((inner, limit, timeout, runtime)) = read else {
                operation.complete(ReadBody::Failed(
                    "http.request.body: request is unavailable".to_owned(),
                ));
                return;
            };
            runtime.spawn(read_body(inner, limit, timeout, operation));
        })
    }
}

/// Take the body as a managed string, or null with this actor's HTTP error set.
///
/// # Safety
///
/// `operation` is a live body read and `out` is writable pointer storage.
#[no_mangle]
pub unsafe extern "C" fn hew_async_http_take_body(
    operation: *const HewAsyncIo,
    out: *mut *mut HewString,
) -> i32 {
    crate::http::client::clear_http_last_error();
    // SAFETY: the caller owns the matching operation and its output storage.
    unsafe {
        *out = std::ptr::null_mut();
        if let Some(answer) = take_library_result::<ReadBody>(operation) {
            match answer {
                ReadBody::Complete(inner) => {
                    let body = std::mem::take(&mut *inner.read());
                    match string_from_utf8(&body) {
                        Ok(text) => *out = text,
                        Err(_) => crate::http::client::set_http_last_error(
                            "http.request.body: body is not valid UTF-8",
                        ),
                    }
                }
                ReadBody::TimedOut => crate::http::client::set_http_last_error_classified(
                    crate::http::client::HTTP_ERR_TIMED_OUT,
                    0,
                    i64::from(library::TIMED_OUT_ERRNO),
                    "http.request.body: request body read deadline exceeded",
                ),
                ReadBody::Failed(detail) => crate::http::client::set_http_last_error(detail),
            }
            return 1;
        }
        i32::from(record_failure(operation, "http.request.body").is_some())
    }
}

/// Return the value of the named HTTP header as an owned managed string.
///
/// Header name matching is case-insensitive. Returns null with no error
/// recorded when the header is absent; records an `InvalidArgument` error
/// (`errno == -1`) and returns null if `req` is null/already responded to or
/// `name` is empty, contains NUL or is not a valid HTTP header name.
///
/// # Safety
///
/// * `req` must be a valid pointer to a [`HewHttpRequest`] whose `inner` is
///   `Some`, or null.
/// * `name` must be a live managed string handle, or null.
#[no_mangle]
pub unsafe extern "C" fn hew_http_request_header(
    req: *const HewHttpRequest,
    name: *const HewString,
) -> *mut HewString {
    clear_listen_error();
    if req.is_null() {
        set_listen_error(-1, "http.request.header: invalid request handle".to_owned());
        return std::ptr::null_mut();
    }
    // SAFETY: req was allocated by hew_async_http_take_request and is valid.
    let request = unsafe { &*req };
    // SAFETY: the caller borrows a live managed string (null means empty).
    let name_str = unsafe { string_as_str(name) };
    if name_str.contains('\0') {
        set_listen_error(-1, "http.request.header: name contains NUL".to_owned());
        return std::ptr::null_mut();
    }
    if name_str.is_empty() {
        set_listen_error(-1, "http.request.header: header name is empty".to_owned());
        return std::ptr::null_mut();
    }
    if hyper::header::HeaderName::from_bytes(name_str.as_bytes()).is_err() {
        set_listen_error(
            -1,
            format!("http.request.header: invalid header name `{name_str}`"),
        );
        return std::ptr::null_mut();
    }
    if request.inner.is_none() {
        set_listen_error(
            -1,
            "http.request.header: request already responded to".to_owned(),
        );
        return std::ptr::null_mut();
    }
    match request.header(name_str) {
        Some(value) => string_from_str(value),
        None => std::ptr::null_mut(),
    }
}

/// Send a whole HTTP response and wait until the client's connection has taken
/// it, or is gone.
///
/// The `Content-Length` header is derived from `body` automatically; callers
/// must not pass it separately. Takes the response out of the request.
///
/// # Safety
///
/// * `req` is null or a live [`HewHttpRequest`] this call borrows exclusively.
/// * `content_type` and `body` are live managed string handles (null means
///   empty), and `waker` is null or live, during submission.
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
            let prepared = response_head(status, content_type).and_then(|head| {
                let request = req.as_mut().ok_or("http.respond: invalid request")?;
                let inner = request
                    .inner
                    .take()
                    .ok_or("http.respond: request already responded to")?;
                let runtime = runtime().map_err(|error| format!("http.respond: {error}"))?;
                let body = Bytes::copy_from_slice(string_as_bytes(body));
                Ok((head, inner, body, runtime))
            });
            let (head, inner, body, runtime) = match prepared {
                Ok(prepared) => prepared,
                Err(detail) => return operation.complete(Responded(Err(detail))),
            };
            runtime.spawn(send_response(
                inner,
                head,
                Content::Whole(body),
                Outgoing::whole(&operation),
            ));
        })
    }
}

/// Take a response's answer: 0, or -1 with this actor's HTTP error set.
///
/// # Safety
///
/// `operation` is a live response and `out` is writable i32 storage.
#[no_mangle]
pub unsafe extern "C" fn hew_async_http_take_respond(
    operation: *const HewAsyncIo,
    out: *mut i32,
) -> i32 {
    crate::http::client::clear_http_last_error();
    // SAFETY: the caller owns the matching operation and its output storage.
    unsafe {
        *out = -1;
        if let Some(Responded(answer)) = take_library_result::<Responded>(operation) {
            match answer {
                Ok(()) => *out = 0,
                Err(detail) => crate::http::client::set_http_last_error(detail),
            }
            return 1;
        }
        i32::from(record_failure(operation, "http.respond").is_some())
    }
}

// ---------------------------------------------------------------------------
// Streaming response support
// ---------------------------------------------------------------------------

/// Begin a streaming HTTP response, returning a `Sink` that writes directly
/// to the response body.
///
/// The response uses `Transfer-Encoding: chunked` so no `Content-Length` is
/// needed. Each `sink.write()` sends a chunk to the client immediately.
/// Finishing or closing the sink ends the body and waits until the client's
/// connection has taken it, or is gone. A sink released by a crash or a
/// cancelled turn leaves the
/// body unfinished: the connection closes without the body's end.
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
    clear_listen_error();
    let deadline_ns = hew_runtime::io_deadline::current_deadline_ns();
    if hew_runtime::io_deadline::deadline_expired(deadline_ns) {
        let message = "http.respond_stream: deadline exceeded".to_owned();
        set_last_error(message.clone());
        set_listen_error(i64::from(library::TIMED_OUT_ERRNO), message);
        return std::ptr::null_mut();
    }
    // SAFETY: the caller borrows the managed string.
    let head = match unsafe { response_head(status, content_type) } {
        Ok(head) => head,
        Err(message) => {
            set_last_error(message);
            return std::ptr::null_mut();
        }
    };
    // SAFETY: req is null or was allocated by hew_async_http_take_request.
    let Some(request) = (unsafe { req.as_mut() }) else {
        set_last_error("invalid request pointer".into());
        return std::ptr::null_mut();
    };
    let Some(inner) = request.inner.take() else {
        set_last_error("request already responded to".into());
        return std::ptr::null_mut();
    };
    let runtime = match runtime() {
        Ok(runtime) => runtime,
        Err(error) => {
            set_last_error(format!("http.respond_stream: {error}"));
            return std::ptr::null_mut();
        }
    };

    // Bounded — backpressure if the network is slower than the producer.
    let (sink, mut reader) = content_sink(64);
    let outgoing = Outgoing::Streamed {
        receipt: reader.take_receipt(),
        deadline_ns,
    };
    runtime.spawn(send_response(
        inner,
        head,
        Content::Streamed(reader),
        outgoing,
    ));
    sink
}

/// Release the listener and finish pending accepts without aborting responses.
///
/// # Safety
///
/// `srv` is null or a live borrowed server.
#[no_mangle]
pub unsafe extern "C" fn hew_http_server_stop_accepting(srv: *const HewHttpServer) {
    // SAFETY: the caller lends a live server, or null.
    if let Some(server) = unsafe { srv.as_ref() } {
        server.stop_accepting();
    }
}

/// Stop accepting and interrupt all remaining connections, including drains.
///
/// # Safety
///
/// `srv` is null or a live borrowed server.
#[no_mangle]
pub unsafe extern "C" fn hew_http_server_cancel_connections(srv: *const HewHttpServer) {
    // SAFETY: the caller lends a live server, or null.
    if let Some(server) = unsafe { srv.as_ref() } {
        server.stop_accepting();
        server.queue.cancelled.send_replace(());
    }
}

/// Close and free the HTTP server. Requests already accepted, and their
/// responses, go on.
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

/// Free a request handle. The client of one that was not responded to gets a
/// server error.
///
/// # Safety
///
/// `req` must be a valid pointer previously returned by
/// [`hew_async_http_take_request`], and must not have been freed already.
#[no_mangle]
pub unsafe extern "C" fn hew_http_request_free(req: *mut HewHttpRequest) {
    if req.is_null() {
        return;
    }
    // SAFETY: req was allocated with Box::into_raw by its accept.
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
/// Records an `InvalidArgument` error (`errno == -1`) and returns an empty
/// vector if `req` is null or has already been responded to. Allocation
/// failure records an error and returns null.
///
/// # Safety
///
/// `req` must be a valid [`HewHttpRequest`] pointer, or null.
#[no_mangle]
pub unsafe extern "C" fn hew_http_request_headers(req: *const HewHttpRequest) -> *mut HewVec {
    clear_listen_error();
    // Build an owned-element Vec backed by the string-pair descriptor.  The
    // Hew drop spine calls `hew_vec_free_owned` on this binding, which invokes
    // `string_pair_drop_thunk` on every live element.
    let layout = string_pair_elem_layout();
    // SAFETY: `layout` is a fully-populated descriptor on the caller's stack;
    // `hew_vec_new_with_elem_layout` copies it into the vec's inline storage.
    let mut vec = unsafe { hew_cabi::vec::hew_vec_new_with_elem_layout(&raw const layout) };
    if vec.is_null() {
        set_listen_error(
            0,
            "http.request.headers: allocation failed while allocating header vector".to_owned(),
        );
        return std::ptr::null_mut();
    }
    if req.is_null() {
        set_listen_error(
            -1,
            "http.request.headers: invalid request handle".to_owned(),
        );
        return vec;
    }
    // SAFETY: req is a valid HewHttpRequest per caller contract.
    let request = unsafe { &*req };
    let Some(inner) = request.inner.as_ref() else {
        set_listen_error(
            -1,
            "http.request.headers: request already responded to".to_owned(),
        );
        return vec;
    };
    for (name, value) in &inner.headers {
        let pair = HewStringPair {
            name: string_from_str(name),
            value: string_from_str(value),
        };
        // push_owned: memcpy the pair into the slot, then `string_pair_clone_thunk`
        // bumps the refcount on both strings (rc: 1→2).
        // SAFETY: vec is a valid owned-layout HewVec; &pair is a HewStringPair.
        unsafe {
            hew_cabi::vec::hew_vec_push_owned(
                &raw mut vec,
                std::ptr::addr_of!(pair).cast::<c_void>(),
            );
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

#[cfg(test)]
mod tests;
