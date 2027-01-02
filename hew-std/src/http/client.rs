//! Hew runtime: `http_client` module.
//!
//! Provides basic HTTP client functionality for compiled Hew programs.
//! Hew-facing strings use the managed UTF-8 ABI. Raw C request helpers and
//! response-body buffers retain their explicit C allocation and release rules.

use super::headers_vec::{string_pair_elem_layout, HewStringPair};
#[cfg(target_family = "wasm")]
use super::host_client::Body;
#[cfg(not(target_family = "wasm"))]
use super::response_body::Body;
use super::response_body::{Answer, Arrived, Ready};
use super::runtime::record_failure;
use crate::managed_bytes::{bytes_of, bytes_view};
#[cfg(not(target_family = "wasm"))]
use crate::network_runtime::runtime;
use hew_cabi::{
    string::{string_as_str, string_from_str, string_from_utf8, string_release, HewString},
    vec::{ElemKind, HewVec},
};
#[cfg(not(target_family = "wasm"))]
use hew_runtime::async_io::library::LibraryOperation;
use hew_runtime::async_io::library::{start_operation, take_library_result, OperationKind};
use hew_runtime::async_io::HewAsyncIo;
use hew_runtime::bytes::BytesTriple;
use hew_runtime::parse_error_slot::{self, ErrorMetadata, ErrorSlotKind};
use hew_runtime::wake::HewWaker;
#[cfg(not(target_family = "wasm"))]
use hyper_util::client::legacy::connect::{Connected, Connection, HttpInfo};
#[cfg(not(target_family = "wasm"))]
use reqwest::Client;
use std::ffi::{c_void, CStr};
use std::os::raw::c_char;
#[cfg(not(target_family = "wasm"))]
use std::sync::{mpsc, OnceLock};
use std::sync::{Arc, Mutex, PoisonError};
#[cfg(not(target_family = "wasm"))]
use std::time::Duration;
#[cfg(not(target_family = "wasm"))]
use tokio::sync::Notify;

/// Structured error-kind tags for [`hew_http_last_error_kind`].
///
/// Mirrors the `HTTP_ERR_*` constants in `std/net/http/client.hew`.
pub(crate) const HTTP_ERR_NONE: i32 = 0;
pub(crate) const HTTP_ERR_INVALID_REQUEST: i32 = 1;
pub(crate) const HTTP_ERR_CONNECT: i32 = 2;
pub(crate) const HTTP_ERR_TIMED_OUT: i32 = 3;
pub(crate) const HTTP_ERR_PROTOCOL: i32 = 4;
pub(crate) const HTTP_ERR_BODY_TOO_LARGE: i32 = 5;
pub(crate) const HTTP_ERR_INVALID_UTF8: i32 = 6;
pub(crate) const HTTP_ERR_CANCELLED: i32 = 7;
pub(crate) const HTTP_ERR_BODY_TAKEN: i32 = 8;

pub(crate) fn set_http_last_error(msg: impl Into<String>) {
    set_http_last_error_with_errno(0, msg);
}

pub(crate) fn set_http_last_error_with_errno(errno: i64, msg: impl Into<String>) {
    set_http_last_error_classified(HTTP_ERR_NONE, 0, errno, msg);
}

pub(crate) fn set_http_last_error_classified(
    kind: i32,
    limit: i64,
    errno: i64,
    msg: impl Into<String>,
) {
    let kind = if errno == i64::from(hew_runtime::async_io::library::CANCELLED_ERRNO) {
        HTTP_ERR_CANCELLED
    } else {
        kind
    };
    parse_error_slot::set_error_with_metadata(
        ErrorSlotKind::Http,
        ErrorMetadata { kind, limit, errno },
        msg,
    );
}

pub(crate) fn clear_http_last_error() {
    parse_error_slot::clear_error(ErrorSlotKind::Http);
}

fn get_http_last_error() -> String {
    parse_error_slot::get_error(ErrorSlotKind::Http).unwrap_or_default()
}

fn http_allocation_failed(api: &str, detail: &str) {
    set_http_last_error_classified(
        HTTP_ERR_PROTOCOL,
        0,
        0,
        format!("{api}: allocation failed while {detail}"),
    );
}

/// Return this actor's last HTTP client error.
///
/// Returns an empty string when no HTTP client error has been recorded.
#[no_mangle]
pub extern "C" fn hew_http_last_error() -> *mut HewString {
    string_from_str(&get_http_last_error())
}

/// Return the structured error-kind tag for the last HTTP client error, or `0`
/// (`HTTP_ERR_NONE`) when no classified error is recorded.
#[no_mangle]
pub extern "C" fn hew_http_last_error_kind() -> i32 {
    parse_error_slot::get_metadata(ErrorSlotKind::Http).kind
}

/// Return the byte limit for the last `BodyTooLarge` HTTP client error, or `0`
/// when no limit error is recorded.
#[no_mangle]
pub extern "C" fn hew_http_last_error_limit() -> i64 {
    parse_error_slot::get_metadata(ErrorSlotKind::Http).limit
}

/// The answer to an HTTP request, whose body is read on demand.
///
/// Must be freed with [`hew_http_response_free`].
#[derive(Debug)]
pub struct HewHttpResponse {
    /// HTTP status code, or -1 when the request failed.
    pub status_code: i32,
    /// Captured response headers (heap-allocated `Box<Vec<(String, String)>>`).
    /// May be null if no headers were captured.
    pub headers: *mut Vec<(String, String)>,
    /// `None` for a failed request, and once [`hew_http_response_take_body`]
    /// has moved it.
    body: Mutex<Option<Body>>,
}

/// Structured client failure carried from the async executor to the caller.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct HttpFailure {
    pub kind: i32,
    pub limit: i64,
    pub message: String,
}

impl HttpFailure {
    pub fn invalid_request(msg: impl Into<String>) -> Self {
        Self {
            kind: HTTP_ERR_INVALID_REQUEST,
            limit: 0,
            message: msg.into(),
        }
    }

    pub fn connect(msg: impl Into<String>) -> Self {
        Self {
            kind: HTTP_ERR_CONNECT,
            limit: 0,
            message: msg.into(),
        }
    }

    pub fn protocol(msg: impl Into<String>) -> Self {
        Self {
            kind: HTTP_ERR_PROTOCOL,
            limit: 0,
            message: msg.into(),
        }
    }

    pub fn body_too_large(limit: i64, msg: impl Into<String>) -> Self {
        Self {
            kind: HTTP_ERR_BODY_TOO_LARGE,
            limit,
            message: msg.into(),
        }
    }

    fn body_taken() -> Self {
        Self {
            kind: HTTP_ERR_BODY_TAKEN,
            limit: 0,
            message: "the response body was taken as a stream".to_owned(),
        }
    }

    fn invalid_utf8(msg: impl Into<String>) -> Self {
        Self {
            kind: HTTP_ERR_INVALID_UTF8,
            limit: 0,
            message: msg.into(),
        }
    }

    #[cfg(not(target_family = "wasm"))]
    pub fn from_reqwest(error: &reqwest::Error, message: String) -> Self {
        Self {
            kind: classify_reqwest_error(error),
            limit: 0,
            message,
        }
    }
}

#[cfg(not(target_family = "wasm"))]
fn has_connect_source(error: &(dyn std::error::Error + 'static)) -> bool {
    let mut source = error.source();
    while let Some(err) = source {
        if err.downcast_ref::<rustls::Error>().is_some() {
            return true;
        }
        if let Some(io_err) = err.downcast_ref::<std::io::Error>() {
            if matches!(
                io_err.kind(),
                std::io::ErrorKind::ConnectionRefused
                    | std::io::ErrorKind::AddrNotAvailable
                    | std::io::ErrorKind::HostUnreachable
                    | std::io::ErrorKind::NetworkUnreachable
            ) {
                return true;
            }
        }
        source = err.source();
    }
    false
}

#[cfg(not(target_family = "wasm"))]
/// Classify a `reqwest::Error` into one of the `HTTP_ERR_*` constants.
fn classify_reqwest_error(error: &reqwest::Error) -> i32 {
    if error.is_timeout() {
        return HTTP_ERR_TIMED_OUT;
    }
    if error.is_builder() {
        return HTTP_ERR_INVALID_REQUEST;
    }
    if error.is_connect() || error.is_dns() || has_connect_source(error) {
        return HTTP_ERR_CONNECT;
    }
    HTTP_ERR_PROTOCOL
}

#[cfg(not(target_family = "wasm"))]
/// Collect all response headers without silently dropping non-UTF-8 values.
fn capture_headers(map: &reqwest::header::HeaderMap) -> Result<Vec<(String, String)>, HttpFailure> {
    let mut pairs = Vec::with_capacity(map.len());
    for (name, value) in map {
        let value = std::str::from_utf8(value.as_bytes()).map_err(|_| {
            HttpFailure::invalid_utf8(format!(
                "response header `{name}` contains bytes that cannot be represented as a Hew string"
            ))
        })?;
        pairs.push((name.to_string(), value.to_string()));
    }
    Ok(pairs)
}

/// A response that owns `headers`, which is null or a leaked box.
pub(super) fn build_response(
    status_code: i32,
    body: Option<Body>,
    headers: *mut Vec<(String, String)>,
) -> *mut HewHttpResponse {
    Box::into_raw(Box::new(HewHttpResponse {
        status_code,
        headers,
        body: Mutex::new(body),
    }))
}

/// The response of a request that failed: no headers, no body and a status of
/// -1. The actor's HTTP error says why.
fn error_response() -> *mut HewHttpResponse {
    build_response(-1, None, std::ptr::null_mut())
}

#[cfg(not(target_family = "wasm"))]
/// Parse a `"Header-Name: value"` line into an owned `(name, value)` pair.
fn parse_header_line(header: &str) -> Option<(String, String)> {
    let (name, value) = header.split_once(':')?;
    let name = name.trim();
    if name.is_empty() {
        return None;
    }
    Some((name.to_string(), value.trim().to_string()))
}

/// Parse a C string array of `header_count` header lines into owned header pairs.
///
/// Fails closed if `header_count` is negative, an entry pointer is null, an
/// entry is not valid UTF-8, or a line does not have `Name: Value` syntax.
#[cfg(not(target_family = "wasm"))]
unsafe fn parse_headers_from_c_array(
    headers: *const *const c_char,
    header_count: i32,
) -> Result<Vec<(String, String)>, HttpFailure> {
    if headers.is_null() {
        return Ok(Vec::new());
    }
    let count = usize::try_from(header_count)
        .map_err(|_| HttpFailure::invalid_request("request header count must be non-negative"))?;
    let mut parsed_headers = Vec::with_capacity(count);
    for i in 0..count {
        // SAFETY: headers is a valid array of header_count C string pointers per
        // caller contract; i < count so the pointer arithmetic is in bounds.
        let header_ptr = unsafe { *headers.add(i) };
        if header_ptr.is_null() {
            return Err(HttpFailure::invalid_request(format!(
                "request header entry at index {i} is null"
            )));
        }
        // SAFETY: each non-null entry is a valid NUL-terminated C string per caller.
        let header_text = unsafe { CStr::from_ptr(header_ptr) }
            .to_str()
            .map_err(|e| {
                HttpFailure::invalid_utf8(format!(
                    "invalid UTF-8 in request header at index {i}: {e}"
                ))
            })?;
        let (name, value) = parse_header_line(header_text).ok_or_else(|| {
            HttpFailure::invalid_request(format!(
                "malformed request header at index {i}: expected `Name: Value`"
            ))
        })?;
        parsed_headers.push((name, value));
    }

    Ok(parsed_headers)
}

/// Parse a Hew `Vec<(String, String)>` of header pairs into owned `(name, value)` pairs.
///
/// Fails closed: returns an error if `headers` is not a Plain-kind vector with the
/// expected element size for a `(String, String)` pair, or if any name or value
/// field contains an embedded NUL. Empty values use the canonical null handle.
unsafe fn parse_headers_from_hew_tuple_vec(
    headers: *mut HewVec,
) -> Result<Vec<(String, String)>, HttpFailure> {
    if headers.is_null() {
        return Ok(Vec::new());
    }

    // SAFETY: caller guarantees headers is a valid HewVec pointer.
    let headers_ref = unsafe { &*headers };
    if headers_ref.elem_kind != ElemKind::Plain {
        return Err(HttpFailure::invalid_request(
            "request headers must be Vec<(String, String)>",
        ));
    }
    let expected_elem_size = 2 * std::mem::size_of::<*mut c_char>();
    if headers_ref.elem_size != expected_elem_size {
        return Err(HttpFailure::invalid_request(format!(
            "request headers Vec element size mismatch: expected {expected_elem_size}, got {}",
            headers_ref.elem_size
        )));
    }

    let mut parsed_headers = Vec::with_capacity(headers_ref.len);
    for index in 0..headers_ref.len {
        // Borrow the live element slot directly. Descriptor-backed tuple Vecs
        // intentionally reject the legacy generic accessor, but this FFI bridge
        // only needs a read-only view while the caller-owned Vec remains live.
        // SAFETY: index < len and elem_size was validated above.
        let elem_ptr = unsafe { headers_ref.data.add(index * headers_ref.elem_size) };
        // SAFETY: elem_ptr addresses one complete HewStringPair slot. The copied
        // raw pointers remain owned by the vector; we only borrow their strings.
        let pair = unsafe { elem_ptr.cast::<HewStringPair>().read_unaligned() };
        // SAFETY: the checked tuple ABI contains borrowed managed strings.
        let name = unsafe { string_as_str(pair.name) };
        // SAFETY: the value remains owned by the caller's vector.
        let value = unsafe { string_as_str(pair.value) };
        if name.contains('\0') || value.contains('\0') {
            return Err(HttpFailure::invalid_request(
                "request header name or value contains NUL",
            ));
        }
        let (name, value) = (name.to_owned(), value.to_owned());
        parsed_headers.push((name, value));
    }

    Ok(parsed_headers)
}

#[cfg(not(target_family = "wasm"))]
const MAX_REDIRECTS: usize = 10;
#[cfg(not(target_family = "wasm"))]
const DEFAULT_REQUEST_TIMEOUT: Duration = Duration::from_secs(30);

#[cfg(not(target_family = "wasm"))]
fn redirect_policy() -> reqwest::redirect::Policy {
    reqwest::redirect::Policy::custom(|attempt| {
        if attempt.previous().len() > MAX_REDIRECTS {
            return attempt.error("too many redirects");
        }
        if attempt
            .previous()
            .iter()
            .any(|previous| previous.scheme() == "https")
            && attempt.url().scheme() == "http"
        {
            return attempt.error("refusing HTTPS to HTTP redirect downgrade");
        }
        attempt.follow()
    })
}

#[cfg(not(target_family = "wasm"))]
/// The process's client for requests like this one. Requests that require a
/// post-quantum key exchange have clients of their own, so they never use a
/// connection made without one. A client that doesn't `keep` its connections
/// opens one for each request.
fn http_client(post_quantum: bool, keep: bool) -> Result<Client, String> {
    static CLIENTS: [OnceLock<Result<Client, String>>; 4] = [const { OnceLock::new() }; 4];
    CLIENTS[usize::from(post_quantum) * 2 + usize::from(keep)]
        .get_or_init(|| {
            let mut builder = hew_runtime::generator::host("use the network", Client::builder)
                .redirect(redirect_policy());
            if post_quantum {
                let tls = post_quantum_tls().map_err(|error| error.to_string())?;
                builder = builder.https_only(true).tls_backend_preconfigured(tls);
            }
            builder = if keep {
                builder.connector_layer(tower::util::MapResponseLayer::new(|connection| {
                    let _ = OPENED.try_with(|opened| opened.set(local_addr(&connection)));
                    connection
                }))
            } else {
                builder.pool_max_idle_per_host(0)
            };
            builder.build().map_err(|error| error.to_string())
        })
        .clone()
}

#[cfg(not(target_family = "wasm"))]
tokio::task_local! {
    /// The local address of the connection that this task's request opened. The
    /// request may still go out on a kept one that came free in the meantime.
    static OPENED: std::cell::Cell<Option<std::net::SocketAddr>>;
}

#[cfg(not(target_family = "wasm"))]
fn local_addr(connection: &impl Connection) -> Option<std::net::SocketAddr> {
    address_of(&connection.connected())
}

#[cfg(not(target_family = "wasm"))]
fn address_of(connection: &Connected) -> Option<std::net::SocketAddr> {
    let mut extras = http::Extensions::new();
    connection.get_extras(&mut extras);
    extras.get::<HttpInfo>().map(HttpInfo::local_addr)
}

#[cfg(not(target_family = "wasm"))]
/// Send a request. A server may close a kept connection just as the request
/// goes out on it. A GET or HEAD asks for no change, so it goes out once more,
/// on a connection of its own; any other request may have taken effect.
async fn send(
    client: &Client,
    request: reqwest::Request,
    post_quantum: bool,
) -> Result<reqwest::Response, HttpFailure> {
    let failure = |error: reqwest::Error| HttpFailure::from_reqwest(&error, error.to_string());
    let started = std::time::Instant::now();
    let again = if request.method().is_safe() {
        request.try_clone()
    } else {
        None
    };
    let (answer, opened) = OPENED
        .scope(std::cell::Cell::new(None), async {
            let answer = client.execute(request).await;
            (answer, OPENED.with(std::cell::Cell::get))
        })
        .await;
    match (answer, again) {
        (Err(error), Some(mut again)) if closed_unanswered(&error, opened) => {
            if let Some(timeout) = again.timeout_mut() {
                *timeout = timeout.saturating_sub(started.elapsed());
            }
            let client = http_client(post_quantum, false).map_err(HttpFailure::connect)?;
            client.execute(again).await.map_err(failure)
        }
        (answer, _) => answer.map_err(failure),
    }
}

#[cfg(not(target_family = "wasm"))]
/// Whether a kept connection, not the one that the request `opened`, ended
/// before any part of an answer arrived.
fn closed_unanswered(error: &reqwest::Error, opened: Option<std::net::SocketAddr>) -> bool {
    use std::io::ErrorKind;
    if error.is_timeout() || error.is_connect() {
        return false;
    }
    let mut source = std::error::Error::source(error);
    while let Some(cause) = source {
        if let Some(cause) = cause.downcast_ref::<hyper_util::client::legacy::Error>() {
            let used = cause.connect_info().and_then(address_of);
            if opened.is_some() && used == opened {
                return false;
            }
        }
        if let Some(cause) = cause.downcast_ref::<hyper::Error>() {
            if cause.is_incomplete_message() || cause.is_canceled() {
                return true;
            }
        }
        if let Some(cause) = cause.downcast_ref::<std::io::Error>() {
            if matches!(
                cause.kind(),
                ErrorKind::ConnectionReset | ErrorKind::ConnectionAborted | ErrorKind::BrokenPipe
            ) {
                return true;
            }
        }
        source = cause.source();
    }
    false
}

#[cfg(not(target_family = "wasm"))]
/// Trust the certificates that reqwest trusts by default: the system's.
fn post_quantum_tls() -> Result<rustls::ClientConfig, rustls::Error> {
    let builder = crate::tls::client_builder(crate::tls::KeyExchange::PostQuantum)?;
    let verifier = rustls_platform_verifier::Verifier::new(Arc::clone(builder.crypto_provider()))?;
    let mut config = builder
        .dangerous()
        .with_custom_certificate_verifier(Arc::new(verifier))
        .with_no_client_auth();
    config.alpn_protocols = vec![b"http/1.1".to_vec()];
    Ok(config)
}

/// The longest body that a program reads as one value.
pub(super) const MAX_BODY_BYTES: usize = 10 * 1024 * 1024;

pub(super) struct Outbound {
    pub method: String,
    pub url: String,
    pub body: Option<Vec<u8>>,
    pub headers: Vec<(String, String)>,
    /// Refuse a server that has no post-quantum key exchange.
    pub post_quantum: bool,
}

#[derive(Debug)]
pub(super) struct Reply {
    pub status: u16,
    pub headers: Vec<(String, String)>,
    pub body: Body,
}

#[cfg(not(target_family = "wasm"))]
async fn execute_request(
    mut outbound: Outbound,
    max_body_bytes: usize,
    timeout: Option<Duration>,
) -> Result<Reply, HttpFailure> {
    let body = outbound.body.take().map(reqwest::Body::from);
    execute(outbound, body, max_body_bytes, timeout).await
}

/// Send a request and wait for the head of its answer.
#[cfg(not(target_family = "wasm"))]
pub(super) async fn execute(
    outbound: Outbound,
    body: Option<reqwest::Body>,
    max_body_bytes: usize,
    timeout: Option<Duration>,
) -> Result<Reply, HttpFailure> {
    use reqwest::Method;

    let method = match outbound.method.to_ascii_uppercase().as_str() {
        "GET" => Method::GET,
        "HEAD" => Method::HEAD,
        "DELETE" => Method::DELETE,
        "POST" => Method::POST,
        "PUT" => Method::PUT,
        "PATCH" => Method::PATCH,
        _ => {
            return Err(HttpFailure::invalid_request(format!(
                "unsupported HTTP method: {}",
                outbound.method
            )))
        }
    };
    let client = http_client(outbound.post_quantum, true).map_err(HttpFailure::connect)?;
    let mut request = client.request(method.clone(), &outbound.url);
    for (name, value) in &outbound.headers {
        request = request.header(name, value);
    }
    if matches!(method, Method::POST | Method::PUT | Method::PATCH) {
        request = request.body(body.unwrap_or_default());
    }
    if let Some(timeout) = timeout {
        request = request.timeout(timeout);
    }
    let request = request
        .build()
        .map_err(|error| HttpFailure::from_reqwest(&error, error.to_string()))?;
    let response = send(&client, request, outbound.post_quantum).await?;
    let status = response.status().as_u16();
    let headers = capture_headers(response.headers())?;
    Ok(Reply {
        status,
        headers,
        body: Body::arriving(response, max_body_bytes),
    })
}

fn response_of(result: Result<Reply, HttpFailure>) -> *mut HewHttpResponse {
    match result {
        Ok(reply) => {
            clear_http_last_error();
            build_response(
                i32::from(reply.status),
                Some(reply.body),
                Box::into_raw(Box::new(reply.headers)),
            )
        }
        Err(failure) => {
            set_http_last_error_classified(failure.kind, failure.limit, 0, &failure.message);
            error_response()
        }
    }
}

#[cfg(not(target_family = "wasm"))]
/// Send a request for an embedding application and block until its answer and
/// the whole body are here.
fn send_request(
    method: &str,
    url: &str,
    body: Option<&[u8]>,
    headers: &[(String, String)],
) -> *mut HewHttpResponse {
    let outbound = Outbound {
        method: method.to_owned(),
        url: url.to_owned(),
        body: body.map(<[u8]>::to_vec),
        headers: headers.to_vec(),
        post_quantum: false,
    };
    let runtime = match runtime() {
        Ok(runtime) => runtime,
        Err(error) => return response_of(Err(HttpFailure::protocol(error.to_string()))),
    };
    let (answer, answered) = mpsc::channel();
    runtime.spawn(async move {
        // The synchronous C entry point has no runtime operation to time it.
        let reply =
            match execute_request(outbound, MAX_BODY_BYTES, Some(DEFAULT_REQUEST_TIMEOUT)).await {
                Ok(reply) => reply.body.receive(Arrived::whole).await.map(|_| reply),
                Err(failure) => Err(failure),
            };
        let _ = answer.send(reply);
    });
    response_of(
        answered
            .recv()
            .unwrap_or_else(|_| Err(HttpFailure::protocol("HTTP request stopped unexpectedly"))),
    )
}

#[cfg(not(target_family = "wasm"))]
/// Parse C ABI request inputs and execute them through [`send_request`].
unsafe fn request_from_c_parts(
    method: *const c_char,
    url: *const c_char,
    body: *const c_char,
    headers: &[(String, String)],
) -> *mut HewHttpResponse {
    if method.is_null() || url.is_null() {
        return response_of(Err(HttpFailure::invalid_request("invalid argument")));
    }
    // SAFETY: method and url are valid NUL-terminated C strings per caller contract.
    let method_str = match unsafe { CStr::from_ptr(method) }.to_str() {
        Ok(s) => s,
        Err(e) => {
            return response_of(Err(HttpFailure::invalid_utf8(format!(
                "invalid UTF-8 in method: {e}"
            ))));
        }
    };
    // SAFETY: url is a valid NUL-terminated C string per caller contract.
    let url_str = match unsafe { CStr::from_ptr(url) }.to_str() {
        Ok(s) => s,
        Err(e) => {
            return response_of(Err(HttpFailure::invalid_utf8(format!(
                "invalid UTF-8 in URL: {e}"
            ))));
        }
    };
    let body_bytes = if body.is_null() {
        None
    } else {
        // SAFETY: body is a valid NUL-terminated C string per caller contract.
        Some(unsafe { CStr::from_ptr(body) }.to_bytes())
    };

    send_request(method_str, url_str, body_bytes, headers)
}

#[cfg(not(target_family = "wasm"))]
/// Make an HTTP GET request.
///
/// Returns a heap-allocated [`HewHttpResponse`]. The caller must free it with
/// [`hew_http_response_free`].
///
/// # Safety
///
/// `url` must be a valid NUL-terminated C string.
#[must_use]
pub unsafe extern "C" fn hew_http_get(url: *const c_char) -> *mut HewHttpResponse {
    if url.is_null() {
        return response_of(Err(HttpFailure::invalid_request("invalid argument")));
    }
    // SAFETY: url is a valid NUL-terminated C string per caller contract.
    let url_str = match unsafe { CStr::from_ptr(url) }.to_str() {
        Ok(s) => s,
        Err(e) => {
            return response_of(Err(HttpFailure::invalid_utf8(format!(
                "invalid UTF-8 in URL: {e}"
            ))));
        }
    };

    send_request("GET", url_str, None, &[])
}

#[cfg(not(target_family = "wasm"))]
/// Make an HTTP POST request with a body.
///
/// Returns a heap-allocated [`HewHttpResponse`]. The caller must free it with
/// [`hew_http_response_free`].
///
/// # Safety
///
/// `url`, `content_type`, and `body` must all be valid NUL-terminated C strings
/// (or null, which is treated as an invalid argument).
#[must_use]
pub unsafe extern "C" fn hew_http_post(
    url: *const c_char,
    content_type: *const c_char,
    body: *const c_char,
) -> *mut HewHttpResponse {
    if url.is_null() || content_type.is_null() || body.is_null() {
        return response_of(Err(HttpFailure::invalid_request("invalid argument")));
    }
    // SAFETY: url is a valid NUL-terminated C string per caller contract.
    let url_str = match unsafe { CStr::from_ptr(url) }.to_str() {
        Ok(s) => s,
        Err(e) => {
            return response_of(Err(HttpFailure::invalid_utf8(format!(
                "invalid UTF-8 in URL: {e}"
            ))));
        }
    };
    // SAFETY: content_type is a valid NUL-terminated C string per caller contract.
    let content_type_str = match unsafe { CStr::from_ptr(content_type) }.to_str() {
        Ok(s) => s,
        Err(e) => {
            return response_of(Err(HttpFailure::invalid_utf8(format!(
                "invalid UTF-8 in content-type: {e}"
            ))));
        }
    };
    // SAFETY: body is a valid NUL-terminated C string per caller contract.
    let body_bytes = unsafe { CStr::from_ptr(body) }.to_bytes();
    let headers = vec![("Content-Type".to_string(), content_type_str.to_string())];

    send_request("POST", url_str, Some(body_bytes), &headers)
}

#[cfg(not(target_family = "wasm"))]
/// Perform an HTTP request with a configurable method, URL, optional body,
/// and optional headers.
///
/// - `method` — `"GET"`, `"POST"`, `"PUT"`, `"DELETE"`, `"PATCH"`, or
///   `"HEAD"` (case-insensitive).
/// - `body` — may be null; ignored for GET / HEAD / DELETE.
/// - `headers` — null-terminated array of `"Key: Value"` strings, or null.
/// - `header_count` — number of entries in `headers`; ignored when `headers`
///   is null.
///
/// Returns a heap-allocated [`HewHttpResponse`]. The caller must free it with
/// [`hew_http_response_free`].
///
/// # Safety
///
/// - `method` and `url` must be valid NUL-terminated C strings.
/// - If `body` is non-null it must be a valid NUL-terminated C string.
/// - If `headers` is non-null it must point to at least `header_count` valid
///   NUL-terminated C string pointers.
#[must_use]
pub unsafe extern "C" fn hew_http_request(
    method: *const c_char,
    url: *const c_char,
    body: *const c_char,
    headers: *const *const c_char,
    header_count: i32,
) -> *mut HewHttpResponse {
    // SAFETY: headers/header_count follow this function's documented raw-array ABI.
    let parsed_headers = match unsafe { parse_headers_from_c_array(headers, header_count) } {
        Ok(parsed_headers) => parsed_headers,
        Err(failure) => return response_of(Err(failure)),
    };
    // SAFETY: method/url/body follow the existing C ABI contract for this function.
    unsafe { request_from_c_parts(method, url, body, &parsed_headers) }
}

/// A request's inputs, copied out of the program's values.
///
/// # Safety
///
/// `method` and `url` borrow managed strings and `body` borrows a `bytes`
/// value (null means empty). `headers` must be null or a valid `Vec<(String, String)>` handle
/// (Plain-kind `HewVec` with element size matching two pointer-width fields).
pub(super) unsafe fn outbound_from_hew(
    method: *const HewString,
    url: *const HewString,
    body: *const BytesTriple,
    headers: *mut HewVec,
    key_exchange: i32,
) -> Result<Outbound, HttpFailure> {
    // SAFETY: headers follows this function's documented tuple vector ABI.
    let headers = unsafe { parse_headers_from_hew_tuple_vec(headers) }?;
    // SAFETY: the caller lends the strings and the body throughout this call.
    let (method, url, body) =
        unsafe { (string_as_str(method), string_as_str(url), bytes_view(body)) };
    if method.contains('\0') || url.contains('\0') {
        return Err(HttpFailure::invalid_request(
            "HTTP method or URL contains NUL",
        ));
    }
    Ok(Outbound {
        method: method.to_owned(),
        url: url.to_owned(),
        body: Some(body.to_vec()),
        headers,
        post_quantum: key_exchange != 0,
    })
}

/// Answer `operation` with what `work` returns on the network's event loop.
/// The work is dropped when the caller gives up.
#[cfg(not(target_family = "wasm"))]
pub(super) fn run_until_interrupted<T: std::any::Any + Send>(
    operation: LibraryOperation<Result<T, HttpFailure>>,
    work: impl std::future::Future<Output = Result<T, HttpFailure>> + Send + 'static,
) {
    let runtime = match runtime() {
        Ok(runtime) => runtime,
        Err(error) => return operation.complete(Err(HttpFailure::connect(error.to_string()))),
    };
    let interrupted = Arc::new(Notify::new());
    let notify = Arc::clone(&interrupted);
    operation.on_interrupt(move |_| notify.notify_one());
    runtime.spawn(async move {
        if !operation.can_start() {
            return;
        }
        tokio::select! {
            biased;
            () = interrupted.notified() => {}
            answer = work => operation.complete(answer),
        }
    });
}

#[cfg(not(target_family = "wasm"))]
/// Send a request and wait for the head of its answer. The request is dropped
/// when its caller gives up. A `key_exchange` other than 0 refuses a server that
/// has no post-quantum key exchange.
///
/// # Safety
///
/// `method` and `url` borrow managed strings and `body` borrows a `bytes`
/// value (null means empty), and `headers` is null or a valid `Vec<(String, String)>` handle, during
/// submission. `waker` is null or live.
#[no_mangle]
pub unsafe extern "C" fn hew_async_http_send(
    method: *const HewString,
    url: *const HewString,
    body: *const BytesTriple,
    headers: *mut HewVec,
    key_exchange: i32,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: the descriptor and inputs are live through synchronous admission.
    unsafe {
        start_operation(waker, OperationKind::Connect, |operation| {
            let outbound = match outbound_from_hew(method, url, body, headers, key_exchange) {
                Ok(outbound) => outbound,
                Err(error) => return operation.complete(Err::<Reply, _>(error)),
            };
            run_until_interrupted(operation, execute_request(outbound, MAX_BODY_BYTES, None));
        })
    }
}

/// Take a request's response. One that failed has no status, and the actor's
/// HTTP error says why.
///
/// # Safety
///
/// `operation` is a live request and `out` is writable pointer storage.
#[no_mangle]
pub unsafe extern "C" fn hew_async_http_take_response(
    operation: *const HewAsyncIo,
    out: *mut *mut HewHttpResponse,
) -> i32 {
    clear_http_last_error();
    // SAFETY: the caller owns the matching operation and its output storage.
    unsafe {
        let Some(answer) = take_library_result::<Result<Reply, HttpFailure>>(operation) else {
            if record_failure(operation, "HTTP request").is_none() {
                return 0;
            }
            *out = error_response();
            return 1;
        };
        *out = response_of(answer);
    }
    1
}

/// Free a [`HewHttpResponse`] previously returned by [`hew_http_get`],
/// [`hew_http_post`], or [`hew_http_request`].
///
/// # Safety
///
/// `resp` must be a pointer previously returned by `hew_http_get`,
/// `hew_http_post`, or `hew_http_request`, and must not have been freed already.
#[no_mangle]
pub unsafe extern "C" fn hew_http_response_free(resp: *mut HewHttpResponse) {
    if resp.is_null() {
        return;
    }
    // SAFETY: resp was allocated with Box::into_raw in build_response.
    let response = unsafe { Box::from_raw(resp) };
    if !response.headers.is_null() {
        // SAFETY: headers was allocated with Box::into_raw for this response.
        drop(unsafe { Box::from_raw(response.headers) });
    }
    // Dropping the box gives up a body that has not arrived whole.
}

// ── Response accessor functions ───────────────────────────────────────

/// Get the HTTP status code from a response.
///
/// Returns -1 if `resp` is null.
///
/// # Safety
///
/// `resp` must be a valid [`HewHttpResponse`] pointer, or null.
#[no_mangle]
pub unsafe extern "C" fn hew_http_response_status(resp: *const HewHttpResponse) -> i32 {
    if resp.is_null() {
        return -1;
    }
    // SAFETY: resp is a valid HewHttpResponse per caller contract.
    unsafe { (*resp).status_code }
}

/// Start a read of the response's body, which `ready` answers.
///
/// # Safety
///
/// `resp` is null or a live [`HewHttpResponse`] during submission, and `waker`
/// is null or live.
unsafe fn read_body(
    resp: *const HewHttpResponse,
    waker: *const HewWaker,
    ready: Ready,
) -> *const HewAsyncIo {
    // SAFETY: the caller lends the response and the descriptor for this call.
    unsafe {
        start_operation(waker, OperationKind::Socket, |operation| {
            let Some(response) = resp.as_ref() else {
                return operation.complete(Err(HttpFailure::invalid_request(
                    "http.response.body: invalid response handle",
                )));
            };
            let body = response.body().clone();
            match body {
                Some(body) => body.read(operation, ready),
                None => operation.complete(Err(HttpFailure::body_taken())),
            }
        })
    }
}

impl HewHttpResponse {
    fn body(&self) -> std::sync::MutexGuard<'_, Option<Body>> {
        self.body.lock().unwrap_or_else(PoisonError::into_inner)
    }
}

/// Read the whole body, which the response keeps.
///
/// # Safety
///
/// `resp` is null or a live [`HewHttpResponse`] during submission, and `waker`
/// is null or live.
#[no_mangle]
pub unsafe extern "C" fn hew_async_http_response_body(
    resp: *const HewHttpResponse,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: this forwards the caller's loans.
    unsafe { read_body(resp, waker, Arrived::whole) }
}

/// Read what arrives next of the body: no bytes at its end.
///
/// # Safety
///
/// `resp` is null or a live [`HewHttpResponse`] during submission, and `waker`
/// is null or live.
#[no_mangle]
pub unsafe extern "C" fn hew_async_http_response_chunk(
    resp: *const HewHttpResponse,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: this forwards the caller's loans.
    unsafe { read_body(resp, waker, Arrived::chunk) }
}

/// Move the body to a response of its own, so that a stream can own it. When
/// it was moved before, the result has status -1 and the actor's HTTP error
/// says so.
///
/// # Safety
///
/// `resp` must be a live [`HewHttpResponse`], or null.
#[no_mangle]
pub unsafe extern "C" fn hew_http_response_take_body(
    resp: *const HewHttpResponse,
) -> *mut HewHttpResponse {
    clear_http_last_error();
    // SAFETY: the caller lends a live response or null.
    let Some(response) = (unsafe { resp.as_ref() }) else {
        return response_of(Err(HttpFailure::invalid_request(
            "http.response.body_stream: invalid response handle",
        )));
    };
    match response.body().take() {
        Some(body) => build_response(response.status_code, Some(body), std::ptr::null_mut()),
        None => response_of(Err(HttpFailure::body_taken())),
    }
}

/// The bytes a read answered, or `Some(Err(()))` with this actor's HTTP error
/// set. `None` when the read has no answer to take.
///
/// # Safety
///
/// `operation` is a live read of a response body.
unsafe fn take_read(operation: *const HewAsyncIo) -> Option<Result<Arc<Vec<u8>>, ()>> {
    clear_http_last_error();
    // SAFETY: the caller owns the matching operation.
    let Some(answer) = (unsafe { take_library_result::<Answer>(operation) }) else {
        // SAFETY: as above.
        return unsafe { record_failure(operation, "HTTP response body") }.map(|_| Err(()));
    };
    Some(answer.map_err(|failure| {
        set_http_last_error_classified(failure.kind, failure.limit, 0, &failure.message);
    }))
}

/// Take a body as a managed string, or null with this actor's HTTP error set.
///
/// # Safety
///
/// `operation` is a live read of a response body and `out` is writable pointer
/// storage.
#[no_mangle]
pub unsafe extern "C" fn hew_async_http_take_response_text(
    operation: *const HewAsyncIo,
    out: *mut *mut HewString,
) -> i32 {
    // SAFETY: the caller owns the matching operation and its output storage.
    unsafe {
        *out = std::ptr::null_mut();
        let Some(body) = take_read(operation) else {
            return 0;
        };
        match body.map(|body| string_from_utf8(&body)) {
            Ok(Ok(text)) => *out = text,
            Ok(Err(_)) => set_http_last_error_classified(
                HTTP_ERR_INVALID_UTF8,
                0,
                0,
                "http.response.body: body is not valid UTF-8",
            ),
            Err(()) => {}
        }
    }
    1
}

/// Take a body, or a chunk of one, as an owned `bytes` value, which is empty
/// when this actor's HTTP error is set.
///
/// # Safety
///
/// `operation` is a live read of a response body and `out` is writable `bytes`
/// storage.
#[no_mangle]
pub unsafe extern "C" fn hew_async_http_take_response_bytes(
    operation: *const HewAsyncIo,
    out: *mut BytesTriple,
) -> i32 {
    // SAFETY: the caller owns the matching operation and its output storage.
    unsafe {
        let Some(body) = take_read(operation) else {
            out.write(bytes_of(&[]));
            return 0;
        };
        out.write(bytes_of(&body.unwrap_or_default()));
    }
    1
}

/// Look up a response header by name (case-insensitive).
///
/// Returns an owned managed string. If the header is not present the
/// returned string is empty (canonical null). Records a classified
/// `InvalidRequest` error if `resp` is null or `name` is empty, contains NUL
/// or is not a valid HTTP header name.
///
/// # Safety
///
/// `resp` must be a valid [`HewHttpResponse`] pointer, or null.
/// `name` must be a live managed string handle, or null.
#[no_mangle]
pub unsafe extern "C" fn hew_http_response_header(
    resp: *const HewHttpResponse,
    name: *const HewString,
) -> *mut HewString {
    clear_http_last_error();
    if resp.is_null() {
        set_http_last_error_classified(
            HTTP_ERR_INVALID_REQUEST,
            0,
            0,
            "http.response.header: invalid response handle",
        );
        return std::ptr::null_mut();
    }
    // SAFETY: name is a borrowed managed string; null means empty.
    let name = unsafe { string_as_str(name) };
    if name.contains('\0') {
        set_http_last_error_classified(
            HTTP_ERR_INVALID_REQUEST,
            0,
            0,
            "http.response.header: name contains NUL",
        );
        return std::ptr::null_mut();
    }
    if name.is_empty() {
        set_http_last_error_classified(
            HTTP_ERR_INVALID_REQUEST,
            0,
            0,
            "http.response.header: header name is empty",
        );
        return std::ptr::null_mut();
    }
    if http::HeaderName::from_bytes(name.as_bytes()).is_err() {
        set_http_last_error_classified(
            HTTP_ERR_INVALID_REQUEST,
            0,
            0,
            format!("http.response.header: invalid header name `{name}`"),
        );
        return std::ptr::null_mut();
    }
    // SAFETY: the caller lends a live response or null.
    unsafe { response_header(resp, name) }
}

/// Whether a response contains a header, including a header with an empty value.
///
/// # Safety
/// `resp` must be a live response or null; `name` must be a live managed string or null.
#[no_mangle]
pub unsafe extern "C" fn hew_http_response_has_header(
    resp: *const HewHttpResponse,
    name: *const HewString,
) -> bool {
    // SAFETY: the caller lends the response and managed name for this call.
    let (Some(response), name) = (unsafe { resp.as_ref() }, unsafe { string_as_str(name) }) else {
        return false;
    };
    // SAFETY: captured headers belong to the live response.
    unsafe { response.headers.as_ref() }.is_some_and(|headers| {
        headers
            .iter()
            .any(|(key, _)| key.eq_ignore_ascii_case(name))
    })
}

unsafe fn response_header(resp: *const HewHttpResponse, name: &str) -> *mut HewString {
    if resp.is_null() {
        return std::ptr::null_mut();
    }
    // SAFETY: the caller lends a live response and its captured headers.
    let response = unsafe { &*resp };
    if response.headers.is_null() {
        return std::ptr::null_mut();
    }
    // SAFETY: headers are owned by the live response.
    let headers = unsafe { &*response.headers };
    headers
        .iter()
        .find(|(key, _)| key.eq_ignore_ascii_case(name))
        .map_or(std::ptr::null_mut(), |(_, value)| string_from_str(value))
}

/// Get the `content-type` response header.
///
/// Convenience shorthand for `hew_http_response_header(resp, "content-type")`.
/// Returns an owned managed string (empty if not present). Returns null if
/// `resp` is null.
///
/// # Safety
///
/// `resp` must be a valid [`HewHttpResponse`] pointer, or null.
#[must_use]
pub unsafe extern "C" fn hew_http_response_content_type(
    resp: *const HewHttpResponse,
) -> *mut HewString {
    clear_http_last_error();
    // SAFETY: the caller lends a live response or null.
    unsafe { response_header(resp, "content-type") }
}

/// Return a new `Vec<(String, String)>` containing all captured response headers.
///
/// Each element is a `(name, value)` pair of managed strings.  The
/// returned `HewVec` is backed by an owned-element descriptor
/// (`string_pair_elem_layout`) so that Hew's compiled destructor can call
/// `hew_vec_free_owned` when the binding goes out of scope — freeing both
/// strings in every pair via `string_pair_drop_thunk`.
///
/// Records a classified `InvalidRequest` error and returns an empty vector if
/// `resp` is null or represents a failed response (`status_code < 0`).
/// Allocation failure records an error and returns null.
///
/// # Safety
///
/// `resp` must be a valid [`HewHttpResponse`] pointer, or null.
#[no_mangle]
pub unsafe extern "C" fn hew_http_response_headers(resp: *const HewHttpResponse) -> *mut HewVec {
    clear_http_last_error();
    // Build an owned-element Vec backed by the string-pair descriptor.  The
    // Hew drop spine calls `hew_vec_free_owned` on this binding, which invokes
    // `string_pair_drop_thunk` on every live element.
    let layout = string_pair_elem_layout();
    // SAFETY: `layout` is a fully-populated descriptor on the caller's stack;
    // `hew_vec_new_with_elem_layout` copies it into the vec's inline storage.
    let mut vec = unsafe { hew_cabi::vec::hew_vec_new_with_elem_layout(&raw const layout) };
    if vec.is_null() {
        http_allocation_failed(
            "hew_http_response_headers",
            "allocating response header vector",
        );
        return std::ptr::null_mut();
    }
    if resp.is_null() {
        set_http_last_error_classified(
            HTTP_ERR_INVALID_REQUEST,
            0,
            0,
            "http.response.headers: invalid response handle",
        );
        return vec;
    }
    // SAFETY: resp is a valid HewHttpResponse per caller contract.
    let r = unsafe { &*resp };
    if r.status_code < 0 {
        set_http_last_error_classified(
            HTTP_ERR_INVALID_REQUEST,
            0,
            0,
            "http.response.headers: response has no headers",
        );
        return vec;
    }
    if r.headers.is_null() {
        return vec;
    }
    // SAFETY: headers was allocated with Box::into_raw for this response.
    let headers = unsafe { &*r.headers };
    for (name, value) in headers {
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
mod tests {
    use super::*;
    use crate::test_operation::Pending;
    use crate::test_string::{ManagedBytes, ManagedString};
    use std::ffi::CString;
    use std::ptr;

    #[test]
    fn capture_headers_rejects_non_utf8_value_instead_of_dropping_it() {
        let mut headers = reqwest::header::HeaderMap::new();
        headers.insert(
            reqwest::header::HeaderName::from_static("x-opaque"),
            reqwest::header::HeaderValue::from_bytes(&[0x80]).unwrap(),
        );
        let err = capture_headers(&headers).unwrap_err();
        assert_eq!(err.kind, HTTP_ERR_INVALID_UTF8);
        assert_eq!(
            err.message,
            "response header `x-opaque` contains bytes that cannot be represented as a Hew string"
        );
    }

    #[test]
    fn capture_headers_preserves_utf8_values() {
        let mut headers = reqwest::header::HeaderMap::new();
        headers.insert(
            reqwest::header::HeaderName::from_static("x-test"),
            reqwest::header::HeaderValue::from_bytes("café".as_bytes()).unwrap(),
        );
        let pairs = capture_headers(&headers).unwrap();
        assert_eq!(pairs.as_slice(), &[("x-test".into(), "café".into())]);
    }

    /// Read a response and free it; returns its status with its body, or with
    /// the error when it has none.
    ///
    /// # Safety
    /// `resp` must be a valid non-null `*mut HewHttpResponse`.
    unsafe fn take_response(resp: *mut HewHttpResponse) -> (i32, String) {
        assert!(!resp.is_null());
        // SAFETY: resp is live until it is freed here.
        unsafe {
            let status = hew_http_response_status(resp);
            let text = if status < 0 {
                get_http_last_error()
            } else {
                let body = body_bytes(resp);
                assert_eq!(get_http_last_error(), "");
                String::from_utf8(body).unwrap()
            };
            hew_http_response_free(resp);
            (status, text)
        }
    }

    /// Read a response's whole body the way a program does.
    fn body_bytes(resp: *const HewHttpResponse) -> Vec<u8> {
        read(resp, hew_async_http_response_body)
    }

    fn next_chunk(resp: *const HewHttpResponse) -> Vec<u8> {
        read(resp, hew_async_http_response_chunk)
    }

    type Submit =
        unsafe extern "C" fn(*const HewHttpResponse, *const HewWaker) -> *const HewAsyncIo;

    fn read(resp: *const HewHttpResponse, submit: Submit) -> Vec<u8> {
        let unset = bytes_of(&[]);
        // SAFETY: each test passes null or a live response, and the adapter
        // takes reads of a body.
        let read = unsafe {
            Pending::start(|waker| submit(resp, waker))
                .take(unset, hew_async_http_take_response_bytes)
        };
        ManagedBytes::owning(read).as_slice().to_vec()
    }

    fn body_text(resp: *const HewHttpResponse) -> Option<String> {
        // SAFETY: as in `read`; the test owns the string.
        unsafe {
            let text = Pending::start(|waker| hew_async_http_response_body(resp, waker))
                .take(ptr::null_mut(), hew_async_http_take_response_text);
            let copy = (!text.is_null()).then(|| string_as_str(text).to_owned());
            string_release(text);
            copy
        }
    }

    /// The whole body of the answer, as a blocking call.
    fn fetch(
        url: String,
        method: &str,
        limit: usize,
        timeout: Option<Duration>,
    ) -> Result<Vec<u8>, HttpFailure> {
        runtime().unwrap().block_on(async {
            let outbound = Outbound {
                method: method.to_owned(),
                url,
                body: None,
                headers: Vec::new(),
                post_quantum: false,
            };
            let reply = execute_request(outbound, limit, timeout).await?;
            let body = reply.body.receive(Arrived::whole).await?;
            Ok(body.to_vec())
        })
    }

    /// Build a Hew `Vec<(String, String)>` populated with the provided `(name, value)` pairs.
    ///
    /// Produces a descriptor-backed `HewVec` of `HewStringPair` elements,
    /// matching the ABI emitted for Hew `Vec<(string, string)>`.
    unsafe fn make_tuple_vec(pairs: &[(&str, &str)]) -> *mut HewVec {
        let layout = string_pair_elem_layout();
        // SAFETY: the descriptor matches HewStringPair and is copied into the Vec.
        let mut vec = unsafe { hew_cabi::vec::hew_vec_new_with_elem_layout(&raw const layout) };
        assert!(!vec.is_null(), "test setup must allocate a HewVec");
        for (name, value) in pairs {
            let pair = HewStringPair {
                name: string_from_str(name),
                value: string_from_str(value),
            };
            // SAFETY: vec is descriptor-backed and pair matches its element layout.
            unsafe {
                hew_cabi::vec::hew_vec_push_owned(
                    &raw mut vec,
                    std::ptr::addr_of!(pair).cast::<c_void>(),
                );
                string_release(pair.name);
                string_release(pair.value);
            };
        }
        vec
    }

    // -- Existing tests (request null/unsupported) --------------------

    #[test]
    fn request_null_method_returns_error() {
        let url = CString::new("http://example.com").unwrap();
        // SAFETY: method is null (invalid), url is valid.
        let resp =
            unsafe { hew_http_request(ptr::null(), url.as_ptr(), ptr::null(), ptr::null(), 0) };
        // SAFETY: resp is a valid error response.
        let (status, body) = unsafe { take_response(resp) };
        assert_eq!(status, -1);
        assert!(!body.is_empty());
    }

    #[test]
    fn request_null_url_returns_error() {
        let method = CString::new("GET").unwrap();
        // SAFETY: url is null (invalid), method is valid.
        let resp =
            unsafe { hew_http_request(method.as_ptr(), ptr::null(), ptr::null(), ptr::null(), 0) };
        // SAFETY: resp is a valid error response.
        let (status, body) = unsafe { take_response(resp) };
        assert_eq!(status, -1);
        assert!(!body.is_empty());
    }

    #[test]
    fn request_unsupported_method_returns_error() {
        let method = CString::new("TRACE").unwrap();
        let url = CString::new("http://example.com").unwrap();
        // SAFETY: both are valid C strings.
        let resp =
            unsafe { hew_http_request(method.as_ptr(), url.as_ptr(), ptr::null(), ptr::null(), 0) };
        // SAFETY: resp is a valid error response.
        let (status, body) = unsafe { take_response(resp) };
        assert_eq!(status, -1);
        assert!(body.contains("unsupported"));
    }

    #[test]
    fn request_header_count_zero_is_accepted() {
        let method = CString::new("GET").unwrap();
        let url = CString::new("http://localhost:0/").unwrap();
        // SAFETY: method and url are valid C strings; headers is null.
        let resp =
            unsafe { hew_http_request(method.as_ptr(), url.as_ptr(), ptr::null(), ptr::null(), 0) };
        // SAFETY: resp is a valid error response.
        let (status, _body) = unsafe { take_response(resp) };
        assert_eq!(status, -1);
    }

    #[test]
    fn response_status_accessor_returns_code() {
        let resp = build_response(201, Some(Body::of(b"created")), std::ptr::null_mut());
        // SAFETY: resp is a valid HewHttpResponse from build_response.
        assert_eq!(unsafe { hew_http_response_status(resp) }, 201);
        // SAFETY: resp is a valid HewHttpResponse.
        unsafe { hew_http_response_free(resp) };
    }

    #[test]
    fn response_status_accessor_null_returns_minus_one() {
        // SAFETY: Null pointer is explicitly handled.
        assert_eq!(unsafe { hew_http_response_status(ptr::null()) }, -1);
    }

    #[test]
    fn a_body_is_read_again_in_either_form() {
        let resp = build_response(200, Some(Body::of(b"hello")), ptr::null_mut());
        assert_eq!(body_text(resp).as_deref(), Some("hello"));
        assert_eq!(body_bytes(resp), b"hello");
        assert_eq!(body_text(resp).as_deref(), Some("hello"));
        assert_eq!(get_http_last_error(), "");
        // SAFETY: resp is freed exactly once.
        unsafe { hew_http_response_free(resp) };
    }

    #[test]
    fn a_binary_body_is_read_as_bytes_and_refused_as_text() {
        let resp = build_response(200, Some(Body::of(b"\xffa\0b")), ptr::null_mut());
        assert_eq!(body_text(resp), None);
        assert_eq!(hew_http_last_error_kind(), HTTP_ERR_INVALID_UTF8);
        assert_eq!(body_bytes(resp), b"\xffa\0b");
        assert_eq!(hew_http_last_error_kind(), HTTP_ERR_NONE);
        // SAFETY: resp is freed exactly once.
        unsafe { hew_http_response_free(resp) };
        assert_eq!(body_bytes(ptr::null()), b"");
        assert_eq!(hew_http_last_error_kind(), HTTP_ERR_INVALID_REQUEST);
    }

    #[test]
    fn a_body_taken_as_a_stream_belongs_to_it() {
        let resp = build_response(200, Some(Body::of(b"hello")), ptr::null_mut());
        // The stream still gets a body that was read before.
        assert_eq!(body_bytes(resp), b"hello");
        // SAFETY: resp is live.
        let stream = unsafe { hew_http_response_take_body(resp) };
        assert_eq!(body_text(resp), None);
        assert_eq!(hew_http_last_error_kind(), HTTP_ERR_BODY_TAKEN);
        // SAFETY: resp is live, and the failed response is freed here.
        unsafe {
            let again = hew_http_response_take_body(resp);
            assert_eq!(hew_http_last_error_kind(), HTTP_ERR_BODY_TAKEN);
            assert_eq!(hew_http_response_status(again), -1);
            hew_http_response_free(again);
            hew_http_response_free(resp);
        }
        assert_eq!(next_chunk(stream), b"hello");
        assert_eq!(next_chunk(stream), b"");
        assert_eq!(next_chunk(stream), b"");
        assert_eq!(hew_http_last_error_kind(), HTTP_ERR_NONE);
        // SAFETY: the stream's response is freed exactly once.
        unsafe { hew_http_response_free(stream) };
    }

    /// Answer one request with `head`, then with each part as it is sent.
    /// The connection closes when the sender goes.
    fn serve_in_parts(
        head: &'static str,
    ) -> (
        String,
        mpsc::Sender<&'static [u8]>,
        thread::JoinHandle<bool>,
    ) {
        use std::io::{Read as _, Write as _};
        let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
        let url = format!("http://{}/", listener.local_addr().unwrap());
        let (parts, due) = mpsc::channel::<&'static [u8]>();
        let server = thread::spawn(move || {
            let (mut stream, _) = listener.accept().unwrap();
            read_method(&mut stream).unwrap();
            stream.write_all(head.as_bytes()).unwrap();
            for part in due {
                stream.write_all(part).unwrap();
            }
            stream.shutdown(std::net::Shutdown::Write).unwrap();
            // Whether the client left without an error.
            matches!(stream.read(&mut [0]), Ok(0))
        });
        (url, parts, server)
    }

    fn get(url: &str) -> *mut HewHttpResponse {
        // SAFETY: make_tuple_vec returns a live, empty vector, freed once.
        unsafe {
            let headers = make_tuple_vec(&[]);
            let resp = send(
                &ManagedString::new("GET"),
                &ManagedString::new(url),
                headers,
            );
            hew_cabi::vec::hew_vec_free(headers);
            resp
        }
    }

    #[test]
    fn a_response_is_here_before_its_body_and_a_read_given_up_loses_nothing() {
        let (url, parts, server) =
            serve_in_parts("HTTP/1.1 200 OK\r\nContent-Length: 6\r\nConnection: close\r\n\r\n");
        let resp = get(&url);
        // SAFETY: resp is live until it is freed below.
        assert_eq!(unsafe { hew_http_response_status(resp) }, 200);
        parts.send(b"abc").unwrap();
        // SAFETY: resp is live through the submission.
        let first = Pending::start(|waker| unsafe { hew_async_http_response_body(resp, waker) });
        assert!(first.is_pending());
        first.cancel();
        parts.send(b"def").unwrap();
        assert_eq!(body_text(resp).as_deref(), Some("abcdef"));
        drop(parts);
        // SAFETY: resp is freed exactly once.
        unsafe { hew_http_response_free(resp) };
        server.join().unwrap();
    }

    #[test]
    fn chunks_arrive_as_they_are_sent_past_the_limit_of_a_whole_body() {
        // Announces 1 GiB; the whole body is refused before it arrives.
        let (url, parts, server) =
            serve_in_parts("HTTP/1.1 200 OK\r\nContent-Length: 1073741824\r\n\r\n");
        let resp = get(&url);
        assert_eq!(body_bytes(resp), b"");
        assert_eq!(hew_http_last_error_kind(), HTTP_ERR_BODY_TOO_LARGE);
        assert_eq!(hew_http_last_error_limit(), 10 * 1024 * 1024);
        // SAFETY: resp is live.
        let stream = unsafe { hew_http_response_take_body(resp) };
        parts.send(b"one").unwrap();
        assert_eq!(next_chunk(stream), b"one");
        parts.send(b"two").unwrap();
        assert_eq!(next_chunk(stream), b"two");
        // The peer leaves before the body's end, and every later read says so.
        drop(parts);
        for _ in 0..2 {
            assert_eq!(next_chunk(stream), b"");
            assert_eq!(hew_http_last_error_kind(), HTTP_ERR_PROTOCOL);
        }
        // SAFETY: both are freed exactly once.
        unsafe {
            hew_http_response_free(stream);
            hew_http_response_free(resp);
        }
        server.join().unwrap();
    }

    #[test]
    fn freeing_an_unread_response_closes_its_connection() {
        use std::io::{Read as _, Write as _};
        let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
        let url = format!("http://{}/", listener.local_addr().unwrap());
        let peer = thread::spawn(move || {
            let (mut stream, _) = listener.accept().unwrap();
            read_method(&mut stream).unwrap();
            stream
                .write_all(b"HTTP/1.1 200 OK\r\nContent-Length: 9\r\n\r\nabc")
                .unwrap();
            // Nothing else is sent, so only the client's leaving ends this.
            stream.read(&mut [0]).unwrap_or(0)
        });
        let resp = get(&url);
        // SAFETY: resp is freed exactly once.
        unsafe { hew_http_response_free(resp) };
        assert_eq!(peer.join().unwrap(), 0);
    }

    #[test]
    fn response_header_lookup_case_insensitive() {
        clear_http_last_error();
        let headers = Box::into_raw(Box::new(vec![(
            "Content-Type".to_string(),
            "application/json".to_string(),
        )]));
        let resp = build_response(200, Some(Body::of(b"")), headers);
        let name = ManagedString::new("content-type");
        // SAFETY: resp and name are valid.
        let h = unsafe { hew_http_response_header(resp, name.as_ptr()) };
        // SAFETY: h is an owned managed string.
        let val = unsafe { string_as_str(h) }.to_owned();
        // SAFETY: h is the outstanding managed string owner.
        unsafe { string_release(h) };
        // SAFETY: resp is still valid.
        unsafe { hew_http_response_free(resp) };
        assert_eq!(val, "application/json");
    }

    #[test]
    fn managed_header_fields_reject_nul_without_consuming_inputs() {
        let method = ManagedString::new("GET");
        let url = ManagedString::new("http://127.0.0.1:1/");
        for fields in [[("X-Name\0Suffix", "value")], [("X-Name", "value\0tail")]] {
            // SAFETY: the fixture returns an owned vector of managed string pairs.
            let headers = unsafe { make_tuple_vec(&fields) };
            // SAFETY: all arguments remain borrowed and live throughout the call.
            let response = send(&method, &url, headers);
            // SAFETY: response is owned here; the rejected headers remain caller-owned.
            let (status, detail) = unsafe { take_response(response) };
            assert_eq!(status, -1);
            assert!(detail.contains("contains NUL"));
            // SAFETY: failed request admission did not consume or modify this vector.
            let pair = unsafe { (*headers).data.cast::<HewStringPair>().read_unaligned() };
            // SAFETY: both managed fields remain borrowed from the vector.
            unsafe {
                assert_eq!(string_as_str(pair.name), fields[0].0);
                assert_eq!(string_as_str(pair.value), fields[0].1);
                hew_cabi::vec::hew_vec_free(headers);
            }
        }
        let response = build_response(200, Some(Body::of(b"")), ptr::null_mut());
        let name = ManagedString::new("x-header\0suffix");
        // SAFETY: the response and managed name remain live through the lookup.
        let value = unsafe { hew_http_response_header(response, name.as_ptr()) };
        assert!(value.is_null());
        assert_eq!(
            get_http_last_error(),
            "http.response.header: name contains NUL"
        );
        // SAFETY: response is still the caller's outstanding owner.
        unsafe { hew_http_response_free(response) };
    }

    #[test]
    fn response_header_missing_returns_empty_string() {
        let resp = build_response(200, Some(Body::of(b"")), std::ptr::null_mut());
        let name = ManagedString::new("x-missing");
        // SAFETY: resp and name are valid.
        let h = unsafe { hew_http_response_header(resp, name.as_ptr()) };
        // SAFETY: h is an owned managed string.
        let val = unsafe { string_as_str(h) }.to_owned();
        // SAFETY: h is the outstanding managed string owner.
        unsafe { string_release(h) };
        // SAFETY: resp is still valid.
        unsafe { hew_http_response_free(resp) };
        assert_eq!(val, "");
    }

    #[test]
    fn response_content_type_returns_header() {
        let headers = Box::into_raw(Box::new(vec![(
            "content-type".to_string(),
            "text/plain".to_string(),
        )]));
        let resp = build_response(200, Some(Body::of(b"")), headers);
        // SAFETY: resp is a valid HewHttpResponse.
        let ct = unsafe { hew_http_response_content_type(resp) };
        // SAFETY: ct is an owned managed string.
        let val = unsafe { string_as_str(ct) }.to_owned();
        // SAFETY: ct is the outstanding managed string owner.
        unsafe { string_release(ct) };
        // SAFETY: resp is still valid.
        unsafe { hew_http_response_free(resp) };
        assert_eq!(val, "text/plain");
    }

    // -- Null/empty input guards --------------------------------------

    #[test]
    fn get_null_url_returns_error_response() {
        // SAFETY: passing null is the tested scenario.
        let resp = unsafe { hew_http_get(ptr::null()) };
        assert!(
            !resp.is_null(),
            "null URL should return error response, not null"
        );
        // SAFETY: resp is a valid error response.
        let (status, body) = unsafe { take_response(resp) };
        assert_eq!(status, -1);
        assert!(body.contains("invalid argument"));
    }

    #[test]
    fn post_null_url_returns_error_response() {
        let ct = CString::new("text/plain").unwrap();
        let body = CString::new("hello").unwrap();
        // SAFETY: url is null (tested scenario); ct and body are valid.
        let resp = unsafe { hew_http_post(ptr::null(), ct.as_ptr(), body.as_ptr()) };
        // SAFETY: resp is a valid error response.
        let (status, _) = unsafe { take_response(resp) };
        assert_eq!(status, -1);
    }

    #[test]
    fn post_null_content_type_returns_error_response() {
        let url = CString::new("http://localhost:1/test").unwrap();
        let body = CString::new("hello").unwrap();
        // SAFETY: content_type is null (tested scenario); url and body valid.
        let resp = unsafe { hew_http_post(url.as_ptr(), ptr::null(), body.as_ptr()) };
        // SAFETY: resp is a valid error response.
        let (status, _) = unsafe { take_response(resp) };
        assert_eq!(status, -1);
    }

    #[test]
    fn post_null_body_returns_error_response() {
        let url = CString::new("http://localhost:1/test").unwrap();
        let ct = CString::new("text/plain").unwrap();
        // SAFETY: body is null (tested scenario); url and ct are valid.
        let resp = unsafe { hew_http_post(url.as_ptr(), ct.as_ptr(), ptr::null()) };
        // SAFETY: resp is a valid error response.
        let (status, _) = unsafe { take_response(resp) };
        assert_eq!(status, -1);
    }

    // -- Response free ------------------------------------------------

    #[test]
    fn response_free_null_is_noop() {
        // SAFETY: null is explicitly handled by hew_http_response_free.
        unsafe { hew_http_response_free(ptr::null_mut()) };
    }

    // -- Response body edge cases -------------------------------------

    #[test]
    fn response_header_null_name_returns_empty() {
        let resp = build_response(200, Some(Body::of(b"")), ptr::null_mut());
        // SAFETY: name is null (tested scenario); resp is valid.
        let h = unsafe { hew_http_response_header(resp, ptr::null()) };
        // SAFETY: h is an owned managed string.
        let val = unsafe { string_as_str(h) }.to_owned();
        // SAFETY: h is the outstanding managed string owner.
        unsafe { string_release(h) };
        // SAFETY: resp is still valid.
        unsafe { hew_http_response_free(resp) };
        assert_eq!(val, "");
    }

    #[test]
    fn response_header_null_resp_returns_empty() {
        let name = ManagedString::new("x-test");
        // SAFETY: resp is null (tested scenario); name is valid.
        let h = unsafe { hew_http_response_header(ptr::null(), name.as_ptr()) };
        // SAFETY: h is an owned managed string.
        let val = unsafe { string_as_str(h) }.to_owned();
        // SAFETY: h is the outstanding managed string owner.
        unsafe { string_release(h) };
        assert_eq!(val, "");
    }

    #[test]
    fn response_content_type_null_resp_returns_empty() {
        // SAFETY: resp is null (tested scenario).
        let ct = unsafe { hew_http_response_content_type(ptr::null()) };
        // SAFETY: ct is an owned managed string.
        let val = unsafe { string_as_str(ct) }.to_owned();
        // SAFETY: ct is the outstanding managed string owner.
        unsafe { string_release(ct) };
        assert_eq!(val, "");
    }

    #[test]
    fn response_multiple_headers_finds_correct_one() {
        let headers = Box::into_raw(Box::new(vec![
            ("X-Request-Id".to_string(), "abc-123".to_string()),
            ("Content-Type".to_string(), "application/json".to_string()),
            ("X-Rate-Limit".to_string(), "100".to_string()),
        ]));
        let resp = build_response(200, Some(Body::of(b"")), headers);
        let name = ManagedString::new("X-RATE-LIMIT");
        // SAFETY: resp and name are valid.
        let h = unsafe { hew_http_response_header(resp, name.as_ptr()) };
        // SAFETY: h is an owned managed string.
        let val = unsafe { string_as_str(h) }.to_owned();
        // SAFETY: h is the outstanding managed string owner.
        unsafe { string_release(h) };
        // SAFETY: resp is still valid.
        unsafe { hew_http_response_free(resp) };
        assert_eq!(val, "100");
    }

    // -- Response headers() accessor ----------------------------------

    #[test]
    fn response_headers_null_resp_records_invalid_request_error() {
        // SAFETY: null is explicitly handled; returns a valid empty vec and records an error.
        let vec = unsafe { hew_http_response_headers(ptr::null()) };
        assert!(!vec.is_null());
        assert_eq!(hew_http_last_error_kind(), HTTP_ERR_INVALID_REQUEST);
        assert!(get_http_last_error().contains("invalid response handle"));
        // SAFETY: vec was just allocated by hew_http_response_headers.
        let len = unsafe { hew_cabi::vec::hew_vec_len(vec) };
        assert_eq!(len, 0);
        // SAFETY: vec is a valid HewVec; no string elements to free (ElemKind::Plain, len=0).
        unsafe { hew_cabi::vec::hew_vec_free(vec) };
    }

    #[test]
    fn response_headers_error_response_records_invalid_request_error() {
        let resp = error_response();
        // SAFETY: resp is a valid failed HewHttpResponse (status_code == -1).
        let vec = unsafe { hew_http_response_headers(resp) };
        assert!(!vec.is_null());
        assert_eq!(hew_http_last_error_kind(), HTTP_ERR_INVALID_REQUEST);
        assert!(get_http_last_error().contains("no headers"));
        // SAFETY: vec and resp are owned here.
        unsafe {
            hew_cabi::vec::hew_vec_free(vec);
            hew_http_response_free(resp);
        }
    }

    #[test]
    fn response_headers_no_headers_field_returns_empty_vec() {
        let resp = build_response(200, Some(Body::of(b"")), ptr::null_mut());
        // SAFETY: resp is a valid HewHttpResponse with null headers.
        let vec = unsafe { hew_http_response_headers(resp) };
        assert!(!vec.is_null());
        // SAFETY: vec was allocated by hew_http_response_headers.
        let len = unsafe { hew_cabi::vec::hew_vec_len(vec) };
        assert_eq!(len, 0);
        // SAFETY: vec is a valid HewVec; no elements to free.
        unsafe { hew_cabi::vec::hew_vec_free(vec) };
        // SAFETY: resp is still valid.
        unsafe { hew_http_response_free(resp) };
    }

    #[test]
    fn response_headers_returns_all_pairs_in_order() {
        clear_http_last_error();
        let headers = Box::into_raw(Box::new(vec![
            ("content-type".to_string(), "application/json".to_string()),
            ("x-request-id".to_string(), "abc-123".to_string()),
        ]));
        let resp = build_response(200, Some(Body::of(b"")), headers);
        // SAFETY: resp is a valid HewHttpResponse.
        let vec = unsafe { hew_http_response_headers(resp) };
        assert!(!vec.is_null());
        // SAFETY: vec is valid.
        let len = unsafe { hew_cabi::vec::hew_vec_len(vec) };
        assert_eq!(len, 2);

        // Read and verify each borrowed (name, value) pair.
        for i in 0..2i64 {
            let index = usize::try_from(i).expect("non-negative in-bounds test index");
            // SAFETY: vec is valid and i is in range.
            let elem_ptr = unsafe { (*vec).data.add(index * (*vec).elem_size) };
            // SAFETY: elem_ptr addresses one complete HewStringPair slot.
            let pair = unsafe { elem_ptr.cast::<HewStringPair>().read_unaligned() };
            // SAFETY: name and value are borrowed managed strings from hew_http_response_headers.
            let name = unsafe { string_as_str(pair.name) }.to_owned();
            // SAFETY: pair.value is an owned managed string from hew_http_response_headers.
            let value = unsafe { string_as_str(pair.value) }.to_owned();
            if i == 0 {
                assert_eq!(name, "content-type");
                assert_eq!(value, "application/json");
            } else {
                assert_eq!(name, "x-request-id");
                assert_eq!(value, "abc-123");
            }
        }

        // SAFETY: descriptor-driven free releases both strings in every pair.
        unsafe { hew_cabi::vec::hew_vec_free(vec) };
        // SAFETY: resp is still valid.
        unsafe { hew_http_response_free(resp) };
    }

    #[test]
    fn response_headers_outlive_response_and_clone_release() {
        let headers = Box::into_raw(Box::new(vec![("x-owner".into(), "kept".into())]));
        let response = build_response(200, Some(Body::of(b"body")), headers);
        // SAFETY: the response owns its captured headers until release below.
        let values = unsafe { hew_http_response_headers(response) };
        // SAFETY: values is an owned descriptor-backed vector; the clone is independent.
        let cloned = unsafe { hew_cabi::vec::hew_vec_clone_owned(values) };
        // SAFETY: each released object is an outstanding owner.
        unsafe {
            hew_http_response_free(response);
            hew_cabi::vec::hew_vec_free(values);
        }
        // SAFETY: cloned still owns one live string pair.
        let pair = unsafe { (*cloned).data.cast::<HewStringPair>().read_unaligned() };
        // SAFETY: pair strings remain borrowed from cloned.
        unsafe {
            assert_eq!(string_as_str(pair.name), "x-owner");
            assert_eq!(string_as_str(pair.value), "kept");
            hew_cabi::vec::hew_vec_free(cloned);
        }
    }

    #[test]
    fn response_headers_single_pair_roundtrip() {
        let headers = Box::into_raw(Box::new(vec![(
            "x-custom".to_string(),
            "my-value".to_string(),
        )]));
        let resp = build_response(200, Some(Body::of(b"")), headers);
        // SAFETY: resp is a valid HewHttpResponse.
        let vec = unsafe { hew_http_response_headers(resp) };
        assert!(!vec.is_null());
        // SAFETY: vec is valid.
        assert_eq!(unsafe { hew_cabi::vec::hew_vec_len(vec) }, 1);

        // SAFETY: index 0 is in range.
        let elem_ptr = unsafe { (*vec).data };
        // SAFETY: elem_ptr addresses one complete HewStringPair slot.
        let pair = unsafe { elem_ptr.cast::<HewStringPair>().read_unaligned() };
        // SAFETY: pointers are borrowed managed strings from hew_http_response_headers.
        let name = unsafe { string_as_str(pair.name) }.to_owned();
        // SAFETY: pair.value is an owned managed string from hew_http_response_headers.
        let value = unsafe { string_as_str(pair.value) }.to_owned();
        assert_eq!(name, "x-custom");
        assert_eq!(value, "my-value");

        // SAFETY: descriptor-driven free releases both strings in the pair.
        unsafe { hew_cabi::vec::hew_vec_free(vec) };
        // SAFETY: resp is still valid.
        unsafe { hew_http_response_free(resp) };
    }

    #[test]
    fn current_thread_async_host_can_call_the_synchronous_http_abi() {
        let (addr, server) = start_echo_server(200, "embedded");
        let url = CString::new(addr).unwrap();
        let runtime = tokio::runtime::Builder::new_current_thread()
            .build()
            .unwrap();
        let (status, body) = runtime.block_on(async {
            // SAFETY: url and the returned response are valid through this call.
            unsafe { take_response(hew_http_get(url.as_ptr())) }
        });
        server.join().unwrap();
        assert_eq!((status, body.as_str()), (200, "embedded"));
    }

    // -- Invalid URL (actual network) ---------------------------------

    #[test]
    fn https_client_offers_hybrid_key_exchange_by_default() {
        crate::net_error_slot_test_support::run_in_isolated_test_process(
            "http::client::tests::https_client_offers_hybrid_key_exchange_by_default",
            &[("NO_PROXY", "*"), ("no_proxy", "*")],
            || {
                let (port, server) = crate::tls::tests::serve_untrusted_peer();

                let url = CString::new(format!("https://localhost:{port}/")).expect("URL");
                // SAFETY: URL and response are valid through the call.
                let (status, _) = unsafe { take_response(hew_http_get(url.as_ptr())) };
                assert_eq!(status, -1, "HTTPS must reject the private test CA");
                assert_eq!(
                    server.join().expect("HTTPS peer"),
                    rustls::NamedGroup::X25519MLKEM768,
                );
            },
        );
    }

    fn post_quantum_get(url: String) -> Result<Reply, HttpFailure> {
        runtime().unwrap().block_on(execute_request(
            Outbound {
                method: "GET".to_owned(),
                url,
                body: None,
                headers: Vec::new(),
                post_quantum: true,
            },
            MAX_BODY_BYTES,
            Some(Duration::from_secs(5)),
        ))
    }

    #[test]
    fn a_post_quantum_request_refuses_every_other_connection() {
        crate::net_error_slot_test_support::run_in_isolated_test_process(
            "http::client::tests::a_post_quantum_request_refuses_every_other_connection",
            &[("NO_PROXY", "*"), ("no_proxy", "*")],
            || {
                let (port, server) = crate::tls::tests::serve_classical_peer();
                let refused = post_quantum_get(format!("https://localhost:{port}/"));
                assert_eq!(refused.err().unwrap().kind, HTTP_ERR_CONNECT);
                server.join().expect("classical peer");

                // A hybrid server gets as far as its untrusted certificate.
                let (port, server) = crate::tls::tests::serve_untrusted_peer();
                let refused = post_quantum_get(format!("https://localhost:{port}/"));
                assert_eq!(refused.err().unwrap().kind, HTTP_ERR_CONNECT);
                assert_eq!(
                    server.join().expect("hybrid peer"),
                    rustls::NamedGroup::X25519MLKEM768,
                );

                // So does the client that sends a request again.
                let (port, server) = crate::tls::tests::serve_classical_peer();
                let again = http_client(true, false).unwrap();
                let refused = runtime()
                    .unwrap()
                    .block_on(again.get(format!("https://localhost:{port}/")).send());
                assert!(refused.unwrap_err().is_connect());
                server.join().expect("classical peer");

                let plain = post_quantum_get("http://localhost:1/".to_owned());
                assert_eq!(plain.err().unwrap().kind, HTTP_ERR_INVALID_REQUEST);
            },
        );
    }

    #[test]
    fn get_invalid_url_returns_transport_error() {
        let url = CString::new("http://[::1]:0/this-will-fail").unwrap();
        // SAFETY: url is a valid C string.
        let resp = unsafe { hew_http_get(url.as_ptr()) };
        assert!(!resp.is_null());
        // SAFETY: resp is a valid response.
        let (status, _body) = unsafe { take_response(resp) };
        assert_eq!(status, -1, "unreachable URL should yield transport error");
    }

    #[test]
    fn post_invalid_url_returns_transport_error() {
        let url = CString::new("http://[::1]:0/this-will-fail").unwrap();
        let ct = CString::new("text/plain").unwrap();
        let body = CString::new("test").unwrap();
        // SAFETY: all pointers are valid C strings.
        let resp = unsafe { hew_http_post(url.as_ptr(), ct.as_ptr(), body.as_ptr()) };
        assert!(!resp.is_null());
        // SAFETY: resp is a valid response.
        let (status, _) = unsafe { take_response(resp) };
        assert_eq!(status, -1);
    }

    #[test]
    fn request_get_invalid_url_returns_transport_error() {
        let method = CString::new("GET").unwrap();
        let url = CString::new("http://[::1]:0/nope").unwrap();
        // SAFETY: method and url are valid C strings.
        let resp =
            unsafe { hew_http_request(method.as_ptr(), url.as_ptr(), ptr::null(), ptr::null(), 0) };
        assert!(!resp.is_null());
        // SAFETY: resp is a valid response.
        let (status, _) = unsafe { take_response(resp) };
        assert_eq!(status, -1);
    }

    // -- hew_http_request with headers --------------------------------

    #[test]
    fn request_with_null_header_entries_fails_closed() {
        let (addr, server) = start_echo_server(200, "unexpected");
        let method = CString::new("GET").unwrap();
        let url = CString::new(format!("{addr}/test")).unwrap();
        let headers: [*const c_char; 2] = [ptr::null(), ptr::null()];
        // SAFETY: method and url valid; headers has null entries that must fail closed.
        let resp = unsafe {
            hew_http_request(
                method.as_ptr(),
                url.as_ptr(),
                ptr::null(),
                headers.as_ptr(),
                2,
            )
        };
        assert_eq!(hew_http_last_error_kind(), HTTP_ERR_INVALID_REQUEST);
        // SAFETY: resp is a valid response.
        let (status, _) = unsafe { take_response(resp) };
        assert_eq!(status, -1);

        // Shut down the unused echo server cleanly by sending one valid request.
        // SAFETY: url is a valid NUL-terminated C string.
        let ok_resp = unsafe { hew_http_get(url.as_ptr()) };
        // SAFETY: ok_resp was returned by hew_http_get.
        unsafe { hew_http_response_free(ok_resp) };
        server.join().unwrap();
    }

    #[test]
    fn request_with_malformed_or_non_utf8_header_fails_closed() {
        let (addr, server) = start_echo_server(200, "unexpected");
        let method = CString::new("GET").unwrap();
        let url = CString::new(format!("{addr}/test")).unwrap();
        let bad_header = CString::new("no-colon-here").unwrap();
        let headers: [*const c_char; 1] = [bad_header.as_ptr()];
        // SAFETY: all pointers are valid.
        let resp = unsafe {
            hew_http_request(
                method.as_ptr(),
                url.as_ptr(),
                ptr::null(),
                headers.as_ptr(),
                1,
            )
        };
        assert_eq!(hew_http_last_error_kind(), HTTP_ERR_INVALID_REQUEST);
        // SAFETY: resp is a valid response.
        let (status, _) = unsafe { take_response(resp) };
        assert_eq!(status, -1);

        let non_utf8_header = CString::new(b"X-Bad: \xff\xfe".as_slice()).unwrap();
        let headers: [*const c_char; 1] = [non_utf8_header.as_ptr()];
        // SAFETY: all pointers are valid.
        let resp = unsafe {
            hew_http_request(
                method.as_ptr(),
                url.as_ptr(),
                ptr::null(),
                headers.as_ptr(),
                1,
            )
        };
        assert_eq!(hew_http_last_error_kind(), HTTP_ERR_INVALID_UTF8);
        // SAFETY: resp is a valid response.
        let (status, _) = unsafe { take_response(resp) };
        assert_eq!(status, -1);

        // SAFETY: url is a valid NUL-terminated C string.
        let ok_resp = unsafe { hew_http_get(url.as_ptr()) };
        // SAFETY: ok_resp was returned by hew_http_get.
        unsafe { hew_http_response_free(ok_resp) };
        server.join().unwrap();
    }

    #[test]
    fn request_hew_rejects_wrong_elem_size_vec() {
        let method = ManagedString::new("GET");
        let url = ManagedString::new("http://example.com");
        // hew_vec_new() produces a Plain-kind vec with elem_size=0, which is not a
        // valid Vec<(String, String)> (expected elem_size = 2 * size_of::<*mut c_char>()).
        // SAFETY: hew_vec_new allocates a valid HewVec handle for the tested failure path.
        let headers = unsafe { hew_cabi::vec::hew_vec_new() };
        let resp = send(&method, &url, headers);
        // SAFETY: resp is a valid error response and headers is still owned by the test.
        let (status, body) = unsafe { take_response(resp) };
        assert_eq!(status, -1);
        assert!(
            body.contains("Vec<(String, String)>") || body.contains("mismatch"),
            "expected type-mismatch error, got: {body}"
        );
        // SAFETY: headers was allocated by hew_vec_new and has not been freed yet.
        unsafe { hew_cabi::vec::hew_vec_free(headers) };
    }

    /// Send a request the way a program does, and wait for its response.
    fn send(
        method: &ManagedString,
        url: &ManagedString,
        headers: *mut HewVec,
    ) -> *mut HewHttpResponse {
        // SAFETY: the inputs outlive the submission, and the operation is a send.
        unsafe {
            Pending::start(|waker| {
                hew_async_http_send(
                    method.as_ptr(),
                    url.as_ptr(),
                    ptr::null(),
                    headers,
                    0,
                    waker,
                )
            })
            .take(ptr::null_mut(), hew_async_http_take_response)
        }
    }

    #[test]
    fn a_request_given_up_is_dropped() {
        use std::io::Read as _;
        let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
        let method = ManagedString::new("GET");
        let url = ManagedString::new(format!("http://{}/", listener.local_addr().unwrap()));
        // SAFETY: make_tuple_vec returns a live, empty Vec<(String, String)> handle.
        let headers = unsafe { make_tuple_vec(&[]) };
        // SAFETY: the inputs outlive the submission.
        let pending = Pending::start(|waker| unsafe {
            hew_async_http_send(
                method.as_ptr(),
                url.as_ptr(),
                ptr::null(),
                headers,
                0,
                waker,
            )
        });
        // SAFETY: the submission copied the headers.
        unsafe { hew_cabi::vec::hew_vec_free(headers) };
        let (mut peer, _) = listener.accept().unwrap();
        let mut sent = Vec::new();
        while !sent.ends_with(b"\r\n\r\n") {
            let mut byte = [0];
            peer.read_exact(&mut byte).unwrap();
            sent.push(byte[0]);
        }
        // The peer never answers; the connection closes without it.
        pending.cancel();
        assert_eq!(peer.read(&mut [0]).unwrap(), 0);
    }

    // -- Loopback integration tests -----------------------------------

    use std::thread;

    fn start_echo_server(
        response_status: u16,
        response_body: &str,
    ) -> (String, thread::JoinHandle<()>) {
        let server = tiny_http::Server::http("127.0.0.1:0").expect("bind to loopback");
        let addr = format!("http://{}", server.server_addr().to_ip().unwrap());
        let body = response_body.to_string();
        let handle = thread::spawn(move || {
            if let Ok(req) = server.recv() {
                let response = tiny_http::Response::from_string(&body)
                    .with_status_code(tiny_http::StatusCode(response_status));
                let _ = req.respond(response);
            }
        });
        (addr, handle)
    }

    #[test]
    fn loopback_get_200_returns_body() {
        let (addr, handle) = start_echo_server(200, "hello from server");
        let url = CString::new(format!("{addr}/test")).unwrap();
        // SAFETY: url is a valid C string.
        let resp = unsafe { hew_http_get(url.as_ptr()) };
        assert!(!resp.is_null());
        // SAFETY: resp is a valid response.
        let (status, body) = unsafe { take_response(resp) };
        assert_eq!(status, 200);
        assert_eq!(body, "hello from server");
        handle.join().unwrap();
    }

    #[test]
    fn loopback_get_404_returns_status_with_body() {
        let (addr, handle) = start_echo_server(404, "not found");
        let url = CString::new(format!("{addr}/missing")).unwrap();
        // SAFETY: url is a valid C string.
        let resp = unsafe { hew_http_get(url.as_ptr()) };
        assert!(!resp.is_null());
        // SAFETY: resp is a valid response.
        let (status, body) = unsafe { take_response(resp) };
        // A 4xx/5xx
        // status still routes through `finish_response` and the server's
        // actual body is preserved, not discarded.
        assert_eq!(status, 404);
        assert_eq!(body, "not found");
        handle.join().unwrap();
    }

    #[test]
    fn loopback_post_sends_body() {
        let server = tiny_http::Server::http("127.0.0.1:0").expect("bind");
        let addr = format!("http://{}", server.server_addr().to_ip().unwrap());

        let handle = thread::spawn(move || {
            let mut req = server.recv().expect("receive request");
            let mut body = String::new();
            req.as_reader().read_to_string(&mut body).unwrap();
            assert_eq!(body, "posted data");
            let response = tiny_http::Response::from_string("accepted")
                .with_status_code(tiny_http::StatusCode(201));
            let _ = req.respond(response);
        });

        let url = CString::new(format!("{addr}/submit")).unwrap();
        let ct = CString::new("text/plain").unwrap();
        let body = CString::new("posted data").unwrap();
        // SAFETY: all pointers are valid C strings.
        let resp = unsafe { hew_http_post(url.as_ptr(), ct.as_ptr(), body.as_ptr()) };
        assert!(!resp.is_null());
        // SAFETY: resp is a valid response.
        let (status, resp_body) = unsafe { take_response(resp) };
        assert_eq!(status, 201);
        assert_eq!(resp_body, "accepted");
        handle.join().unwrap();
    }

    #[test]
    fn loopback_request_put_with_body() {
        let server = tiny_http::Server::http("127.0.0.1:0").expect("bind");
        let addr = format!("http://{}", server.server_addr().to_ip().unwrap());

        let handle = thread::spawn(move || {
            let mut req = server.recv().expect("receive request");
            assert_eq!(req.method().as_str(), "PUT");
            let mut body = String::new();
            req.as_reader().read_to_string(&mut body).unwrap();
            assert_eq!(body, "update payload");
            let response = tiny_http::Response::from_string("updated")
                .with_status_code(tiny_http::StatusCode(200));
            let _ = req.respond(response);
        });

        let method = CString::new("PUT").unwrap();
        let url = CString::new(format!("{addr}/resource")).unwrap();
        let body = CString::new("update payload").unwrap();
        // SAFETY: all pointers are valid C strings.
        let resp = unsafe {
            hew_http_request(method.as_ptr(), url.as_ptr(), body.as_ptr(), ptr::null(), 0)
        };
        assert!(!resp.is_null());
        // SAFETY: resp is a valid response.
        let (status, resp_body) = unsafe { take_response(resp) };
        assert_eq!(status, 200);
        assert_eq!(resp_body, "updated");
        handle.join().unwrap();
    }

    #[test]
    fn loopback_request_delete() {
        let server = tiny_http::Server::http("127.0.0.1:0").expect("bind");
        let addr = format!("http://{}", server.server_addr().to_ip().unwrap());

        let handle = thread::spawn(move || {
            let req = server.recv().expect("receive request");
            assert_eq!(req.method().as_str(), "DELETE");
            let response =
                tiny_http::Response::from_string("").with_status_code(tiny_http::StatusCode(204));
            let _ = req.respond(response);
        });

        let method = CString::new("DELETE").unwrap();
        let url = CString::new(format!("{addr}/item/42")).unwrap();
        // SAFETY: all pointers are valid C strings.
        let resp =
            unsafe { hew_http_request(method.as_ptr(), url.as_ptr(), ptr::null(), ptr::null(), 0) };
        assert!(!resp.is_null());
        // SAFETY: resp is a valid response.
        let (status, _) = unsafe { take_response(resp) };
        assert_eq!(status, 204);
        handle.join().unwrap();
    }

    #[test]
    fn loopback_request_with_custom_headers() {
        let server = tiny_http::Server::http("127.0.0.1:0").expect("bind");
        let addr = format!("http://{}", server.server_addr().to_ip().unwrap());

        let handle = thread::spawn(move || {
            let req = server.recv().expect("receive request");
            let mut found = false;
            for h in req.headers() {
                if h.field.as_str().as_str().eq_ignore_ascii_case("x-custom") {
                    assert_eq!(h.value.as_str(), "test-value");
                    found = true;
                }
            }
            assert!(found, "custom header not found on server side");
            let response =
                tiny_http::Response::from_string("ok").with_status_code(tiny_http::StatusCode(200));
            let _ = req.respond(response);
        });

        let method = CString::new("GET").unwrap();
        let url = CString::new(format!("{addr}/headers")).unwrap();
        let h1 = CString::new("X-Custom: test-value").unwrap();
        let headers: [*const c_char; 1] = [h1.as_ptr()];
        // SAFETY: all pointers are valid C strings.
        let resp = unsafe {
            hew_http_request(
                method.as_ptr(),
                url.as_ptr(),
                ptr::null(),
                headers.as_ptr(),
                1,
            )
        };
        assert!(!resp.is_null());
        // SAFETY: resp is a valid response.
        let (status, _) = unsafe { take_response(resp) };
        assert_eq!(status, 200);
        handle.join().unwrap();
    }

    #[test]
    fn loopback_request_hew_with_custom_headers() {
        let server = tiny_http::Server::http("127.0.0.1:0").expect("bind");
        let addr = format!("http://{}", server.server_addr().to_ip().unwrap());

        let handle = thread::spawn(move || {
            let req = server.recv().expect("receive request");
            let mut found = false;
            for h in req.headers() {
                if h.field
                    .as_str()
                    .as_str()
                    .eq_ignore_ascii_case("x-hew-surface")
                {
                    assert_eq!(h.value.as_str(), "client");
                    found = true;
                }
            }
            assert!(found, "hew surface header not found on server side");
            let response =
                tiny_http::Response::from_string("ok").with_status_code(tiny_http::StatusCode(200));
            let _ = req.respond(response);
        });

        let method = ManagedString::new("GET");
        let url = ManagedString::new(format!("{addr}/hew-surface"));
        // SAFETY: make_tuple_vec returns a live Vec<(String, String)> handle for this request.
        let headers = unsafe { make_tuple_vec(&[("X-Hew-Surface", "client")]) };
        let resp = send(&method, &url, headers);
        assert!(!resp.is_null());
        // SAFETY: resp is a valid response handle.
        let (status, body) = unsafe { take_response(resp) };
        assert_eq!(status, 200);
        assert_eq!(body, "ok");
        // SAFETY: headers was allocated by make_tuple_vec and its string fields are freed by hew_vec_free.
        unsafe { hew_cabi::vec::hew_vec_free(headers) };
        handle.join().unwrap();
    }

    #[test]
    fn loopback_response_captures_headers() {
        let server = tiny_http::Server::http("127.0.0.1:0").expect("bind");
        let addr = format!("http://{}", server.server_addr().to_ip().unwrap());

        let handle = thread::spawn(move || {
            let req = server.recv().expect("receive request");
            let header = tiny_http::Header::from_bytes("X-Server-Id", "srv-42").unwrap();
            let response = tiny_http::Response::from_string("ok")
                .with_status_code(tiny_http::StatusCode(200))
                .with_header(header);
            let _ = req.respond(response);
        });

        let url = CString::new(format!("{addr}/capture")).unwrap();
        // SAFETY: url is a valid C string.
        let resp = unsafe { hew_http_get(url.as_ptr()) };
        assert!(!resp.is_null());

        let name = ManagedString::new("X-Server-Id");
        // SAFETY: resp and name are valid.
        let h = unsafe { hew_http_response_header(resp, name.as_ptr()) };
        // SAFETY: h is an owned managed string.
        let val = unsafe { string_as_str(h) }.to_owned();
        // SAFETY: h is the outstanding managed string owner.
        unsafe { string_release(h) };
        assert_eq!(val, "srv-42");

        // SAFETY: resp is still valid.
        unsafe { hew_http_response_free(resp) };
        handle.join().unwrap();
    }

    // -- primitive-chain success path (exercises the Hew-level request_string wrapper) --

    #[test]
    fn loopback_primitive_chain_some_path() {
        // Verifies that the chain hew_async_http_send → hew_http_response_status →
        // hew_async_http_response_body → hew_http_response_free works end-to-end with a
        // successful 200 response, matching the logic of the Hew-level `request_string`.
        let (addr, handle) = start_echo_server(200, "primitive chain body");
        let method = ManagedString::new("GET");
        let url = ManagedString::new(format!("{addr}/primitive-chain"));
        // SAFETY: make_tuple_vec returns a live, empty Vec<(String, String)> handle.
        let headers = unsafe { make_tuple_vec(&[]) };
        let resp = send(&method, &url, headers);
        // SAFETY: headers was allocated by make_tuple_vec.
        unsafe { hew_cabi::vec::hew_vec_free(headers) };
        assert!(!resp.is_null());
        // SAFETY: resp is a valid non-null HewHttpResponse.
        let status = unsafe { hew_http_response_status(resp) };
        assert!(status >= 0, "status must be ≥ 0 (Some path); got {status}");
        let body = body_text(resp).unwrap();
        // SAFETY: resp is still valid; free it last.
        unsafe { hew_http_response_free(resp) };
        assert_eq!(body, "primitive chain body");
        handle.join().unwrap();
    }

    #[test]
    fn client_error_follows_actor_across_worker_threads() {
        use crate::net_error_slot_test_support::{
            across_workers, run_in_isolated_test_process, NetErrorSlotRuntimeGuard,
        };
        run_in_isolated_test_process(
            "http::client::tests::client_error_follows_actor_across_worker_threads",
            &[],
            || {
                let _runtime = NetErrorSlotRuntimeGuard::new();
                for _ in 0..3 {
                    across_workers(
                        || {
                            let response = response_of(Err(HttpFailure::body_too_large(
                                1_i64 << 34,
                                "body too large",
                            )));
                            // SAFETY: response_of transfers ownership of the response.
                            unsafe { hew_http_response_free(response) };
                        },
                        || {
                            assert_eq!(hew_http_last_error_kind(), HTTP_ERR_BODY_TOO_LARGE);
                            assert_eq!(hew_http_last_error_limit(), 1_i64 << 34);
                            assert_eq!(crate::http::server::hew_http_last_listen_errno(), 0);
                            assert_eq!(get_http_last_error(), "body too large");
                        },
                    );
                }
            },
        );
    }

    #[test]
    fn classify_invalid_request_errors() {
        let method = ManagedString::new("TRACE");
        let url = ManagedString::new("http://127.0.0.1:1/");
        // SAFETY: empty tuple vec is valid for this call.
        let headers = unsafe { make_tuple_vec(&[]) };
        let resp = send(&method, &url, headers);
        assert_eq!(hew_http_last_error_kind(), HTTP_ERR_INVALID_REQUEST);
        assert_eq!(hew_http_last_error_limit(), 0);
        // SAFETY: resp and headers are owned here.
        unsafe {
            let (status, _) = take_response(resp);
            assert_eq!(status, -1);
            hew_cabi::vec::hew_vec_free(headers);
        }

        let get_method = ManagedString::new("GET");
        let bad_url = ManagedString::new("://not-a-url");
        // SAFETY: empty tuple vec is valid for this call.
        let headers = unsafe { make_tuple_vec(&[]) };
        let resp = send(&get_method, &bad_url, headers);
        assert_eq!(hew_http_last_error_kind(), HTTP_ERR_INVALID_REQUEST);
        // SAFETY: resp and headers are owned here.
        unsafe {
            let (status, _) = take_response(resp);
            assert_eq!(status, -1);
            hew_cabi::vec::hew_vec_free(headers);
        }

        // SAFETY: header pair tuple vec is valid for this call.
        let bad_headers = unsafe { make_tuple_vec(&[("Bad Header Name", "value")]) };
        let valid_url = ManagedString::new("http://127.0.0.1:1/");
        let resp = send(&get_method, &valid_url, bad_headers);
        assert_eq!(hew_http_last_error_kind(), HTTP_ERR_INVALID_REQUEST);
        // SAFETY: resp and bad_headers are owned here.
        unsafe {
            let (status, _) = take_response(resp);
            assert_eq!(status, -1);
            hew_cabi::vec::hew_vec_free(bad_headers);
        }
    }

    #[test]
    fn classify_connect_error_on_closed_loopback_port() {
        let method = ManagedString::new("GET");
        let url = ManagedString::new("http://127.0.0.1:1/");
        // SAFETY: empty tuple vec is valid for this call.
        let headers = unsafe { make_tuple_vec(&[]) };
        let resp = send(&method, &url, headers);
        assert_eq!(hew_http_last_error_kind(), HTTP_ERR_CONNECT);
        assert!(!get_http_last_error().is_empty());
        // SAFETY: resp and headers are owned here.
        unsafe {
            let (status, _) = take_response(resp);
            assert_eq!(status, -1);
            hew_cabi::vec::hew_vec_free(headers);
        }
    }

    #[test]
    fn expired_http_request_reports_timeout_before_setup() {
        // SAFETY: the borrowed inputs are empty. The caller owns the
        // operation and its returned response through the matching adapter.
        unsafe {
            let operation = Pending::expired(|waker| {
                hew_async_http_send(
                    ptr::null(),
                    ptr::null(),
                    ptr::null(),
                    ptr::null_mut(),
                    0,
                    waker,
                )
            });
            let response = operation.take(ptr::null_mut(), hew_async_http_take_response);
            assert_eq!(hew_http_last_error_kind(), HTTP_ERR_TIMED_OUT);
            let (status, detail) = take_response(response);
            assert_eq!(status, -1);
            assert!(!detail.is_empty());
        }
    }

    #[test]
    fn classify_protocol_error_on_malformed_peer_response() {
        use std::io::{BufRead as _, Write as _};

        let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
        let addr = listener.local_addr().unwrap();
        let server = thread::spawn(move || {
            let (mut stream, _) = listener.accept().unwrap();
            // Closing with the request unread would reset the connection.
            let request = std::io::BufReader::new(stream.try_clone().unwrap());
            request
                .lines()
                .take_while(|line| !line.as_ref().unwrap().is_empty())
                .for_each(drop);
            let _ = stream.write_all(b"NOT-HTTP GARBAGE\r\n\r\n");
        });

        let method = ManagedString::new("GET");
        let url = ManagedString::new(format!("http://{addr}/bad"));
        // SAFETY: empty tuple vec is valid for this call.
        let headers = unsafe { make_tuple_vec(&[]) };
        let resp = send(&method, &url, headers);
        server.join().unwrap();

        assert_eq!(hew_http_last_error_kind(), HTTP_ERR_PROTOCOL);
        // SAFETY: resp and headers are owned here.
        unsafe {
            let (status, _) = take_response(resp);
            assert_eq!(status, -1);
            hew_cabi::vec::hew_vec_free(headers);
        }
    }

    #[test]
    fn classify_body_too_large_preserves_limit() {
        let (addr, server) = start_echo_server(200, "0123456789abcdef0123456789abcdef");
        let result = fetch(format!("{addr}/big"), "GET", 16, None);
        server.join().unwrap();

        let err = result.expect_err("body over limit must fail");
        assert_eq!(err.kind, HTTP_ERR_BODY_TOO_LARGE);
        assert_eq!(err.limit, 16);
        let resp = response_of(Err(err));
        assert_eq!(hew_http_last_error_kind(), HTTP_ERR_BODY_TOO_LARGE);
        assert_eq!(hew_http_last_error_limit(), 16);
        // SAFETY: resp is owned here.
        unsafe { hew_http_response_free(resp) };
    }

    #[test]
    fn a_binary_response_arrives_whole() {
        use std::io::{Read as _, Write as _};

        let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
        let addr = listener.local_addr().unwrap();
        let server = thread::spawn(move || {
            let (mut stream, _) = listener.accept().unwrap();
            let mut req_buf = [0u8; 1024];
            let mut received = Vec::new();
            while !received.windows(4).any(|w| w == b"\r\n\r\n") {
                match stream.read(&mut req_buf) {
                    Ok(0) | Err(_) => break,
                    Ok(n) => received.extend_from_slice(&req_buf[..n]),
                }
            }
            let _ = stream.write_all(
                b"HTTP/1.1 200 OK\r\nContent-Length: 2\r\nConnection: close\r\n\r\n\xff\xfe",
            );
            let _ = stream.flush();
            let _ = stream.shutdown(std::net::Shutdown::Write);
        });

        let method = ManagedString::new("GET");
        let url = ManagedString::new(format!("http://{addr}/utf8"));
        // SAFETY: empty tuple vec is valid for this call.
        let headers = unsafe { make_tuple_vec(&[]) };
        let resp = send(&method, &url, headers);
        server.join().unwrap();

        assert_eq!(hew_http_last_error_kind(), HTTP_ERR_NONE);
        // SAFETY: resp and headers are owned here.
        unsafe {
            assert_eq!(hew_http_response_status(resp), 200);
            assert_eq!(body_bytes(resp), b"\xff\xfe");
            hew_http_response_free(resp);
            hew_cabi::vec::hew_vec_free(headers);
        }
    }

    #[test]
    fn response_header_validation_classifies_bad_names_and_null_handle() {
        let resp = build_response(200, Some(Body::of(b"")), ptr::null_mut());
        let bad = ManagedString::new("Bad Header");
        // SAFETY: resp and bad are valid.
        assert!(unsafe { hew_http_response_header(resp, bad.as_ptr()) }.is_null());
        assert_eq!(hew_http_last_error_kind(), HTTP_ERR_INVALID_REQUEST);
        assert!(get_http_last_error().contains("invalid header name"));

        // SAFETY: resp is valid; null name represents empty string.
        assert!(unsafe { hew_http_response_header(resp, ptr::null()) }.is_null());
        assert_eq!(hew_http_last_error_kind(), HTTP_ERR_INVALID_REQUEST);
        assert!(get_http_last_error().contains("empty"));

        let missing = ManagedString::new("X-Absent");
        // SAFETY: resp and missing are valid; absent header is not an error.
        assert!(unsafe { hew_http_response_header(resp, missing.as_ptr()) }.is_null());
        assert_eq!(hew_http_last_error_kind(), HTTP_ERR_NONE);
        assert_eq!(get_http_last_error(), "");

        // SAFETY: resp is owned here.
        unsafe { hew_http_response_free(resp) };

        // SAFETY: null response handle is explicitly rejected with InvalidRequest.
        assert!(unsafe { hew_http_response_header(ptr::null(), missing.as_ptr()) }.is_null());
        assert_eq!(hew_http_last_error_kind(), HTTP_ERR_INVALID_REQUEST);
    }

    /// Read one request head and return its method; `None` once the client
    /// has left.
    fn read_method(stream: &mut std::net::TcpStream) -> Option<String> {
        use std::io::Read as _;
        let mut received = Vec::new();
        let mut byte = [0u8; 1];
        while !received.ends_with(b"\r\n\r\n") {
            match stream.read(&mut byte) {
                Ok(0) | Err(_) => return None,
                Ok(_) => received.push(byte[0]),
            }
        }
        let head = String::from_utf8(received).unwrap();
        head.split(' ').next().map(str::to_owned)
    }

    #[test]
    fn a_read_survives_a_kept_connection_that_closes_and_a_write_reports_it() {
        use std::io::Write as _;

        const ANSWER: &[u8] = b"HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok";
        let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
        let addr = listener.local_addr().unwrap();
        // Each connection answers its first request, keeps the connection,
        // and closes it on reading the next one.
        let served = Arc::new(std::sync::Mutex::new(Vec::new()));
        let log = Arc::clone(&served);
        thread::spawn(move || {
            for stream in listener.incoming() {
                let (mut stream, log) = (stream.unwrap(), Arc::clone(&log));
                thread::spawn(move || {
                    let mut kept = false;
                    while let Some(method) = read_method(&mut stream) {
                        log.lock().unwrap().push((method, kept));
                        if kept {
                            break;
                        }
                        stream.write_all(ANSWER).unwrap();
                        kept = true;
                    }
                });
            }
        });
        let ask = |method: &str| {
            fetch(
                format!("http://{addr}/"),
                method,
                16,
                Some(Duration::from_secs(5)),
            )
            .map_err(|failure| failure.kind)
        };

        for _ in 0..20 {
            assert_eq!(ask("GET"), Ok(b"ok".to_vec()));
        }
        let lost = (0..20)
            .filter(|_| match ask("POST") {
                Ok(body) => {
                    assert_eq!(body, b"ok");
                    false
                }
                Err(kind) => {
                    assert_eq!(kind, HTTP_ERR_PROTOCOL);
                    true
                }
            })
            .count();

        // Each write reached the server once, and the caller heard of each
        // one that went unanswered.
        let served = served.lock().unwrap();
        let posts: Vec<_> = served
            .iter()
            .filter(|(method, _)| method == "POST")
            .collect();
        assert_eq!(posts.len(), 20);
        assert_eq!(posts.iter().filter(|(_, kept)| *kept).count(), lost);
        // Both methods met a kept connection that closed.
        assert!(served.iter().any(|(method, kept)| method == "GET" && *kept));
        assert!(lost > 0);
    }

    #[test]
    fn a_read_goes_out_once_on_the_connection_it_opened() {
        let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
        let url = format!("http://{}/", listener.local_addr().unwrap());
        let server = thread::spawn(move || {
            let (mut stream, _) = listener.accept().unwrap();
            assert_eq!(read_method(&mut stream).as_deref(), Some("GET"));
            drop(stream);
            listener
        });
        let failure = runtime()
            .unwrap()
            .block_on(execute_request(
                Outbound {
                    method: "GET".to_owned(),
                    url,
                    body: None,
                    headers: Vec::new(),
                    post_quantum: false,
                },
                16,
                Some(Duration::from_secs(5)),
            ))
            .expect_err("nobody answered");
        assert_eq!(failure.kind, HTTP_ERR_PROTOCOL);
        let listener = server.join().unwrap();
        listener.set_nonblocking(true).unwrap();
        assert!(listener.accept().is_err(), "the request went out again");
    }

    #[test]
    fn oversized_content_length_is_pre_rejected_before_body_arrives() {
        use std::io::{Read as _, Write as _};

        let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
        let addr = listener.local_addr().unwrap();
        let server = thread::spawn(move || {
            let (mut stream, _) = listener.accept().unwrap();
            let mut req_buf = [0u8; 1024];
            let mut received = Vec::new();
            while !received.windows(4).any(|w| w == b"\r\n\r\n") {
                match stream.read(&mut req_buf) {
                    Ok(0) | Err(_) => break,
                    Ok(n) => received.extend_from_slice(&req_buf[..n]),
                }
            }
            // Advertise 1024 bytes but only send headers (no body) so a pre-check
            // rejects immediately without waiting for body bytes or timeouts.
            let _ = stream.write_all(b"HTTP/1.1 200 OK\r\nContent-Length: 1024\r\n\r\n");
            let _ = stream.flush();
            thread::sleep(Duration::from_millis(200));
        });

        let started = std::time::Instant::now();
        let result = fetch(
            format!("http://{addr}/huge-cl"),
            "GET",
            16,
            Some(Duration::from_secs(5)),
        );
        let elapsed = started.elapsed();
        server.join().unwrap();

        let err = result.expect_err("oversized Content-Length must fail");
        assert_eq!(err.kind, HTTP_ERR_BODY_TOO_LARGE);
        assert_eq!(err.limit, 16);
        assert!(elapsed < Duration::from_secs(2), "{elapsed:?}");
    }

    #[test]
    fn redirect_policy_blocks_https_to_http_downgrade_and_preserves_limit() {
        use std::io::{Read as _, Write as _};

        // 1. Test direct policy via a localhost HTTP redirect chain: 10 hops allowed, 11th rejected.
        let hops_listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
        let hops_addr = hops_listener.local_addr().unwrap();
        let stop_hops = std::sync::Arc::new(std::sync::atomic::AtomicBool::new(false));
        let stop_hops_flag = std::sync::Arc::clone(&stop_hops);
        let hops_server = thread::spawn(move || {
            let mut hop = 0usize;
            while !stop_hops_flag.load(std::sync::atomic::Ordering::Acquire) {
                let Ok((mut stream, _)) = hops_listener.accept() else {
                    break;
                };
                if stop_hops_flag.load(std::sync::atomic::Ordering::Acquire) {
                    break;
                }
                hop += 1;
                let mut req_buf = [0u8; 1024];
                let mut received = Vec::new();
                while !received.windows(4).any(|w| w == b"\r\n\r\n") {
                    match stream.read(&mut req_buf) {
                        Ok(0) | Err(_) => break,
                        Ok(n) => received.extend_from_slice(&req_buf[..n]),
                    }
                }
                let response = format!(
                    "HTTP/1.1 302 Found\r\nLocation: http://{hops_addr}/hop/{hop}\r\nContent-Length: 0\r\nConnection: close\r\n\r\n"
                );
                let _ = stream.write_all(response.as_bytes());
            }
            hop
        });

        let rt = runtime().unwrap();
        let err = rt
            .block_on(execute_request(
                Outbound {
                    method: "GET".to_owned(),
                    url: format!("http://{hops_addr}/start"),
                    body: None,
                    headers: Vec::new(),
                    post_quantum: false,
                },
                MAX_BODY_BYTES,
                Some(Duration::from_secs(5)),
            ))
            .expect_err("11th redirect must be rejected");
        assert_eq!(err.kind, HTTP_ERR_PROTOCOL);
        stop_hops.store(true, std::sync::atomic::Ordering::Release);
        let _ = std::net::TcpStream::connect(hops_addr);
        assert_eq!(hops_server.join().unwrap(), 11);

        // 2. Verify HTTPS -> HTTP downgrade fails with redirect error in a custom client
        //    trusting a local test certificate.
        let (ca_pem, server_config) = crate::tls::tests::ca_and_server();
        let tls_listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
        let tls_addr = tls_listener.local_addr().unwrap();
        let tls_port = tls_addr.port();
        let tls_server = thread::spawn(move || {
            let (mut tcp, _) = tls_listener.accept().unwrap();
            let mut tls = rustls::ServerConnection::new(server_config).unwrap();
            let mut stream = rustls::Stream::new(&mut tls, &mut tcp);
            let mut req_buf = [0u8; 1024];
            let mut received = Vec::new();
            while !received.windows(4).any(|w| w == b"\r\n\r\n") {
                match stream.read(&mut req_buf) {
                    Ok(0) | Err(_) => break,
                    Ok(n) => received.extend_from_slice(&req_buf[..n]),
                }
            }
            let _ = stream.write_all(
                b"HTTP/1.1 302 Found\r\nLocation: http://127.0.0.1:1/downgraded\r\nContent-Length: 0\r\nConnection: close\r\n\r\n",
            );
            let _ = stream.flush();
            tls.send_close_notify();
            let _ = tls.complete_io(&mut tcp);
        });
        let client = reqwest::Client::builder()
            .no_proxy()
            .resolve("localhost", tls_addr)
            .tls_certs_only([reqwest::Certificate::from_pem(ca_pem.as_bytes()).unwrap()])
            .redirect(redirect_policy())
            .build()
            .unwrap();
        let err = rt
            .block_on(client.get(format!("https://localhost:{tls_port}/")).send())
            .expect_err("https -> http downgrade must be rejected");
        assert!(err.is_redirect(), "expected redirect error, got: {err:?}");
        tls_server.join().unwrap();
    }
}
