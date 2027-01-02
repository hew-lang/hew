use super::*;
use crate::http::headers_vec::HewStringPair;
use crate::test_operation::Pending;
use crate::test_string::{ManagedBytes, ManagedString};
use hew_cabi::sink::HewSink;
use hew_cabi::string::string_release;
use std::io::{Read as _, Write as _};
use std::net::{Shutdown, TcpStream};

fn owned_text(text: *mut HewString) -> String {
    // SAFETY: the caller hands over an owned managed string, or null.
    let owned = unsafe { string_as_str(text) }.to_owned();
    // SAFETY: as above; the borrow has ended.
    unsafe { string_release(text) };
    owned
}

fn http_last_error_text() -> String {
    owned_text(crate::http::client::hew_http_last_error())
}

#[test]
fn cancelling_a_response_wait_releases_the_caller_before_flush() {
    use hew_runtime::async_io::{
        hew_async_io_cancel, hew_async_io_cleanup_status, hew_async_io_free,
    };

    let mut outgoing = None;
    // SAFETY: the test owns the operation and retains its wire receipt.
    unsafe {
        let operation = start_operation(std::ptr::null(), OperationKind::Socket, |op| {
            outgoing = Some(Outgoing::whole(&op));
        });
        assert_eq!(hew_async_io_cleanup_status(operation, std::ptr::null()), 0);
        assert_eq!(hew_async_io_cancel(operation), 1);
        assert_eq!(hew_async_io_cleanup_status(operation, std::ptr::null()), 1);
        hew_async_io_free(operation);
    }
    outgoing
        .expect("wire receipt survives cancellation")
        .complete(Ok(()));
}

#[test]
fn cancelling_a_body_read_while_another_reader_holds_the_exchange() {
    use hew_runtime::async_io::{
        hew_async_io_cancel, hew_async_io_cleanup_status, hew_async_io_free,
    };
    use std::future::Future;
    use std::task::{Context, Waker};

    let inner = Arc::new(Inner {
        head: Head::Parts(http::Request::new(()).into_parts().0),
        exchange: tokio::sync::Mutex::new(None),
        read: Mutex::default(),
        wire: Arc::default(),
    });
    let guard = inner.exchange.try_lock().unwrap();
    let mut read = None;
    // SAFETY: the test holds the request through cancellation and quiescence.
    unsafe {
        let operation = start_operation(std::ptr::null(), OperationKind::Socket, |operation| {
            read = Some(Box::pin(read_body(
                Arc::clone(&inner),
                1,
                Duration::MAX,
                operation,
            )));
        });
        let mut read = read.expect("admitted body read");
        let mut cx = Context::from_waker(Waker::noop());
        assert!(read.as_mut().poll(&mut cx).is_pending());
        assert_eq!(hew_async_io_cancel(operation), 1);
        assert!(read.as_mut().poll(&mut cx).is_ready());
        assert_eq!(hew_async_io_cleanup_status(operation, std::ptr::null()), 1);
        hew_async_io_free(operation);
    }
    drop(guard);
}

// -- Handles ------------------------------------------------------------

struct Server(*mut HewHttpServer);

impl Server {
    fn new() -> Self {
        let addr = ManagedString::new("127.0.0.1:0");
        // SAFETY: addr is a live managed string.
        let server = unsafe { hew_http_server_new(addr.as_ptr()) };
        assert!(!server.is_null(), "{}", http_last_error_text());
        Self(server)
    }

    fn limited(cap: i64, timeout: i64, age: i64) -> Self {
        let addr = ManagedString::new("127.0.0.1:0");
        // SAFETY: addr is a live managed string.
        let server = unsafe { hew_http_server_new_with_limits(addr.as_ptr(), cap, timeout, age) };
        assert!(!server.is_null(), "{}", http_last_error_text());
        Self(server)
    }

    fn stop_accepting(&self) {
        // SAFETY: the handle remains live until Drop.
        unsafe { hew_http_server_stop_accepting(self.0) };
    }

    fn cancel_connections(&self) {
        // SAFETY: the handle remains live until Drop.
        unsafe { hew_http_server_cancel_connections(self.0) };
    }

    fn port(&self) -> u16 {
        // SAFETY: the server is live.
        u16::try_from(unsafe { hew_http_server_port(self.0) }).unwrap()
    }

    fn url(&self) -> String {
        format!("http://127.0.0.1:{}", self.port())
    }

    fn connect(&self) -> TcpStream {
        TcpStream::connect(("127.0.0.1", self.port())).unwrap()
    }

    fn start_accept(&self) -> Pending {
        // SAFETY: the server outlives the submission.
        Pending::start(|waker| unsafe { hew_async_http_server_recv(self.0, waker) })
    }

    fn accept(&self) -> AcceptedRequest {
        AcceptedRequest::take(&self.start_accept())
    }
}

impl Drop for Server {
    fn drop(&mut self) {
        // SAFETY: the server is released once.
        unsafe { hew_http_server_close(self.0) };
    }
}

struct AcceptedRequest(*mut HewHttpRequest);

impl AcceptedRequest {
    fn take(accept: &Pending) -> Self {
        // SAFETY: the operation is an accept.
        let request = unsafe { accept.take(std::ptr::null_mut(), hew_async_http_take_request) };
        assert!(!request.is_null(), "{}", http_last_error_text());
        Self(request)
    }

    fn method(&self) -> String {
        // SAFETY: the request is live.
        owned_text(unsafe { hew_http_request_method(self.0) })
    }

    fn path(&self) -> String {
        // SAFETY: the request is live.
        owned_text(unsafe { hew_http_request_path(self.0) })
    }

    fn header(&self, name: &str) -> Option<String> {
        let name = ManagedString::new(name);
        // SAFETY: both handles are live.
        unsafe {
            hew_http_request_has_header(self.0, name.as_ptr())
                .then(|| owned_text(hew_http_request_header(self.0, name.as_ptr())))
        }
    }

    fn headers(&self) -> Vec<(String, String)> {
        // SAFETY: the request is live and each element is one string pair.
        unsafe {
            let list = hew_http_request_headers(self.0);
            let pairs = (0..(*list).len)
                .map(|index| {
                    let pair = (*list)
                        .data
                        .add(index * (*list).elem_size)
                        .cast::<HewStringPair>()
                        .read_unaligned();
                    (
                        string_as_str(pair.name).to_owned(),
                        string_as_str(pair.value).to_owned(),
                    )
                })
                .collect();
            hew_cabi::vec::hew_vec_free_owned(list);
            pairs
        }
    }

    fn start_body(&self) -> Pending {
        // SAFETY: the request outlives the submission.
        Pending::start(|waker| unsafe { hew_async_http_request_body(self.0, waker) })
    }

    fn body(&self) -> Result<String, String> {
        take_body(&self.start_body())
    }

    fn start_respond(&self, status: i32, content_type: &str, body: impl AsRef<[u8]>) -> Pending {
        let (content_type, body) = (ManagedString::new(content_type), ManagedBytes::new(body));
        // SAFETY: the request, the string and the body outlive the submission.
        Pending::start(|waker| unsafe {
            hew_async_http_respond(self.0, status, content_type.as_ptr(), body.as_ptr(), waker)
        })
    }

    fn respond(
        &self,
        status: i32,
        content_type: &str,
        body: impl AsRef<[u8]>,
    ) -> Result<(), String> {
        take_respond(&self.start_respond(status, content_type, body))
    }

    fn respond_stream(&self) -> *mut HewSink {
        let content_type = ManagedString::new("text/plain");
        // SAFETY: the request and the string are live.
        let half = unsafe { hew_http_respond_stream(self.0, 200, content_type.as_ptr()) };
        assert!(!half.is_null());
        // SAFETY: the pair is live, and is released once without its sink.
        unsafe {
            let sink = std::mem::replace(&mut (*half).sink, std::ptr::null_mut());
            hew_runtime::stream::hew_stream_pair_free(half);
            sink
        }
    }
}

impl Drop for AcceptedRequest {
    fn drop(&mut self) {
        // SAFETY: the request is released once.
        unsafe { hew_http_request_free(self.0) };
    }
}

fn take_body(read: &Pending) -> Result<String, String> {
    // SAFETY: the operation is a body read.
    let body = owned_text(unsafe { read.take(std::ptr::null_mut(), hew_async_http_take_body) });
    match http_last_error_text() {
        error if error.is_empty() => Ok(body),
        error => Err(error),
    }
}

fn take_respond(respond: &Pending) -> Result<(), String> {
    // SAFETY: the operation is a response.
    if unsafe { respond.take(0, hew_async_http_take_respond) } == 0 {
        Ok(())
    } else {
        Err(http_last_error_text())
    }
}

fn consumed_request() -> HewHttpRequest {
    HewHttpRequest {
        inner: None,
        max_body_size: 0,
        request_body_timeout: Duration::ZERO,
    }
}

fn get(url: String) -> std::thread::JoinHandle<(u16, String)> {
    std::thread::spawn(move || {
        let response = reqwest::blocking::get(url).unwrap();
        (response.status().as_u16(), response.text().unwrap())
    })
}

fn post(url: String, body: &'static str) -> std::thread::JoinHandle<(u16, String)> {
    std::thread::spawn(move || {
        let response = reqwest::blocking::Client::new()
            .post(url)
            .body(body)
            .send()
            .unwrap();
        (response.status().as_u16(), response.text().unwrap())
    })
}

const GET: &[u8] = b"GET / HTTP/1.1\r\nHost: test\r\nConnection: close\r\n\r\n";

/// The bytes of a chunked response's body, and whether its end arrived.
fn chunked_body(response: &[u8]) -> (Vec<u8>, bool) {
    let head = response
        .windows(4)
        .position(|window| window == b"\r\n\r\n")
        .expect("response head");
    let mut rest = &response[head + 4..];
    let mut body = Vec::new();
    while let Some(line) = rest.windows(2).position(|window| window == b"\r\n") {
        let size = usize::from_str_radix(std::str::from_utf8(&rest[..line]).unwrap(), 16).unwrap();
        rest = &rest[line + 2..];
        if size == 0 {
            return (body, true);
        }
        if rest.len() < size + 2 {
            body.extend_from_slice(&rest[..size.min(rest.len())]);
            break;
        }
        body.extend_from_slice(&rest[..size]);
        rest = &rest[size + 2..];
    }
    (body, false)
}

// -- Errors and validation ----------------------------------------------

#[test]
fn http_error_and_errno_follow_actor_across_worker_threads() {
    crate::net_error_slot_test_support::run_in_isolated_test_process(
        "http::server::tests::http_error_and_errno_follow_actor_across_worker_threads",
        &[],
        || {
            use crate::http::client;
            use crate::net_error_slot_test_support::{across_workers, NetErrorSlotRuntimeGuard};

            let _runtime = NetErrorSlotRuntimeGuard::new();
            for _ in 0..3 {
                across_workers(
                    || {
                        client::set_http_last_error_classified(
                            client::HTTP_ERR_BODY_TOO_LARGE,
                            8192,
                            0,
                            "previous response",
                        );
                        // SAFETY: null is the documented invalid-address path.
                        assert!(unsafe { hew_http_server_new(std::ptr::null()) }.is_null());
                    },
                    || {
                        assert_eq!(client::hew_http_last_error_kind(), client::HTTP_ERR_NONE);
                        assert_eq!(client::hew_http_last_error_limit(), 0);
                        // Constructing a NetError must leave the diagnostic readable.
                        for _ in 0..2 {
                            assert_eq!(hew_http_last_listen_errno(), -1);
                            assert_eq!(http_last_error_text(), "http.listen: address is null");
                        }
                    },
                );
                let cancelled = i64::from(hew_runtime::async_io::library::CANCELLED_ERRNO);
                across_workers(
                    || set_listen_error(cancelled, "accept cancelled".into()),
                    || {
                        assert_eq!(
                            client::hew_http_last_error_kind(),
                            client::HTTP_ERR_CANCELLED
                        );
                        assert_eq!(client::hew_http_last_error_limit(), 0);
                        assert_eq!(hew_http_last_listen_errno(), cancelled);
                        assert_eq!(http_last_error_text(), "accept cancelled");
                    },
                );
            }
        },
    );
}

#[test]
fn response_status_and_content_type_are_checked() {
    assert!(check_response_head(99, "").is_err());
    assert!(check_response_head(600, "").is_err());

    for (value, refusal) in [
        ("text/plain\r\nX-Injected: yes", "forbidden bytes"),
        ("text/pl\0ain", "NUL"),
        ("t\u{e9}xt/plain", "forbidden bytes"),
    ] {
        let error = check_response_head(200, value).unwrap_err();
        assert!(error.contains(refusal), "{error}");
    }
    assert_eq!(check_response_head(200, ""), Ok(()));

    let server = Server::new();
    let client = get(server.url());
    let request = server.accept();
    assert_eq!(
        request.respond(600, "text/plain", ""),
        Err("invalid HTTP response status 600: expected 100..=599".to_owned())
    );
    // The refusal leaves the request to be answered.
    request.respond(200, "text/plain", "answered").unwrap();
    assert_eq!(client.join().unwrap(), (200, "answered".to_owned()));
}

#[test]
fn a_consumed_or_null_request_answers_nothing() {
    let mut consumed = consumed_request();
    let name = ManagedString::new("content-type");
    for request in [std::ptr::null_mut(), &raw mut consumed] {
        // SAFETY: null and a local request without a connection are the cases.
        unsafe {
            assert!(hew_http_request_method(request).is_null());
            assert!(hew_http_request_path(request).is_null());
            assert!(hew_http_request_header(request, name.as_ptr()).is_null());
            assert_eq!(hew_http_last_listen_errno(), -1);
            assert!(!http_last_error_text().is_empty());
            assert!(hew_http_request_header(request, std::ptr::null()).is_null());
            assert_eq!(hew_http_last_listen_errno(), -1);
            assert!(!http_last_error_text().is_empty());
            assert!(!hew_http_request_has_header(request, name.as_ptr()));
            let headers = hew_http_request_headers(request);
            assert_eq!(hew_cabi::vec::hew_vec_len(headers), 0);
            assert_eq!(hew_http_last_listen_errno(), -1);
            assert!(!http_last_error_text().is_empty());
            hew_cabi::vec::hew_vec_free_owned(headers);
            assert!(hew_http_respond_stream(request, 200, name.as_ptr()).is_null());
            hew_cabi::sink::take_last_error().expect("a refused stream says why");
            let body = take_body(&Pending::start(|waker| {
                hew_async_http_request_body(request, waker)
            }));
            assert_eq!(
                body,
                Err("http.request.body: request is unavailable".to_owned())
            );
            take_respond(&Pending::start(|waker| {
                hew_async_http_respond(request, 200, std::ptr::null(), std::ptr::null(), waker)
            }))
            .unwrap_err();
        }
    }
    // SAFETY: null is the tested case.
    unsafe {
        assert!(hew_http_server_new(std::ptr::null()).is_null());
        assert_eq!(hew_http_server_port(std::ptr::null()), -1);
        hew_http_server_close(std::ptr::null_mut());
        hew_http_request_free(std::ptr::null_mut());
    }
}

#[test]
fn a_bad_address_says_why() {
    let addr = ManagedString::new("not-a-valid-address");
    // SAFETY: addr is a live managed string.
    let server = unsafe { hew_http_server_new(addr.as_ptr()) };
    assert!(server.is_null(), "invalid address should return null");
    assert_eq!(hew_http_last_listen_errno(), -1);
    let detail = http_last_error_text();
    let prefix = "http.listen: cannot bind `not-a-valid-address`: ";
    assert!(detail.starts_with(prefix), "{detail}");
    assert!(detail.len() > prefix.len(), "{detail}");
    // Classification and detail are observational; neither read consumes
    // the actor-local pair needed by the Hew surface.
    assert_eq!(hew_http_last_listen_errno(), -1);
    assert_eq!(http_last_error_text(), detail);
}

#[test]
fn a_closed_server_gives_its_address_back() {
    let server = Server::new();
    let address = format!("127.0.0.1:{}", server.port());
    drop(server);
    let addr = ManagedString::new(&address);
    for _ in 0..20 {
        let deadline = Instant::now() + Duration::from_secs(1);
        let again = loop {
            // SAFETY: addr is a live managed string.
            let again = unsafe { hew_http_server_new(addr.as_ptr()) };
            // macOS can hold the address for a moment after the close returns.
            let held = cfg!(target_vendor = "apple")
                && hew_http_last_listen_errno() == i64::from(libc::EADDRINUSE);
            if !(again.is_null() && held && Instant::now() < deadline) {
                break again;
            }
            std::thread::yield_now();
        };
        assert!(!again.is_null(), "{}", http_last_error_text());
        // SAFETY: the server is released once.
        unsafe { hew_http_server_close(again) };
    }
}

/// A child process between fork and exec holds a copy of the listener, so
/// closing the server's own descriptor alone leaves the address bound.
#[cfg(target_os = "linux")]
#[test]
fn a_closed_server_gives_its_address_back_while_a_child_holds_it() {
    let server = Server::new();
    let addr = ManagedString::new(format!("127.0.0.1:{}", server.port()));
    let child = crate::forked_child::ForkedChild::hold_descriptors();
    drop(server);
    // SAFETY: addr is a live managed string.
    let again = unsafe { hew_http_server_new(addr.as_ptr()) };
    drop(child);
    assert!(!again.is_null(), "{}", http_last_error_text());
    // SAFETY: the server is released once.
    unsafe { hew_http_server_close(again) };
}

#[cfg(target_os = "linux")]
#[test]
fn dropping_an_unpolled_listener_releases_the_inherited_socket() {
    // This runtime never enters block_on, so shutdown drops the task before
    // it can run its first accept or reach the end of its async body.
    let runtime = tokio::runtime::Builder::new_current_thread()
        .enable_io()
        .build()
        .unwrap();
    let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
    let inherited = listener.try_clone().unwrap();
    let server = serve(listener, &runtime, None).unwrap();
    drop(runtime);
    drop(server);
    assert_eq!(
        inherited.accept().unwrap_err().kind(),
        io::ErrorKind::InvalidInput,
        "the inherited descriptor must no longer be a listener"
    );
}

#[test]
fn limits_must_be_positive() {
    let server = Server::new();
    // SAFETY: the server is live, or null.
    unsafe {
        for bad in [0, -1] {
            assert_eq!(hew_http_server_set_max_body(server.0, bad), -1);
            assert_eq!(hew_http_last_listen_errno(), -1);
            assert!(http_last_error_text().contains("max_bytes"));
            assert_eq!(hew_http_server_set_request_timeout_ms(server.0, bad), -1);
            assert_eq!(hew_http_last_listen_errno(), -1);
            assert!(http_last_error_text().contains("set_request_timeout"));
        }
        assert_eq!(
            hew_http_server_set_request_timeout_ms(server.0, i64::MAX),
            -1
        );
        assert_eq!(hew_http_last_listen_errno(), -1);
        assert!(http_last_error_text().contains("representable"));
        assert_eq!(hew_http_server_set_max_body(server.0, 4096), 0);
        assert_eq!(hew_http_last_listen_errno(), 0);
        assert_eq!(http_last_error_text(), "");
        assert_eq!(hew_http_server_set_request_timeout_ms(server.0, 250), 0);
        assert_eq!(hew_http_last_listen_errno(), 0);
        assert_eq!(http_last_error_text(), "");
        assert_eq!(hew_http_server_set_max_body(std::ptr::null_mut(), 1), -1);
        assert_eq!(hew_http_last_listen_errno(), -1);
        assert!(http_last_error_text().contains("invalid server handle"));
        assert_eq!(
            hew_http_server_set_request_timeout_ms(std::ptr::null_mut(), 1),
            -1
        );
        assert_eq!(hew_http_last_listen_errno(), -1);
        assert!(http_last_error_text().contains("invalid server handle"));
    }
}

#[test]
fn require_text_headers_rejects_non_utf8_with_header_name() {
    let mut map = hyper::HeaderMap::new();
    map.insert(
        hyper::header::HeaderName::from_static("x-ok"),
        hyper::header::HeaderValue::from_static("valid"),
    );
    map.insert(
        hyper::header::HeaderName::from_static("x-opaque"),
        hyper::header::HeaderValue::from_bytes(&[0xff]).unwrap(),
    );
    let err = connection::require_text_headers(&map).unwrap_err();
    assert!(err.contains("x-opaque"), "{err}");
    assert!(err.contains("UTF-8"), "{err}");
}

#[test]
fn request_header_distinguishes_invalid_name_from_absent() {
    let server = Server::new();
    let mut client = server.connect();
    client
        .write_all(b"GET / HTTP/1.1\r\nHost: test\r\nX-Present: ok\r\nConnection: close\r\n\r\n")
        .unwrap();
    let request = server.accept();

    for (bad_name, expected_fragment) in [
        ("", "empty"),
        ("x-bad\0name", "NUL"),
        ("bad name", "invalid header name"),
    ] {
        let name = ManagedString::new(bad_name);
        // SAFETY: request and name are live.
        let value = unsafe { hew_http_request_header(request.0, name.as_ptr()) };
        assert!(value.is_null());
        assert_eq!(hew_http_last_listen_errno(), -1);
        let detail = http_last_error_text();
        assert!(
            detail.contains(expected_fragment),
            "bad header `{bad_name}` should report `{expected_fragment}`, got `{detail}`"
        );
    }

    let missing = ManagedString::new("x-missing");
    // SAFETY: request and missing are live.
    let absent = unsafe { hew_http_request_header(request.0, missing.as_ptr()) };
    assert!(absent.is_null());
    assert_eq!(hew_http_last_listen_errno(), 0);
    assert_eq!(http_last_error_text(), "");

    request.respond(200, "", "ok").unwrap();
}

// -- Requests -----------------------------------------------------------

#[test]
fn a_request_shows_its_head() {
    let server = Server::new();
    let mut client = server.connect();
    client
        .write_all(
            b"GET /path?query=1 HTTP/1.1\r\nHost: test\r\nX-One: a\r\nX-Two: b\r\nX-Empty:\r\n\
              Connection: close\r\n\r\n",
        )
        .unwrap();
    let request = server.accept();
    assert_eq!(request.method(), "GET");
    assert_eq!(request.path(), "/path?query=1");
    assert_eq!(request.header("x-ONE").as_deref(), Some("a"));
    assert_eq!(request.header("X-Empty").as_deref(), Some(""));
    assert_eq!(request.header("x-missing"), None);
    let named: Vec<_> = request
        .headers()
        .into_iter()
        .filter(|(name, _)| name.starts_with("x-"))
        .collect();
    assert_eq!(
        named,
        [("x-one", "a"), ("x-two", "b"), ("x-empty", "")]
            .map(|(name, value)| (name.to_owned(), value.to_owned()))
    );
    request
        .respond(404, "application/json", "{\"a\":1}")
        .unwrap();
    let mut response = String::new();
    client.read_to_string(&mut response).unwrap();
    assert!(response.starts_with("HTTP/1.1 404 "), "{response}");
    assert!(
        response.contains("content-type: application/json\r\n"),
        "{response}"
    );
    assert!(response.contains("content-length: 7\r\n"), "{response}");
    assert!(response.ends_with("{\"a\":1}"), "{response}");
}

#[test]
fn a_header_that_is_not_text_is_refused() {
    let server = Server::new();
    let mut client = server.connect();
    client
        .write_all(b"GET / HTTP/1.1\r\nHost: test\r\nX-Bad: \xff\r\nConnection: close\r\n\r\n")
        .unwrap();
    let mut response = String::new();
    client.read_to_string(&mut response).unwrap();
    assert!(response.starts_with("HTTP/1.1 400 "), "{response}");
    assert!(server.start_accept().is_pending());
}

#[test]
fn bodies_are_read_to_their_end() {
    let server = Server::new();
    for (sent, seen) in [("hello", "hello"), ("", "")] {
        let client = post(server.url(), sent);
        let request = server.accept();
        assert_eq!(request.method(), "POST");
        assert_eq!(request.body().as_deref(), Ok(seen));
        // All of it was read.
        assert_eq!(request.body().as_deref(), Ok(""));
        request.respond(200, "", "").unwrap();
        assert_eq!(client.join().unwrap(), (200, String::new()));
    }
}

#[test]
fn a_body_that_is_not_text_is_an_error() {
    let server = Server::new();
    let mut client = server.connect();
    client
        .write_all(b"POST / HTTP/1.1\r\nHost: test\r\nContent-Length: 2\r\n\r\n\xff\xfe")
        .unwrap();
    let request = server.accept();
    assert_eq!(
        request.body(),
        Err("http.request.body: body is not valid UTF-8".to_owned())
    );
}

#[test]
fn a_binary_body_crosses_both_ways_unchanged() {
    let every_byte: Vec<u8> = (0..=255).collect();
    let server = Server::new();
    let mut client = server.connect();
    client
        .write_all(
            b"POST / HTTP/1.1\r\nHost: test\r\nContent-Length: 256\r\nConnection: close\r\n\r\n",
        )
        .unwrap();
    client.write_all(&every_byte).unwrap();
    let request = server.accept();
    let read = || {
        let unset = crate::managed_bytes::bytes_of(b"");
        // SAFETY: the operation is a body read, whose value the test owns.
        ManagedBytes::owning(unsafe {
            request
                .start_body()
                .take(unset, hew_async_http_take_body_bytes)
        })
    };
    assert_eq!(read().as_slice(), every_byte);
    assert_eq!(http_last_error_text(), "");
    // The first read took all of it.
    assert_eq!(read().as_slice(), b"");
    request
        .respond(200, "application/octet-stream", &every_byte)
        .unwrap();
    let mut response = Vec::new();
    client.read_to_end(&mut response).unwrap();
    assert!(response.ends_with(&every_byte));
}

#[test]
fn a_body_over_the_limit_is_refused() {
    let server = Server::new();
    // SAFETY: the server is live.
    assert_eq!(unsafe { hew_http_server_set_max_body(server.0, 4) }, 0);
    let client = post(server.url(), "too long");
    let request = server.accept();
    assert_eq!(
        request.body(),
        Err("http.request.body: exceeds 4 bytes".to_owned())
    );
    assert_eq!(client.join().unwrap().0, 413);
    // The refusal answered the request.
    assert_eq!(
        request.respond(200, "", ""),
        Err("http.respond: request already responded to".to_owned())
    );
}

#[test]
fn a_declared_length_over_the_limit_is_refused_before_the_body() {
    for length in ["10485761", "99999999999999"] {
        let server = Server::new();
        let mut client = server.connect();
        let head = format!("POST / HTTP/1.1\r\nHost: test\r\nContent-Length: {length}\r\n\r\n");
        client.write_all(head.as_bytes()).unwrap();
        // The client sends nothing more, so a read that waited would time out.
        let request = server.accept();
        assert_eq!(
            request.body(),
            Err("http.request.body: exceeds 10485760 bytes".to_owned())
        );
        let mut status = [0; 12];
        client.read_exact(&mut status).unwrap();
        assert_eq!(&status, b"HTTP/1.1 413");
        assert!(closed_within(&mut client, Duration::from_secs(5)));
    }
}

#[test]
fn a_body_that_ends_early_is_a_bad_request() {
    for body in [
        "Content-Length: 5\r\n\r\nab",
        "Transfer-Encoding: chunked\r\n\r\n5\r\nab",
        "Transfer-Encoding: chunked\r\n\r\nnot a size\r\n",
    ] {
        let server = Server::new();
        let mut client = server.connect();
        client
            .write_all(format!("POST / HTTP/1.1\r\nHost: test\r\n{body}").as_bytes())
            .unwrap();
        client.shutdown(Shutdown::Write).unwrap();
        server.accept().body().unwrap_err();
        let mut status = [0; 12];
        client.read_exact(&mut status).unwrap();
        assert_eq!(&status, b"HTTP/1.1 400", "{body:?}");
        assert!(closed_within(&mut client, Duration::from_secs(5)));
    }
}

#[test]
fn a_stalled_body_times_out() {
    let server = Server::new();
    // SAFETY: the server is live.
    let set = unsafe { hew_http_server_set_request_timeout_ms(server.0, 20) };
    assert_eq!(set, 0);
    let mut client = server.connect();
    client
        .write_all(b"POST / HTTP/1.1\r\nHost: test\r\nContent-Length: 5\r\n\r\nab")
        .unwrap();
    let request = server.accept();
    assert_eq!(
        request.body(),
        Err("http.request.body: request body read deadline exceeded".to_owned())
    );
    assert_eq!(
        hew_http_last_listen_errno(),
        i64::from(library::TIMED_OUT_ERRNO)
    );
    let mut status = [0; 12];
    client.read_exact(&mut status).unwrap();
    assert_eq!(&status, b"HTTP/1.1 408");
    assert!(closed_within(&mut client, Duration::from_secs(5)));
}

#[test]
fn a_body_whose_client_leaves_is_an_error() {
    let server = Server::new();
    let mut client = server.connect();
    client
        .write_all(b"POST / HTTP/1.1\r\nHost: test\r\nContent-Length: 5\r\n\r\nab")
        .unwrap();
    let request = server.accept();
    client.shutdown(Shutdown::Both).unwrap();
    request.body().unwrap_err();
}

#[test]
fn a_read_given_up_leaves_the_body_to_the_next() {
    let server = Server::new();
    let mut client = server.connect();
    client
        .write_all(b"POST / HTTP/1.1\r\nHost: test\r\nContent-Length: 5\r\n\r\nab")
        .unwrap();
    let request = server.accept();
    let given_up = request.start_body();
    assert!(given_up.is_pending());
    given_up.cancel();
    let read = request.start_body();
    client.write_all(b"cde").unwrap();
    assert_eq!(take_body(&read).as_deref(), Ok("abcde"));
}

// -- Accepts ------------------------------------------------------------

#[test]
fn an_accept_given_up_loses_no_request() {
    let server = Server::new();
    let (given_up, waiting) = (server.start_accept(), server.start_accept());
    given_up.cancel();
    let mut client = server.connect();
    client.write_all(GET).unwrap();
    let request = AcceptedRequest::take(&waiting);
    request.respond(200, "", "first").unwrap();

    // One that a request already completed gives it back, unless it is taken.
    let completed = server.start_accept();
    let client = get(server.url());
    completed.wait();
    drop(completed);
    server.accept().respond(200, "", "second").unwrap();
    assert_eq!(client.join().unwrap(), (200, "second".to_owned()));
}

#[test]
fn an_unanswered_request_is_a_server_error() {
    let server = Server::new();
    let client = get(server.url());
    drop(server.accept());
    assert_eq!(client.join().unwrap().0, 500);
}

#[test]
fn closing_a_server_turns_away_what_it_did_not_accept() {
    let server = Server::new();
    let mut client = server.connect();
    client.write_all(GET).unwrap();
    // The request has arrived once this accept completes; it goes back.
    let accept = server.start_accept();
    accept.wait();
    drop(accept);
    drop(server);
    let mut status = [0; 12];
    client.read_exact(&mut status).unwrap();
    assert_eq!(&status, b"HTTP/1.1 503");
}

// -- Responses ----------------------------------------------------------

/// More than a connection's buffers hold, though Windows takes one write of any
/// size into an empty buffer.
fn large_body() -> String {
    "0123456789abcdef".repeat(1 << 20)
}

#[test]
fn a_response_waits_until_its_client_has_taken_it() {
    let server = Server::new();
    let mut client = server.connect();
    client.write_all(GET).unwrap();
    let body = large_body();
    let request = server.accept();
    let respond = request.start_respond(200, "", &body);
    assert!(cfg!(windows) || respond.is_pending());
    let mut response = Vec::new();
    client.read_to_end(&mut response).unwrap();
    take_respond(&respond).unwrap();
    assert!(response.ends_with(&body.as_bytes()[body.len() - 64..]));
    assert!(response.len() > body.len());
}

#[test]
fn a_response_whose_client_left_is_over() {
    let server = Server::new();
    let mut client = server.connect();
    client.write_all(GET).unwrap();
    let request = server.accept();
    let respond = request.start_respond(200, "", large_body());
    drop(client);
    take_respond(&respond).unwrap();
}

#[test]
fn a_head_request_gets_no_body() {
    let server = Server::new();
    let mut client = server.connect();
    client
        .write_all(b"HEAD / HTTP/1.1\r\nHost: test\r\nConnection: close\r\n\r\n")
        .unwrap();
    server.accept().respond(200, "", "not sent").unwrap();
    let mut response = String::new();
    client.read_to_string(&mut response).unwrap();
    assert!(response.contains("content-length: 8\r\n"), "{response}");
    assert!(response.ends_with("\r\n\r\n"), "{response}");
}

fn start_finish(sink: *mut HewSink) -> Pending {
    // SAFETY: the sink outlives its finish.
    Pending::start(|waker| unsafe { hew_runtime::async_io::hew_async_sink_finish(sink, waker) })
}

fn release_sink(sink: *mut HewSink) {
    // SAFETY: the sink is released once.
    unsafe { hew_runtime::stream::hew_sink_close(sink) };
}

#[test]
fn closing_a_server_leaves_its_responses_going() {
    let server = Server::new();
    let mut client = server.connect();
    client.write_all(GET).unwrap();
    let request = server.accept();
    let sink = request.respond_stream();
    // SAFETY: the sink is live.
    unsafe { (*sink).write_item(b"before ") };
    drop(server);
    // SAFETY: as above.
    unsafe { (*sink).write_item(b"after") };
    start_finish(sink).wait();
    release_sink(sink);
    let mut response = Vec::new();
    client.read_to_end(&mut response).unwrap();
    assert_eq!(chunked_body(&response), (b"before after".to_vec(), true));
}

#[test]
fn finishing_a_stream_waits_until_its_client_has_taken_it() {
    let server = Server::new();
    let mut client = server.connect();
    client.write_all(GET).unwrap();
    let request = server.accept();
    let sink = request.respond_stream();
    let body = large_body();
    for _ in 0..2 {
        // SAFETY: the sink is live.
        unsafe { (*sink).write_item(body.as_bytes()) };
    }
    let finish = start_finish(sink);
    assert!(finish.is_pending());
    let mut response = Vec::new();
    client.read_to_end(&mut response).unwrap();
    finish.wait();
    release_sink(sink);
    let (received, ended) = chunked_body(&response);
    assert!(ended);
    assert_eq!(received.len(), 2 * body.len());
}

#[test]
fn a_stream_whose_client_left_is_over() {
    let server = Server::new();
    let mut client = server.connect();
    client.write_all(GET).unwrap();
    let request = server.accept();
    let sink = request.respond_stream();
    // SAFETY: the sink is live.
    unsafe { (*sink).write_item(large_body().as_bytes()) };
    let finish = start_finish(sink);
    drop(client);
    finish.wait();
    release_sink(sink);
}

#[test]
fn a_stream_released_by_a_crash_has_no_end() {
    let server = Server::new();
    let mut client = server.connect();
    client.write_all(GET).unwrap();
    let request = server.accept();
    let sink = request.respond_stream();
    // SAFETY: the sink is live, and its core outlives this call.
    unsafe {
        (*sink).write_item(b"partial");
        (*(*sink)
            .channel_core_ptr()
            .cast::<hew_runtime::channel_core::ChannelCore>())
        .fault_close(7);
    }
    // Nothing is left to wait for, and the connection closes.
    start_finish(sink).wait();
    release_sink(sink);
    let mut response = Vec::new();
    client.read_to_end(&mut response).unwrap();
    assert_eq!(chunked_body(&response), (b"partial".to_vec(), false));
}

/// Drain a test client until EOF or a peer disconnect. The server may
/// already have reset the connection. On macOS, changing a socket timeout
/// at that point can fail before the read observes the reset.
fn closed_within(stream: &mut TcpStream, limit: Duration) -> bool {
    use std::io::ErrorKind;

    stream.set_nonblocking(true).unwrap();
    let deadline = Instant::now() + limit;
    let mut buf = [0u8; 4096];
    while Instant::now() < deadline {
        match stream.read(&mut buf) {
            Ok(0) => return true,
            Ok(_) => {}
            Err(error) => match error.kind() {
                ErrorKind::ConnectionReset
                | ErrorKind::ConnectionAborted
                | ErrorKind::NotConnected => return true,
                ErrorKind::Interrupted => {}
                ErrorKind::WouldBlock => std::thread::sleep(Duration::from_millis(5)),
                _ => panic!("read while waiting for disconnect: {error}"),
            },
        }
    }
    false
}

#[test]
fn closure_probe_requires_a_disconnect_after_buffered_data() {
    let listener = std::net::TcpListener::bind(("127.0.0.1", 0)).unwrap();
    let mut client = TcpStream::connect(listener.local_addr().unwrap()).unwrap();
    let (mut peer, _) = listener.accept().unwrap();
    peer.write_all(b"pending").unwrap();
    assert!(!closed_within(&mut client, Duration::from_millis(25)));
    peer.shutdown(Shutdown::Write).unwrap();
    assert!(closed_within(&mut client, Duration::from_secs(3)));
}

#[test]
fn a_client_that_never_finishes_its_request_head_is_closed() {
    use std::io::Write;
    let server = Server::new();
    // SAFETY: the server is live.
    let set = unsafe { hew_http_server_set_request_timeout_ms(server.0, 300) };
    assert_eq!(set, 0);
    let mut silent = server.connect();
    let mut trickle = server.connect();
    trickle.write_all(b"GET / HTTP/1.1\r\nHost: x\r\n").unwrap();
    assert!(
        closed_within(&mut silent, Duration::from_secs(5)),
        "a connection that sends nothing is closed"
    );
    assert!(
        closed_within(&mut trickle, Duration::from_secs(5)),
        "a connection that never finishes its headers is closed"
    );
}

#[test]
fn an_idle_keep_alive_connection_is_closed() {
    use std::io::Write;
    let server = Server::new();
    // SAFETY: the server is live.
    let set = unsafe { hew_http_server_set_request_timeout_ms(server.0, 300) };
    assert_eq!(set, 0);
    let mut client = server.connect();
    client
        .write_all(b"GET / HTTP/1.1\r\nHost: x\r\n\r\n")
        .unwrap();
    let request = server.accept();
    request.respond(200, "text/plain", "ok").unwrap();
    assert!(
        closed_within(&mut client, Duration::from_secs(5)),
        "an idle keep-alive connection is closed"
    );
}

#[test]
fn configured_limits_fail_before_binding() {
    let addr = ManagedString::new("not an endpoint");
    for (cap, timeout, age) in [
        (0, 1, 0),
        (-1, 1, 0),
        (1025, 1, 0),
        (1, 0, 0),
        (1, -1, 0),
        (1, 1, -1),
    ] {
        // SAFETY: addr is a live managed string.
        let server = unsafe { hew_http_server_new_with_limits(addr.as_ptr(), cap, timeout, age) };
        assert!(server.is_null());
        assert_eq!(hew_http_last_listen_errno(), -1);
        assert!(http_last_error_text().contains("http.listen"));
    }
}

#[test]
fn a_configured_listener_times_out_the_first_incomplete_head() {
    let server = Server::limited(1, 250, 0);
    let mut client = server.connect();
    client.write_all(b"GET / HTTP/1.1\r\nHost: x\r\n").unwrap();
    assert!(closed_within(&mut client, Duration::from_secs(5)));
    assert!(server.start_accept().is_pending());
}

#[test]
fn a_full_listener_rejects_excess_connections_and_drains_the_first() {
    let server = Server::limited(1, 30_000, 0);
    let mut first = server.connect();
    first
        .write_all(b"GET / HTTP/1.1\r\nHost: test\r\n\r\n")
        .unwrap();
    let request = server.accept();
    let mut excess = server.connect();
    assert!(closed_within(&mut excess, Duration::from_secs(3)));

    let pending = server.start_accept();
    assert!(pending.is_pending());
    server.stop_accepting();
    server.stop_accepting();
    for accept in [pending, server.start_accept()] {
        // SAFETY: both operations are accepts.
        let result = unsafe { accept.take(std::ptr::null_mut(), hew_async_http_take_request) };
        assert!(result.is_null());
        assert_eq!(
            hew_http_last_listen_errno(),
            i64::from(library::CANCELLED_ERRNO)
        );
    }
    assert!(TcpStream::connect(("127.0.0.1", server.port())).is_err());
    first
        .set_read_timeout(Some(Duration::from_secs(3)))
        .unwrap();
    request.respond(200, "", "finished").unwrap();
    let mut response = String::new();
    first.read_to_string(&mut response).unwrap();
    assert!(response.ends_with("finished"));
}

#[test]
fn absolute_age_expires_a_keep_alive_and_a_request_waiting_for_accept() {
    let server = Server::limited(2, 30_000, 1000);
    let mut kept = server.connect();
    kept.write_all(b"GET / HTTP/1.1\r\nHost: test\r\n\r\n")
        .unwrap();
    server.accept().respond(200, "", "ok").unwrap();
    let mut queued = server.connect();
    queued.write_all(GET).unwrap();
    // Wait until the second request is definitely queued, then return it.
    let accept = server.start_accept();
    accept.wait();
    drop(accept);
    assert!(closed_within(&mut kept, Duration::from_secs(5)));
    assert!(closed_within(&mut queued, Duration::from_secs(5)));
    let next = server.start_accept();
    assert!(
        next.is_pending(),
        "an expired request was still in the queue"
    );
    let mut fresh = server.connect();
    fresh
        .write_all(b"GET /fresh HTTP/1.1\r\nHost: test\r\n\r\n")
        .unwrap();
    assert_eq!(AcceptedRequest::take(&next).path(), "/fresh");
}

fn assert_settled(operation: &Pending) {
    let deadline = Instant::now() + Duration::from_secs(5);
    while operation.is_pending() {
        assert!(
            Instant::now() < deadline,
            "a connection wait did not settle"
        );
        std::thread::sleep(Duration::from_millis(5));
    }
}

#[test]
fn cancellation_interrupts_a_body_read_during_drain() {
    let server = Server::limited(1, 30_000, 60_000);
    let mut client = server.connect();
    client
        .write_all(
            b"POST / HTTP/1.1\r\nHost: test\r\nExpect: 100-continue\r\nContent-Length: 5\r\n\r\n",
        )
        .unwrap();
    let request = server.accept();
    let body = request.start_body();
    // Hyper emits the interim response only once the body read is active.
    client
        .set_read_timeout(Some(Duration::from_secs(5)))
        .unwrap();
    let mut status = [0; 12];
    client.read_exact(&mut status).unwrap();
    assert_eq!(&status, b"HTTP/1.1 100");
    client.write_all(b"ab").unwrap();
    server.stop_accepting();
    assert!(body.is_pending());
    server.cancel_connections();
    server.cancel_connections();
    assert_settled(&body);
    assert!(
        take_body(&body).is_err(),
        "a partial body must not look complete"
    );
    assert!(closed_within(&mut client, Duration::from_secs(3)));
}

#[test]
fn cancellation_and_age_both_settle_a_stream_held_by_a_slow_reader() {
    let body = large_body();
    for age in [0, 1500] {
        let server = Server::limited(1, 30_000, age);
        let mut client = server.connect();
        client.write_all(GET).unwrap();
        let sink = server.accept().respond_stream();
        // Windows can buffer one entire large write in an empty socket.
        for _ in 0..2 {
            // SAFETY: the sink is live.
            unsafe { (*sink).write_item(body.as_bytes()) };
        }
        let finish = start_finish(sink);
        server.stop_accepting();
        assert!(finish.is_pending());
        if age == 0 {
            server.cancel_connections();
        }
        assert_settled(&finish);
        release_sink(sink);
    }
}

#[test]
fn a_response_to_an_expired_request_reports_the_deadline() {
    let server = Server::limited(1, 30_000, 500);
    let mut client = server.connect();
    client.write_all(GET).unwrap();
    let request = server.accept();
    server.stop_accepting();
    assert!(closed_within(&mut client, Duration::from_secs(5)));
    let error = request.respond(200, "", "too late").unwrap_err();
    assert!(error.contains("age limit"), "{error}");
}
