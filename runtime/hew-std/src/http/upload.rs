//! A request whose body the program sends in parts.
//!
//! On native targets [`Upload`] feeds them to the connection; in a `wasm32`
//! host `host_client.rs` hands them to the host.

use hew_cabi::string::HewString;
use hew_cabi::vec::HewVec;
use hew_runtime::async_io::library::{start_operation, take_library_result, OperationKind};
use hew_runtime::async_io::HewAsyncIo;
use hew_runtime::bytes::BytesTriple;
use hew_runtime::io_deadline::current_deadline_ns;
use hew_runtime::monotonic::monotonic_ns;
use hew_runtime::wake::HewWaker;

use super::client::{
    clear_http_last_error, outbound_from_hew, set_http_last_error_classified, HttpFailure, Reply,
};
#[cfg(target_family = "wasm")]
use super::host_client::Upload;
use super::runtime::record_failure;
use crate::managed_bytes::bytes_view;
#[cfg(not(target_family = "wasm"))]
use native::Upload;

/// A request that is still taking its body. Freeing it before
/// [`hew_async_http_upload_finish`] gives the request up.
#[derive(Debug)]
pub struct HewHttpUpload(Upload);

/// What a send answers: whether the server still wants the body.
pub(super) type Sent = Result<bool, HttpFailure>;

fn released() -> HttpFailure {
    HttpFailure::invalid_request("http.request: invalid upload handle")
}

fn report(failure: &HttpFailure) {
    set_http_last_error_classified(failure.kind, failure.limit, 0, &failure.message);
}

/// Begin a request whose body follows in parts.
///
/// # Safety
///
/// `method` and `url` borrow managed strings, and `headers` is null or a valid
/// `Vec<(String, String)>` handle, during submission. `waker` is null or live.
#[no_mangle]
pub unsafe extern "C" fn hew_async_http_upload_open(
    method: *const HewString,
    url: *const HewString,
    headers: *mut HewVec,
    key_exchange: i32,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: the descriptor and inputs are live through synchronous admission.
    unsafe {
        start_operation(waker, OperationKind::Connect, |operation| {
            let outbound = outbound_from_hew(method, url, std::ptr::null(), headers, key_exchange);
            operation.complete(outbound.and_then(|mut outbound| {
                outbound.method.make_ascii_uppercase();
                if matches!(outbound.method.as_str(), "GET" | "HEAD" | "DELETE") {
                    return Err(HttpFailure::invalid_request(format!(
                        "a {} request has no body to stream",
                        outbound.method
                    )));
                }
                Upload::open(outbound)
            }));
        })
    }
}

/// Take a begun request, or null with this actor's HTTP error set.
///
/// # Safety
///
/// `operation` is a live open and `out` is writable pointer storage.
#[no_mangle]
pub unsafe extern "C" fn hew_async_http_take_upload(
    operation: *const HewAsyncIo,
    out: *mut *mut HewHttpUpload,
) -> i32 {
    clear_http_last_error();
    // SAFETY: the caller owns the matching operation and its output storage.
    unsafe {
        *out = std::ptr::null_mut();
        match take_library_result::<Result<Upload, HttpFailure>>(operation) {
            Some(Ok(upload)) => *out = Box::into_raw(Box::new(HewHttpUpload(upload))),
            Some(Err(failure)) => report(&failure),
            None => return i32::from(record_failure(operation, "HTTP request").is_some()),
        }
    }
    1
}

/// Send the next part of the body, and wait until there is room for another.
///
/// # Safety
///
/// `upload` is null or a live [`HewHttpUpload`] and `part` borrows a `bytes`
/// value during submission. `waker` is null or live.
#[no_mangle]
pub unsafe extern "C" fn hew_async_http_upload_send(
    upload: *const HewHttpUpload,
    part: *const BytesTriple,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: the descriptor and inputs are live through synchronous admission.
    unsafe {
        start_operation(waker, OperationKind::Socket, |operation| {
            match upload.as_ref() {
                Some(upload) => upload.0.send(operation, bytes_view(part).to_vec()),
                None => operation.complete(Sent::Err(released())),
            }
        })
    }
}

/// Take a send's answer: 1 while the server wants more of the body, 0 when it
/// has answered without the rest, and -1 with this actor's HTTP error set.
///
/// # Safety
///
/// `operation` is a live send and `out` is writable.
#[no_mangle]
pub unsafe extern "C" fn hew_async_http_take_upload_send(
    operation: *const HewAsyncIo,
    out: *mut i32,
) -> i32 {
    clear_http_last_error();
    // SAFETY: the caller owns the matching operation and its output storage.
    unsafe {
        *out = -1;
        match take_library_result::<Sent>(operation) {
            Some(Ok(wanted)) => *out = i32::from(wanted),
            Some(Err(failure)) => report(&failure),
            None => return i32::from(record_failure(operation, "HTTP request body").is_some()),
        }
    }
    1
}

/// The nanoseconds that this call's `timeout:` and the enclosing deadlines
/// leave, or -1 for no end.
#[no_mangle]
pub extern "C" fn hew_http_time_left() -> i64 {
    match current_deadline_ns() {
        none if none < 0 => -1,
        deadline => deadline
            .saturating_sub(i64::try_from(monotonic_ns()).unwrap_or(i64::MAX))
            .max(0),
    }
}

/// End the body, and wait for the head of the answer, which
/// [`super::client::hew_async_http_take_response`] takes.
///
/// # Safety
///
/// `upload` is null or a live [`HewHttpUpload`] during submission, and `waker`
/// is null or live.
#[no_mangle]
pub unsafe extern "C" fn hew_async_http_upload_finish(
    upload: *const HewHttpUpload,
    waker: *const HewWaker,
) -> *const HewAsyncIo {
    // SAFETY: the descriptor and the handle are live through synchronous admission.
    unsafe {
        start_operation(waker, OperationKind::Socket, |operation| {
            match upload.as_ref() {
                Some(upload) => upload.0.finish(operation),
                None => operation.complete(Result::<Reply, _>::Err(released())),
            }
        })
    }
}

/// Release an upload, which gives up a request that has no answer yet.
///
/// # Safety
///
/// `upload` is null or came from [`hew_async_http_take_upload`], and is freed once.
#[no_mangle]
pub unsafe extern "C" fn hew_http_upload_free(upload: *mut HewHttpUpload) {
    if !upload.is_null() {
        // SAFETY: the caller gives up the box that the take made.
        drop(unsafe { Box::from_raw(upload) });
    }
}

#[cfg(not(target_family = "wasm"))]
pub(super) use native::Part;

#[cfg(not(target_family = "wasm"))]
mod native {
    use std::pin::Pin;
    use std::sync::{Arc, Mutex, PoisonError};
    use std::task::{Context, Poll};

    use bytes::Bytes;
    use hew_runtime::async_io::library::LibraryOperation;
    use http_body::Frame;
    use tokio::sync::{mpsc, watch};
    use tokio::task::JoinHandle;

    use super::Sent;
    use crate::http::client::{
        execute, run_until_interrupted, HttpFailure, Outbound, Reply, MAX_BODY_BYTES,
    };
    use crate::network_runtime::runtime;

    #[derive(Debug)]
    pub(in crate::http) enum Part {
        Bytes(Bytes),
        End,
    }

    /// The body as the connection reads it. One that stops without its end
    /// closes the connection, so that the server can tell.
    struct Parts {
        incoming: mpsc::Receiver<Part>,
        ended: bool,
    }

    impl http_body::Body for Parts {
        type Data = Bytes;
        type Error = std::io::Error;

        fn poll_frame(
            mut self: Pin<&mut Self>,
            cx: &mut Context<'_>,
        ) -> Poll<Option<Result<Frame<Bytes>, std::io::Error>>> {
            if self.ended {
                return Poll::Ready(None);
            }
            self.incoming.poll_recv(cx).map(|part| match part {
                Some(Part::Bytes(bytes)) => Some(Ok(Frame::data(bytes))),
                Some(Part::End) => {
                    self.ended = true;
                    None
                }
                None => Some(Err(std::io::Error::new(
                    std::io::ErrorKind::UnexpectedEof,
                    "the program gave up the request body",
                ))),
            })
        }
    }

    #[derive(Debug)]
    struct Answering(JoinHandle<Result<Reply, HttpFailure>>);

    impl Drop for Answering {
        fn drop(&mut self) {
            self.0.abort();
        }
    }

    #[derive(Debug)]
    pub(in crate::http) struct Upload {
        parts: mpsc::Sender<Part>,
        answer: Arc<Mutex<Option<Answering>>>,
        /// The server answered with a redirect or an error, so the rest of the
        /// body is of no use to it.
        refused: watch::Receiver<bool>,
    }

    impl Upload {
        pub fn open(outbound: Outbound) -> Result<Self, HttpFailure> {
            let runtime = runtime().map_err(|error| HttpFailure::connect(error.to_string()))?;
            let (parts, incoming) = mpsc::channel(1);
            let (refuse, refused) = watch::channel(false);
            let body = reqwest::Body::wrap(Parts {
                incoming,
                ended: false,
            });
            let answering = runtime.spawn(async move {
                let reply = execute(outbound, Some(body), MAX_BODY_BYTES, None).await?;
                refuse.send_replace(reply.status >= 300);
                Ok(reply)
            });
            Ok(Self {
                parts,
                answer: Arc::new(Mutex::new(Some(Answering(answering)))),
                refused,
            })
        }

        pub fn send(&self, operation: LibraryOperation<Sent>, part: Vec<u8>) {
            let (parts, refused) = (self.parts.clone(), self.refused.clone());
            run_until_interrupted(operation, async move {
                Ok(pass(&parts, refused, Part::Bytes(part.into())).await)
            });
        }

        pub fn finish(&self, operation: LibraryOperation<Result<Reply, HttpFailure>>) {
            let (parts, refused) = (self.parts.clone(), self.refused.clone());
            let answer = Arc::clone(&self.answer);
            run_until_interrupted(operation, async move {
                let answering = answer.lock().unwrap_or_else(PoisonError::into_inner).take();
                let Some(mut answering) = answering else {
                    return Err(HttpFailure::invalid_request("the request was finished"));
                };
                let ended = pass(&parts, refused, Part::End).await;
                let mut reply = (&mut answering.0)
                    .await
                    .map_err(|error| HttpFailure::connect(error.to_string()))??;
                if !ended {
                    reply.body.keep_open(parts);
                }
                Ok(reply)
            });
        }
    }

    /// Hand `part` to the connection. False when nothing wants it any longer.
    async fn pass(
        parts: &mpsc::Sender<Part>,
        mut refused: watch::Receiver<bool>,
        part: Part,
    ) -> bool {
        let refused = async { refused.wait_for(|refused| *refused).await.is_ok() };
        tokio::select! {
            biased;
            true = refused => false,
            sent = parts.send(part) => sent.is_ok(),
        }
    }
}

#[cfg(all(test, not(target_family = "wasm")))]
mod tests {
    use std::io::{Read as _, Write as _};
    use std::net::{TcpListener, TcpStream};
    use std::ptr;
    use std::thread::{self, JoinHandle};

    use super::*;
    use crate::http::client::{
        hew_async_http_response_body, hew_async_http_take_response,
        hew_async_http_take_response_text, hew_http_last_error_kind, hew_http_response_free,
        hew_http_response_status, HewHttpResponse, HTTP_ERR_PROTOCOL,
    };
    use crate::test_operation::Pending;
    use crate::test_string::{ManagedBytes, ManagedString};

    /// A server for one connection: `answer` gets it after the request's head.
    fn serve<T: std::marker::Send + 'static>(
        answer: impl FnOnce(TcpStream) -> T + std::marker::Send + 'static,
    ) -> (String, JoinHandle<T>) {
        let listener = TcpListener::bind("127.0.0.1:0").unwrap();
        let url = format!("http://{}/", listener.local_addr().unwrap());
        let server = thread::spawn(move || {
            let (mut stream, _) = listener.accept().unwrap();
            let mut head = Vec::new();
            while !head.ends_with(b"\r\n\r\n") {
                let mut byte = [0];
                stream.read_exact(&mut byte).unwrap();
                head.push(byte[0]);
            }
            answer(stream)
        });
        (url, server)
    }

    fn open(url: &str) -> *mut HewHttpUpload {
        let (method, url) = (ManagedString::new("POST"), ManagedString::new(url));
        // SAFETY: the inputs outlive the submission, which the take matches.
        let upload = unsafe {
            Pending::start(|waker| {
                hew_async_http_upload_open(method.as_ptr(), url.as_ptr(), ptr::null_mut(), 0, waker)
            })
            .take(ptr::null_mut(), hew_async_http_take_upload)
        };
        assert!(!upload.is_null());
        upload
    }

    fn send(upload: *const HewHttpUpload, part: &[u8]) -> i32 {
        let part = ManagedBytes::new(part);
        // SAFETY: the upload is live and the part outlives the submission.
        unsafe {
            Pending::start(|waker| hew_async_http_upload_send(upload, part.as_ptr(), waker))
                .take(-1, hew_async_http_take_upload_send)
        }
    }

    fn finish(upload: *mut HewHttpUpload) -> *mut HewHttpResponse {
        // SAFETY: the upload is live, and is freed once.
        unsafe {
            let response = Pending::start(|waker| hew_async_http_upload_finish(upload, waker))
                .take(ptr::null_mut(), hew_async_http_take_response);
            hew_http_upload_free(upload);
            response
        }
    }

    #[test]
    fn a_server_that_refuses_a_body_early_is_not_sent_the_rest() {
        let (url, server) = serve(|mut stream| {
            stream
                .write_all(b"HTTP/1.1 413 Too Large\r\nContent-Length: 5\r\n\r\nlarge")
                .unwrap();
            let mut body = Vec::new();
            let _ = stream.read_to_end(&mut body);
            body
        });
        let upload = open(&url);
        while send(upload, &[b'x'; 16384]) == 1 {}
        assert_eq!(hew_http_last_error_kind(), 0);
        let response = finish(upload);
        // SAFETY: the response is live until it is freed once.
        unsafe {
            assert_eq!(hew_http_response_status(response), 413);
            let text = Pending::start(|waker| hew_async_http_response_body(response, waker))
                .take(ptr::null_mut(), hew_async_http_take_response_text);
            assert_eq!(hew_cabi::string::string_as_str(text), "large");
            hew_cabi::string::string_release(text);
            hew_http_response_free(response);
        }
        assert!(!server.join().unwrap().ends_with(b"0\r\n\r\n"));
    }

    #[test]
    fn a_request_given_up_has_no_end() {
        let (url, server) = serve(|mut stream| {
            let mut body = Vec::new();
            let _ = stream.read_to_end(&mut body);
            body
        });
        let upload = open(&url);
        assert_eq!(send(upload, b"begun"), 1);
        assert_eq!(send(upload, b"more"), 1);
        // SAFETY: the upload is freed once.
        unsafe { hew_http_upload_free(upload) };
        assert!(!server.join().unwrap().ends_with(b"0\r\n\r\n"));
    }

    #[test]
    fn a_server_that_leaves_ends_the_body() {
        let (url, server) = serve(drop);
        let upload = open(&url);
        while send(upload, &[b'x'; 16384]) == 1 {}
        assert_eq!(hew_http_last_error_kind(), 0);
        let response = finish(upload);
        assert_eq!(hew_http_last_error_kind(), HTTP_ERR_PROTOCOL);
        // SAFETY: the failed response is freed once.
        unsafe { hew_http_response_free(response) };
        server.join().unwrap();
    }
}
