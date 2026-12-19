//! One client connection: the requests it brings and the responses it takes.

use std::future::Future;
use std::io;
use std::pin::{pin, Pin};
use std::sync::{Arc, Mutex, MutexGuard, PoisonError};
use std::task::{ready, Context, Poll, Waker};

use bytes::Bytes;
use hew_runtime::async_io::library::LibraryOperation;
use hew_runtime::stream::library::{ContentReader, DeliveryReceipt, Unfinished};
use http_body::{Frame, SizeHint};
use hyper::body::Incoming;
use hyper::service::service_fn;
use hyper::{Request, Response, StatusCode};
use hyper_util::rt::{TokioIo, TokioTimer};
use tokio::io::{AsyncRead, AsyncWrite, ReadBuf};
use tokio::net::TcpStream;
use tokio::sync::{oneshot, watch};
use tokio::time::Instant;

use super::{Arrival, HewHttpRequest, Queue, Responded};

/// Whoever waits for a response to reach the client.
pub(super) enum Outgoing {
    /// The finish of a streamed body.
    Streamed {
        receipt: Option<DeliveryReceipt>,
        deadline_ns: i64,
    },
    /// A whole response.
    Whole(Arc<Mutex<Option<LibraryOperation<Responded>>>>),
    /// Nobody does.
    Unwatched,
}

impl Outgoing {
    /// The wire owns the response. A caller that cancels its wait releases
    /// just its completion receipt, even while a slow peer holds up the write.
    pub(super) fn whole(operation: &LibraryOperation<Responded>) -> Self {
        let receipt = Arc::new(Mutex::new(Some(operation.clone())));
        let waiting = Arc::downgrade(&receipt);
        operation.on_interrupt(move |_| {
            if let Some(receipt) = waiting.upgrade() {
                let operation = receipt
                    .lock()
                    .unwrap_or_else(PoisonError::into_inner)
                    .take();
                drop(operation);
            }
        });
        Self::Whole(receipt)
    }

    /// Recheck after any wait for the request body, before giving the
    /// response to the connection. Expiry may take the receipt's lock.
    pub(super) fn can_start(&self) -> bool {
        match self {
            Self::Whole(receipt) => {
                let operation = receipt
                    .lock()
                    .unwrap_or_else(PoisonError::into_inner)
                    .clone();
                operation.is_some_and(|operation| operation.can_start())
            }
            Self::Streamed { deadline_ns, .. } => {
                !hew_runtime::io_deadline::deadline_expired(*deadline_ns)
            }
            Self::Unwatched => true,
        }
    }

    pub(super) fn fail_timed_out(self) {
        if let Self::Streamed {
            receipt: Some(receipt),
            ..
        } = self
        {
            receipt.fail_timed_out();
        }
    }

    pub(super) fn complete(self, result: Result<(), String>) {
        if let Self::Whole(receipt) = self {
            let operation = receipt
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .take();
            if let Some(operation) = operation {
                operation.complete(Responded(result));
            }
        }
    }

    /// A forced close interrupts delivery. A flush or ordinary peer exit
    /// settles the write as before.
    fn settle(self, abort: Option<&str>) {
        self.complete(abort.map_or(Ok(()), |error| Err(error.to_owned())));
    }
}

/// What the operating system has taken of a connection's responses.
#[derive(Default)]
pub(super) struct Wire(Mutex<WireState>);

#[derive(Default)]
struct WireState {
    /// The response whose body has ended, until it is flushed.
    ended: Option<Outgoing>,
    closed: bool,
    abort: Option<&'static str>,
    /// How often everything written so far was flushed.
    flushes: u64,
    /// Waits for the next flush.
    flushing: Option<Waker>,
}

impl Wire {
    fn state(&self) -> MutexGuard<'_, WireState> {
        self.0.lock().unwrap_or_else(PoisonError::into_inner)
    }

    fn body_ended(&self, outgoing: Outgoing) {
        let mut state = self.state();
        if !state.closed {
            state.ended = Some(outgoing);
            return;
        }
        let abort = state.abort;
        drop(state);
        outgoing.settle(abort);
    }

    fn flushed(&self) {
        let (ended, flushing) = {
            let mut state = self.state();
            state.flushes += 1;
            (state.ended.take(), state.flushing.take())
        };
        if let Some(outgoing) = ended {
            outgoing.settle(None);
        }
        if let Some(flushing) = flushing {
            flushing.wake();
        }
    }

    /// Wait for a flush after the first call, which set `since`.
    fn poll_flushed(&self, since: &mut Option<u64>, cx: &Context<'_>) -> Poll<()> {
        let mut state = self.state();
        if *since.get_or_insert(state.flushes) != state.flushes {
            return Poll::Ready(());
        }
        state.flushing = Some(cx.waker().clone());
        Poll::Pending
    }

    pub(super) fn aborted(&self) -> bool {
        self.state().abort.is_some()
    }

    fn close(&self, abort: Option<&'static str>) {
        let ended = {
            let mut state = self.state();
            state.closed = true;
            state.abort = abort;
            state.ended.take()
        };
        if let Some(outgoing) = ended {
            outgoing.settle(abort);
        }
    }
}

/// A response body. The connection drops it once it has read all of it.
pub(super) struct Body {
    content: Content,
    outgoing: Option<Outgoing>,
    wire: Arc<Wire>,
    /// The flush count when the content turned out to be unfinished.
    unfinished: Option<u64>,
}

pub(super) enum Content {
    Whole(Bytes),
    Streamed(ContentReader),
}

impl Body {
    pub(super) fn new(content: Content, outgoing: Outgoing, wire: Arc<Wire>) -> Self {
        Self {
            content,
            outgoing: Some(outgoing),
            wire,
            unfinished: None,
        }
    }
}

impl Drop for Body {
    fn drop(&mut self) {
        if let Some(outgoing) = self.outgoing.take() {
            self.wire.body_ended(outgoing);
        }
    }
}

impl http_body::Body for Body {
    type Data = Bytes;
    type Error = io::Error;

    fn poll_frame(
        mut self: Pin<&mut Self>,
        cx: &mut Context<'_>,
    ) -> Poll<Option<io::Result<Frame<Bytes>>>> {
        let body = &mut *self;
        match &mut body.content {
            Content::Whole(content) => {
                let content = std::mem::take(content);
                Poll::Ready((!content.is_empty()).then(|| Ok(Frame::data(content))))
            }
            Content::Streamed(reader) => {
                let item = match &body.unfinished {
                    Some(_) => Some(Err(Unfinished)),
                    None => ready!(reader.poll_next(cx)),
                };
                Poll::Ready(match item {
                    None => None,
                    Some(Ok(content)) => Some(Ok(Frame::data(content.into()))),
                    // The connection closes without the body's end, once the
                    // client has what came before.
                    Some(Err(Unfinished)) => {
                        ready!(body.wire.poll_flushed(&mut body.unfinished, cx));
                        let reason = "the response body was left unfinished";
                        Some(Err(io::Error::other(reason)))
                    }
                })
            }
        }
    }

    fn is_end_stream(&self) -> bool {
        matches!(&self.content, Content::Whole(content) if content.is_empty())
    }

    fn size_hint(&self) -> SizeHint {
        match &self.content {
            Content::Whole(content) => SizeHint::with_exact(content.len() as u64),
            Content::Streamed(_) => SizeHint::default(),
        }
    }
}

/// A connection's socket, which tells its wire what reached the system.
struct Socket {
    stream: TcpStream,
    wire: Arc<Wire>,
}

impl AsyncRead for Socket {
    fn poll_read(
        mut self: Pin<&mut Self>,
        cx: &mut Context<'_>,
        buf: &mut ReadBuf<'_>,
    ) -> Poll<io::Result<()>> {
        Pin::new(&mut self.stream).poll_read(cx, buf)
    }
}

impl AsyncWrite for Socket {
    fn poll_write(
        mut self: Pin<&mut Self>,
        cx: &mut Context<'_>,
        buf: &[u8],
    ) -> Poll<io::Result<usize>> {
        Pin::new(&mut self.stream).poll_write(cx, buf)
    }

    fn poll_write_vectored(
        mut self: Pin<&mut Self>,
        cx: &mut Context<'_>,
        bufs: &[io::IoSlice<'_>],
    ) -> Poll<io::Result<usize>> {
        Pin::new(&mut self.stream).poll_write_vectored(cx, bufs)
    }

    fn is_write_vectored(&self) -> bool {
        self.stream.is_write_vectored()
    }

    /// The connection flushes once everything it buffered is written.
    fn poll_flush(mut self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<io::Result<()>> {
        ready!(Pin::new(&mut self.stream).poll_flush(cx))?;
        self.wire.flushed();
        Poll::Ready(Ok(()))
    }

    fn poll_shutdown(mut self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<io::Result<()>> {
        Pin::new(&mut self.stream).poll_shutdown(cx)
    }
}

/// Serve one client until it leaves, or until the server closed and the
/// response in progress is done.
pub(super) async fn serve(
    stream: TcpStream,
    queue: Arc<Queue>,
    mut open: watch::Receiver<()>,
    mut cancelled: watch::Receiver<()>,
    expires: Option<Instant>,
) {
    let _ = stream.set_nodelay(true);
    let wire = Arc::new(Wire::default());
    // A client has the request deadline to send each request head, including
    // the next one on a kept-alive connection, so an idle or trickling client
    // cannot hold its connection open.
    let head_timeout = queue.request_timeout();
    let service = service_fn(|request| respond(request, Arc::clone(&queue), Arc::clone(&wire)));
    let mut connection = pin!(hyper::server::conn::http1::Builder::new()
        // A client may shut down its sending side and still read the response.
        .half_close(true)
        .timer(TokioTimer::new())
        .header_read_timeout(head_timeout)
        .serve_connection(
            TokioIo::new(Socket {
                stream,
                wire: Arc::clone(&wire),
            }),
            service,
        ));
    // Keep the absolute deadline and forced cancellation active throughout
    // graceful shutdown, including while a slow client holds up the last flush.
    let lifetime = async {
        match expires {
            Some(deadline) => tokio::time::sleep_until(deadline).await,
            None => std::future::pending().await,
        }
    };
    let abort = tokio::select! {
        biased;
        _ = cancelled.changed() => Some("http.respond: connection cancelled"),
        () = lifetime => Some("http.respond: connection age limit reached"),
        () = async {
            tokio::select! {
                biased;
                _ = open.changed() => {
                    connection.as_mut().graceful_shutdown();
                    let _ = connection.await;
                }
                _ = connection.as_mut() => {}
            }
        } => None,
    };
    wire.close(abort);
    if abort.is_some() {
        // A client can expire before a program is ready to accept its request.
        queue.discard(&wire);
    }
}

/// Queue a request for the program and wait for its response.
fn respond(
    request: Request<Incoming>,
    queue: Arc<Queue>,
    wire: Arc<Wire>,
) -> impl Future<Output = io::Result<Response<Body>>> {
    let (sender, response) = oneshot::channel();
    let readable = match text_headers(request.headers()) {
        Ok(headers) => {
            let request = HewHttpRequest::received(request, headers, sender, Arc::clone(&wire));
            queue.push(Arrival::Request(Box::new(request)));
            true
        }
        Err(_) => false,
    };
    async move {
        if !readable {
            let status = StatusCode::BAD_REQUEST;
            return Ok(plain_response(status, "", Outgoing::Unwatched, wire));
        }
        let mut response = response.await.unwrap_or_else(|_| {
            // The program released the request, or the server, unanswered.
            let status = if queue.is_closed() {
                StatusCode::SERVICE_UNAVAILABLE
            } else {
                StatusCode::INTERNAL_SERVER_ERROR
            };
            plain_response(status, "", Outgoing::Unwatched, wire)
        });
        if hew_runtime::async_io::library::listeners_closed() || queue.is_closed() {
            response.headers_mut().insert(
                hyper::header::CONNECTION,
                hyper::header::HeaderValue::from_static("close"),
            );
        }
        Ok(response)
    }
}

/// Extract a request's headers as UTF-8 `(name, value)` pairs, returning an
/// error naming the offending header if any value contains non-UTF-8 bytes
/// rather than silently dropping it.
pub(super) fn text_headers(headers: &hyper::HeaderMap) -> Result<Vec<(String, String)>, String> {
    let mut pairs = Vec::with_capacity(headers.len());
    for (name, value) in headers {
        let value = std::str::from_utf8(value.as_bytes()).map_err(|_| {
            format!("http.request.headers: header `{name}` contains invalid UTF-8 bytes")
        })?;
        pairs.push((name.to_string(), value.to_owned()));
    }
    Ok(pairs)
}

/// A whole response in plain text.
pub(super) fn plain_response(
    status: StatusCode,
    text: &'static str,
    outgoing: Outgoing,
    wire: Arc<Wire>,
) -> Response<Body> {
    let body = Body::new(
        Content::Whole(Bytes::from_static(text.as_bytes())),
        outgoing,
        wire,
    );
    let mut response = Response::new(body);
    *response.status_mut() = status;
    if !text.is_empty() {
        response.headers_mut().insert(
            hyper::header::CONTENT_TYPE,
            hyper::header::HeaderValue::from_static("text/plain; charset=UTF-8"),
        );
    }
    response
}
