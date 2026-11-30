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
use hyper_util::rt::TokioIo;
use tokio::io::{AsyncRead, AsyncWrite, ReadBuf};
use tokio::net::TcpStream;
use tokio::sync::{oneshot, watch};

use super::{Arrival, HewHttpRequest, Queue, Responded};

/// Whoever waits for a response to reach the client.
pub(super) enum Outgoing {
    /// The finish of a streamed body.
    Streamed { _receipt: Option<DeliveryReceipt> },
    /// A whole response.
    Whole(LibraryOperation<Responded>),
    /// Nobody does.
    Unwatched,
}

impl Outgoing {
    /// The response was written, or the client is gone.
    fn settle(self) {
        if let Self::Whole(operation) = self {
            operation.complete(Responded(Ok(())));
        }
    }
}

/// What the operating system has taken of a connection's responses.
#[derive(Default)]
pub(super) struct Wire(Mutex<WireState>);

#[derive(Default)]
struct WireState {
    /// The response whose body has ended, until it is flushed.
    ended: Option<Outgoing>,
    /// The client is not taking what was written.
    blocked: bool,
    closed: bool,
    /// How often everything written so far was flushed.
    flushes: u64,
    /// Waits for the next flush.
    flushing: Option<Waker>,
}

impl Wire {
    fn state(&self) -> MutexGuard<'_, WireState> {
        self.0.lock().unwrap_or_else(PoisonError::into_inner)
    }

    /// Whether a write waits for the client.
    pub(super) fn is_blocked(&self) -> bool {
        self.state().blocked
    }

    fn body_ended(&self, outgoing: Outgoing) {
        let mut state = self.state();
        if !state.closed {
            state.ended = Some(outgoing);
            return;
        }
        drop(state);
        outgoing.settle();
    }

    fn flushed(&self) {
        let (ended, flushing) = {
            let mut state = self.state();
            state.flushes += 1;
            (state.ended.take(), state.flushing.take())
        };
        if let Some(outgoing) = ended {
            outgoing.settle();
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

    fn close(&self) {
        let ended = {
            let mut state = self.state();
            state.closed = true;
            state.ended.take()
        };
        if let Some(outgoing) = ended {
            outgoing.settle();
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

impl Socket {
    fn observe(&self, written: Poll<io::Result<usize>>) -> Poll<io::Result<usize>> {
        self.wire.state().blocked = written.is_pending();
        written
    }
}

impl AsyncWrite for Socket {
    fn poll_write(
        mut self: Pin<&mut Self>,
        cx: &mut Context<'_>,
        buf: &[u8],
    ) -> Poll<io::Result<usize>> {
        let written = Pin::new(&mut self.stream).poll_write(cx, buf);
        self.observe(written)
    }

    fn poll_write_vectored(
        mut self: Pin<&mut Self>,
        cx: &mut Context<'_>,
        bufs: &[io::IoSlice<'_>],
    ) -> Poll<io::Result<usize>> {
        let written = Pin::new(&mut self.stream).poll_write_vectored(cx, bufs);
        self.observe(written)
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
pub(super) async fn serve(stream: TcpStream, queue: Arc<Queue>, mut open: watch::Receiver<()>) {
    let _ = stream.set_nodelay(true);
    let wire = Arc::new(Wire::default());
    let service = service_fn(|request| respond(request, Arc::clone(&queue), Arc::clone(&wire)));
    let mut connection = pin!(hyper::server::conn::http1::Builder::new()
        // A client may shut down its sending side and still read the response.
        .half_close(true)
        .header_read_timeout(None)
        .serve_connection(
            TokioIo::new(Socket {
                stream,
                wire: Arc::clone(&wire),
            }),
            service,
        ));
    tokio::select! {
        _ = connection.as_mut() => {}
        _ = open.changed() => {
            connection.as_mut().graceful_shutdown();
            let _ = connection.await;
        }
    }
    wire.close();
}

/// Queue a request for the program and wait for its response.
fn respond(
    request: Request<Incoming>,
    queue: Arc<Queue>,
    wire: Arc<Wire>,
) -> impl Future<Output = io::Result<Response<Body>>> {
    let (sender, response) = oneshot::channel();
    let readable = match text_headers(request.headers()) {
        Some(headers) => {
            let request = HewHttpRequest::received(request, headers, sender, Arc::clone(&wire));
            queue.push(Arrival::Request(Box::new(request)));
            true
        }
        None => false,
    };
    async move {
        if !readable {
            let status = StatusCode::BAD_REQUEST;
            return Ok(plain_response(status, "", Outgoing::Unwatched, wire));
        }
        Ok(response.await.unwrap_or_else(|_| {
            // The program released the request, or the server, unanswered.
            let status = if queue.is_closed() {
                StatusCode::SERVICE_UNAVAILABLE
            } else {
                StatusCode::INTERNAL_SERVER_ERROR
            };
            plain_response(status, "", Outgoing::Unwatched, wire)
        }))
    }
}

/// A request's headers, unless a value is not text a program could read.
fn text_headers(headers: &hyper::HeaderMap) -> Option<Vec<(String, String)>> {
    headers
        .iter()
        .map(|(name, value)| {
            let value = std::str::from_utf8(value.as_bytes()).ok()?;
            Some((name.to_string(), value.to_owned()))
        })
        .collect()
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
