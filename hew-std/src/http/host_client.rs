//! Hew runtime: HTTP client requests that a `wasm32` host answers.
//!
//! The host answers a `fetch` with the `response` head. It then sends one
//! `chunk` of the body, or its `end`, for each `read`, so that it holds back
//! what the program has not asked for. A `fetch` with a `stream` waits for its
//! body: a `part` for each piece, then `sent`.

use std::sync::atomic::{AtomicBool, AtomicU32, Ordering};
use std::sync::{Arc, Mutex, MutexGuard, PoisonError, Weak};

use hew_cabi::string::HewString;
use hew_cabi::vec::HewVec;
use hew_runtime::async_io::library::{start_operation, LibraryOperation, OperationKind};
use hew_runtime::async_io::HewAsyncIo;
use hew_runtime::bytes::BytesTriple;
use hew_runtime::wake::HewWaker;
use serde_json::{json, Value};

use super::client::{
    outbound_from_hew, HttpFailure, Outbound, Reply, HTTP_ERR_PROTOCOL, MAX_BODY_BYTES,
};
use super::host;
use super::response_body::{Answer, Arrived, Ready};
use super::upload::Sent;

type Send = LibraryOperation<Result<Reply, HttpFailure>>;

static SENT: Mutex<Vec<(u32, Send)>> = Mutex::new(Vec::new());

fn sent() -> MutexGuard<'static, Vec<(u32, Send)>> {
    SENT.lock().unwrap_or_else(PoisonError::into_inner)
}

/// Hand a request to the host, which answers it later. The host makes the
/// connection, so a `key_exchange` other than 0 is refused.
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
        start_operation(
            waker,
            OperationKind::Connect,
            |operation| match outbound_from_hew(method, url, body, headers, key_exchange)
                .and_then(|outbound| fetch(outbound, false))
            {
                Ok(id) => sent().push((id, operation)),
                Err(error) => operation.complete(Err(error)),
            },
        )
    }
}

fn fetch(mut outbound: Outbound, stream: bool) -> Result<u32, HttpFailure> {
    static NEXT: AtomicU32 = AtomicU32::new(1);
    if outbound.post_quantum {
        return Err(HttpFailure::invalid_request(
            "the host of a WebAssembly program makes its connections, so a \
             post-quantum key exchange cannot be required",
        ));
    }
    outbound.method.make_ascii_uppercase();
    let body = match outbound.method.as_str() {
        "GET" | "HEAD" | "DELETE" => Vec::new(),
        "POST" | "PUT" | "PATCH" => outbound.body.unwrap_or_default(),
        method => {
            return Err(HttpFailure::invalid_request(format!(
                "unsupported HTTP method: {method}"
            )))
        }
    };
    let id = NEXT.fetch_add(1, Ordering::Relaxed);
    host::send(
        &json!({
            "type": "fetch", "id": id, "method": outbound.method,
            "url": outbound.url, "headers": outbound.headers, "stream": stream,
        }),
        &body,
    );
    Ok(id)
}

/// A request whose body the host gathers. Dropping it before it is sent tells
/// the host to forget it.
#[derive(Debug)]
pub(super) struct Upload {
    id: u32,
    sent: AtomicBool,
}

impl Upload {
    pub fn open(outbound: Outbound) -> Result<Self, HttpFailure> {
        fetch(outbound, true).map(|id| Self {
            id,
            sent: AtomicBool::new(false),
        })
    }

    pub fn send(&self, operation: LibraryOperation<Sent>, part: Vec<u8>) {
        host::send(&json!({ "type": "part", "id": self.id }), &part);
        operation.complete(Ok(true));
    }

    pub fn finish(&self, operation: Send) {
        if self.sent.swap(true, Ordering::Relaxed) {
            return operation.complete(Err(HttpFailure::invalid_request(
                "the request was finished",
            )));
        }
        host::send(&json!({ "type": "sent", "id": self.id }), &[]);
        sent().push((self.id, operation));
    }
}

impl Drop for Upload {
    fn drop(&mut self) {
        if !*self.sent.get_mut() {
            host::send(&json!({ "type": "cancel", "id": self.id }), &[]);
        }
    }
}

/// Tell the host to drop the requests whose callers gave up.
pub(super) fn cancel_abandoned() {
    sent().retain(|(id, operation)| {
        let pending = operation.is_pending();
        if !pending {
            host::send(&json!({ "type": "cancel", "id": id }), &[]);
        }
        pending
    });
}

/// Deliver the host's answer to the request, or the body, it names.
pub(super) fn answered(header: &Value) {
    let id = host::id(header);
    let operation = {
        let mut sent = sent();
        sent.iter()
            .position(|(sent, _)| *sent == id)
            .map(|index| sent.swap_remove(index).1)
    };
    let failed = header["type"] == "failed";
    match operation {
        Some(operation) if failed => operation.complete(Err(failure(header))),
        Some(operation) => operation.complete(Ok(Reply {
            status: header["status"]
                .as_u64()
                .and_then(|status| u16::try_from(status).ok())
                .unwrap_or(0),
            headers: host::headers(header),
            body: Body::arriving(id),
        })),
        None if failed => body_ended(id, Err(failure(header))),
        None => {}
    }
}

fn failure(header: &Value) -> HttpFailure {
    HttpFailure {
        kind: header["kind"]
            .as_i64()
            .and_then(|kind| i32::try_from(kind).ok())
            .unwrap_or(HTTP_ERR_PROTOCOL),
        limit: 0,
        message: host::text(header, "message"),
    }
}

/// A body that the host holds. Dropping it tells the host to drop the rest.
#[derive(Debug, Clone)]
pub(super) struct Body(Arc<Mutex<Reading>>);

struct Reading {
    id: u32,
    arrived: Arrived,
    /// The host has sent all it will.
    over: bool,
    /// The host owes an answer to a `read`.
    asked: bool,
    waiting: Vec<(LibraryOperation<Answer>, Ready)>,
}

impl std::fmt::Debug for Reading {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Reading")
            .field("id", &self.id)
            .field("over", &self.over)
            .finish_non_exhaustive()
    }
}

impl Drop for Reading {
    fn drop(&mut self) {
        if !self.over {
            host::send(&json!({ "type": "cancel", "id": self.id }), &[]);
        }
    }
}

static BODIES: Mutex<Vec<(u32, Weak<Mutex<Reading>>)>> = Mutex::new(Vec::new());

fn body(id: u32) -> Option<Body> {
    let mut bodies = BODIES.lock().unwrap_or_else(PoisonError::into_inner);
    bodies.retain(|(_, body)| body.strong_count() > 0);
    let (_, body) = bodies.iter().find(|(open, _)| *open == id)?;
    body.upgrade().map(Body)
}

/// Deliver a chunk of a body, or its end.
pub(super) fn body_arrived(header: &Value, chunk: &[u8]) {
    let id = host::id(header);
    if header["type"] == "end" {
        return body_ended(id, Ok(()));
    }
    if let Some(body) = body(id) {
        let mut reading = body.lock();
        reading.asked = false;
        reading.arrived.push(chunk);
        Body::advance(reading);
    }
}

fn body_ended(id: u32, end: Result<(), HttpFailure>) {
    if let Some(body) = body(id) {
        let mut reading = body.lock();
        reading.asked = false;
        reading.over = true;
        reading.arrived.finish(end);
        Body::advance(reading);
    }
}

impl Body {
    fn arriving(id: u32) -> Self {
        let body = Self(Arc::new(Mutex::new(Reading {
            id,
            arrived: Arrived::new(None, MAX_BODY_BYTES),
            over: false,
            asked: false,
            waiting: Vec::new(),
        })));
        BODIES
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .push((id, Arc::downgrade(&body.0)));
        body
    }

    fn lock(&self) -> MutexGuard<'_, Reading> {
        self.0.lock().unwrap_or_else(PoisonError::into_inner)
    }

    /// Answer `operation` with what `ready` makes of the body. A read that its
    /// caller gives up keeps what arrived for the next one.
    pub fn read(self, operation: LibraryOperation<Answer>, ready: Ready) {
        let mut reading = self.lock();
        reading.waiting.push((operation, ready));
        Self::advance(reading);
    }

    /// Answer the reads that have what they need, and ask for more if one
    /// does not.
    fn advance(mut reading: MutexGuard<'_, Reading>) {
        let mut answers = Vec::new();
        let Reading {
            arrived, waiting, ..
        } = &mut *reading;
        waiting.retain(|(operation, ready)| {
            if !operation.is_pending() {
                return false;
            }
            let answer = ready(arrived);
            let waits = answer.is_none();
            answers.extend(answer.map(|answer| (operation.clone(), answer)));
            waits
        });
        if !reading.waiting.is_empty() && !reading.asked {
            reading.asked = true;
            host::send(&json!({ "type": "read", "id": reading.id }), &[]);
        }
        drop(reading);
        for (operation, answer) in answers {
            operation.complete(answer);
        }
    }
}
