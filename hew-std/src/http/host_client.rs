//! Hew runtime: HTTP client requests that a `wasm32` host answers.

use std::sync::atomic::{AtomicU32, Ordering};
use std::sync::{Mutex, MutexGuard, PoisonError};

use hew_cabi::string::HewString;
use hew_cabi::vec::HewVec;
use hew_runtime::async_io::library::{start_operation, LibraryOperation, OperationKind};
use hew_runtime::async_io::HewAsyncIo;
use hew_runtime::wake::HewWaker;
use serde_json::{json, Value};

use super::client::{outbound_from_hew, HttpFailure, Outbound, Reply, HTTP_ERR_PROTOCOL};
use super::host;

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
/// `method`, `url`, and `body` borrow managed strings (null means empty), and
/// `headers` is null or a valid `Vec<(String, String)>` handle, during
/// submission. `waker` is null or live.
#[no_mangle]
pub unsafe extern "C" fn hew_async_http_send(
    method: *const HewString,
    url: *const HewString,
    body: *const HewString,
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
                .and_then(fetch)
            {
                Ok(id) => sent().push((id, operation)),
                Err(error) => operation.complete(Err(error)),
            },
        )
    }
}

fn fetch(mut outbound: Outbound) -> Result<u32, HttpFailure> {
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
            "url": outbound.url, "headers": outbound.headers,
        }),
        &body,
    );
    Ok(id)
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

/// Deliver the host's answer to the request it names.
pub(super) fn answered(header: &Value, body: &[u8]) {
    let id = host::id(header);
    let operation = {
        let mut sent = sent();
        let Some(index) = sent.iter().position(|(sent, _)| *sent == id) else {
            return;
        };
        sent.swap_remove(index).1
    };
    operation.complete(if header["type"] == "failed" {
        Err(HttpFailure {
            kind: header["kind"]
                .as_i64()
                .and_then(|kind| i32::try_from(kind).ok())
                .unwrap_or(HTTP_ERR_PROTOCOL),
            limit: header["limit"].as_i64().unwrap_or(0),
            message: host::text(header, "message"),
        })
    } else {
        String::from_utf8(body.to_vec())
            .map_err(|_| HttpFailure::invalid_utf8("failed to read response body: invalid UTF-8"))
            .map(|body| Reply {
                status: header["status"]
                    .as_u64()
                    .and_then(|status| u16::try_from(status).ok())
                    .unwrap_or(0),
                headers: host::headers(header),
                body,
            })
    });
}
