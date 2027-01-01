//! The server entries that do not depend on who owns the connection: the
//! native event loop in `server.rs`, or a `wasm32` host in `host_server.rs`.

use std::ffi::c_void;

use hew_cabi::string::{
    string_as_str, string_from_str, string_from_utf8, string_release, HewString,
};
use hew_cabi::vec::HewVec;
use hew_runtime::async_io::HewAsyncIo;
use hew_runtime::bytes::BytesTriple;

use super::client::{
    clear_http_last_error as clear_listen_error, set_http_last_error,
    set_http_last_error_with_errno as set_listen_error,
};
use super::headers_vec::{string_pair_elem_layout, HewStringPair};
use super::server::{take_body, HewHttpRequest, HewHttpServer};
use crate::managed_bytes::bytes_of;

/// The head of a request, kept as native `http` parts when available and
/// projected to text on demand.
#[derive(Debug)]
pub(super) enum Head {
    #[cfg(not(target_arch = "wasm32"))]
    Parts(http::request::Parts),
    #[cfg(target_arch = "wasm32")]
    Text {
        method: String,
        target: String,
        headers: Vec<(String, String)>,
    },
}

impl Head {
    pub fn method(&self) -> &str {
        match self {
            #[cfg(not(target_arch = "wasm32"))]
            Self::Parts(parts) => parts.method.as_str(),
            #[cfg(target_arch = "wasm32")]
            Self::Text { method, .. } => method.as_str(),
        }
    }

    pub fn target(&self) -> std::borrow::Cow<'_, str> {
        match self {
            #[cfg(not(target_arch = "wasm32"))]
            Self::Parts(parts) => {
                let uri = &parts.uri;
                match (uri.scheme(), uri.path_and_query()) {
                    (None, Some(target)) => std::borrow::Cow::Borrowed(target.as_str()),
                    _ => std::borrow::Cow::Owned(uri.to_string()),
                }
            }
            #[cfg(target_arch = "wasm32")]
            Self::Text { target, .. } => std::borrow::Cow::Borrowed(target.as_str()),
        }
    }

    pub fn header(&self, name: &str) -> Option<&str> {
        match self {
            #[cfg(not(target_arch = "wasm32"))]
            Self::Parts(parts) => parts
                .headers
                .get(name)
                .and_then(|value| std::str::from_utf8(value.as_bytes()).ok()),
            #[cfg(target_arch = "wasm32")]
            Self::Text { headers, .. } => headers
                .iter()
                .find(|(field, _)| field.eq_ignore_ascii_case(name))
                .map(|(_, value)| value.as_str()),
        }
    }

    pub fn for_each_header(&self, mut visit: impl FnMut(&str, &str)) {
        match self {
            #[cfg(not(target_arch = "wasm32"))]
            Self::Parts(parts) => {
                for (name, value) in &parts.headers {
                    if let Ok(text) = std::str::from_utf8(value.as_bytes()) {
                        visit(name.as_str(), text);
                    }
                }
            }
            #[cfg(target_arch = "wasm32")]
            Self::Text { headers, .. } => {
                for (name, value) in headers {
                    visit(name.as_str(), value.as_str());
                }
            }
        }
    }
}

/// Check the head of a response.
pub(super) fn check_response_head(status: i32, content_type: &str) -> Result<(), String> {
    if !(100..=599).contains(&status) {
        return Err(format!(
            "invalid HTTP response status {status}: expected 100..=599"
        ));
    }
    if content_type.contains('\0') {
        return Err("invalid Content-Type: value contains NUL".to_owned());
    }
    if !content_type
        .bytes()
        .all(|byte| (b' '..0x7f).contains(&byte))
    {
        return Err("invalid Content-Type: value contains forbidden bytes".to_owned());
    }
    Ok(())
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
    unsafe { srv.as_ref() }.map_or(-1, |server| i32::from(server.port()))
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
    request
        .head()
        .is_some_and(|head| head.header(name).is_some())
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
    unsafe { req.as_ref() }
        .and_then(HewHttpRequest::head)
        .map_or(std::ptr::null_mut(), |head| string_from_str(head.method()))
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
    unsafe { req.as_ref() }
        .and_then(HewHttpRequest::head)
        .map_or(std::ptr::null_mut(), |head| string_from_str(&head.target()))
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
    if http::HeaderName::from_bytes(name_str.as_bytes()).is_err() {
        set_listen_error(
            -1,
            format!("http.request.header: invalid header name `{name_str}`"),
        );
        return std::ptr::null_mut();
    }
    let Some(head) = request.head() else {
        set_listen_error(
            -1,
            "http.request.header: request already responded to".to_owned(),
        );
        return std::ptr::null_mut();
    };
    head.header(name_str)
        .map_or(std::ptr::null_mut(), string_from_str)
}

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
    let Some(head) = request.head() else {
        set_listen_error(
            -1,
            "http.request.headers: request already responded to".to_owned(),
        );
        return vec;
    };
    head.for_each_header(|name, value| {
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
    });
    vec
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
        server.cancel_connections();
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
    // SAFETY: the caller owns the matching operation and its output storage.
    unsafe {
        *out = std::ptr::null_mut();
        let Some(body) = take_body(operation) else {
            return 0;
        };
        match body.map(|body| string_from_utf8(&body)) {
            Some(Ok(text)) => *out = text,
            Some(Err(_)) => set_http_last_error("http.request.body: body is not valid UTF-8"),
            None => {}
        }
    }
    1
}

/// Take the body as an owned `bytes` value, which is empty when this actor's
/// HTTP error is set.
///
/// # Safety
///
/// `operation` is a live body read and `out` is writable `bytes` storage.
#[no_mangle]
pub unsafe extern "C" fn hew_async_http_take_body_bytes(
    operation: *const HewAsyncIo,
    out: *mut BytesTriple,
) -> i32 {
    // SAFETY: the caller owns the matching operation and its output storage.
    unsafe {
        let body = take_body(operation);
        out.write(bytes_of(
            body.as_ref().and_then(Option::as_deref).unwrap_or_default(),
        ));
        i32::from(body.is_some())
    }
}
