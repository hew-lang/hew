//! Report a failed HTTP operation on the caller.

use hew_runtime::async_io::{AsyncIoStatus, HewAsyncIo};
use hew_runtime::stream_error::{IO_ERROR_KIND_CANCELLED, IO_ERROR_KIND_TIMED_OUT};

use super::client::{
    set_http_last_error_classified, HTTP_ERR_CANCELLED, HTTP_ERR_CONNECT, HTTP_ERR_TIMED_OUT,
};

/// Record why the runtime ended `operation` before it was answered, as this
/// actor's HTTP error. Returns the reason, or `None` when it did not fail.
///
/// # Safety
/// `operation` is a live request.
pub(super) unsafe fn record_failure(operation: *const HewAsyncIo, call: &str) -> Option<String> {
    // SAFETY: the caller owns the live request.
    let status = unsafe { hew_runtime::async_io::hew_async_io_restore_error(operation) };
    if status != AsyncIoStatus::Error as i32 {
        return None;
    }
    let (kind, errno) = hew_runtime::stream_error::take_last_error_kind_and_errno();
    let kind = match kind {
        IO_ERROR_KIND_TIMED_OUT => HTTP_ERR_TIMED_OUT,
        IO_ERROR_KIND_CANCELLED => HTTP_ERR_CANCELLED,
        _ => HTTP_ERR_CONNECT,
    };
    let detail = hew_runtime::stream_error::take_last_error().unwrap_or_default();
    let detail = format!("{call}: {detail}");
    set_http_last_error_classified(kind, 0, i64::from(errno), detail.clone());
    Some(detail)
}
