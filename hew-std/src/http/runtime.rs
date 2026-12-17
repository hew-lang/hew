//! Report a failed HTTP operation on the caller.

use hew_runtime::async_io::{AsyncIoStatus, HewAsyncIo};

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
    let errno = hew_runtime::stream_error::take_last_errno();
    let detail = hew_runtime::stream_error::take_last_error().unwrap_or_default();
    let detail = format!("{call}: {detail}");
    super::client::set_http_last_error_classified(
        super::client::HTTP_ERR_PROTOCOL,
        0,
        i64::from(errno),
        detail.clone(),
    );
    Some(detail)
}
