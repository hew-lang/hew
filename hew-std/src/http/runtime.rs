//! The event loop HTTP connections run on.

use std::io;
use std::sync::OnceLock;

use hew_runtime::async_io::{AsyncIoStatus, HewAsyncIo};
use tokio::runtime::{Builder, Runtime};

static RUNTIME: OnceLock<Runtime> = OnceLock::new();

/// The process's HTTP event loop, started by its first use. Its threads never
/// run the program's code and end with the process.
pub(super) fn runtime() -> io::Result<&'static Runtime> {
    if let Some(runtime) = RUNTIME.get() {
        return Ok(runtime);
    }
    let runtime = Builder::new_multi_thread()
        .worker_threads(2)
        .thread_name("hew-http")
        .enable_all()
        .build()?;
    Ok(RUNTIME.get_or_init(|| runtime))
}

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
    super::client::set_http_last_error_with_errno(i64::from(errno), detail.clone());
    Some(detail)
}
