//! Errno discriminator tests for TCP FFI guard paths.

use hew_cabi::sink::hew_stream_last_errno;
use hew_runtime::transport::{hew_tcp_read, hew_tcp_set_read_timeout, hew_tcp_set_write_timeout};

fn clear_errno() {
    let _ = hew_stream_last_errno();
}

#[test]
fn tcp_set_read_timeout_invalid_handle_sets_ebadf() {
    clear_errno();

    let status = hew_tcp_set_read_timeout(99_999, 100);

    assert_eq!(status, -1);
    assert_eq!(hew_stream_last_errno(), 9);
}

#[test]
fn tcp_set_write_timeout_invalid_handle_sets_ebadf() {
    clear_errno();

    let status = hew_tcp_set_write_timeout(99_999, 100);

    assert_eq!(status, -1);
    assert_eq!(hew_stream_last_errno(), 9);
}

#[test]
fn tcp_read_invalid_handle_sets_ebadf_not_an_empty_success() {
    clear_errno();

    let data = hew_tcp_read(99_999);

    assert_eq!(data.len, 0);
    assert!(data.ptr.is_null());
    assert_eq!(hew_stream_last_errno(), 9);
}
