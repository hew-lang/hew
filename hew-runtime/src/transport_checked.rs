//! Native compiler adapter from a borrowed managed string to the TCP listen C
//! ABI. Connections go through the asynchronous adapters in `async_io`.

use hew_cabi::string::{string_to_cstring, HewString};
use std::ffi::c_char;

use crate::{stream_error, transport};

fn invalid_input(operation: &str, reason: &str) -> i32 {
    stream_error::set_last_error_with_errno(format!("{operation}: {reason}"), 22); // EINVAL
    -1
}

/// Borrow a managed value for one transport call, releasing its foreign copy
/// when the call returns. Keep transport diagnostics, or publish an unknown
/// error when an existing transport failure supplies no diagnostic.
///
/// # Safety
///
/// `address` must be null (empty) or a live managed string for this call.
unsafe fn with_c_address(
    address: *const HewString,
    operation: &str,
    call: impl FnOnce(*const c_char) -> i32,
) -> i32 {
    let _ = stream_error::take_last_error();
    // SAFETY: the caller keeps the managed owner alive throughout the copy.
    let Ok(address) = (unsafe { string_to_cstring(address) }) else {
        return invalid_input(operation, "address contains an embedded NUL");
    };
    let result = call(address.as_ptr());
    if result < 0 && !stream_error::hew_stream_has_error() {
        // Some legacy transport failures have no OS error available. Do not
        // invent an errno or expose a previous operation's thread-local error.
        stream_error::set_last_error(format!("{operation}: TCP operation failed"));
    }
    result
}

/// Listen on a managed `host:port` address. Returns a positive listener or -1.
/// Embedded NUL is rejected with EINVAL in the stream error channel.
///
/// # Safety
///
/// `address` must be null (empty) or a live borrowed managed string.
#[no_mangle]
pub unsafe extern "C" fn hew_checked_tcp_listen(address: *const HewString) -> i32 {
    // SAFETY: the managed borrow is valid and the temporary C string remains
    // alive until the synchronous transport call returns.
    unsafe {
        with_c_address(address, "hew_checked_tcp_listen", |address| {
            transport::hew_tcp_listen(address)
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use hew_cabi::string::{string_as_str, string_from_str, string_release};

    fn managed_call(value: &str, call: impl FnOnce(*const HewString) -> i32) -> i32 {
        let managed = string_from_str(value);
        let result = call(managed);
        // SAFETY: the adapter borrows the owner; it remains readable and is
        // released once here after the transport has finished using its copy.
        unsafe {
            assert_eq!(string_as_str(managed), value);
            string_release(managed);
        }
        result
    }

    #[test]
    fn embedded_nul_rejects_listen_without_truncation() {
        // SAFETY: the managed string includes its full embedded-NUL length.
        let result = managed_call("127.0.0.1:0\0ignored", |address| unsafe {
            hew_checked_tcp_listen(address)
        });
        assert_eq!(result, -1);
        assert_eq!(hew_cabi::sink::take_last_errno(), 22);
        assert!(hew_cabi::sink::take_last_error().unwrap().contains("NUL"));
    }

    #[test]
    fn invalid_inputs_publish_fresh_thread_local_errors() {
        let _guard = crate::runtime_test_guard();
        stream_error::set_last_error_with_errno("stale".into(), 9);
        // SAFETY: the invalid port is still a valid UTF-8 managed string.
        let result = managed_call("127.0.0.1:é", |address| unsafe {
            hew_checked_tcp_listen(address)
        });
        assert_eq!(result, -1);
        assert!(!hew_cabi::sink::take_last_error().unwrap().contains("stale"));
        // SAFETY: null is the canonical empty managed string.
        assert_eq!(unsafe { hew_checked_tcp_listen(std::ptr::null()) }, -1);
        assert!(hew_cabi::sink::take_last_error().is_some());

        stream_error::set_last_error_with_errno("caller error".into(), 9);
        std::thread::spawn(|| {
            assert!(!stream_error::hew_stream_has_error());
            // SAFETY: managed_call keeps the embedded-NUL string live.
            let result = managed_call("bad\0host:1", |address| unsafe {
                hew_checked_tcp_listen(address)
            });
            assert_eq!(result, -1);
            assert_eq!(hew_cabi::sink::take_last_errno(), 22);
        })
        .join()
        .unwrap();
        assert_eq!(hew_cabi::sink::take_last_errno(), 9);
        assert_eq!(
            hew_cabi::sink::take_last_error().as_deref(),
            Some("caller error")
        );
    }
}
