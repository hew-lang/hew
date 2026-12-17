//! Hew `std::net::dns` — DNS hostname resolution.
//!
//! Resolves hostnames to IP address strings using the system resolver
//! (`std::net::ToSocketAddrs`). Hostnames borrow managed UTF-8 strings; results
//! transfer managed owners. Null is the canonical empty string.
//!
//! These calls block in `getaddrinfo`. Their `std.net.dns` declarations are
//! `#[offload]`, so a Hew caller parks while the pool runs them, and a
//! deadline is a `scope within` around the call.
use hew_cabi::string::{string_as_str, string_from_str, string_release, HewString};
use hew_cabi::vec::HewVec;
use std::cell::RefCell;
use std::io;
use std::net::{IpAddr, ToSocketAddrs};

/// No DNS error recorded.
pub const DNS_ERR_NONE: i32 = 0;
/// Empty hostname, embedded NUL, or invalid input rejected before/by resolver.
pub const DNS_ERR_INVALID_INPUT: i32 = 1;
/// Resolution timed out.
pub const DNS_ERR_TIMED_OUT: i32 = 2;
/// Hostname could not be resolved (NXDOMAIN / no records).
pub const DNS_ERR_NOT_FOUND: i32 = 3;
/// Underlying OS/system I/O error with a raw errno.
pub const DNS_ERR_IO: i32 = 4;
/// Resolution was cancelled.
pub const DNS_ERR_CANCELLED: i32 = 5;

struct LastDnsError {
    message: Option<String>,
    errno: i32,
    kind: i32,
}

impl LastDnsError {
    const fn empty() -> Self {
        Self {
            message: None,
            errno: 0,
            kind: DNS_ERR_NONE,
        }
    }
}

thread_local! {
    static LAST_DNS_ERROR: RefCell<LastDnsError> = const { RefCell::new(LastDnsError::empty()) };
}

fn set_dns_error(kind: i32, errno: i32, msg: String) {
    // Mirror into the runtime stream-error channel so `#[offload]` carries
    // the classification, errno and detail back from the blocking pool thread
    // onto the calling actor's worker thread.
    hew_runtime::stream_error::set_last_error_with_errno_and_kind(msg.clone(), errno, kind);
    LAST_DNS_ERROR.with(|slot| {
        *slot.borrow_mut() = LastDnsError {
            message: Some(msg),
            errno,
            kind,
        };
    });
}

fn clear_dns_error() {
    let _ = hew_runtime::stream_error::take_last_error();
    LAST_DNS_ERROR.with(|slot| {
        *slot.borrow_mut() = LastDnsError::empty();
    });
}

/// Pull an error carried back across an `#[offload]` boundary (when present)
/// into this thread's module-private DNS error slot.
fn sync_from_offload_error() {
    if !hew_runtime::stream_error::hew_stream_has_error() {
        return;
    }
    let (raw_kind, errno) = hew_runtime::stream_error::take_last_error_kind_and_errno();
    let message = hew_runtime::stream_error::take_last_error();
    let kind = if raw_kind == hew_runtime::stream_error::IO_ERROR_KIND_CANCELLED
        || errno == hew_runtime::async_io::library::CANCELLED_ERRNO
    {
        DNS_ERR_CANCELLED
    } else if (DNS_ERR_INVALID_INPUT..=DNS_ERR_CANCELLED).contains(&raw_kind) {
        raw_kind
    } else {
        DNS_ERR_IO
    };
    LAST_DNS_ERROR.with(|slot| {
        *slot.borrow_mut() = LastDnsError {
            message,
            errno,
            kind,
        };
    });
}

fn classify_dns_io_error(host: &str, err: &io::Error) -> (i32, i32, String) {
    let errno = err.raw_os_error().unwrap_or(0);
    let kind = match err.kind() {
        io::ErrorKind::TimedOut | io::ErrorKind::WouldBlock => DNS_ERR_TIMED_OUT,
        io::ErrorKind::InvalidInput => DNS_ERR_INVALID_INPUT,
        io::ErrorKind::NotFound => DNS_ERR_NOT_FOUND,
        _ if errno == hew_runtime::async_io::library::CANCELLED_ERRNO => DNS_ERR_CANCELLED,
        _ if errno != 0 => DNS_ERR_IO,
        _ => DNS_ERR_NOT_FOUND,
    };
    (
        kind,
        errno,
        format!("dns: failed to resolve `{host}`: {err}"),
    )
}

// ---------------------------------------------------------------------------
// C ABI exports
// ---------------------------------------------------------------------------

/// Run `getaddrinfo` for `host:0`. Records structured error metadata on failure
/// and clears it on success.
///
/// # Safety
///
/// `hostname` must be a live managed string handle (null means empty).
unsafe fn resolve(hostname: *const HewString) -> Vec<IpAddr> {
    // SAFETY: hostname borrows a live managed string or canonical empty.
    let host = unsafe { string_as_str(hostname) };
    if host.is_empty() {
        set_dns_error(
            DNS_ERR_INVALID_INPUT,
            0,
            "dns: hostname is empty".to_owned(),
        );
        return Vec::new();
    }
    if host.contains('\0') {
        set_dns_error(
            DNS_ERR_INVALID_INPUT,
            0,
            "dns: hostname contains embedded NUL".to_owned(),
        );
        return Vec::new();
    }
    match (host, 0u16).to_socket_addrs() {
        Ok(addrs) => {
            let ips: Vec<IpAddr> = addrs.map(|address| address.ip()).collect();
            if ips.is_empty() {
                set_dns_error(
                    DNS_ERR_NOT_FOUND,
                    0,
                    format!("dns: no addresses found for `{host}`"),
                );
            } else {
                clear_dns_error();
            }
            ips
        }
        Err(err) => {
            let (kind, errno, message) = classify_dns_io_error(host, &err);
            set_dns_error(kind, errno, message);
            Vec::new()
        }
    }
}

/// Return this thread's last DNS resolution error as an owned managed UTF-8
/// string, or null (canonical empty) when no error is recorded.
#[no_mangle]
pub extern "C" fn hew_dns_last_error() -> *mut HewString {
    sync_from_offload_error();
    LAST_DNS_ERROR.with(|slot| match &slot.borrow().message {
        Some(msg) => string_from_str(msg),
        None => std::ptr::null_mut(),
    })
}

/// Return the raw OS errno of this thread's last DNS resolution error, or `0`
/// when none applies.
#[no_mangle]
pub extern "C" fn hew_dns_last_errno() -> i32 {
    sync_from_offload_error();
    LAST_DNS_ERROR.with(|slot| slot.borrow().errno)
}

/// Return the structured error-kind tag of this thread's last DNS resolution
/// error (`0` none, `1` invalid input, `2` timed out, `3` not found, `4` I/O,
/// `5` cancelled).
#[no_mangle]
pub extern "C" fn hew_dns_last_error_kind() -> i32 {
    sync_from_offload_error();
    LAST_DNS_ERROR.with(|slot| slot.borrow().kind)
}

/// Resolve a hostname to all associated IP addresses.
///
/// Returns an owned `Vec<string>`, one managed string per resolved address.
/// Returns an empty vector on failure, empty input or embedded NUL.
///
/// # Safety
///
/// `hostname` must be a live managed string handle (null means empty).
#[no_mangle]
pub unsafe extern "C" fn hew_dns_resolve(hostname: *const HewString) -> *mut HewVec {
    // SAFETY: hew_vec_new_str allocates a valid string-typed HewVec.
    let vec = unsafe { hew_cabi::vec::hew_vec_new_str() };
    // SAFETY: forwarded borrowed hostname.
    for addr in unsafe { resolve(hostname) } {
        let ip = string_from_str(&addr.to_string());
        // SAFETY: vec is a live Vec<string>; push retains the borrowed managed
        // address. Release the producer owner after the vector acquires its own.
        unsafe {
            hew_cabi::vec::hew_vec_push_str(vec, ip);
            string_release(ip);
        }
    }
    vec
}

/// Resolve a hostname to its first IP address.
///
/// Returns an owned managed string with the first resolved address; release it
/// with `string_release`. Failure, empty input or embedded NUL returns null.
///
/// # Safety
///
/// `hostname` must be a live managed string handle (null means empty).
#[no_mangle]
pub unsafe extern "C" fn hew_dns_lookup_host(hostname: *const HewString) -> *mut HewString {
    // SAFETY: forwarded borrowed hostname.
    unsafe { resolve(hostname) }
        .first()
        .map_or(std::ptr::null_mut(), |addr| {
            string_from_str(&addr.to_string())
        })
}

// ---------------------------------------------------------------------------
// Tests
// ---------------------------------------------------------------------------

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_string::ManagedString;

    /// Helper: copy and release an owned managed string.
    unsafe fn read_and_free(ptr: *mut HewString) -> String {
        assert!(!ptr.is_null());
        // SAFETY: ptr is non-null (asserted above) and points to a live managed string handle.
        let s = unsafe { string_as_str(ptr) }.to_owned();
        // SAFETY: ptr was returned as an owned managed string by the FFI layer.
        unsafe { string_release(ptr) };
        s
    }

    #[test]
    fn resolve_localhost() {
        let host = ManagedString::new("localhost");
        // SAFETY: host is a live managed string handle.
        let vec = unsafe { hew_dns_resolve(host.as_ptr()) };
        assert!(!vec.is_null());

        // SAFETY: vec is a valid HewVec returned by hew_dns_resolve.
        let len = unsafe { hew_cabi::vec::hew_vec_len(vec) };
        // localhost should resolve to at least one address (127.0.0.1 or ::1).
        assert!(len > 0, "expected at least one address for localhost");

        // SAFETY: vec is valid and index 0 is within bounds (len > 0).
        let first = unsafe { hew_cabi::vec::hew_vec_get_str(vec, 0) };
        assert!(!first.is_null());
        // SAFETY: get retained the managed result, which survives the vector's release.
        unsafe { hew_cabi::vec::hew_vec_free(vec) };
        // SAFETY: first still owns the reference returned by the getter.
        let first_str = unsafe { read_and_free(first.cast_mut()) };
        assert!(
            first_str == "127.0.0.1" || first_str == "::1",
            "expected 127.0.0.1 or ::1, got {first_str}"
        );
    }

    #[test]
    fn managed_nul_hostname_does_not_resolve_a_valid_prefix() {
        for text in ["127.0.0.1\0suffix", "localhost\0suffix", "\0"] {
            let host = ManagedString::new(text);
            // SAFETY: each input is valid managed UTF-8; embedded NUL is an invalid hostname.
            unsafe {
                let result = hew_dns_resolve(host.as_ptr());
                assert!(!result.is_null());
                assert_eq!(hew_cabi::vec::hew_vec_len(result), 0);
                hew_cabi::vec::hew_vec_free(result);
                assert!(hew_dns_lookup_host(host.as_ptr()).is_null());
                assert_eq!(string_as_str(host.as_ptr()), text);
            }
        }
    }

    #[test]
    fn lookup_host_localhost() {
        let host = ManagedString::new("localhost");
        // SAFETY: host is a live managed string handle.
        let result = unsafe { hew_dns_lookup_host(host.as_ptr()) };
        assert!(!result.is_null());

        // SAFETY: result is non-null and was returned by hew_dns_lookup_host.
        let ip = unsafe { read_and_free(result) };
        assert!(
            ip == "127.0.0.1" || ip == "::1",
            "expected 127.0.0.1 or ::1, got {ip}"
        );
    }

    #[test]
    fn resolve_null_returns_empty_vec() {
        // SAFETY: Null pointer is explicitly handled by hew_dns_resolve.
        let vec = unsafe { hew_dns_resolve(std::ptr::null()) };
        assert!(!vec.is_null());
        // SAFETY: vec is a valid HewVec returned by hew_dns_resolve.
        assert_eq!(unsafe { hew_cabi::vec::hew_vec_len(vec) }, 0);
        // SAFETY: vec was allocated by hew_dns_resolve and has not been freed.
        unsafe { hew_cabi::vec::hew_vec_free(vec) };
    }

    #[test]
    fn lookup_host_null_returns_null() {
        // SAFETY: Null pointer is explicitly handled by hew_dns_lookup_host.
        let result = unsafe { hew_dns_lookup_host(std::ptr::null()) };
        assert!(result.is_null());
    }

    #[test]
    fn resolve_invalid_hostname_returns_empty() {
        let host = ManagedString::new("this-host-does-not-exist.invalid.test");
        // SAFETY: host is a live managed string handle.
        let vec = unsafe { hew_dns_resolve(host.as_ptr()) };
        assert!(!vec.is_null());
        // SAFETY: vec is a valid HewVec returned by hew_dns_resolve.
        assert_eq!(unsafe { hew_cabi::vec::hew_vec_len(vec) }, 0);
        // SAFETY: vec was allocated by hew_dns_resolve and has not been freed.
        unsafe { hew_cabi::vec::hew_vec_free(vec) };
    }

    #[test]
    fn lookup_host_invalid_returns_null() {
        let host = ManagedString::new("this-host-does-not-exist.invalid.test");
        // SAFETY: host is a live managed string handle.
        let result = unsafe { hew_dns_lookup_host(host.as_ptr()) };
        assert!(result.is_null());
    }

    #[test]
    fn resolve_empty_string_returns_empty() {
        let host = ManagedString::new("");
        // SAFETY: host is a live managed string handle (empty).
        let vec = unsafe { hew_dns_resolve(host.as_ptr()) };
        assert!(!vec.is_null());
        // SAFETY: vec is a valid HewVec returned by hew_dns_resolve.
        assert_eq!(unsafe { hew_cabi::vec::hew_vec_len(vec) }, 0);
        // SAFETY: vec was allocated by hew_dns_resolve and has not been freed.
        unsafe { hew_cabi::vec::hew_vec_free(vec) };
    }

    #[test]
    fn lookup_host_empty_string_returns_null() {
        let host = ManagedString::new("");
        // SAFETY: host is a live managed string handle (empty).
        let result = unsafe { hew_dns_lookup_host(host.as_ptr()) };
        assert!(result.is_null());
        assert_eq!(hew_dns_last_error_kind(), DNS_ERR_INVALID_INPUT);
        assert_eq!(hew_dns_last_errno(), 0);
        // SAFETY: hew_dns_last_error returns a live owned managed string.
        let message = unsafe { read_and_free(hew_dns_last_error()) };
        assert_eq!(message, "dns: hostname is empty");
    }

    #[test]
    fn dns_last_error_distinguishes_invalid_not_found_and_clears_on_success() {
        // Embedded NUL -> InvalidInput.
        let nul_host = ManagedString::new("localhost\0bad");
        // SAFETY: nul_host owns a live managed string.
        assert!(unsafe { hew_dns_lookup_host(nul_host.as_ptr()) }.is_null());
        assert_eq!(hew_dns_last_error_kind(), DNS_ERR_INVALID_INPUT);
        // SAFETY: error string is populated.
        let nul_msg = unsafe { read_and_free(hew_dns_last_error()) };
        assert!(nul_msg.contains("embedded NUL"), "got: {nul_msg}");

        // Unresolvable host -> NotFound (or IO if OS reports a raw errno).
        let missing = ManagedString::new("this-host-does-not-exist.invalid.test");
        // SAFETY: missing owns a live managed string.
        assert!(unsafe { hew_dns_lookup_host(missing.as_ptr()) }.is_null());
        let kind = hew_dns_last_error_kind();
        assert!(
            kind == DNS_ERR_NOT_FOUND || kind == DNS_ERR_IO,
            "expected NotFound or IO, got {kind}"
        );
        // SAFETY: error string is populated.
        let missing_msg = unsafe { read_and_free(hew_dns_last_error()) };
        assert!(
            missing_msg.contains("this-host-does-not-exist.invalid.test"),
            "got: {missing_msg}"
        );

        // Success clears error state completely.
        let good = ManagedString::new("127.0.0.1");
        // SAFETY: good owns a live managed string.
        let ip = unsafe { hew_dns_lookup_host(good.as_ptr()) };
        assert!(!ip.is_null());
        // SAFETY: ip is owned.
        let ip_text = unsafe { read_and_free(ip) };
        assert_eq!(ip_text, "127.0.0.1");
        assert_eq!(hew_dns_last_error_kind(), DNS_ERR_NONE);
        assert_eq!(hew_dns_last_errno(), 0);
        assert!(hew_dns_last_error().is_null());
    }

    #[test]
    fn classify_dns_io_error_distinguishes_all_kinds() {
        let (kind, _, _) = classify_dns_io_error(
            "example.com",
            &io::Error::new(io::ErrorKind::TimedOut, "timeout"),
        );
        assert_eq!(kind, DNS_ERR_TIMED_OUT);

        let (kind, _, _) = classify_dns_io_error(
            "example.com",
            &io::Error::new(io::ErrorKind::InvalidInput, "bad name"),
        );
        assert_eq!(kind, DNS_ERR_INVALID_INPUT);

        let (kind, _, _) = classify_dns_io_error(
            "example.com",
            &io::Error::new(io::ErrorKind::NotFound, "nxdomain"),
        );
        assert_eq!(kind, DNS_ERR_NOT_FOUND);

        let (kind, errno, _) =
            classify_dns_io_error("example.com", &io::Error::from_raw_os_error(libc::EIO));
        assert_eq!(kind, DNS_ERR_IO);
        assert_eq!(errno, libc::EIO);

        let (kind, errno, _) = classify_dns_io_error(
            "example.com",
            &io::Error::from_raw_os_error(hew_runtime::async_io::library::CANCELLED_ERRNO),
        );
        assert_eq!(kind, DNS_ERR_CANCELLED);
        assert_eq!(errno, hew_runtime::async_io::library::CANCELLED_ERRNO);
    }
}
