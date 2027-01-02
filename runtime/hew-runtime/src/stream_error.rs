//! Single-owner thread-local error channel for fallible stream/sink operations.
//!
//! This module is the ONE definition of the `hew_stream_*` C ABI in the entire
//! linked image. It lives in `hew-runtime` (which is bundled into `libhew.a`)
//! rather than in `hew-cabi` for two load-bearing reasons:
//!
//!   * **Link correctness.** `hew-cabi` is statically linked into every native
//!     package (HTTP, and any ecosystem module). If the `#[no_mangle]`
//!     definitions lived in `hew-cabi`, each package staticlib would carry its
//!     own copy of `hew_stream_last_error` / `hew_stream_last_errno`, and the
//!     final link against `libhew.a` would fail with a duplicate-symbol error
//!     (the macOS linker rejects these unconditionally). Declaring them here —
//!     and only here — means a package's `hew-cabi` references them as
//!     undefined symbols that resolve against `libhew.a` at final link.
//!
//!   * **State correctness.** The error state is a thread-local. If each package
//!     carried its own copy, a producer inside a separately-compiled package
//!     would write *its* thread-local while the program read *libhew*'s — and
//!     the error would be silently lost (fail-soft). A single owner keeps the
//!     producer (`hew_cabi::sink::set_last_error`) and the consumer
//!     (`hew_stream_last_error`) pointed at the same cell.
//!
//! `hew-cabi` declares these four symbols as `extern "C"` imports and exposes
//! thin safe wrappers, so the public `hew_cabi::sink` API is unchanged.

use hew_cabi::string::{string_from_str, HewString};

pub(crate) struct LastStreamError {
    /// A failed offload crossed the point where side effects became possible.
    offload_started: bool,
    message: Option<String>,
    /// OS errno associated with the last error, or 0 when not set.
    errno: i32,
    /// Canonical, platform-independent error-kind tag for the last error, or
    /// 0 (`IO_ERROR_KIND_UNCLASSIFIED`) when not set. See [`io_error_kind_tag`].
    kind: i32,
}

impl LastStreamError {
    pub(crate) const fn empty() -> Self {
        Self {
            offload_started: false,
            message: None,
            errno: 0,
            kind: IO_ERROR_KIND_UNCLASSIFIED,
        }
    }

    pub(crate) fn is_empty(&self) -> bool {
        !self.offload_started
            && self.message.is_none()
            && self.errno == 0
            && self.kind == IO_ERROR_KIND_UNCLASSIFIED
    }
}

// ── Canonical error-kind tags ─────────────────────────────────────────────────
//
// POSIX errno and Windows Win32 error codes diverge — "already exists" is
// `EEXIST` = 17 on unix but `ERROR_ALREADY_EXISTS` = 183 on Windows, and
// "access denied" is `EACCES` = 13 vs `ERROR_ACCESS_DENIED` = 5 — and worse,
// some codes *collide* with different meanings across the two spaces (Win32 5 =
// access-denied, POSIX 5 = `EIO`). A classifier that sees only the raw integer
// therefore cannot be correct on both platforms at once.
//
// `std::io::ErrorKind` is the portable authority, but it only exists runtime
// side where the `io::Error` is in scope. These tags carry that classification
// across the C ABI so `std/fs.hew` picks the right `IoError` variant identically
// on every platform, while the variant payload still surfaces the raw OS errno
// for platform-specific inspection.
//
// Tag 0 means "unclassified": the consumer falls back to mapping the raw errno,
// which preserves platform detail for kinds without a canonical tag (for
// example `EISDIR` and `ENOTDIR` become `IoError.Message`). Keep the values in
// sync with `io_error_from_kind` in `std/fs.hew`.

/// The platform's cancellation code for socket waits and refused admission.
pub(crate) const CANCELLED_ERRNO: i32 = if cfg!(windows) {
    10_103
} else {
    libc::ECANCELED
};

/// No canonical classification; the consumer falls back to raw-errno mapping.
pub const IO_ERROR_KIND_UNCLASSIFIED: i32 = 0;
/// Portable `std::io::ErrorKind::NotFound`.
pub const IO_ERROR_KIND_NOT_FOUND: i32 = 1;
/// Portable `std::io::ErrorKind::PermissionDenied`.
pub const IO_ERROR_KIND_PERMISSION_DENIED: i32 = 2;
/// Portable `std::io::ErrorKind::AlreadyExists`.
pub const IO_ERROR_KIND_ALREADY_EXISTS: i32 = 3;
/// Portable `std::io::ErrorKind::TimedOut`.
pub const IO_ERROR_KIND_TIMED_OUT: i32 = 4;
/// The peer is gone: `BrokenPipe`, `ConnectionReset`, `ConnectionAborted` or
/// `NotConnected`. A socket send reports it as `SendError.Closed`.
pub const IO_ERROR_KIND_CONNECTION_CLOSED: i32 = 5;
/// The platform cannot perform the operation as asked: a Unix permission mode
/// on Windows, for example. Portable `std::io::ErrorKind::Unsupported`.
pub const IO_ERROR_KIND_UNSUPPORTED: i32 = 6;
/// The operation was cancelled (`ECANCELED`, or the Windows equivalents).
/// Produced by [`errno_kind_tag`]; Rust has no portable `ErrorKind` for it.
pub const IO_ERROR_KIND_CANCELLED: i32 = 7;
/// The peer refused the connection (`ECONNREFUSED`).
pub const IO_ERROR_KIND_CONNECTION_REFUSED: i32 = 8;
/// The local address is already bound (`EADDRINUSE`).
pub const IO_ERROR_KIND_ADDRESS_IN_USE: i32 = 9;
/// The local address cannot be assigned (`EADDRNOTAVAIL`).
pub const IO_ERROR_KIND_ADDRESS_NOT_AVAILABLE: i32 = 10;

/// Map a portable [`std::io::ErrorKind`] to its canonical cross-platform tag.
///
/// Returns [`IO_ERROR_KIND_UNCLASSIFIED`] for kinds without a stable
/// user-facing `IoError` variant, so the consumer keeps the raw errno detail
/// rather than flattening it to a wrong classification.
#[must_use]
pub fn io_error_kind_tag(kind: std::io::ErrorKind) -> i32 {
    use std::io::ErrorKind;
    match kind {
        ErrorKind::NotFound => IO_ERROR_KIND_NOT_FOUND,
        ErrorKind::PermissionDenied => IO_ERROR_KIND_PERMISSION_DENIED,
        ErrorKind::AlreadyExists => IO_ERROR_KIND_ALREADY_EXISTS,
        ErrorKind::TimedOut => IO_ERROR_KIND_TIMED_OUT,
        ErrorKind::BrokenPipe
        | ErrorKind::ConnectionReset
        | ErrorKind::ConnectionAborted
        | ErrorKind::NotConnected => IO_ERROR_KIND_CONNECTION_CLOSED,
        ErrorKind::Unsupported => IO_ERROR_KIND_UNSUPPORTED,
        _ => IO_ERROR_KIND_UNCLASSIFIED,
    }
}

/// Classify a raw OS error code by the target's own errno space.
///
/// This is the one authority for turning a bare integer into a canonical tag
/// when no `std::io::Error` is in scope. The integer spaces differ by target
/// and collide: `wasm32-wasip1` numbers its errors in the WASI preview1 space
/// (`ENOENT` = 44, `ECONNREFUSED` = 14) where Linux reads 44 as `ECHRNG` and 14
/// as `EFAULT`. A WASI module therefore classifies only against that target's
/// own constants.
///
/// Native targets accept the documented cross-platform set: the POSIX codes of
/// Linux, macOS and FreeBSD plus the Windows `Win32` / `WinSock` codes, because a
/// native program may carry a code recorded on a peer platform.
///
/// Returns [`IO_ERROR_KIND_UNCLASSIFIED`] for every code without a tag.
#[must_use]
pub fn errno_kind_tag(errno: i32) -> i32 {
    #[cfg(target_os = "wasi")]
    {
        match errno {
            e if e == libc::ENOENT => IO_ERROR_KIND_NOT_FOUND,
            e if e == libc::EACCES => IO_ERROR_KIND_PERMISSION_DENIED,
            e if e == libc::EEXIST => IO_ERROR_KIND_ALREADY_EXISTS,
            e if e == libc::ETIMEDOUT => IO_ERROR_KIND_TIMED_OUT,
            e if e == libc::ECANCELED => IO_ERROR_KIND_CANCELLED,
            e if e == libc::ECONNREFUSED => IO_ERROR_KIND_CONNECTION_REFUSED,
            e if e == libc::EADDRINUSE => IO_ERROR_KIND_ADDRESS_IN_USE,
            e if e == libc::EADDRNOTAVAIL => IO_ERROR_KIND_ADDRESS_NOT_AVAILABLE,
            _ => IO_ERROR_KIND_UNCLASSIFIED,
        }
    }
    #[cfg(not(target_os = "wasi"))]
    {
        match errno {
            // ENOENT: Linux, macOS, FreeBSD.
            2 => IO_ERROR_KIND_NOT_FOUND,
            // EACCES.
            13 => IO_ERROR_KIND_PERMISSION_DENIED,
            // EEXIST; ERROR_ALREADY_EXISTS is not a POSIX errno.
            17 | 183 => IO_ERROR_KIND_ALREADY_EXISTS,
            // ETIMEDOUT: Linux 110, macOS 60; WSAETIMEDOUT.
            110 | 60 | 10_060 => IO_ERROR_KIND_TIMED_OUT,
            // ECANCELED: Linux 125, macOS 89, FreeBSD 85; ERROR_OPERATION_ABORTED
            // and WSAECANCELLED on Windows.
            125 | 89 | 85 | 995 | 10_103 => IO_ERROR_KIND_CANCELLED,
            // ECONNREFUSED: Linux 111, macOS 61; WSAECONNREFUSED.
            111 | 61 | 10_061 => IO_ERROR_KIND_CONNECTION_REFUSED,
            // EADDRINUSE: Linux 98, macOS 48; WSAEADDRINUSE.
            98 | 48 | 10_048 => IO_ERROR_KIND_ADDRESS_IN_USE,
            // EADDRNOTAVAIL: Linux 99, macOS 49; WSAEADDRNOTAVAIL.
            99 | 49 | 10_049 => IO_ERROR_KIND_ADDRESS_NOT_AVAILABLE,
            _ => IO_ERROR_KIND_UNCLASSIFIED,
        }
    }
}

/// C ABI wrapper over [`errno_kind_tag`] for `std.fs` and `std.net`.
///
/// A negative code is unclassified; callers narrow an `i64` before the call.
///
/// INTERNAL-ABI: the Hew standard library calls this so the raw-errno helpers
/// share the runtime's per-target errno authority instead of repeating
/// numeric tables.
#[no_mangle]
pub extern "C" fn hew_errno_kind(errno: i32) -> i32 {
    errno_kind_tag(errno)
}

/// Return a human-readable OS error description for `errno`, or an empty
/// string when `errno <= 0`.
///
/// Strips Rust's trailing `" (os error N)"` suffix so callers formatting
/// `Variant(errno): <message>` do not duplicate the numeric code.
#[must_use]
pub fn errno_message(errno: i32) -> String {
    if errno <= 0 {
        return String::new();
    }
    let raw = std::io::Error::from_raw_os_error(errno).to_string();
    let trimmed = raw
        .rsplit_once(" (os error ")
        .map_or(raw.as_str(), |(prefix, _)| prefix);
    trimmed.to_owned()
}

/// C ABI wrapper over [`errno_message`] for `std.fs`, `std.net`, and
/// `std.process`.
///
/// Returns an owned managed string holding the host OS description for `errno`,
/// or an empty string when `errno <= 0`. The caller must release the returned
/// pointer with `hew_string_drop`.
#[no_mangle]
pub extern "C" fn hew_errno_message(errno: i32) -> *mut HewString {
    string_from_str(&errno_message(errno))
}

// ── In-crate Rust helpers ─────────────────────────────────────────────────────
//
// Used directly by the runtime's own fallible call sites (`stream`, `file_io`).
// Native packages reach the same thread-local through the C ABI below, via the
// `hew_cabi::sink` wrappers.

/// Store an error message for the current thread. Retrievable via
/// [`hew_stream_last_error`]. The associated errno and error-kind are cleared.
pub fn set_last_error(msg: String) {
    crate::turn_poll::with_rare_mut(|rare| {
        rare.stream_error = LastStreamError {
            offload_started: false,
            message: Some(msg),
            errno: 0,
            kind: IO_ERROR_KIND_UNCLASSIFIED,
        };
    });
}

/// Store an error message together with its OS errno for the current thread.
/// Both are retrievable via [`hew_stream_last_error`] and [`hew_stream_last_errno`].
///
/// The canonical error-kind is reset to unclassified: callers on this path do
/// not have a Rust `io::Error` in scope, so the consumer maps the raw errno.
pub fn set_last_error_with_errno(msg: String, errno: i32) {
    crate::turn_poll::with_rare_mut(|rare| {
        rare.stream_error = LastStreamError {
            offload_started: false,
            message: Some(msg),
            errno,
            kind: IO_ERROR_KIND_UNCLASSIFIED,
        };
    });
}

/// Store an error message together with its OS errno *and* its canonical,
/// platform-independent error-kind tag for the current thread. Retrievable via
/// [`hew_stream_last_error`], [`hew_stream_last_errno`], and
/// [`hew_stream_last_error_kind`].
///
/// Use this at call sites where a Rust [`std::io::Error`] is in scope, passing
/// `errno = error.raw_os_error()` and `kind = io_error_kind_tag(error.kind())`,
/// so the raw platform code is preserved while classification stays correct
/// across platforms whose errno spaces diverge.
pub fn set_last_error_with_errno_and_kind(msg: String, errno: i32, kind: i32) {
    restore_operation_error(msg, errno, kind, false);
}

pub(crate) fn restore_operation_error(msg: String, errno: i32, kind: i32, offload_started: bool) {
    crate::turn_poll::with_rare_mut(|rare| {
        rare.stream_error = LastStreamError {
            offload_started,
            message: Some(msg),
            errno,
            kind,
        };
    });
}

/// Whether the failed offload may have changed external state. Read once
/// alongside the error before the next operation replaces its metadata.
#[no_mangle]
pub extern "C" fn hew_stream_last_offload_started() -> bool {
    crate::turn_poll::with_rare_mut_if_present(|rare| {
        std::mem::take(&mut rare.stream_error.offload_started)
    })
    .unwrap_or(false)
}

/// Whether the current thread has a stream/sink error, even with an empty
/// message and no OS errno. This Boolean probe does not consume any metadata.
#[no_mangle]
pub extern "C" fn hew_stream_has_error() -> bool {
    crate::turn_poll::with_rare(|rare| rare.stream_error.message.is_some()).unwrap_or(false)
}

/// Take and clear the last error, if any. Also clears the associated errno and
/// error-kind.
#[must_use]
pub fn take_last_error() -> Option<String> {
    crate::turn_poll::with_rare_mut_if_present(|rare| {
        rare.stream_error.errno = 0;
        rare.stream_error.kind = IO_ERROR_KIND_UNCLASSIFIED;
        rare.stream_error.message.take()
    })
    .flatten()
}

/// Atomically take and clear both the canonical error-kind tag and OS errno.
///
/// Prefer this helper in Rust callers that need both values so call order
/// cannot accidentally clear the error-kind tag before reading it. Leaves any
/// stored message intact for [`take_last_error`].
#[must_use]
pub fn take_last_error_kind_and_errno() -> (i32, i32) {
    crate::turn_poll::with_rare_mut_if_present(|rare| {
        let kind = std::mem::replace(&mut rare.stream_error.kind, IO_ERROR_KIND_UNCLASSIFIED);
        let errno = std::mem::replace(&mut rare.stream_error.errno, 0);
        (kind, errno)
    })
    .unwrap_or((IO_ERROR_KIND_UNCLASSIFIED, 0))
}

/// Take and clear the last errno, if any. Returns 0 when none was set.
///
/// The canonical error-kind is metadata of the errno, so it is cleared here
/// too: a caller that reads only the errno cannot leave a stale classification
/// parked for an unrelated later read.
#[must_use]
pub fn take_last_errno() -> i32 {
    take_last_error_kind_and_errno().1
}

/// Take and clear the canonical error-kind tag, if any. Returns
/// [`IO_ERROR_KIND_UNCLASSIFIED`] when none was set.
///
/// Rust callers that also read the errno should prefer
/// [`take_last_error_kind_and_errno`]. C ABI consumers MUST call
/// [`hew_stream_last_error_kind`] before [`hew_stream_last_errno`], which
/// clears the tag as errno metadata.
#[must_use]
pub fn take_last_error_kind() -> i32 {
    crate::turn_poll::with_rare_mut_if_present(|rare| {
        std::mem::replace(&mut rare.stream_error.kind, IO_ERROR_KIND_UNCLASSIFIED)
    })
    .unwrap_or(IO_ERROR_KIND_UNCLASSIFIED)
}

/// Reconstruct an owned `String` from a borrowed byte range. A null pointer or
/// zero length yields an empty string. Invalid UTF-8 is replaced lossily; the
/// producers (`hew_cabi::sink`) always pass valid UTF-8, so this is defensive.
///
/// # Safety
/// When `ptr` is non-null and `len` is non-zero, `ptr` must point to at least
/// `len` initialized bytes that remain valid for the duration of the call.
unsafe fn bytes_to_string(ptr: *const u8, len: usize) -> String {
    if ptr.is_null() || len == 0 {
        return String::new();
    }
    // SAFETY: caller guarantees `ptr` is valid for `len` initialized bytes.
    let slice = unsafe { std::slice::from_raw_parts(ptr, len) };
    String::from_utf8_lossy(slice).into_owned()
}

// ── C ABI (the single definition in the linked image) ─────────────────────────

/// Producer entry point for native packages: store an error message for the
/// current thread (errno cleared to 0). Reached via `hew_cabi::sink::set_last_error`.
///
/// # Safety
/// `ptr`/`len` must describe a valid initialized byte range, or `ptr` may be
/// null with `len` 0. The bytes are copied into the runtime-owned thread-local;
/// the caller's buffer is not retained.
#[no_mangle]
pub unsafe extern "C" fn hew_stream_set_last_error(ptr: *const u8, len: usize) {
    // SAFETY: forwarded contract — see this fn's `# Safety`.
    let msg = unsafe { bytes_to_string(ptr, len) };
    set_last_error(msg);
}

/// Producer entry point for native packages: store an error message together
/// with its OS errno. Reached via `hew_cabi::sink::set_last_error_with_errno`.
///
/// # Safety
/// As [`hew_stream_set_last_error`]; `errno` is stored verbatim.
#[no_mangle]
pub unsafe extern "C" fn hew_stream_set_last_error_with_errno(
    ptr: *const u8,
    len: usize,
    errno: i32,
) {
    // SAFETY: forwarded contract — see this fn's `# Safety`.
    let msg = unsafe { bytes_to_string(ptr, len) };
    set_last_error_with_errno(msg, errno);
}

/// Take the last stream/sink error as an owned managed UTF-8 string.
///
/// Clears the message, errno and error kind. Null represents either no error
/// or an empty message. Release the result with `hew_string_drop`.
#[no_mangle]
pub extern "C" fn hew_stream_last_error() -> *mut HewString {
    match take_last_error() {
        Some(msg) => string_from_str(&msg),
        None => std::ptr::null_mut(),
    }
}

/// Return the OS errno associated with the last stream/sink error, or 0 if none.
///
/// Clears the errno after reading. This export is intentionally independent of
/// [`hew_stream_last_error`] — callers may read errno without consuming the message,
/// or vice-versa, though typical usage reads both.
///
/// INTERNAL-ABI: populated by `set_last_error_with_errno` at runtime call sites where
/// a Rust `io::Error` is in scope. String-only errors (no OS errno) leave this as 0.
#[no_mangle]
pub extern "C" fn hew_stream_last_errno() -> i32 {
    take_last_errno()
}

/// Return the canonical, platform-independent error-kind tag associated with
/// the last stream/sink error, or 0 (`IO_ERROR_KIND_UNCLASSIFIED`) if none.
///
/// Clears the tag after reading. Consumers MUST read this *before*
/// [`hew_stream_last_errno`], which also clears the tag as errno metadata. See
/// the `IO_ERROR_KIND_*` constants and [`io_error_kind_tag`] for the mapping;
/// `std/fs.hew` uses this to classify I/O failures identically across platforms
/// whose raw errno spaces diverge (POSIX `EEXIST` = 17 vs Win32
/// `ERROR_ALREADY_EXISTS` = 183, etc.) while still surfacing the raw errno in
/// the `IoError` payload.
///
/// INTERNAL-ABI: populated by `set_last_error_with_errno_and_kind` at runtime
/// call sites where a Rust `io::Error` is in scope. Error paths without a Rust
/// error kind leave this as 0.
#[no_mangle]
pub extern "C" fn hew_stream_last_error_kind() -> i32 {
    take_last_error_kind()
}

/// Record how much of an item a timed-out write committed.
pub fn set_last_write_committed(committed: i64) {
    if committed == 0 {
        crate::turn_poll::with_rare_mut_if_present(|rare| rare.write_committed = 0);
    } else {
        crate::turn_poll::with_rare_mut(|rare| rare.write_committed = committed);
    }
}

/// Bytes of the item the last timed-out socket write committed to the OS
/// before its deadline, or 0. Clears the count after reading.
#[no_mangle]
pub extern "C" fn hew_stream_last_write_committed() -> i64 {
    crate::turn_poll::with_rare_mut_if_present(|rare| std::mem::take(&mut rare.write_committed))
        .unwrap_or(0)
}

/// Isolate this thread's stream error state around a synchronous inline offload.
pub(crate) fn take_for_offload() -> (LastStreamError, i64) {
    crate::turn_poll::with_rare_mut_if_present(|rare| {
        (
            std::mem::replace(&mut rare.stream_error, LastStreamError::empty()),
            std::mem::take(&mut rare.write_committed),
        )
    })
    .unwrap_or_else(|| (LastStreamError::empty(), 0))
}

/// Restore the stream error state isolated by [`take_for_offload`].
pub(crate) fn restore_after_offload((error, committed): (LastStreamError, i64)) {
    if error.is_empty() && committed == 0 {
        crate::turn_poll::with_rare_mut_if_present(|rare| {
            rare.stream_error = LastStreamError::empty();
            rare.write_committed = 0;
        });
    } else {
        crate::turn_poll::with_rare_mut(|rare| {
            rare.stream_error = error;
            rare.write_committed = committed;
        });
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use hew_cabi::string::{string_as_str, string_release};

    // ── Thread-local error helpers ───────────────────────────────────────

    #[test]
    fn take_last_error_returns_none_when_empty() {
        // Clear any residual state from other tests in this thread.
        let _ = take_last_error();
        assert_eq!(take_last_error(), None);
    }

    #[test]
    fn set_and_take_roundtrip() {
        set_last_error("something went wrong".to_string());
        let err = take_last_error();
        assert_eq!(err.as_deref(), Some("something went wrong"));
    }

    #[test]
    fn take_clears_the_error() {
        set_last_error("first".to_string());
        let _ = take_last_error();
        assert_eq!(take_last_error(), None, "second take should be None");
    }

    #[test]
    fn set_overwrites_previous_error() {
        set_last_error("old".to_string());
        set_last_error("new".to_string());
        assert_eq!(take_last_error().as_deref(), Some("new"));
    }

    #[test]
    fn empty_error_remains_present_until_consumed() {
        let _ = take_last_error();
        assert!(!hew_stream_has_error());
        set_last_error(String::new());
        assert!(hew_stream_has_error());
        assert_eq!(hew_stream_last_errno(), 0);
        assert!(hew_stream_has_error());
        // Empty error text and no error share a null string carrier, but not status.
        assert!(hew_stream_last_error().is_null());
        assert!(!hew_stream_has_error());
    }

    // ── hew_stream_last_error (C ABI) ────────────────────────────────────

    #[test]
    fn hew_stream_last_error_returns_null_when_no_error() {
        // Clear any residual state.
        let _ = take_last_error();
        let ptr = hew_stream_last_error();
        assert!(ptr.is_null());
    }

    #[test]
    fn hew_stream_last_error_returns_managed_string() {
        set_last_error("connection refused".to_string());
        let ptr = hew_stream_last_error();
        assert!(!ptr.is_null());
        // SAFETY: ptr is a fresh managed allocation.
        unsafe {
            let recovered = string_as_str(ptr);
            assert_eq!(recovered, "connection refused");
            string_release(ptr);
        }
    }

    #[test]
    fn hew_stream_last_error_clears_after_read() {
        set_last_error("timeout".to_string());
        let ptr = hew_stream_last_error();
        assert!(!ptr.is_null());
        // SAFETY: ptr is a managed allocation.
        unsafe { string_release(ptr) };
        // Second call should return null — error was consumed.
        let ptr2 = hew_stream_last_error();
        assert!(ptr2.is_null(), "error should be cleared after first read");
    }

    #[test]
    fn hew_stream_last_error_handles_unicode() {
        set_last_error("échec de connexion 🔥".to_string());
        let ptr = hew_stream_last_error();
        assert!(!ptr.is_null());
        // SAFETY: ptr is a managed allocation.
        unsafe {
            let recovered = string_as_str(ptr);
            assert_eq!(recovered, "échec de connexion 🔥");
            string_release(ptr);
        }
    }

    #[test]
    fn hew_stream_last_error_preserves_interior_nul() {
        set_last_error("bad\0message".to_string());
        let ptr = hew_stream_last_error();
        assert!(!ptr.is_null());
        // SAFETY: ptr is a managed allocation.
        unsafe {
            let recovered = string_as_str(ptr);
            assert_eq!(recovered, "bad\0message");
            string_release(ptr);
        }
    }

    // ── hew_stream_last_errno (C ABI) ────────────────────────────────────

    #[test]
    fn hew_stream_last_errno_returns_zero_when_not_set() {
        // Clear any residual state.
        let _ = take_last_error();
        let _ = take_last_errno();
        assert_eq!(hew_stream_last_errno(), 0);
    }

    #[test]
    fn set_last_error_with_errno_roundtrip_via_abi() {
        set_last_error_with_errno("connection refused".to_string(), 111);
        assert_eq!(hew_stream_last_errno(), 111);
        // Consuming errno does not consume the message.
        let ptr = hew_stream_last_error();
        assert!(!ptr.is_null());
        // SAFETY: ptr is a managed allocation.
        unsafe {
            let recovered = string_as_str(ptr);
            assert_eq!(recovered, "connection refused");
            string_release(ptr);
        }
    }

    #[test]
    fn hew_stream_last_errno_clears_after_read() {
        set_last_error_with_errno("some error".to_string(), 42);
        // Consume via C ABI.
        let first = hew_stream_last_errno();
        assert_eq!(first, 42);
        // Second read must return 0 — errno was cleared.
        assert_eq!(
            hew_stream_last_errno(),
            0,
            "errno must be cleared after first read"
        );
        let ptr = hew_stream_last_error();
        if !ptr.is_null() {
            // SAFETY: ptr is a managed allocation.
            unsafe { string_release(ptr) };
        }
    }

    #[test]
    fn set_last_error_plain_clears_errno() {
        // Pre-load an errno.
        set_last_error_with_errno("original".to_string(), 99);
        // Overwrite with plain set_last_error — errno must reset to 0.
        set_last_error("replacement".to_string());
        assert_eq!(
            take_last_errno(),
            0,
            "plain set_last_error must clear errno to 0"
        );
        let _ = take_last_error();
    }

    #[test]
    fn errno_and_message_are_independent_paths() {
        // Set with errno, consume errno first, message should still be present.
        set_last_error_with_errno("disk full".to_string(), 28);
        let errno = take_last_errno();
        assert_eq!(errno, 28);
        // Message should survive the errno read.
        let msg = take_last_error();
        assert_eq!(msg.as_deref(), Some("disk full"));
        // After take_last_error the errno path is also cleared.
        assert_eq!(take_last_errno(), 0);
    }

    // ── canonical error-kind tag (cross-platform classification) ─────────

    #[test]
    fn io_error_kind_tag_maps_portable_kinds() {
        use std::io::ErrorKind;
        // These portable kinds are what Rust's std maps the divergent raw OS
        // codes to (e.g. Windows ERROR_ALREADY_EXISTS=183 and POSIX EEXIST=17
        // both become ErrorKind::AlreadyExists), so tagging on the kind is
        // correct on every platform without seeing the raw integer.
        assert_eq!(
            io_error_kind_tag(ErrorKind::NotFound),
            IO_ERROR_KIND_NOT_FOUND
        );
        assert_eq!(
            io_error_kind_tag(ErrorKind::PermissionDenied),
            IO_ERROR_KIND_PERMISSION_DENIED
        );
        assert_eq!(
            io_error_kind_tag(ErrorKind::AlreadyExists),
            IO_ERROR_KIND_ALREADY_EXISTS
        );
        assert_eq!(
            io_error_kind_tag(ErrorKind::TimedOut),
            IO_ERROR_KIND_TIMED_OUT
        );
        // Kinds without a canonical IoError variant stay unclassified so the
        // consumer includes the raw errno in the message for EISDIR and ENOTDIR.
        assert_eq!(
            io_error_kind_tag(ErrorKind::WouldBlock),
            IO_ERROR_KIND_UNCLASSIFIED
        );
        assert_eq!(
            io_error_kind_tag(ErrorKind::Other),
            IO_ERROR_KIND_UNCLASSIFIED
        );
    }

    #[test]
    #[cfg(not(target_os = "wasi"))]
    fn errno_kind_tag_classifies_native_and_peer_platform_codes() {
        assert_eq!(errno_kind_tag(2), IO_ERROR_KIND_NOT_FOUND);
        assert_eq!(errno_kind_tag(13), IO_ERROR_KIND_PERMISSION_DENIED);
        assert_eq!(errno_kind_tag(17), IO_ERROR_KIND_ALREADY_EXISTS);
        assert_eq!(errno_kind_tag(183), IO_ERROR_KIND_ALREADY_EXISTS);
        for code in [110, 60, 10_060] {
            assert_eq!(errno_kind_tag(code), IO_ERROR_KIND_TIMED_OUT, "{code}");
        }
        for code in [125, 89, 85, 995, 10_103] {
            assert_eq!(errno_kind_tag(code), IO_ERROR_KIND_CANCELLED, "{code}");
        }
        for code in [111, 61, 10_061] {
            assert_eq!(
                errno_kind_tag(code),
                IO_ERROR_KIND_CONNECTION_REFUSED,
                "{code}"
            );
        }
        for code in [98, 48, 10_048] {
            assert_eq!(errno_kind_tag(code), IO_ERROR_KIND_ADDRESS_IN_USE, "{code}");
        }
        for code in [99, 49, 10_049] {
            assert_eq!(
                errno_kind_tag(code),
                IO_ERROR_KIND_ADDRESS_NOT_AVAILABLE,
                "{code}"
            );
        }
        // 14 is EFAULT here but ECONNREFUSED in the WASI space; 44 is ECHRNG.
        for code in [0, 5, 14, 44, 73, -1] {
            assert_eq!(errno_kind_tag(code), IO_ERROR_KIND_UNCLASSIFIED, "{code}");
        }
        assert_eq!(hew_errno_kind(2), IO_ERROR_KIND_NOT_FOUND);
    }

    /// The WASI preview1 errno space is disjoint from the POSIX one the native
    /// table recognizes, so a WASI module must classify only its own codes.
    #[test]
    #[cfg(target_os = "wasi")]
    fn errno_kind_tag_uses_the_wasi_errno_space() {
        assert_eq!(errno_kind_tag(44), IO_ERROR_KIND_NOT_FOUND);
        assert_eq!(errno_kind_tag(2), IO_ERROR_KIND_PERMISSION_DENIED);
        assert_eq!(errno_kind_tag(20), IO_ERROR_KIND_ALREADY_EXISTS);
        assert_eq!(errno_kind_tag(73), IO_ERROR_KIND_TIMED_OUT);
        assert_eq!(errno_kind_tag(11), IO_ERROR_KIND_CANCELLED);
        assert_eq!(errno_kind_tag(14), IO_ERROR_KIND_CONNECTION_REFUSED);
        assert_eq!(errno_kind_tag(3), IO_ERROR_KIND_ADDRESS_IN_USE);
        assert_eq!(errno_kind_tag(4), IO_ERROR_KIND_ADDRESS_NOT_AVAILABLE);
        // Native peer-platform values mean something else under WASI.
        for code in [17, 110, 111, 125, 61, 48, 183, 10_061] {
            assert_eq!(errno_kind_tag(code), IO_ERROR_KIND_UNCLASSIFIED, "{code}");
        }
    }

    #[test]
    fn set_last_error_with_errno_and_kind_roundtrip() {
        let _ = take_last_error();
        set_last_error_with_errno_and_kind(
            "hew_fs_mkdir: File exists".to_string(),
            17,
            IO_ERROR_KIND_ALREADY_EXISTS,
        );
        // The Boolean peek preserves all metadata; read kind before errno.
        assert!(hew_stream_has_error());
        assert_eq!(hew_stream_last_error_kind(), IO_ERROR_KIND_ALREADY_EXISTS);
        assert_eq!(hew_stream_last_errno(), 17);
        // Kind is consumed after reading.
        assert_eq!(hew_stream_last_error_kind(), IO_ERROR_KIND_UNCLASSIFIED);
        let _ = take_last_error();
    }

    #[test]
    fn take_last_errno_clears_kind_metadata() {
        set_last_error_with_errno_and_kind("boom".to_string(), 13, IO_ERROR_KIND_PERMISSION_DENIED);
        // A consumer that reads only the errno must not leave a stale kind
        // parked for an unrelated later read.
        assert_eq!(take_last_errno(), 13);
        assert_eq!(take_last_error_kind(), IO_ERROR_KIND_UNCLASSIFIED);
        let _ = take_last_error();
    }

    #[test]
    fn plain_and_errno_setters_reset_kind() {
        // A stale AlreadyExists kind must not survive into a later error set
        // through a path that has no Rust error kind in scope.
        set_last_error_with_errno_and_kind("old".to_string(), 17, IO_ERROR_KIND_ALREADY_EXISTS);
        set_last_error_with_errno("new-errno-only".to_string(), 2);
        assert_eq!(take_last_error_kind(), IO_ERROR_KIND_UNCLASSIFIED);

        set_last_error_with_errno_and_kind("old2".to_string(), 17, IO_ERROR_KIND_ALREADY_EXISTS);
        set_last_error("new-message-only".to_string());
        assert_eq!(take_last_error_kind(), IO_ERROR_KIND_UNCLASSIFIED);
        let _ = take_last_error();
    }

    #[test]
    fn take_last_error_message_clears_kind() {
        set_last_error_with_errno_and_kind(
            "drain me".to_string(),
            17,
            IO_ERROR_KIND_ALREADY_EXISTS,
        );
        // Draining the message also drops the classification.
        let _ = take_last_error();
        assert_eq!(take_last_error_kind(), IO_ERROR_KIND_UNCLASSIFIED);
        assert_eq!(take_last_errno(), 0);
    }

    // ── string_release roundtrip: hew_stream_last_error allocator contract ──
    //
    // This test acts as the Hew drop spine: it calls hew_stream_last_error and
    // releases the result via string_release (exactly what hew_string_drop does at
    // runtime). It asserts no abort/leak, proving the allocator pairing survives
    // the move into hew-runtime (the allocator still comes from hew_cabi::string).

    /// Drop-spine simulation: `hew_stream_last_error` + `string_release` roundtrip.
    #[test]
    fn hew_stream_last_error_string_release_roundtrip() {
        set_last_error("connection reset by peer".to_string());
        let ptr = hew_stream_last_error();
        assert!(
            !ptr.is_null(),
            "error must be non-null after set_last_error"
        );
        // SAFETY: ptr was produced by hew_stream_last_error via string_from_str
        // (managed). Reading it as a managed string and releasing via string_release
        // both satisfy the managed precondition.
        unsafe {
            let msg = string_as_str(ptr);
            assert_eq!(msg, "connection reset by peer");
            // This is the exact call the Hew drop spine makes via hew_string_drop.
            string_release(ptr);
        }
        // Error was consumed; a second call must return null.
        assert!(hew_stream_last_error().is_null());
    }

    #[test]
    fn take_last_error_kind_and_errno_reads_and_clears_both_preserving_message() {
        let _ = take_last_error();
        set_last_error_with_errno_and_kind(
            "permission denied".to_string(),
            13,
            IO_ERROR_KIND_PERMISSION_DENIED,
        );
        assert_eq!(
            take_last_error_kind_and_errno(),
            (IO_ERROR_KIND_PERMISSION_DENIED, 13)
        );
        assert_eq!(
            take_last_error_kind_and_errno(),
            (IO_ERROR_KIND_UNCLASSIFIED, 0)
        );
        assert!(hew_stream_has_error());
        assert_eq!(take_last_error().as_deref(), Some("permission denied"));
    }

    #[test]
    fn hew_stream_last_errno_before_kind_clears_kind_via_c_abi() {
        let _ = take_last_error();
        set_last_error_with_errno_and_kind("timed out".to_string(), 110, IO_ERROR_KIND_TIMED_OUT);
        // C ABI callers that read errno first clear the paired kind metadata.
        assert_eq!(hew_stream_last_errno(), 110);
        assert_eq!(hew_stream_last_error_kind(), IO_ERROR_KIND_UNCLASSIFIED);
        let _ = take_last_error();
    }

    #[test]
    fn io_error_kind_tags_are_contiguous_and_distinct() {
        let tags = [
            IO_ERROR_KIND_UNCLASSIFIED,
            IO_ERROR_KIND_NOT_FOUND,
            IO_ERROR_KIND_PERMISSION_DENIED,
            IO_ERROR_KIND_ALREADY_EXISTS,
            IO_ERROR_KIND_TIMED_OUT,
            IO_ERROR_KIND_CONNECTION_CLOSED,
            IO_ERROR_KIND_UNSUPPORTED,
            IO_ERROR_KIND_CANCELLED,
            IO_ERROR_KIND_CONNECTION_REFUSED,
            IO_ERROR_KIND_ADDRESS_IN_USE,
            IO_ERROR_KIND_ADDRESS_NOT_AVAILABLE,
        ];
        for (expected, actual) in tags.into_iter().enumerate() {
            assert_eq!(actual, i32::try_from(expected).unwrap());
        }
    }

    #[test]
    fn errno_message_formats_os_codes_and_clears_nonpositive() {
        assert_eq!(errno_message(0), "");
        assert_eq!(errno_message(-1), "");
        let enoent = errno_message(libc::ENOENT);
        assert!(!enoent.is_empty());
        assert!(
            !enoent.contains("(os error "),
            "unexpected duplicate os error suffix: {enoent}"
        );
        let eacces = errno_message(libc::EACCES);
        assert!(!eacces.is_empty());
        assert_ne!(enoent, eacces);

        let ptr = hew_errno_message(libc::ENOENT);
        assert!(!ptr.is_null());
        // SAFETY: `ptr` is a freshly allocated managed string returned above.
        let rendered = unsafe { hew_cabi::string::string_as_str(ptr) }.to_owned();
        assert_eq!(rendered, enoent);
        // SAFETY: `ptr` is owned by this test and released once.
        unsafe { hew_cabi::string::string_release(ptr) };

        let zero_ptr = hew_errno_message(0);
        // SAFETY: null is canonical empty; non-null is a fresh managed string.
        let empty_message = unsafe { hew_cabi::string::string_as_str(zero_ptr) }.to_owned();
        assert_eq!(empty_message, "");
        // SAFETY: `zero_ptr` is owned by this test (release ignores null).
        unsafe { hew_cabi::string::string_release(zero_ptr) };
    }
}
