//! Hew runtime: environment variables and process arguments.
//!
//! Provides access to environment variables, command-line arguments, and basic
//! process/system information for compiled Hew programs. All returned strings
//! are managed UTF-8 values released with `hew_string_drop`.

use crate::lifetime::PoisonSafeRw;
use hew_cabi::string::{string_as_str, string_from_str, HewString};
#[cfg(unix)]
use std::ffi::c_char;
#[cfg(any(unix, test))]
use std::ffi::CStr;
#[cfg(any(target_os = "freebsd", test))]
use std::sync::atomic::{AtomicBool, Ordering};

/// Global lock for environment variable access synchronization.
///
/// This protects against thread-safety issues with `std::env::set_var` and
/// `std::env::remove_var`, which are unsafe in multi-threaded contexts because
/// they modify the process-global `environ` array without synchronization.
///
/// Note: External C code calling `setenv`/`getenv`/`unsetenv` bypasses this lock
/// (POSIX limitation). Hew programs should use the `hew_env_*` functions exclusively.
pub(crate) static ENV_LOCK: std::sync::LazyLock<PoisonSafeRw<()>> =
    // `()` is intentional; this lock only synchronizes environ access.
    std::sync::LazyLock::new(|| PoisonSafeRw::new(()));

fn is_valid_env_key(key: &str) -> bool {
    !key.is_empty() && !key.contains(['=', '\0'])
}

// ---------------------------------------------------------------------------
// Environment variables
// ---------------------------------------------------------------------------

/// Get the value of an environment variable.
///
/// Returns an owned managed string, or null if the
/// variable is not set. The caller must free the result with `hew_string_drop`.
///
/// # Safety
///
/// `key` must be a live managed string.
#[no_mangle]
pub unsafe extern "C" fn hew_env_get(key: *const HewString) -> *mut HewString {
    crate::generator::refuse("use environment variables");
    if key.is_null() {
        return std::ptr::null_mut();
    }
    // SAFETY: caller guarantees `key` is a live managed string.
    let key_str = unsafe { string_as_str(key) };
    if !is_valid_env_key(key_str) {
        return std::ptr::null_mut();
    }
    // SAFETY: ENV_LOCK synchronizes access to the process-global environ array.
    ENV_LOCK.read_access(|()| match std::env::var(key_str) {
        Ok(val) => string_from_str(&val),
        Err(_) => std::ptr::null_mut(),
    })
}

/// Set an environment variable.
///
/// Returns 0 on success, -1 when the key is invalid, and -2 when the value
/// contains an interior NUL.
///
/// # Safety
///
/// Both `key` and `val` must be live managed strings.
#[no_mangle]
pub unsafe extern "C" fn hew_env_set(key: *const HewString, val: *const HewString) -> i32 {
    crate::generator::refuse("use environment variables");
    if key.is_null() {
        return -1;
    }
    // SAFETY: caller guarantees both pointers are live managed strings.
    let key_str = unsafe { string_as_str(key) };
    if !is_valid_env_key(key_str) {
        return -1;
    }
    // SAFETY: caller guarantees val is a live managed string.
    let val_str = unsafe { string_as_str(val) };
    if val_str.contains('\0') {
        return -2;
    }
    // SAFETY: ENV_LOCK synchronizes access to the process-global environ array;
    // set_var is safe when protected by exclusive write access.
    ENV_LOCK.access(|()| unsafe { std::env::set_var(key_str, val_str) });
    0
}

/// Remove an environment variable.
///
/// Returns 0 on success and -1 when the key is invalid.
///
/// # Safety
///
/// `key` must be a live managed string.
#[no_mangle]
pub unsafe extern "C" fn hew_env_remove(key: *const HewString) -> i32 {
    crate::generator::refuse("use environment variables");
    if key.is_null() {
        return -1;
    }
    // SAFETY: caller guarantees `key` is a live managed string.
    let key_str = unsafe { string_as_str(key) };
    if !is_valid_env_key(key_str) {
        return -1;
    }
    // SAFETY: ENV_LOCK synchronizes access to the process-global environ array;
    // remove_var is safe when protected by exclusive write access.
    ENV_LOCK.access(|()| unsafe { std::env::remove_var(key_str) });
    0
}

/// Check if an environment variable exists. Returns 1 if set, 0 otherwise.
///
/// # Safety
///
/// `key` must be a live managed string (or null, which returns 0).
#[no_mangle]
pub unsafe extern "C" fn hew_env_has(key: *const HewString) -> i32 {
    crate::generator::refuse("use environment variables");
    if key.is_null() {
        return 0;
    }
    // SAFETY: caller guarantees `key` is a live managed string.
    let key_str = unsafe { string_as_str(key) };
    if !is_valid_env_key(key_str) {
        return 0;
    }
    // SAFETY: ENV_LOCK synchronizes access to the process-global environ array.
    ENV_LOCK.read_access(|()| i32::from(std::env::var(key_str).is_ok()))
}

// ---------------------------------------------------------------------------
// Command-line arguments
// ---------------------------------------------------------------------------
//
// `std::env::args()` only works when the Rust runtime has been initialized
// (i.e. when `main` is the Rust-generated entry point).  In Hew, `main` is
// generated by the LLVM codegen — the Rust runtime is never started, so
// `std::env::args()` returns an empty iterator on platforms that don't have
// a fallback (FreeBSD, some BSDs).  Linux works by accident because Rust
// reads `/proc/self/cmdline`; macOS uses `_NSGetArgv()`.
//
// To be portable, we read process args via platform-specific APIs:
//   - Linux:   /proc/self/cmdline
//   - macOS:   _NSGetArgc / _NSGetArgv
//   - FreeBSD: sysctl(KERN_PROC_ARGS)
//   - Others:  fall back to std::env::args() (best-effort)

/// Read the process argv from the OS, returning a `Vec<String>`.
fn read_process_args() -> Vec<String> {
    #[cfg(target_os = "freebsd")]
    {
        // FreeBSD relies on `kern.proc.args`; if that sysctl fails, prefer an
        // observable fallback over silently turning argv into `[]`.
        read_process_args_with_freebsd(&FreeBsdSysctl, || std::env::args().collect())
    }
    #[cfg(not(target_os = "freebsd"))]
    {
        // WASI supplies arguments directly to the guest. Like Linux and
        // macOS, it does not need a Rust entry point for this lookup.
        std::env::args().collect()
    }
}

#[cfg(any(target_os = "freebsd", test))]
static FREEBSD_ARGV_SYSCTL_WARNED: AtomicBool = AtomicBool::new(false);

#[cfg(any(target_os = "freebsd", test))]
#[derive(Debug, Clone, PartialEq, Eq)]
enum FreeBsdArgvError {
    SysctlFailed {
        phase: &'static str,
        errno: i32,
        message: String,
    },
    EmptyBuffer {
        phase: &'static str,
    },
    TruncatedBuffer {
        expected: usize,
        actual: usize,
    },
}

#[cfg(any(target_os = "freebsd", test))]
impl std::fmt::Display for FreeBsdArgvError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::SysctlFailed {
                phase,
                errno,
                message,
            } => {
                write!(f, "freebsd argv sysctl {phase} failed (errno {errno}): {message}")
            }
            Self::EmptyBuffer { phase } => {
                write!(f, "freebsd argv sysctl {phase} returned an empty buffer")
            }
            Self::TruncatedBuffer { expected, actual } => write!(
                f,
                "freebsd argv sysctl returned a truncated buffer (capacity {expected}, actual {actual})"
            ),
        }
    }
}

#[cfg(any(target_os = "freebsd", test))]
trait FreeBsdArgvReader {
    fn query_len(&self) -> Result<usize, FreeBsdArgvError>;
    fn fill_buffer(&self, buffer: &mut [u8]) -> Result<usize, FreeBsdArgvError>;
}

#[cfg(any(target_os = "freebsd", test))]
fn read_process_args_with_freebsd<R, F>(reader: &R, fallback: F) -> Vec<String>
where
    R: FreeBsdArgvReader,
    F: FnOnce() -> Vec<String>,
{
    match freebsd_args_with(reader) {
        Ok(args) => args,
        Err(err) => {
            crate::set_last_error(err.to_string());
            warn_freebsd_argv_fallback(&err);
            fallback()
        }
    }
}

#[cfg(any(target_os = "freebsd", test))]
fn freebsd_args_with<R: FreeBsdArgvReader>(reader: &R) -> Result<Vec<String>, FreeBsdArgvError> {
    let len = reader.query_len()?;
    if len == 0 {
        return Err(FreeBsdArgvError::EmptyBuffer {
            phase: "size query",
        });
    }

    let mut buf = vec![0u8; len];
    let actual = reader.fill_buffer(&mut buf)?;
    if actual == 0 {
        return Err(FreeBsdArgvError::EmptyBuffer {
            phase: "buffer fill",
        });
    }
    if actual > buf.len() {
        return Err(FreeBsdArgvError::TruncatedBuffer {
            expected: buf.len(),
            actual,
        });
    }

    buf.truncate(actual);
    Ok(parse_freebsd_args(&buf))
}

/// `kern.proc.args` NUL-terminates every argument, so the buffer ends in a
/// terminator whose split yields one empty tail segment. Only that tail is
/// dropped: an interior empty segment is a real empty argument, which a
/// program passing `""` through `process.run_argv` must still receive.
#[cfg(any(target_os = "freebsd", test))]
fn parse_freebsd_args(buf: &[u8]) -> Vec<String> {
    let arguments = buf.strip_suffix(b"\0").unwrap_or(buf);
    if arguments.is_empty() {
        return Vec::new();
    }
    arguments
        .split(|&b| b == 0)
        .map(|segment| String::from_utf8_lossy(segment).into_owned())
        .collect()
}

#[cfg(any(target_os = "freebsd", test))]
fn warn_freebsd_argv_fallback(err: &FreeBsdArgvError) {
    if FREEBSD_ARGV_SYSCTL_WARNED
        .compare_exchange(false, true, Ordering::Relaxed, Ordering::Relaxed)
        .is_ok()
    {
        tracing::warn!(
            error = %err,
            "freebsd argv sysctl failed; falling back to std::env::args()"
        );
    }
}

#[cfg(test)]
fn reset_freebsd_argv_warning_for_tests() {
    FREEBSD_ARGV_SYSCTL_WARNED.store(false, Ordering::Relaxed);
}

/// Read process arguments via FreeBSD's `kern.proc.args` sysctl.
///
/// Only called from the `#[cfg(target_os = "freebsd")]` integration test
/// (`test_freebsd_sysctl_happy_path_matches_std_env_args`). The live path
/// invokes `freebsd_args_with(&FreeBsdSysctl)` directly; this wrapper exists
/// so the test can call it without importing `FreeBsdSysctl`.
#[cfg(target_os = "freebsd")]
#[allow(
    dead_code,
    reason = "test-only wrapper; the live path calls freebsd_args_with directly"
)]
fn freebsd_args() -> Result<Vec<String>, FreeBsdArgvError> {
    freebsd_args_with(&FreeBsdSysctl)
}

#[cfg(target_os = "freebsd")]
struct FreeBsdSysctl;

#[cfg(target_os = "freebsd")]
impl FreeBsdSysctl {
    fn current_process_mib() -> [libc::c_int; 4] {
        // SAFETY: getpid has no preconditions and cannot fail.
        let pid = unsafe { libc::getpid() };
        [libc::CTL_KERN, libc::KERN_PROC, libc::KERN_PROC_ARGS, pid]
    }

    fn sysctl_failed(phase: &'static str) -> FreeBsdArgvError {
        let os_error = std::io::Error::last_os_error();
        FreeBsdArgvError::SysctlFailed {
            phase,
            errno: os_error.raw_os_error().unwrap_or(0),
            message: os_error.to_string(),
        }
    }
}

#[cfg(target_os = "freebsd")]
impl FreeBsdArgvReader for FreeBsdSysctl {
    fn query_len(&self) -> Result<usize, FreeBsdArgvError> {
        // CTL_KERN=1, KERN_PROC=14, KERN_PROC_ARGS=7
        let mut mib = Self::current_process_mib();

        let mut len: libc::size_t = 0;
        // SAFETY: sysctl with null oldp and valid &mut len returns the buffer size.
        let rc = unsafe {
            libc::sysctl(
                mib.as_mut_ptr(),
                4,
                std::ptr::null_mut(),
                &raw mut len,
                std::ptr::null(),
                0,
            )
        };
        if rc != 0 {
            return Err(Self::sysctl_failed("size query"));
        }

        Ok(len)
    }

    fn fill_buffer(&self, buffer: &mut [u8]) -> Result<usize, FreeBsdArgvError> {
        let mut mib = Self::current_process_mib();
        let mut len = buffer.len();

        // SAFETY: `buffer` is valid for `buffer.len()` bytes and `mib` is initialized.
        let rc = unsafe {
            libc::sysctl(
                mib.as_mut_ptr(),
                4,
                buffer.as_mut_ptr().cast(),
                &raw mut len,
                std::ptr::null(),
                0,
            )
        };
        if rc != 0 {
            return Err(Self::sysctl_failed("buffer fill"));
        }

        Ok(len)
    }
}

/// Return the number of command-line arguments.
///
/// # Safety
///
/// No preconditions.
#[expect(
    clippy::cast_possible_truncation,
    clippy::cast_possible_wrap,
    reason = "Argument count is bounded by OS limits, always fits in i32"
)]
#[no_mangle]
pub unsafe extern "C" fn hew_args_count() -> i32 {
    read_process_args().len() as i32
}

/// Get the command-line argument at `index`.
///
/// Build-time generators see `hew generate` at index zero, independent of
/// their temporary executable path. All supplied arguments retain their indices.
///
/// Returns an owned managed string, or null if the
/// index is out of bounds. The caller must free the result with `hew_string_drop`.
///
/// # Safety
///
/// No preconditions beyond a valid `i32`.
#[no_mangle]
pub unsafe extern "C" fn hew_args_get(index: i32) -> *mut HewString {
    if index < 0 {
        return std::ptr::null_mut();
    }
    let args = read_process_args();
    #[expect(clippy::cast_sign_loss, reason = "guarded by index >= 0")]
    let idx = index as usize;
    if idx >= args.len() {
        return std::ptr::null_mut();
    }
    if idx == 0 && crate::generator::enabled() {
        return string_from_str("hew generate");
    }
    string_from_str(&args[idx])
}

// ---------------------------------------------------------------------------
// Process / system info
// ---------------------------------------------------------------------------

/// Return the current working directory as an owned managed string.
/// Returns null on failure and records the error on the stream error channel.
///
/// # Safety
///
/// No preconditions. The returned pointer must be freed with `hew_string_drop`.
#[no_mangle]
pub unsafe extern "C" fn hew_cwd() -> *mut HewString {
    let cwd = match std::env::current_dir() {
        Ok(cwd) => cwd,
        Err(error) => {
            crate::file_io::set_file_io_error("hew_cwd", &error);
            return std::ptr::null_mut();
        }
    };
    let Some(s) = cwd.to_str() else {
        crate::file_io::set_file_io_errno(
            "hew_cwd",
            "current working directory is not valid UTF-8",
            libc::EILSEQ,
        );
        return std::ptr::null_mut();
    };
    crate::file_io::clear_file_io_error();
    string_from_str(s)
}

/// Return the temporary directory name as an owned managed string.
/// On WASI a name alone confers no access to the host filesystem.
///
/// # Safety
///
/// No preconditions. The returned pointer must be freed with `hew_string_drop`.
#[no_mangle]
pub unsafe extern "C" fn hew_temp_dir() -> *mut HewString {
    crate::generator::refuse("use environment variables");
    ENV_LOCK.read_access(|()| {
        // Rust's WASI temp_dir panics. Use the guest environment, just as
        // hew_home_dir does, and the conventional guest name when unset.
        #[cfg(target_arch = "wasm32")]
        let tmp = std::env::var("TMPDIR")
            .ok()
            .filter(|value| !value.is_empty())
            .unwrap_or_else(|| "/tmp".to_owned());
        #[cfg(not(target_arch = "wasm32"))]
        let tmp = std::env::temp_dir().to_string_lossy().into_owned();
        // Keep the separator on a filesystem root, including a drive root.
        let path = std::path::Path::new(&tmp);
        let name = if path.has_root() && path.parent().is_none() {
            &tmp
        } else {
            tmp.trim_end_matches(std::path::is_separator)
        };
        string_from_str(name)
    })
}

/// Return the home directory as an owned managed string.
/// Returns null if unavailable.
///
/// # Safety
///
/// No preconditions. The returned pointer must be freed with `hew_string_drop`.
#[no_mangle]
pub unsafe extern "C" fn hew_home_dir() -> *mut HewString {
    crate::generator::refuse("use environment variables");
    // SAFETY: ENV_LOCK synchronizes access to the process-global environ array.
    ENV_LOCK.read_access(|()| {
        match std::env::var("HOME").or_else(|_| std::env::var("USERPROFILE")) {
            Ok(home) => string_from_str(&home),
            Err(_) => std::ptr::null_mut(),
        }
    })
}

/// Return the system hostname as an owned managed string.
/// Returns null on failure and records the error on the stream error channel.
///
/// # Safety
///
/// No preconditions. The returned pointer must be freed with `hew_string_drop`.
#[cfg(not(target_arch = "wasm32"))]
#[no_mangle]
pub unsafe extern "C" fn hew_hostname() -> *mut HewString {
    crate::generator::refuse("read the host name");
    #[cfg(unix)]
    {
        let mut buf = [0u8; 256];
        // SAFETY: gethostname with a valid buffer and size is always safe.
        let rc = unsafe { libc::gethostname(buf.as_mut_ptr().cast::<c_char>(), buf.len()) };
        if rc != 0 {
            let error = std::io::Error::last_os_error();
            crate::file_io::set_file_io_error("hew_hostname", &error);
            return std::ptr::null_mut();
        }
        buf[buf.len() - 1] = 0;
        // SAFETY: buf is NUL-terminated after gethostname success.
        let cstr = unsafe { CStr::from_ptr(buf.as_ptr().cast::<c_char>()) };
        let Ok(s) = cstr.to_str() else {
            crate::file_io::set_file_io_errno(
                "hew_hostname",
                "hostname is not valid UTF-8",
                libc::EILSEQ,
            );
            return std::ptr::null_mut();
        };
        crate::file_io::clear_file_io_error();
        string_from_str(s)
    }
    #[cfg(windows)]
    {
        // Use COMPUTERNAME environment variable (always set on Windows).
        // SAFETY: ENV_LOCK synchronizes access to the process-global environ array.
        ENV_LOCK.read_access(|()| {
            let Ok(name) = std::env::var("COMPUTERNAME") else {
                crate::stream_error::set_last_error_with_errno_and_kind(
                    "hew_hostname: COMPUTERNAME environment variable is not set".to_owned(),
                    0,
                    crate::stream_error::IO_ERROR_KIND_NOT_FOUND,
                );
                return std::ptr::null_mut();
            };
            crate::file_io::clear_file_io_error();
            string_from_str(&name)
        })
    }
    #[cfg(not(any(unix, windows)))]
    {
        crate::stream_error::set_last_error_with_errno_and_kind(
            "hew_hostname: unsupported on this platform".to_owned(),
            0,
            crate::stream_error::IO_ERROR_KIND_UNSUPPORTED,
        );
        std::ptr::null_mut()
    }
}

/// Return the current process ID.
///
/// # Safety
///
/// No preconditions.
#[cfg(not(target_arch = "wasm32"))]
#[no_mangle]
pub unsafe extern "C" fn hew_pid() -> i32 {
    crate::generator::refuse("read its process id");
    std::process::id().cast_signed()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_string::ManagedString;
    use hew_cabi::string::string_release;

    #[test]
    fn managed_env_values_preserve_empty_and_reject_nul() {
        let key = ManagedString::new(format!("HEW_MANAGED_ENV_{}", std::process::id()));
        let value = ManagedString::new("é\0discarded");
        let bad_key = ManagedString::new("HEW_MANAGED\0ENV");
        // SAFETY: all arguments are live managed values; null is canonical empty.
        unsafe {
            assert_eq!(hew_env_set(key.as_ptr(), std::ptr::null()), 0);
            assert_eq!(hew_env_has(key.as_ptr()), 1);
            assert_eq!(read_and_free(hew_env_get(key.as_ptr())), "");
            assert_eq!(hew_env_set(key.as_ptr(), value.as_ptr()), -2);
            assert_eq!(hew_env_set(bad_key.as_ptr(), value.as_ptr()), -1);
            assert_eq!(hew_env_remove(bad_key.as_ptr()), -1);
            assert_eq!(hew_env_has(bad_key.as_ptr()), 0);
            assert!(hew_env_get(bad_key.as_ptr()).is_null());
            assert_eq!(hew_env_remove(key.as_ptr()), 0);
        }
    }
    use std::io;
    use std::sync::{Arc, Mutex, PoisonError};

    #[derive(Clone, Default)]
    struct TestLogBuffer {
        bytes: Arc<Mutex<Vec<u8>>>,
    }

    impl TestLogBuffer {
        fn contents(&self) -> String {
            let bytes = self.bytes.lock().unwrap_or_else(PoisonError::into_inner);
            String::from_utf8_lossy(&bytes).into_owned()
        }
    }

    struct TestLogWriter {
        bytes: Arc<Mutex<Vec<u8>>>,
    }

    impl io::Write for TestLogWriter {
        fn write(&mut self, buf: &[u8]) -> io::Result<usize> {
            self.bytes
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .extend_from_slice(buf);
            Ok(buf.len())
        }

        fn flush(&mut self) -> io::Result<()> {
            Ok(())
        }
    }

    impl<'a> tracing_subscriber::fmt::MakeWriter<'a> for TestLogBuffer {
        type Writer = TestLogWriter;

        fn make_writer(&'a self) -> Self::Writer {
            TestLogWriter {
                bytes: Arc::clone(&self.bytes),
            }
        }
    }

    #[derive(Clone)]
    struct FakeFreeBsdArgvReader {
        query_len: Result<usize, FreeBsdArgvError>,
        fill_buffer: Result<(usize, Vec<u8>), FreeBsdArgvError>,
    }

    impl FakeFreeBsdArgvReader {
        fn success(args: &[&str]) -> Self {
            let mut payload = Vec::new();
            for arg in args {
                payload.extend_from_slice(arg.as_bytes());
                payload.push(0);
            }
            let len = payload.len();
            Self {
                query_len: Ok(len),
                fill_buffer: Ok((len, payload)),
            }
        }

        fn query_failure(errno: i32) -> Self {
            Self {
                query_len: Err(FreeBsdArgvError::SysctlFailed {
                    phase: "size query",
                    errno,
                    message: std::io::Error::from_raw_os_error(errno).to_string(),
                }),
                fill_buffer: Ok((0, Vec::new())),
            }
        }

        fn truncated(expected: usize, actual: usize) -> Self {
            Self {
                query_len: Ok(expected),
                fill_buffer: Ok((actual, vec![0; expected])),
            }
        }
    }

    impl FreeBsdArgvReader for FakeFreeBsdArgvReader {
        fn query_len(&self) -> Result<usize, FreeBsdArgvError> {
            self.query_len.clone()
        }

        fn fill_buffer(&self, buffer: &mut [u8]) -> Result<usize, FreeBsdArgvError> {
            match &self.fill_buffer {
                Ok((actual, payload)) => {
                    let copy_len = payload.len().min(buffer.len());
                    buffer[..copy_len].copy_from_slice(&payload[..copy_len]);
                    Ok(*actual)
                }
                Err(err) => Err(err.clone()),
            }
        }
    }

    fn last_error_string() -> Option<String> {
        let ptr = crate::hew_last_error();
        if ptr.is_null() {
            return None;
        }
        Some(
            // SAFETY: `hew_last_error` returns a NUL-terminated pointer valid until
            // the next error update on this thread.
            unsafe { CStr::from_ptr(ptr) }
                .to_string_lossy()
                .into_owned(),
        )
    }

    /// Helper to read a managed string and free it.
    ///
    /// # Safety
    ///
    /// `ptr` must be a live managed string, including canonical null/empty.
    unsafe fn read_and_free(ptr: *mut HewString) -> String {
        // SAFETY: ptr is a live managed result, including canonical empty.
        let s = unsafe { string_as_str(ptr) }.to_owned();
        // SAFETY: ptr was allocated by string_from_str (env string).
        unsafe { string_release(ptr) };
        s
    }

    #[test]
    fn test_env_set_get_has_roundtrip() {
        let unique_key = format!("HEW_TEST_ENV_VAR_{}", std::process::id());
        let key = ManagedString::new(unique_key);
        let val = ManagedString::new("hello_hew");

        // SAFETY: both pointers are live managed strings.
        unsafe {
            // Should not exist yet.
            assert_eq!(hew_env_has(key.as_ptr()), 0);
            assert!(hew_env_get(key.as_ptr()).is_null());

            assert_eq!(hew_env_set(key.as_ptr(), val.as_ptr()), 0);
            assert_eq!(hew_env_has(key.as_ptr()), 1);

            let got = hew_env_get(key.as_ptr());
            let text = read_and_free(got);
            assert_eq!(text, "hello_hew");

            assert_eq!(hew_env_remove(key.as_ptr()), 0);
            assert_eq!(hew_env_has(key.as_ptr()), 0);
        }
    }

    #[test]
    fn test_env_set_and_remove_reject_invalid_keys() {
        let empty = ManagedString::new("");
        let equals = ManagedString::new("HEW=INVALID");
        let value = ManagedString::new("value");

        // SAFETY: all strings are live managed strings.
        unsafe {
            assert_eq!(hew_env_set(empty.as_ptr(), value.as_ptr()), -1);
            assert_eq!(hew_env_set(equals.as_ptr(), value.as_ptr()), -1);
            assert_eq!(hew_env_remove(empty.as_ptr()), -1);
            assert_eq!(hew_env_remove(equals.as_ptr()), -1);
        }
    }

    #[test]
    fn test_env_get_null_and_missing() {
        // SAFETY: null is explicitly handled.
        assert!(unsafe { hew_env_get(std::ptr::null()) }.is_null());

        let missing = ManagedString::new("HEW_DEFINITELY_NOT_SET_XYZ_123");
        // SAFETY: missing.as_ptr() is a live managed string.
        assert!(unsafe { hew_env_get(missing.as_ptr()) }.is_null());
    }

    #[test]
    fn test_args_count() {
        // SAFETY: no preconditions.
        let count = unsafe { hew_args_count() };
        // There is always at least the program name.
        assert!(count >= 1);
    }

    #[test]
    fn test_args_get_out_of_bounds() {
        // SAFETY: no preconditions.
        assert!(unsafe { hew_args_get(-1) }.is_null());
        // SAFETY: no preconditions; out-of-bounds index returns null.
        assert!(unsafe { hew_args_get(9999) }.is_null());
    }

    #[test]
    fn test_cwd_returns_nonempty() {
        // SAFETY: no preconditions.
        let ptr = unsafe { hew_cwd() };
        // SAFETY: cwd should succeed in test environment.
        let text = unsafe { read_and_free(ptr) };
        assert!(!text.is_empty());
    }

    #[test]
    fn test_hostname_returns_nonempty() {
        // SAFETY: no preconditions.
        let ptr = unsafe { hew_hostname() };
        // SAFETY: hostname should succeed in test environment.
        let text = unsafe { read_and_free(ptr) };
        assert!(!text.is_empty());
    }

    #[test]
    fn test_pid_is_positive() {
        // SAFETY: no preconditions.
        let pid = unsafe { hew_pid() };
        assert!(pid > 0);
    }

    #[test]
    fn test_injected_freebsd_sysctl_happy_path_parses_args() {
        let args = freebsd_args_with(&FakeFreeBsdArgvReader::success(&[
            "hew",
            "--flag",
            "spaced arg",
        ]))
        .expect("fake sysctl should succeed");
        assert_eq!(args, vec!["hew", "--flag", "spaced arg"]);
    }

    /// An empty argument is an ordinary argument; only the buffer's own
    /// trailing terminator is not one.
    #[test]
    fn test_injected_freebsd_sysctl_keeps_empty_arguments() {
        let args = freebsd_args_with(&FakeFreeBsdArgvReader::success(&[
            "hew", "", "child", "", "hello", "",
        ]))
        .expect("fake sysctl should succeed");
        assert_eq!(args, vec!["hew", "", "child", "", "hello", ""]);
    }

    #[cfg(target_os = "freebsd")]
    #[test]
    fn test_freebsd_sysctl_happy_path_matches_std_env_args() {
        crate::hew_clear_error();
        let args = freebsd_args().expect("real freebsd sysctl should read argv");
        assert_eq!(args, std::env::args().collect::<Vec<_>>());
        assert!(crate::hew_last_error().is_null());
    }

    #[test]
    fn test_injected_freebsd_sysctl_truncation_surfaces_error() {
        let err = freebsd_args_with(&FakeFreeBsdArgvReader::truncated(4, 8))
            .expect_err("oversized sysctl result should be rejected");
        assert_eq!(
            err,
            FreeBsdArgvError::TruncatedBuffer {
                expected: 4,
                actual: 8,
            }
        );
    }

    #[test]
    fn test_injected_freebsd_sysctl_failure_falls_back_and_warns_once() {
        crate::hew_clear_error();
        reset_freebsd_argv_warning_for_tests();

        let logs = TestLogBuffer::default();
        let subscriber = tracing_subscriber::fmt()
            .with_ansi(false)
            .without_time()
            .with_target(false)
            .with_writer(logs.clone())
            .finish();
        let fallback = vec!["hew".to_owned(), "--fallback".to_owned()];
        let reader = FakeFreeBsdArgvReader::query_failure(libc::ENOMEM);

        tracing::subscriber::with_default(subscriber, || {
            let first = read_process_args_with_freebsd(&reader, || fallback.clone());
            let second = read_process_args_with_freebsd(&reader, || fallback.clone());
            assert_eq!(first, fallback);
            assert_eq!(second, fallback);
        });

        let last_error =
            last_error_string().expect("freebsd sysctl failure should populate hew_last_error");
        assert!(
            last_error.contains("freebsd argv sysctl size query failed"),
            "unexpected last error: {last_error}"
        );
        let log_output = logs.contents();
        assert_eq!(
            log_output
                .matches("freebsd argv sysctl failed; falling back to std::env::args()")
                .count(),
            1,
            "fallback warning should be logged once, saw logs:\n{log_output}"
        );

        crate::hew_clear_error();
        reset_freebsd_argv_warning_for_tests();
    }

    #[test]
    fn test_temp_dir_returns_nonempty() {
        // SAFETY: hew_temp_dir returns a managed string; no preconditions.
        let ptr = unsafe { hew_temp_dir() };
        // SAFETY: ptr is a live managed string.
        let text = unsafe { read_and_free(ptr) };
        assert!(!text.is_empty());
        let path = std::path::Path::new(&text);
        assert!(path.parent().is_none() || !text.ends_with(std::path::is_separator));
    }

    #[test]
    fn test_env_concurrent_access_stress() {
        use std::sync::{Arc, Barrier};
        use std::thread;

        const NUM_WRITER_THREADS: usize = 4;
        const NUM_READER_THREADS: usize = 4;
        const ITERATIONS_PER_THREAD: usize = 100;

        // Unique test key to avoid conflicts with other tests.
        let test_key_base = format!("HEW_STRESS_TEST_{}", std::process::id());
        let key_string = Arc::new(ManagedString::new(test_key_base));

        // Barrier to synchronize all threads starting at the same time.
        let barrier = Arc::new(Barrier::new(NUM_WRITER_THREADS + NUM_READER_THREADS));

        let mut handles = Vec::new();

        for i in 0..NUM_WRITER_THREADS {
            let key = Arc::clone(&key_string);
            let barrier = Arc::clone(&barrier);
            let handle = thread::spawn(move || {
                barrier.wait();
                for j in 0..ITERATIONS_PER_THREAD {
                    let value = format!("writer{i}_{j}");
                    let value_string = ManagedString::new(value);
                    // SAFETY: Both pointers are live managed strings.
                    unsafe {
                        hew_env_set(key.as_ptr(), value_string.as_ptr());
                    }
                    // Occasionally remove the variable to test write/write contention.
                    if j % 10 == 0 {
                        // SAFETY: key is a live managed string.
                        unsafe {
                            hew_env_remove(key.as_ptr());
                        }
                    }
                }
            });
            handles.push(handle);
        }

        for _i in 0..NUM_READER_THREADS {
            let key = Arc::clone(&key_string);
            let barrier = Arc::clone(&barrier);
            let handle = thread::spawn(move || {
                barrier.wait();
                for _j in 0..ITERATIONS_PER_THREAD {
                    // SAFETY: key is a live managed string.
                    let has_var = unsafe { hew_env_has(key.as_ptr()) };
                    if has_var == 1 {
                        // SAFETY: key is a live managed string.
                        let ptr = unsafe { hew_env_get(key.as_ptr()) };
                        if !ptr.is_null() {
                            // SAFETY: ptr is a live managed string.
                            unsafe {
                                string_release(ptr);
                            }
                        }
                    }
                }
            });
            handles.push(handle);
        }

        for handle in handles {
            handle.join().expect("Thread panicked");
        }

        // Clean up: remove the test variable if it exists.
        // SAFETY: key is a live managed string.
        unsafe {
            hew_env_remove(key_string.as_ptr());
        }

        // If we reach here without panicking, the stress test passed.
    }

    /// `hew_temp_dir` must acquire `ENV_LOCK` so it doesn't race with
    /// concurrent `hew_env_set` calls that modify TMPDIR/TMP.
    #[test]
    fn temp_dir_concurrent_with_env_set() {
        use std::sync::{Arc, Barrier};
        use std::thread;

        const THREADS: usize = 4;
        const ITERS: usize = 200;

        let key = ManagedString::new("TMPDIR");

        // Toggle TMPDIR only between real, always-present directories.
        //
        // WHY: this test mutates the process-wide TMPDIR env var, which
        // `std::env::temp_dir()` reads. Under the parallel test runner a
        // sibling test that calls `tempdir()` resolves its base directory from
        // whatever value TMPDIR holds at that instant. The previous version
        // toggled TMPDIR to `/tmp/hew_test_{i}` — paths that this test never
        // creates — so a sibling could observe TMPDIR pointing at a
        // non-existent directory and its `tempdir()` failed `NotFound`
        // (the cross-test flake reported in the nightly ASan job). Toggling
        // only between two directories that always exist keeps the concurrency
        // stress on `hew_temp_dir`/`ENV_LOCK` (the actual unit under test)
        // while never exposing a sibling to an unresolvable base. Both are
        // system temp roots on every supported platform.
        let real_tmp = std::env::temp_dir();
        let alt_tmp = real_tmp.join("hew_env_test_stable");
        std::fs::create_dir_all(&alt_tmp).expect("alt temp root must be creatable");
        let val_a = ManagedString::new(real_tmp.to_string_lossy());
        let val_b = ManagedString::new(alt_tmp.to_string_lossy());

        // Snapshot original TMPDIR so we can restore it.
        // SAFETY: key is a live managed string.
        let orig_ptr = unsafe { hew_env_get(key.as_ptr()) };
        let orig_value: Option<ManagedString> = if orig_ptr.is_null() {
            None
        } else {
            // SAFETY: orig_ptr is a live managed string.
            let s = ManagedString::new(unsafe { string_as_str(orig_ptr) });
            // SAFETY: orig_ptr was allocated by string_from_str.
            unsafe { string_release(orig_ptr) };
            Some(s)
        };

        let barrier = Arc::new(Barrier::new(THREADS * 2));
        let mut handles = Vec::new();

        // Writer threads toggle TMPDIR between two always-present directories.
        for _ in 0..THREADS {
            let key = key.clone();
            let val_a = val_a.clone();
            let val_b = val_b.clone();
            let b = Arc::clone(&barrier);
            handles.push(thread::spawn(move || {
                b.wait();
                for j in 0..ITERS {
                    let val = if j % 2 == 0 { &val_a } else { &val_b };
                    // SAFETY: both pointers are live managed strings.
                    unsafe { hew_env_set(key.as_ptr(), val.as_ptr()) };
                }
            }));
        }

        // Reader threads call hew_temp_dir concurrently.
        for _ in 0..THREADS {
            let b = Arc::clone(&barrier);
            handles.push(thread::spawn(move || {
                b.wait();
                for _ in 0..ITERS {
                    // SAFETY: no preconditions for hew_temp_dir.
                    let ptr = unsafe { hew_temp_dir() };
                    assert!(!ptr.is_null());
                    // SAFETY: ptr was allocated by string_from_str.
                    unsafe { string_release(ptr) };
                }
            }));
        }

        for h in handles {
            h.join().expect("thread panicked — possible data race");
        }

        match orig_value {
            // SAFETY: both key and val are live managed strings.
            Some(val) => unsafe {
                hew_env_set(key.as_ptr(), val.as_ptr());
            },
            // SAFETY: key is a live managed string.
            None => unsafe {
                hew_env_remove(key.as_ptr());
            },
        }
    }
}
