//! Hew runtime: `path` module — filesystem metadata and glob expansion.
//!
//! Provides the C ABI symbols called from `std/path.hew`:
//!
//! - `hew_path_is_file`   — test whether a path is a regular file
//! - `hew_path_is_dir`    — test whether a path is a directory
//! - `hew_path_absolute`  — resolve a path to an absolute form
//! - `hew_path_separator` — native separator for Hew lexical path helpers
//! - `hew_glob`           — expand a glob pattern
//! - `hew_glob_is_valid`  — whether the expansion completed without error
//! - `hew_glob_error`     — the expansion failure detail, when there is one
//! - `hew_glob_count`     — number of matched paths in a `HewGlobResult`
//! - `hew_glob_get`       — retrieve a matched path by index
//! - `hew_glob_free`      — release a `HewGlobResult`
//!
//! The metadata helpers fail-closed (null / false / 0) rather than propagating
//! I/O errors, consistent with the existing `hew_path_exists` contract in
//! `file_io.rs`. Unix uses POSIX `glob(3)`. Windows and WASI walk the
//! filesystem through Rust, respecting the host’s directory grants. An
//! expansion that aborts (an unreadable directory, an allocation failure, or a
//! platform with no implementation) records the failure on the result instead
//! of returning zero matches, so a caller can tell "nothing matched" apart from
//! "the walk never completed".

use hew_cabi::string::{string_as_str, string_from_str, HewString};
use std::ffi::CStr;

/// Return the native path separator as an owned managed string.
///
/// The caller owns the result and releases it with `hew_string_drop`.
#[no_mangle]
pub extern "C" fn hew_path_separator() -> *mut HewString {
    string_from_str(std::path::MAIN_SEPARATOR_STR)
}

// ── Simple filesystem-metadata helpers ──────────────────────────────────────

/// Test whether `path` refers to a regular file.
///
/// Returns `1` if the path names a regular file, `0` otherwise (including on
/// empty input, interior NUL, I/O error, or any other failure).
///
/// # Safety
///
/// `path` must be a live managed string (or null).
#[no_mangle]
pub unsafe extern "C" fn hew_path_is_file(path: *const HewString) -> i32 {
    // SAFETY: the caller lends the managed path for this call.
    let Some(path) = (unsafe {
        crate::file_io::file_path(path, "hew_path_is_file", crate::generator::Access::Read)
    }) else {
        return 0;
    };
    i32::from(path.is_file())
}

/// Test whether `path` refers to a directory.
///
/// Returns `1` if the path names a directory, `0` otherwise (including on
/// empty input, interior NUL, I/O error, or any other failure).
///
/// # Safety
///
/// `path` must be a live managed string (or null).
#[no_mangle]
pub unsafe extern "C" fn hew_path_is_dir(path: *const HewString) -> i32 {
    // SAFETY: the caller lends the managed path for this call.
    let Some(path) = (unsafe {
        crate::file_io::file_path(path, "hew_path_is_dir", crate::generator::Access::Read)
    }) else {
        return 0;
    };
    i32::from(path.is_dir())
}

/// Return the absolute form of `path`.
///
/// Resolves the path against the process working directory using
/// [`std::path::absolute`]. Under generator confinement, relative paths are
/// rejected so host `cwd` cannot leak, and absolute paths are checked against
/// the generator read policy without exposing the internal staging path.
/// Returns an owned managed string that the caller must release with
/// `hew_string_drop`.
///
/// Returns null on empty input, interior NUL, policy denial, or resolution
/// failure.
///
/// # Safety
///
/// `path` must be a live managed string (or null).
///
/// # Ownership
///
/// The caller owns the returned pointer and must free it with `hew_string_drop`.
#[no_mangle]
pub unsafe extern "C" fn hew_path_absolute(path: *const HewString) -> *mut HewString {
    if path.is_null() {
        return std::ptr::null_mut();
    }
    // SAFETY: caller guarantees `path` is a live managed string.
    let rust_path = unsafe { string_as_str(path) };
    if rust_path.is_empty() || rust_path.contains('\0') {
        return std::ptr::null_mut();
    }
    if crate::generator::enabled() {
        // Confined generators must not observe host cwd, probe undeclared
        // paths, or observe the remapped staging root.
        if !std::path::Path::new(rust_path).is_absolute() {
            crate::file_io::set_file_io_error(
                "hew_path_absolute",
                &std::io::Error::new(
                    std::io::ErrorKind::PermissionDenied,
                    "generators cannot resolve relative paths against host cwd",
                ),
            );
            return std::ptr::null_mut();
        }
        // SAFETY: the caller lends the managed path for this call.
        if unsafe {
            crate::file_io::file_path(path, "hew_path_absolute", crate::generator::Access::Read)
        }
        .is_none()
        {
            return std::ptr::null_mut();
        }
    }
    let Ok(abs) = std::path::absolute(rust_path) else {
        return std::ptr::null_mut();
    };
    let Some(abs_str) = abs.to_str() else {
        return std::ptr::null_mut();
    };
    crate::file_io::clear_file_io_error();
    string_from_str(abs_str)
}

// ── Glob expansion ───────────────────────────────────────────────────────────

/// Heap-owned result of a glob expansion.
///
/// Opaque to the Hew compiler — always manipulated through the
/// Structured glob error kind tags returned by [`hew_glob_error_kind`].
/// Keep these values aligned with the `GLOB_ERR_*` constants in `std/path.hew`.
pub const GLOB_ERR_OK: i32 = 0;
/// The glob pattern was syntactically invalid or contained an illegal byte.
pub const GLOB_ERR_INVALID_PATTERN: i32 = 1;
/// An I/O error aborted directory traversal while expanding the pattern.
pub const GLOB_ERR_IO: i32 = 2;
/// Glob expansion is not supported in the current execution context.
pub const GLOB_ERR_UNSUPPORTED: i32 = 3;

/// `hew_glob_*` C ABI.
#[derive(Debug)]
pub struct HewGlobResult {
    /// The matched paths, each an owned UTF-8 string.
    matches: Vec<String>,
    /// `Some(detail)` when the expansion did not complete.  A failed
    /// expansion has no meaningful match list.
    error: Option<String>,
    /// Structured error tag (`GLOB_ERR_*`) set directly from `GlobFailure`.
    error_kind: i32,
}

/// Classification of a glob expansion failure.
#[derive(Debug)]
enum GlobFailure {
    InvalidPattern(String),
    Io(String),
    Unsupported(String),
}

/// Expand a glob pattern and return the matches, or the failure detail.
type GlobExpansion = Result<Vec<String>, GlobFailure>;

/// Expand `pattern` using POSIX `glob(3)` and return a `HewGlobResult`.
///
/// The returned pointer is heap-allocated and must be freed by calling
/// `hew_glob_free`.  Returns a non-null pointer even when there are zero
/// matches — the caller uses `hew_glob_count` to check.  A pattern whose
/// expansion aborted produces a result that reports `hew_glob_is_valid` as
/// false, which is distinct from a completed expansion with zero matches.
///
/// Returns null only on allocation failure.
///
/// # Safety
///
/// `pattern` must be a live managed string (or null).
///
/// # Ownership
///
/// The caller owns the returned pointer and must release it with `hew_glob_free`.
#[no_mangle]
pub unsafe extern "C" fn hew_glob(pattern: *const HewString) -> *mut HewGlobResult {
    let expansion = if pattern.is_null() {
        Err(GlobFailure::InvalidPattern(
            "hew_glob: pattern is null".to_owned(),
        ))
    } else if crate::generator::enabled() {
        // A glob can enumerate names outside a generator's declared inputs.
        Err(GlobFailure::Unsupported(
            "hew_glob: generators cannot expand path patterns".to_owned(),
        ))
    } else {
        // SAFETY: the caller guarantees a live managed string.
        unsafe { hew_cabi::string::string_to_cstring(pattern) }
            .map_err(|_| {
                GlobFailure::InvalidPattern("hew_glob: pattern contains interior NUL".to_owned())
            })
            .and_then(|pattern| glob_expand(&pattern))
    };

    match expansion {
        Ok(matches) => {
            crate::file_io::clear_file_io_error();
            Box::into_raw(Box::new(HewGlobResult {
                matches,
                error: None,
                error_kind: GLOB_ERR_OK,
            }))
        }
        Err(failure) => {
            let (detail, error_kind, errno, stream_kind) = match failure {
                GlobFailure::InvalidPattern(detail) => (
                    detail,
                    GLOB_ERR_INVALID_PATTERN,
                    libc::EINVAL,
                    crate::stream_error::IO_ERROR_KIND_UNCLASSIFIED,
                ),
                GlobFailure::Io(detail) => (
                    detail,
                    GLOB_ERR_IO,
                    libc::EIO,
                    crate::stream_error::IO_ERROR_KIND_UNCLASSIFIED,
                ),
                GlobFailure::Unsupported(detail) => (
                    detail,
                    GLOB_ERR_UNSUPPORTED,
                    0,
                    crate::stream_error::IO_ERROR_KIND_UNSUPPORTED,
                ),
            };
            crate::set_last_error(detail.clone());
            crate::stream_error::set_last_error_with_errno_and_kind(
                detail.clone(),
                errno,
                stream_kind,
            );
            Box::into_raw(Box::new(HewGlobResult {
                matches: vec![],
                error: Some(detail),
                error_kind,
            }))
        }
    }
}

/// Perform the glob expansion and return the matched strings.
///
/// Unix uses `libc::glob`. Windows, WASI and Android, whose older releases have
/// no `glob(3)`, use the `glob` crate.
fn glob_expand(pattern: &CStr) -> GlobExpansion {
    #[cfg(all(target_family = "unix", not(target_os = "android")))]
    {
        glob_expand_unix(pattern)
    }
    #[cfg(any(not(target_family = "unix"), target_os = "android"))]
    {
        glob_expand_portable(pattern)
    }
}

/// Build the `Io` failure reported when a matched glob entry cannot be
/// represented as UTF-8.
fn non_utf8_glob_error(pattern_text: &str) -> GlobFailure {
    GlobFailure::Io(format!(
        "hew_glob: expansion of '{pattern_text}' matched a non-UTF-8 path"
    ))
}

/// Expand `pattern` using the `glob` crate: results are the matched paths in
/// sorted order, and an entry that cannot be read (rather than simply not
/// matching) aborts the whole expansion. Note that `glob` 0.3 filters non-UTF-8
/// directory entries internally before yielding `PathBuf` items; if a yielded
/// path still cannot convert to UTF-8, fail closed with [`non_utf8_glob_error`].
#[cfg(any(not(target_family = "unix"), target_os = "android"))]
fn glob_expand_portable(pattern: &CStr) -> GlobExpansion {
    let pattern_text = pattern.to_string_lossy();

    // A pattern with no glob metacharacters is a literal path. POSIX
    // `glob(3)` returns that path unchanged (with a check for existence),
    // rather than re-deriving it by walking the filesystem, so its separators
    // and case are exactly the caller's. The `glob` crate instead reconstructs
    // matches component-by-component from a directory walk, which normalizes
    // separators to the OS-native `\` and can't reproduce a caller's own
    // mixed-separator literal (e.g. `path.join`'s `/`-joined temp path).
    // Match the POSIX contract exactly for the literal case instead of
    // reporting a spuriously different string back.
    if !pattern_text.contains(['*', '?', '[']) {
        return Ok(if std::path::Path::new(pattern_text.as_ref()).exists() {
            vec![pattern_text.into_owned()]
        } else {
            Vec::new()
        });
    }

    let paths = match glob::glob(&pattern_text) {
        Ok(paths) => paths,
        Err(err) => {
            return Err(GlobFailure::InvalidPattern(format!(
                "hew_glob: expansion of '{pattern_text}' failed: invalid pattern: {err}"
            )));
        }
    };

    let mut results: Vec<String> = Vec::new();
    for entry in paths {
        match entry {
            Ok(path) => match path.to_str() {
                Some(s) => results.push(s.replace(std::path::MAIN_SEPARATOR, "/")),
                None => return Err(non_utf8_glob_error(&pattern_text)),
            },
            Err(err) => {
                return Err(GlobFailure::Io(format!(
                    "hew_glob: expansion of '{pattern_text}' aborted: {err}"
                )));
            }
        }
    }
    Ok(results)
}

/// Decode one POSIX `glob(3)` result entry, failing closed with
/// [`GlobFailure::Io`] on non-UTF-8 bytes instead of silently dropping it.
#[cfg(all(target_family = "unix", not(target_os = "android")))]
fn decode_unix_glob_entry(entry: &CStr, pattern_text: &str) -> Result<String, GlobFailure> {
    entry
        .to_str()
        .map(str::to_owned)
        .map_err(|_| non_utf8_glob_error(pattern_text))
}

#[cfg(all(target_family = "unix", not(target_os = "android")))]
fn glob_expand_unix(pattern: &CStr) -> GlobExpansion {
    use libc::{glob as libc_glob, glob_t, globfree, GLOB_ABORTED, GLOB_ERR, GLOB_NOMATCH};

    let mut g: glob_t;
    // SAFETY: `glob_t` is a C struct; zeroing it is the correct initialization
    // before passing it to `glob(3)`.
    g = unsafe { std::mem::zeroed() };

    // GLOB_ERR  — abort on read errors (directories we cannot open)
    // GLOB_NOCHECK — return the pattern unchanged if there are no matches,
    //                rather than reporting GLOB_NOMATCH.
    //
    // We ignore GLOB_NOCHECK here: we interpret GLOB_NOMATCH as "zero results"
    // which is the least-surprise behaviour for a Hew stdlib glob call.
    let flags = GLOB_ERR;

    // SAFETY: `g` is a zeroed `glob_t`; `pattern.as_ptr()` is a valid C string
    // for the lifetime of this call; no error callback.
    let rc = unsafe { libc_glob(pattern.as_ptr(), flags, None, &raw mut g) };

    // rc == 0        → success, g.gl_pathc paths in g.gl_pathv
    // rc == GLOB_NOMATCH → the walk completed and matched nothing
    // other          → the walk aborted (unreadable directory, out of memory);
    //                  the partial match list is not a result
    //
    // In all cases we must call globfree before returning.
    let pattern_text = pattern.to_string_lossy();
    let mut results: Vec<String> = Vec::new();
    let mut decode_error: Option<GlobFailure> = None;

    if rc == 0 {
        let count = g.gl_pathc;
        for i in 0..count {
            // SAFETY: gl_pathv[i] is a valid NUL-terminated C string for
            // indices 0..gl_pathc, per POSIX glob(3).
            let entry_ptr = unsafe { *g.gl_pathv.add(i) };
            if entry_ptr.is_null() {
                break;
            }
            // SAFETY: entry_ptr is a valid NUL-terminated C string.
            match decode_unix_glob_entry(unsafe { CStr::from_ptr(entry_ptr) }, &pattern_text) {
                Ok(s) => results.push(s),
                Err(failure) => {
                    decode_error = Some(failure);
                    break;
                }
            }
        }
    }

    // SAFETY: `g` was initialized and (successfully or not) filled by `glob`.
    unsafe { globfree(&raw mut g) };

    if let Some(failure) = decode_error {
        return Err(failure);
    }
    match rc {
        0 => Ok(results),
        GLOB_NOMATCH => Ok(Vec::new()),
        GLOB_ABORTED => Err(GlobFailure::Io(format!(
            "hew_glob: expansion of '{pattern_text}' aborted: a matching directory could not be read"
        ))),
        other => Err(GlobFailure::Io(format!(
            "hew_glob: expansion of '{pattern_text}' failed with glob(3) status {other}"
        ))),
    }
}

/// Report whether the expansion behind `result` completed.
///
/// Returns `false` on null input and on any expansion that aborted, so an
/// empty match list from a completed walk is never confused with a failure.
///
/// # Safety
///
/// `result` must be a pointer returned by [`hew_glob`] that has not yet been
/// freed, or null.
#[no_mangle]
pub unsafe extern "C" fn hew_glob_is_valid(result: *mut HewGlobResult) -> bool {
    if result.is_null() {
        return false;
    }
    // SAFETY: caller guarantees `result` is a live HewGlobResult.
    let r = unsafe { &*result };
    r.error.is_none()
}

/// Return the structured error-kind tag (`GLOB_ERR_*`) recorded on `result`.
///
/// Returns [`GLOB_ERR_OK`] when the expansion completed and [`GLOB_ERR_IO`] on
/// a null handle.
///
/// # Safety
///
/// `result` must be a pointer returned by [`hew_glob`] that has not yet been
/// freed, or null.
#[no_mangle]
pub unsafe extern "C" fn hew_glob_error_kind(result: *mut HewGlobResult) -> i32 {
    if result.is_null() {
        return GLOB_ERR_IO;
    }
    // SAFETY: caller guarantees `result` is a live HewGlobResult.
    unsafe { &*result }.error_kind
}

/// Return the failure detail recorded on `result` as an owned managed
/// string, or an empty string when the expansion completed.
///
/// # Safety
///
/// `result` must be a pointer returned by [`hew_glob`] that has not yet been
/// freed, or null.
///
/// # Ownership
///
/// The returned pointer is a managed owner.  The caller must free it with
/// `hew_string_drop`.
#[no_mangle]
pub unsafe extern "C" fn hew_glob_error(result: *mut HewGlobResult) -> *mut HewString {
    if result.is_null() {
        return string_from_str("hew_glob: result handle is null");
    }
    // SAFETY: caller guarantees `result` is a live HewGlobResult.
    let r = unsafe { &*result };
    match r.error.as_deref() {
        Some(detail) => string_from_str(detail),
        None => string_from_str(""),
    }
}

/// Return the number of paths in `result`.
///
/// Returns 0 on null input.
///
/// # Safety
///
/// `result` must be a pointer returned by [`hew_glob`] that has not yet been
/// freed, or null.
#[no_mangle]
pub unsafe extern "C" fn hew_glob_count(result: *mut HewGlobResult) -> i32 {
    if result.is_null() {
        return 0;
    }
    // SAFETY: caller guarantees `result` is a live HewGlobResult.
    let r = unsafe { &*result };
    i32::try_from(r.matches.len()).unwrap_or(i32::MAX)
}

/// Return the path at `index` from `result` as an owned managed string.
///
/// Returns null on null input or out-of-range index.
///
/// # Safety
///
/// `result` must be a pointer returned by [`hew_glob`] that has not yet been
/// freed, or null.
///
/// # Ownership
///
/// The returned pointer is a managed owner.  The caller must free it with
/// `hew_string_drop`.
#[no_mangle]
pub unsafe extern "C" fn hew_glob_get(result: *mut HewGlobResult, index: i32) -> *mut HewString {
    if result.is_null() || index < 0 {
        return std::ptr::null_mut();
    }
    // SAFETY: caller guarantees `result` is a live HewGlobResult.
    let r = unsafe { &*result };
    // SAFETY: index >= 0 guarded above.
    #[expect(clippy::cast_sign_loss, reason = "index < 0 is guarded above")]
    let idx = index as usize;
    let Some(s) = r.matches.get(idx) else {
        return std::ptr::null_mut();
    };
    string_from_str(s)
}

/// Free a `HewGlobResult` returned by [`hew_glob`].
///
/// Passing null is safe and has no effect.
///
/// # Safety
///
/// `result` must be a pointer returned by [`hew_glob`] that has not yet been
/// freed, or null.  After this call the pointer is invalid.
#[no_mangle]
pub unsafe extern "C" fn hew_glob_free(result: *mut HewGlobResult) {
    if result.is_null() {
        return;
    }
    // SAFETY: `result` was produced by `Box::into_raw(Box::new(...))` in
    // `hew_glob`; we are the sole owner.
    drop(unsafe { Box::from_raw(result) });
}

// ── Tests ────────────────────────────────────────────────────────────────────

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_string::ManagedString;
    use hew_cabi::string::string_release;

    #[test]
    fn managed_paths_reject_nul_before_os_calls() {
        let dir = tempfile::tempdir().unwrap();
        let file = dir.path().join("present.txt");
        std::fs::write(&file, "unchanged").unwrap();
        let file_path = ManagedString::new(format!("{}\0suffix", file.display()));
        let dir_path = ManagedString::new(format!("{}\0suffix", dir.path().display()));
        // SAFETY: the managed inputs remain live through every borrowed call.
        unsafe {
            assert_eq!(hew_path_is_file(file_path.as_ptr()), 0);
            assert_eq!(hew_path_is_dir(dir_path.as_ptr()), 0);
            assert!(hew_path_absolute(file_path.as_ptr()).is_null());
            let glob = hew_glob(file_path.as_ptr());
            assert!(!hew_glob_is_valid(glob));
            let error = hew_glob_error(glob);
            hew_glob_free(glob);
            assert!(string_as_str(error).contains("interior NUL"));
            string_release(error);
        }
        assert_eq!(std::fs::read_to_string(file).unwrap(), "unchanged");
    }
    use std::path::PathBuf;

    fn cpath(p: &std::path::Path) -> ManagedString {
        ManagedString::new(p.to_str().unwrap())
    }

    fn test_dir(name: &str) -> PathBuf {
        tempfile::Builder::new()
            .prefix(&format!("hew_path_{name}_"))
            .tempdir()
            .unwrap()
            .keep()
    }

    // ── hew_path_is_file ────────────────────────────────────────────────

    #[test]
    fn is_file_returns_one_for_regular_file() {
        let dir = test_dir("is_file_yes");
        let f = dir.join("test.txt");
        std::fs::write(&f, "x").unwrap();
        let p = cpath(&f);
        // SAFETY: p is a live managed string.
        assert_eq!(unsafe { hew_path_is_file(p.as_ptr()) }, 1);
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn is_file_returns_zero_for_directory() {
        let dir = test_dir("is_file_dir");
        let p = cpath(&dir);
        // SAFETY: p is a live managed string (directory path).
        assert_eq!(unsafe { hew_path_is_file(p.as_ptr()) }, 0);
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn is_file_returns_zero_for_nonexistent() {
        let p = ManagedString::new("/tmp/hew_path_is_file_ghost_12345");
        // SAFETY: p is a live managed string.
        assert_eq!(unsafe { hew_path_is_file(p.as_ptr()) }, 0);
    }

    #[test]
    fn is_file_returns_zero_for_null() {
        // SAFETY: null is the value under test; the function handles it.
        assert_eq!(unsafe { hew_path_is_file(std::ptr::null()) }, 0);
    }

    // ── hew_path_is_dir ─────────────────────────────────────────────────

    #[test]
    fn is_dir_returns_one_for_directory() {
        let dir = test_dir("is_dir_yes");
        let p = cpath(&dir);
        // SAFETY: p is a live managed string.
        assert_eq!(unsafe { hew_path_is_dir(p.as_ptr()) }, 1);
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn is_dir_returns_zero_for_regular_file() {
        let dir = test_dir("is_dir_file");
        let f = dir.join("test.txt");
        std::fs::write(&f, "x").unwrap();
        let p = cpath(&f);
        // SAFETY: p is a live managed string.
        assert_eq!(unsafe { hew_path_is_dir(p.as_ptr()) }, 0);
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn is_dir_returns_zero_for_nonexistent() {
        let p = ManagedString::new("/tmp/hew_path_is_dir_ghost_12345");
        // SAFETY: p is a live managed string.
        assert_eq!(unsafe { hew_path_is_dir(p.as_ptr()) }, 0);
    }

    #[test]
    fn is_dir_returns_zero_for_null() {
        // SAFETY: null is the value under test; the function handles it.
        assert_eq!(unsafe { hew_path_is_dir(std::ptr::null()) }, 0);
    }

    // ── hew_path_absolute ───────────────────────────────────────────────

    #[test]
    fn absolute_returns_non_null_for_valid_path() {
        let p = ManagedString::new("/tmp");
        // SAFETY: p is a live managed string.
        let ptr = unsafe { hew_path_absolute(p.as_ptr()) };
        assert!(!ptr.is_null());
        // SAFETY: ptr was returned by hew_path_absolute (string_from_str alloc).
        unsafe { string_release(ptr) };
    }

    #[test]
    fn absolute_resolves_dot_to_cwd() {
        let p = ManagedString::new(".");
        // SAFETY: p is a live managed string.
        let ptr = unsafe { hew_path_absolute(p.as_ptr()) };
        assert!(!ptr.is_null());
        // SAFETY: ptr is a live managed string from string_from_str.
        let s = unsafe { string_as_str(ptr) }.to_owned();
        // SAFETY: ptr was returned by hew_path_absolute.
        unsafe { string_release(ptr) };
        // Absoluteness is platform-shaped: POSIX roots at '/', Windows at a
        // drive prefix. Assert via the platform's own notion, not a literal.
        assert!(
            std::path::Path::new(&s).is_absolute(),
            "absolute path must be platform-absolute; got {s}"
        );
    }

    #[test]
    fn absolute_returns_null_for_null_input() {
        // SAFETY: null is the value under test; the function handles it.
        let ptr = unsafe { hew_path_absolute(std::ptr::null()) };
        assert!(ptr.is_null());
    }

    // ── hew_glob_* ──────────────────────────────────────────────────────

    #[cfg(target_family = "unix")]
    #[test]
    fn glob_returns_non_null_for_matching_pattern() {
        let dir = test_dir("glob_match");
        std::fs::write(dir.join("a.txt"), "").unwrap();
        std::fs::write(dir.join("b.txt"), "").unwrap();
        let pattern = format!("{}/*.txt", dir.to_str().unwrap());
        let cp = ManagedString::new(pattern);
        // SAFETY: cp is a live managed string.
        let res = unsafe { hew_glob(cp.as_ptr()) };
        assert!(!res.is_null());
        // SAFETY: res is a live HewGlobResult.
        assert!(unsafe { hew_glob_is_valid(res) });
        // SAFETY: res is a live HewGlobResult.
        let count = unsafe { hew_glob_count(res) };
        assert_eq!(count, 2);
        // SAFETY: res is live; index 0 is valid.
        let p0 = unsafe { hew_glob_get(res, 0) };
        assert!(!p0.is_null());
        // SAFETY: p0 is a live managed string from string_from_str.
        unsafe { string_release(p0) };
        // SAFETY: res is a live HewGlobResult.
        unsafe { hew_glob_free(res) };
        let _ = std::fs::remove_dir_all(&dir);
    }

    /// Read `hew_glob_error` for `res` as an owned Rust string.
    fn glob_error_text(res: *mut HewGlobResult) -> String {
        // SAFETY: res is a live HewGlobResult or null; both are in contract.
        let ptr = unsafe { hew_glob_error(res) };
        // SAFETY: ptr is a live managed string from string_from_str.
        let text = unsafe { string_as_str(ptr) }.to_owned();
        // SAFETY: ptr was returned by hew_glob_error (string_from_str alloc).
        unsafe { string_release(ptr) };
        text
    }

    // Windows glob is implemented via the `glob` crate (glob_expand_portable)
    // and normalizes matched paths to '/' separators, matching the POSIX walk.
    #[cfg(not(target_family = "unix"))]
    #[test]
    fn glob_matches_files_with_forward_slashes() {
        let dir = test_dir("glob_match");
        std::fs::write(dir.join("a.txt"), "").unwrap();
        let pattern = format!("{}/*.txt", dir.to_str().unwrap().replace('\\', "/"));
        let cp = ManagedString::new(pattern);
        // SAFETY: cp is a live managed string.
        let res = unsafe { hew_glob(cp.as_ptr()) };
        assert!(!res.is_null());
        // SAFETY: res is a live HewGlobResult.
        assert!(unsafe { hew_glob_is_valid(res) });
        // SAFETY: res is a live HewGlobResult.
        assert_eq!(unsafe { hew_glob_count(res) }, 1);
        // SAFETY: res is live; index 0 is valid.
        let p0 = unsafe { hew_glob_get(res, 0) };
        assert!(!p0.is_null());
        // SAFETY: p0 is a live managed string from string_from_str.
        let matched = unsafe { string_as_str(p0) }.to_owned();
        assert!(
            !matched.contains('\\'),
            "expected '/' separators, got {matched}"
        );
        assert!(matched.ends_with("a.txt"));
        // SAFETY: p0 is a live managed string from string_from_str.
        unsafe { string_release(p0) };
        // SAFETY: res is a live HewGlobResult.
        unsafe { hew_glob_free(res) };
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn glob_no_match_reflects_the_platform_contract() {
        let p = ManagedString::new("/tmp/hew_path_glob_nomatch_*_zzz_999");
        // SAFETY: p is a live managed string.
        let res = unsafe { hew_glob(p.as_ptr()) };
        assert!(!res.is_null());
        // SAFETY: res is a live HewGlobResult.
        let count = unsafe { hew_glob_count(res) };
        assert_eq!(count, 0);
        // Zero matches is a valid, error-free walk on every platform now
        // that Windows glob support is implemented.
        // SAFETY: res is a live HewGlobResult.
        assert!(unsafe { hew_glob_is_valid(res) });
        assert_eq!(glob_error_text(res), "");
        // SAFETY: res is live.
        unsafe { hew_glob_free(res) };
    }

    // An aborted walk must be distinguishable from "no matches". A directory with no read permission is the portable POSIX reproducer:
    // GLOB_ERR makes glob(3) return GLOB_ABORTED with zero paths collected.
    #[cfg(target_family = "unix")]
    #[test]
    fn glob_unreadable_directory_reports_failure_not_no_matches() {
        use std::os::unix::fs::PermissionsExt as _;

        let dir = test_dir("glob_denied");
        let denied = dir.join("denied");
        std::fs::create_dir_all(&denied).unwrap();
        std::fs::write(denied.join("present.txt"), "x").unwrap();
        std::fs::set_permissions(&denied, std::fs::Permissions::from_mode(0o000)).unwrap();

        let readable = std::fs::read_dir(&denied).is_ok();
        // A privileged test runner can read a 0o000 directory; the abort
        // condition does not exist there, so there is nothing to assert.
        if !readable {
            let pattern = format!("{}/*", denied.to_str().unwrap());
            let cp = ManagedString::new(pattern);
            // SAFETY: cp is a live managed string.
            let res = unsafe { hew_glob(cp.as_ptr()) };
            assert!(!res.is_null());
            // SAFETY: res is a live HewGlobResult.
            assert_eq!(unsafe { hew_glob_count(res) }, 0);
            // SAFETY: res is a live HewGlobResult.
            let completed = unsafe { hew_glob_is_valid(res) };
            assert!(
                !completed,
                "an aborted walk must not report as a completed expansion"
            );
            assert!(glob_error_text(res).contains("aborted"));
            // SAFETY: res is live.
            unsafe { hew_glob_free(res) };
        }

        std::fs::set_permissions(&denied, std::fs::Permissions::from_mode(0o755)).unwrap();
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn glob_null_pattern_reports_failure() {
        // SAFETY: null is the value under test; hew_glob handles it.
        let res = unsafe { hew_glob(std::ptr::null()) };
        assert!(!res.is_null());
        // SAFETY: res is a live HewGlobResult.
        let count = unsafe { hew_glob_count(res) };
        assert_eq!(count, 0);
        // SAFETY: res is a live HewGlobResult.
        assert!(!unsafe { hew_glob_is_valid(res) });
        // SAFETY: res is a live HewGlobResult.
        let error_kind = unsafe { hew_glob_error_kind(res) };
        assert_eq!(error_kind, GLOB_ERR_INVALID_PATTERN);
        assert!(glob_error_text(res).contains("pattern is null"));
        // SAFETY: res is live.
        unsafe { hew_glob_free(res) };
    }

    #[cfg(unix)]
    #[test]
    fn glob_unreadable_dir_named_unsupported_still_reports_io_kind() {
        use std::os::unix::fs::PermissionsExt as _;

        let dir = test_dir("glob_denied_adversarial_name");
        let denied = dir.join("unsupported invalid pattern");
        std::fs::create_dir_all(&denied).unwrap();
        std::fs::write(denied.join("present.txt"), "x").unwrap();
        std::fs::set_permissions(&denied, std::fs::Permissions::from_mode(0o000)).unwrap();

        let readable = std::fs::read_dir(&denied).is_ok();
        if !readable {
            let pattern = format!("{}/*", denied.to_str().unwrap());
            let cp = ManagedString::new(pattern);
            // SAFETY: cp is a live managed string.
            let res = unsafe { hew_glob(cp.as_ptr()) };
            assert!(!res.is_null());
            // SAFETY: res is a live HewGlobResult.
            assert!(!unsafe { hew_glob_is_valid(res) });
            // SAFETY: res is a live HewGlobResult.
            let error_kind = unsafe { hew_glob_error_kind(res) };
            assert_eq!(
                error_kind, GLOB_ERR_IO,
                "user-controlled path text must never override GLOB_ERR_IO"
            );
            let detail = glob_error_text(res);
            assert!(detail.contains("unsupported"));
            assert!(detail.contains("invalid pattern"));
            // SAFETY: res is live.
            unsafe { hew_glob_free(res) };
        }

        std::fs::set_permissions(&denied, std::fs::Permissions::from_mode(0o755)).unwrap();
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn glob_is_valid_and_error_handle_null_result() {
        // SAFETY: null is explicitly allowed by both contracts.
        assert!(!unsafe { hew_glob_is_valid(std::ptr::null_mut()) });
        assert!(glob_error_text(std::ptr::null_mut()).contains("null"));
    }

    #[test]
    fn glob_free_null_is_safe() {
        // SAFETY: null is explicitly allowed by hew_glob_free's contract.
        unsafe { hew_glob_free(std::ptr::null_mut()) };
    }

    #[test]
    fn glob_count_null_returns_zero() {
        // SAFETY: null is explicitly allowed by hew_glob_count's contract.
        assert_eq!(unsafe { hew_glob_count(std::ptr::null_mut()) }, 0);
    }

    #[test]
    fn glob_get_null_result_returns_null() {
        // SAFETY: null result is explicitly allowed by hew_glob_get's contract.
        assert!(unsafe { hew_glob_get(std::ptr::null_mut(), 0) }.is_null());
    }

    #[test]
    fn glob_get_out_of_range_returns_null() {
        let p = ManagedString::new("/tmp/hew_path_glob_oor_*_zzz_999");
        // SAFETY: p is a live managed string.
        let res = unsafe { hew_glob(p.as_ptr()) };
        assert!(!res.is_null());
        // SAFETY: res is live; index 99 is out of range for zero matches.
        let ptr = unsafe { hew_glob_get(res, 99) };
        assert!(ptr.is_null());
        // SAFETY: res is live.
        unsafe { hew_glob_free(res) };
    }

    /// Deterministic check of the Unix glob entry decoder independent of
    /// whether the host filesystem (such as ZFS or APFS) permits creating
    /// non-UTF-8 filenames.
    #[cfg(target_family = "unix")]
    #[test]
    fn glob_unix_entry_decoder_rejects_non_utf8_bytes() {
        assert_eq!(
            decode_unix_glob_entry(c"/tmp/ok.txt", "/tmp/*.txt")
                .ok()
                .as_deref(),
            Some("/tmp/ok.txt")
        );

        match decode_unix_glob_entry(c"/tmp/bad_\xff.txt", "/tmp/*.txt") {
            Err(GlobFailure::Io(detail)) => {
                assert!(detail.contains("non-UTF-8"), "got: {detail}");
                assert!(detail.contains("/tmp/*.txt"), "got: {detail}");
            }
            other => panic!("expected GlobFailure::Io for non-UTF-8 entry, got {other:?}"),
        }
    }

    #[cfg(target_family = "unix")]
    #[test]
    fn glob_non_utf8_entry_reports_io_failure() {
        use std::ffi::OsStr;
        use std::os::unix::ffi::OsStrExt as _;

        let dir = test_dir("glob_non_utf8");
        let valid_file = dir.join("ok.txt");
        std::fs::write(&valid_file, "ok").unwrap();
        let bad_file = dir.join(OsStr::from_bytes(b"bad_\xff.txt"));
        // Filesystems such as APFS reject non-UTF-8 filenames at creation time;
        // only assert when the underlying filesystem permits the entry.
        if std::fs::write(&bad_file, "bad").is_ok() {
            let pattern = format!("{}/*.txt", dir.to_str().unwrap());
            let cp = ManagedString::new(pattern);
            // SAFETY: cp is a live managed string.
            let res = unsafe { hew_glob(cp.as_ptr()) };
            assert!(!res.is_null());
            // SAFETY: res is a live HewGlobResult.
            let valid = unsafe { hew_glob_is_valid(res) };
            assert!(
                !valid,
                "non-UTF-8 match must fail closed rather than silently dropping entries"
            );
            // SAFETY: res is a live HewGlobResult.
            assert_eq!(unsafe { hew_glob_error_kind(res) }, GLOB_ERR_IO);
            // SAFETY: res is a live HewGlobResult.
            assert_eq!(unsafe { hew_glob_count(res) }, 0);
            assert!(glob_error_text(res).contains("non-UTF-8"));
            // SAFETY: res is live.
            unsafe { hew_glob_free(res) };
        }
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[test]
    fn absolute_is_confined_under_generator_policy() {
        if let Some(root) = std::env::var_os("HEW_PATH_ABS_GEN_ROOT") {
            let root = PathBuf::from(root);
            let dot = ManagedString::new(".");
            let rel_input = ManagedString::new("input.json");
            let undeclared = ManagedString::new(root.join("other.txt").to_str().unwrap());
            let declared_input = ManagedString::new(root.join("input.json").to_str().unwrap());
            let declared_output =
                ManagedString::new(root.join("output/result.hew").to_str().unwrap());
            // SAFETY: every managed string remains live for its call.
            unsafe {
                // Relative paths must not leak host cwd even when root is readable.
                assert!(hew_path_absolute(dot.as_ptr()).is_null());
                assert_eq!(
                    crate::stream_error::take_last_error_kind(),
                    crate::stream_error::IO_ERROR_KIND_PERMISSION_DENIED
                );
                assert!(hew_path_absolute(rel_input.as_ptr()).is_null());
                assert_eq!(
                    crate::stream_error::take_last_error_kind(),
                    crate::stream_error::IO_ERROR_KIND_PERMISSION_DENIED
                );
                // Undeclared absolute paths are denied like is_file/is_dir.
                assert!(hew_path_absolute(undeclared.as_ptr()).is_null());
                assert_eq!(
                    crate::stream_error::take_last_error_kind(),
                    crate::stream_error::IO_ERROR_KIND_PERMISSION_DENIED
                );
                // Re-trigger a denial without consuming the error slots, then
                // verify a subsequent allowed call clears both generic and stream
                // error state.
                assert!(hew_path_absolute(undeclared.as_ptr()).is_null());
                assert!(!crate::hew_last_error().is_null());
                // Declared absolute input succeeds and clears stale error state.
                let abs_in = hew_path_absolute(declared_input.as_ptr());
                assert!(!abs_in.is_null());
                assert!(
                    crate::hew_last_error().is_null(),
                    "allowed hew_path_absolute must clear stale generic last error"
                );
                assert!(
                    crate::stream_error::take_last_error().is_none(),
                    "allowed hew_path_absolute must clear stale stream error"
                );
                assert_eq!(
                    string_as_str(abs_in),
                    std::path::absolute(root.join("input.json"))
                        .unwrap()
                        .to_str()
                        .unwrap()
                );
                string_release(abs_in);
                // Declared absolute output succeeds without leaking staging.
                let abs_out = hew_path_absolute(declared_output.as_ptr());
                assert!(!abs_out.is_null());
                let abs_out_str = string_as_str(abs_out).to_owned();
                string_release(abs_out);
                assert_eq!(
                    abs_out_str,
                    std::path::absolute(root.join("output/result.hew"))
                        .unwrap()
                        .to_str()
                        .unwrap()
                );
                assert!(!abs_out_str.contains("staging"));
            }
            return;
        }

        let dir = test_dir("abs_generator");
        std::fs::create_dir_all(dir.join("staging")).unwrap();
        std::fs::write(dir.join("input.json"), "{}").unwrap();
        std::fs::write(dir.join("other.txt"), "secret").unwrap();
        let record = serde_json::json!({
            "read_files": [&dir, dir.join("input.json")],
            "read_roots": [],
            "output": dir.join("output"),
            "staging": dir.join("staging"),
        });
        let child = std::process::Command::new(std::env::current_exe().unwrap())
            .args([
                "--exact",
                "path::tests::absolute_is_confined_under_generator_policy",
                "--nocapture",
            ])
            .current_dir(&dir)
            .env("HEW_PATH_ABS_GEN_ROOT", &dir)
            .env("HEW_GENERATE_POLICY", record.to_string())
            .output()
            .unwrap();
        let _ = std::fs::remove_dir_all(&dir);
        assert!(
            child.status.success(),
            "child failed:\nstdout:\n{}\nstderr:\n{}",
            String::from_utf8_lossy(&child.stdout),
            String::from_utf8_lossy(&child.stderr)
        );
    }
}
